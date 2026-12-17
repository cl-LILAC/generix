;;;; Run via make test-side2. The screenshot runs in a separate wlroots process.
;;;;
;;;; Every connection here goes to a mock side2d on a private temporary socket.
;;;; Nothing in this file may reach the user's running side2d. The buffers under
;;;; review and the terminals live in the mock's memory: no file named here is
;;;; written and no real terminal is attached, typed into or resized.
;;;; Remote hosts are mocks too: the ssh tunnel starter is replaced by a test
;;;; double before anything connects, so no ssh process is ever started.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.side2-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications #:generix.test-helpers)
  (:local-nicknames (#:mc #:generix.side2-ui) (#:fp #:generix.front-panel)
                    (#:apps #:generix.apps) (#:wb #:generix.workbench)
                    (#:plugins #:generix.plugins)))
(in-package #:generix.side2-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

;;; The default socket must never resolve to a live daemon from this process.
(defvar *directory*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-test-~D" (string-right-trim "/" base) (sb-posix:getpid))))
    (sb-posix:mkdir dir #o700)
    dir))
(defun socket-path (name) (format nil "~A/~A.sock" *directory* name))
(sb-posix:setenv "SIDE2_SOCKET" (socket-path "nothing-listens-here") 1)
(setf mc:*side2-auto-connect* nil
      mc:*side2-names-persist-p* nil)

;;; No ssh may run from this process either. A remote host's tunnel is a struct,
;;; and the local end of it is a socket in the private directory, where a mock
;;; listens when the scenario wants the host to be up.
(defstruct fake-tunnel endpoint (alive t) (stopped nil))
(defvar *tunnels* nil "Every tunnel the fake starter made, newest first.")
(defvar *tunnel-refusals* nil "ssh hosts whose tunnel the fake starter will not start.")
(defun fake-tunnel-starter (endpoint)
  (if (member (endpoint-ssh-host endpoint) *tunnel-refusals* :test #'string=)
      (values nil (format nil "ssh: connect to host ~A: no route to host"
                          (endpoint-ssh-host endpoint)))
      (first (push (make-fake-tunnel :endpoint endpoint) *tunnels*))))
(defun fake-tunnel-stopper (tunnel)
  (setf (fake-tunnel-alive tunnel) nil (fake-tunnel-stopped tunnel) t))
(defun fake-tunnel-alive-p (tunnel) (fake-tunnel-alive tunnel))
(setf *ssh-tunnel-starter* 'fake-tunnel-starter
      *ssh-tunnel-stopper* 'fake-tunnel-stopper
      *ssh-tunnel-alive-p* 'fake-tunnel-alive-p
      *side2-forward-directory* *directory*)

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
(sb-alien:define-alien-routine ("gx_mock_rename_terminal" mock-rename-terminal) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64))
  (name (sb-alien:c-string :external-format :utf-8)))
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

(sb-alien:define-alien-routine ("gx_mock_term_write" mock-term-write) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64))
  (text (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_term_script" mock-term-script) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64)) (count sb-alien:int))
(sb-alien:define-alien-routine ("gx_mock_term_reset" mock-term-reset) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64))
  (cols sb-alien:unsigned-int) (rows sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_term_history" mock-term-history) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_term_attached" mock-term-attached) sb-alien:int
  (mock sb-sys:system-area-pointer) (session (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_key_log" %mock-key-log) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer)
  (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_input_log" %mock-input-log) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer)
  (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_last_terminal_argv" %mock-last-terminal-argv) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer)
  (cap sb-alien:unsigned-int))

(sb-alien:define-alien-routine ("gx_mock_select_space" mock-select-space) sb-alien:int
  (mock sb-sys:system-area-pointer) (space (sb-alien:unsigned 64)))
(sb-alien:define-alien-routine ("gx_mock_workspace_text" %mock-workspace-text) sb-alien:int
  (mock sb-sys:system-area-pointer) (out sb-sys:system-area-pointer) (cap sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("gx_mock_push_transcript" mock-push-transcript) sb-alien:int
  (mock sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8))
  (jsonl-line (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_set_image" %mock-set-image) sb-alien:int
  (mock sb-sys:system-area-pointer)
  (path (sb-alien:c-string :external-format :utf-8))
  (bytes sb-sys:system-area-pointer) (len sb-alien:unsigned-int)
  (mime (sb-alien:c-string :external-format :utf-8)))
(sb-alien:define-alien-routine ("gx_mock_add_fleet_peer" mock-add-fleet-peer) sb-alien:int
  (mock sb-sys:system-area-pointer)
  (id (sb-alien:c-string :external-format :utf-8))
  (label (sb-alien:c-string :external-format :utf-8))
  (ssh (sb-alien:c-string :external-format :utf-8))
  (rtt-ms sb-alien:unsigned-int)
  (target-socket-path (sb-alien:c-string :external-format :utf-8)))

(defun mock-set-image (mock path octets &optional (mime "image/png"))
  (sb-sys:with-pinned-objects (octets)
    (%mock-set-image mock path (sb-sys:vector-sap octets) (length octets) mime)))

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
(defconstant +attaches+ 23)
(defconstant +detaches+ 24)
(defconstant +last-attach-session+ 25)
(defconstant +resizes+ 26)
(defconstant +last-resize-cols+ 27)
(defconstant +last-resize-rows+ 28)
(defconstant +keys+ 29)
(defconstant +inputs+ 32)
(defconstant +history-reads+ 33)
(defconstant +last-resize-cell+ 36)
(defconstant +space-creates+ 37)
(defconstant +space-updates+ 38)
(defconstant +space-selects+ 39)
(defconstant +tab-creates+ 40)
(defconstant +tab-updates+ 41)
(defconstant +tab-closes+ 42)
(defconstant +tab-selects+ 43)
(defconstant +terminal-creates+ 44)
(defconstant +workspace-refusals+ 45)
(defconstant +transcript-finds+ 46)
(defconstant +transcript-tails+ 47)
(defconstant +transcript-watches+ 48)
(defconstant +transcript-unwatches+ 49)
(defconstant +terminal-renames+ 50)
(defconstant +space-deletes+ 51)
(defconstant +terminal-closes+ 52)
(defconstant +last-close-session+ 53)
(defconstant +last-close-signal+ 54)
(defconstant +terminal-clear-flags+ 55)
(defconstant +last-clear-flags-session+ 56)
(defconstant +client-negotiates+ 57)
(defconstant +pings+ 58)
(defconstant +image-fetches+ 59)
(defconstant +fleet-peers-lists+ 60)
(defconstant +fleet-peer-upserts+ 61)
(defconstant +fleet-peer-removes+ 62)
(defconstant +fleet-peer-reconnects+ 63)
(defconstant +fleet-binds+ 64)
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
(defun mock-last-terminal-argv (&optional (mock *mock*))
  (mock-string (lambda (out cap) (%mock-last-terminal-argv mock out cap))))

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
(defun press (button state &optional (mods 0))
  (hal-inject-pointer-button (session-backend *session*) button state mods)
  (pump))
(defun drop-stale-toast-boxes ()
  "Works around a Generix bug in code this suite does not own: when the last
toast goes, %sync-notifications hides the toast layer but leaves
*toast-hit-boxes* behind, so clicks where a toast used to be never reach the
window under it. Mission Control's last tabs sit in that corner."
  (unless (list-notifications) (setf generix.notifications::*toast-hit-boxes* nil)))
(defun click (node &optional (button 272) (mods 0))
  (drop-stale-toast-boxes)
  (pump 2)
  (at (+ (ui-x node) 5) (+ (ui-y node) 6))
  (press button 1 mods) (press button 0 mods))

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

(defun mock-socket-ownership-test ()
  (let* ((path (socket-path "owned")) (mock (mock-start path 4 1)))
    (assert (plusp (sb-sys:sap-int mock)))
    (unwind-protect
         (progn
           (check "A second mock cannot displace the listening mock"
             (zerop (sb-sys:sap-int (mock-start path 4 2))))
           (sb-posix:unlink path)
           (with-open-file (out path :direction :output :if-does-not-exist :create)
             (write-line "replacement" out)))
      (mock-stop mock))
    (check "Stopping the mock preserves a replacement at its old socket path"
      (with-open-file (in path) (string= (read-line in) "replacement")))
    (delete-file path)))

(defun lazy-wake-tests ()
  (multiple-value-bind (entered signal-entry) (sb-posix:pipe)
    (multiple-value-bind (gate release) (sb-posix:pipe)
      (let ((pair (sb-alien:make-alien sb-alien:int 2))
            (started (sb-thread:make-semaphore))
            (done (sb-thread:make-semaphore))
            (thread nil) (endpoint nil))
        (unwind-protect
             (progn
               (setf (sb-alien:deref pair 0) signal-entry (sb-alien:deref pair 1) gate)
               (assert (not (side2-available-p)))
               (side2-set-wake-callback (sb-sys:find-foreign-symbol-address "gx_mock_blocking_wake")
                                        (sb-sys:sap-int (sb-alien:alien-sap pair)))
               (setf endpoint (side2-connect :socket-path (socket-path "wake-test")))
               (check "A first lazy connect installs the previously requested wake callback"
                 (sb-sys:wait-until-fd-usable entered :input 3))
               (setf thread
                     (sb-thread:make-thread
                      (lambda ()
                        (sb-thread:signal-semaphore started)
                        (side2-set-wake-callback 0 0)
                        (sb-thread:signal-semaphore done))))
               (sb-thread:wait-on-semaphore started)
               (check "Unregister waits for the native callback already using its context"
                 (not (sb-thread:wait-on-semaphore done :timeout 0.1))))
          (sb-posix:close release)
          (when thread (sb-thread:join-thread thread))
          (side2-set-wake-callback 0 0)
          (when endpoint (side2-disconnect endpoint))
          (mapc #'sb-posix:close (list entered signal-entry gate))
          (sb-alien:free-alien pair))))))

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
    ;; The terminal: observer attach, the screen, input, the opt-in resize and scrollback.
    ("terminal-attach" "0000001A0006000000000000002900000000000000070000000000000000")
    ("terminal-detach" "000000120007000000000000002A0000000000000007")
    ("terminal-frame" "00000058000E00000000000000000000000000000007000000000000000900000200030000010002010100000001000000020000000200000001000003BB010200000002001020300101000000000000000000000000000000000000")
    ("terminal-key-event" "0000001E0009000000000000002B0000000000000007000000160100020000000163")
    ("terminal-input-bytes" "000000190008000000000000002C0000000000000007000000036C730D")
    ("terminal-resize" "0000001A000A000000000000002D00000000000000070064001E00080010")
    ("terminal-scrollback-read" "0000001A000B000000000000002E000000000000000700000078000000C8")
    ("scrollback-rows" "0000003B000C000000000000002E0000000000000007000000000000014100000001000000780000000100000001000003BB01020000000200102030010100")
    ("ack" "0000000A001F0000000000000023")
    ;; Workspace edits and their replies.
    ("space-create" "00000029004D0000000000000033000000056E6F7465730000000A2F7372632F6E6F7465730000000000000000")
    ("space-update" "0000005C004E000000000000003400000000000000010000000C67656E657269782D6E6578740000000C2F7372632F67656E6572697800000000000000000000000100000004686F7374000000056C6F63616C000000097B22687565223A377D")
    ("space-select" "00000012005000000000000000350000000000000001")
    ("tab-create" "00000071005100000000000000360000000000000001000000057368656C6C00000000010000000001F4000000000000000000000000000000000800000000000000000000000001000000057368656C6C0000000C2F7372632F67656E657269780000000000000000000000000000000000000000")
    ("tab-update" "00000190005200000000000000370000000000000002000000066167656E74730000000004000000050101000001F400000001000000020000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001F400000000000000000000000000000000070000000000000000000000000100000006636C61756465000000000000000200000006636C61756465000000082D2D726573756D6500000006636C617564650000000001000000019000000003000000040000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001F400000000000000000100000000000000000000000000000004000000000000000000000000000000000000000000000000000000000001F4000000000000000000000000000000000800000000000000000000000001000000057368656C6C0000000C2F7372632F67656E6572697800000000000000000000000000000001000000047465616D0000000275690000000A7B2269636F6E223A317D")
    ("tab-close" "00000012005400000000000000380000000000000002")
    ("tab-select" "0000001A0055000000000000003900000000000000010000000000000002")
    ("terminal-create" "000000220002000000000000003A005000180000000C2F7372632F67656E6572697800000000")
    ("space-state" "000000630059000000000000003300000000000000010000000767656E657269780000000C2F7372632F67656E6572697800000000000000020000000100000000000000020000000100000004686F7374000000056C6F63616C000000097B22687565223A377D")
    ("tab-state" "00000117005A000000000000003600000000000000020000000000000001000000066167656E74730000000001000000030101000001F400000001000000020000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001F400000000000000000000000000000000070000000000000000000000000100000006636C61756465000000000000000200000006636C61756465000000082D2D726573756D6500000006636C61756465000000000000000001F4000000000000000001000000000000000000000000000000040000000000000000000000000000000000000000000000000000000001000000047465616D0000000275690000000A7B2269636F6E223A317D")
    ("terminal-created" "000000320003000000000000003A00000000000000080000000000000008000000000000000101005000180000000000000000000000")))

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

(defun frame-reader (octets)
  "A reader of side2's wire fields in OCTETS, starting after the frame header:
length, opcode and request id. Integers are big-endian; a string and a list
carry a 32-bit count."
  (let ((position 14))
    (labels ((int (width)
               (let ((value 0))
                 (dotimes (i width value)
                   (setf value (+ (* 256 value) (aref octets position)))
                   (incf position))))
             (text ()
               (let* ((length (int 4)) (end (+ position length)))
                 (prog1 (sb-ext:octets-to-string (subseq octets position end)
                                                 :external-format :utf-8)
                   (setf position end))))
             (many (reader) (loop repeat (int 4) collect (funcall reader))))
      (lambda (kind)
        (ecase kind
          (:u8 (int 1)) (:u16 (int 2)) (:u32 (int 4)) (:u64 (int 8))
          (:string (text)) (:strings (many #'text))
          (:labels (many (lambda () (cons (text) (text)))))
          (:end (= position (length octets))))))))

(defun read-fields (reader &rest kinds) (mapcar (lambda (kind) (funcall reader kind)) kinds))
(defun read-split-nodes (reader)
  "A vector<SplitNode>, each node with its KeepSpec, in protocol.hpp's field order."
  (loop repeat (funcall reader :u32)
        collect (read-fields reader :u8 :u8 :u32 :u32 :u32 :u8 :u64 :u64 :string
                             :u8 :string :string :strings :string :string)))

(defun workspace-wire-tests ()
  "The edits Generix sends, field by field as shared/protocol.hpp declares them."
  (flet ((fixture (name) (frame-reader (side2-wire-fixture name)))
         (header (name) (let ((octets (side2-wire-fixture name)))
                          (list (+ (* 256 (aref octets 4)) (aref octets 5)) (aref octets 13)
                                (= (- (length octets) 4)
                                   (+ (ash (aref octets 2) 8) (aref octets 3)))))))
    (check "SpaceCreate, SpaceUpdate and SpaceSelect carry protocol.hpp's fields in order"
      (and (equal '(77 51 t) (header "space-create"))
           (equal '("notes" "/src/notes" nil "" t)
                  (read-fields (fixture "space-create") :string :string :labels :string :end))
           ;; A rename sends the Space's directory, labels and metadata back, and
           ;; a zero tab id, which side2d reads as "keep the active tab".
           (equal '(78 52 t) (header "space-update"))
           (equal '(1 "generix-next" "/src/generix" 0 (("host" . "local")) "{\"hue\":7}" t)
                  (read-fields (fixture "space-update")
                               :u64 :string :string :u64 :labels :string :end))
           (equal '(80 53 t) (header "space-select"))
           (equal '(1 t) (read-fields (fixture "space-select") :u64 :end))))
    (check "TabCreate, TabClose, TabSelect and TerminalCreate carry protocol.hpp's fields in order"
      (and (equal '(81 54 t) (header "tab-create"))
           (let ((reader (fixture "tab-create")))
             (and (equal '(1 "shell" 0) (read-fields reader :u64 :string :u8))
                  ;; One new terminal pane, kept by side2 as a shell in its directory.
                  (equal '((0 0 500 0 0 0 8 0 "" 1 "shell" "/src/generix" nil "" ""))
                         (read-split-nodes reader))
                  (equal '(nil "" t) (read-fields reader :labels :string :end))))
           (equal '(84 56 t) (header "tab-close"))
           (equal '(2 t) (read-fields (fixture "tab-close") :u64 :end))
           (equal '(85 57 t) (header "tab-select"))
           (equal '(1 2 t) (read-fields (fixture "tab-select") :u64 :u64 :end))
           (equal '(2 58 t) (header "terminal-create"))
           (equal '(80 24 "/src/generix" nil t)
                  (read-fields (fixture "terminal-create") :u16 :u16 :string :strings :end))))
    (check "TabUpdate carries the whole tab: title, pin, active leaf, every node with its keep spec, labels, metadata"
      (let ((reader (fixture "tab-update")))
        (and (equal '(82 55 t) (header "tab-update"))
             (equal '(2 "agents" 0 4) (read-fields reader :u64 :string :u8 :u32))
             (equal '((1 1 500 1 2 0 0 0 "" 0 "" "" nil "" "")
                      ;; The claude pane goes back as side2d had it.
                      (0 0 500 0 0 0 7 0 "" 1 "claude" "" ("claude" "--resume") "claude" "")
                      (1 0 400 3 4 0 0 0 "" 0 "" "" nil "" "")
                      (0 0 500 0 0 1 0 4 "" 0 "" "" nil "" "")
                      (0 0 500 0 0 0 8 0 "" 1 "shell" "/src/generix" nil "" ""))
                    (read-split-nodes reader))
             (equal '((("team" . "ui")) "{\"icon\":1}" t)
                    (read-fields reader :labels :string :end)))))
    (check "SpaceState, TabState and TerminalCreated replies decode to what the request made"
      (and (equal '(:kind :object :full nil :request 51 :what :space :id 1)
                  (side2-decode-frame (side2-wire-fixture "space-state")))
           (equal '(:kind :object :full nil :request 54 :what :tab :id 2)
                  (side2-decode-frame (side2-wire-fixture "tab-state")))
           (equal '(:kind :object :full nil :request 58 :what :terminal :id 8)
                  (side2-decode-frame (side2-wire-fixture "terminal-created")))
           ;; The requests themselves are nothing a client reads.
           (eq :reply (getf (side2-decode-frame (side2-wire-fixture "tab-update")) :kind))))
    (check "Phase 4 starts switched off: no Activity pairing, no hook, no remote host"
      (and (null *side2-sync-activities-p*) (null (list-side2-hooks))
           (null (side2-remote-hosts)) (side2-layout-available-p)))))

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
(defun working-led ()
  (let ((box (instrument-box)))
    (front-panel-canvas-pixel box (+ 11 (floor (presentation-box-w box) 2)) 27)))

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
  (check "Tree shows the daemon, 2 Spaces, 3 Tabs and 4 flat Shells (zero split rows)"
    (let ((labels (row-labels :tree)))
      (and (= 10 (length labels))
           (search "CONNECTED rev 4" (first labels))
           (not (some (lambda (lbl) (search "split  " lbl)) labels))
           (equal (rest labels)
                  '("generix  (active)" "agents"
                    "claude #1  WORKING" "codex #2  IDLE"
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
           (null (find-id :dismiss))
           (find-id '(:jump-blocked 2))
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
    (click (row-for :agents (agent 2)) 273 #x40)
    (pump 4)
    (let ((inspector (session-inspector-win *session*)))
      (check "Super+right-click on an agent row opens it in the Object Inspector"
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
  (let ((lists (mock-counter *mock* +terminal-lists+)) (failure nil))
    (generix.side2::%next-request-id *endpoint* (lambda (event) (setf failure event)))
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
      (and (search "overflow" (getf failure :message))
           (= 1 (mock-counter *mock* +terminal-lists+))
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
(defun click-view-row (row &optional (button 272) (mods 0))
  (let ((scroll (find-id :review-scroll)))
    (drop-stale-toast-boxes)
    (pump 2)
    (at (+ (ui-x scroll) mc::*review-gutter* 40)
        (+ (ui-y (review-node)) 3 (* (position row (mc::view-rows (review-node))) mc::*review-row-height*) 8))
    (press button 1 mods) (press button 0 mods) (pump 2)))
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
         (equal '("Agents" "Status" "Prompts" "Reviewer" "Terminal")
                (generix.ui::tab-titles (find-id :tabs)))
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
      (click-view-row (view-row :context 3) 273 #x40)
      (pump 4)
      (let ((inspector (session-inspector-win *session*)))
        (check "Super+right-click on a marked line opens its diagnostic in the Object Inspector"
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
  ;; A Mission Control built before the Reviewer and the Terminal existed
  ;; gains both tabs, in order, on refresh.
  (let ((old (find-id :reviewer)) (old-terminal (find-id :terminal)))
    (ui-detach old)
    (ui-detach old-terminal)
    (remhash :reviewer (mc::widgets *app*))
    (remhash :terminal (mc::widgets *app*))
    (setf (ui-selected-index (find-id :tabs)) 0)
    (pump 2)
    (check "An older Mission Control instance gains the Reviewer and Terminal tabs after a hot reload"
      (and (not (eq old (find-id :reviewer))) (typep (find-id :reviewer) 'ui-split-pane)
           (not (eq old-terminal (find-id :terminal)))
           (typep (find-id :terminal-view) 'mc::ui-side2-terminal)
           (equal (list (find-id :reviewer) (find-id :terminal))
                  (nthcdr 3 (ui-children (find-id :tabs))))
           (equal '("Agents" "Status" "Prompts" "Reviewer" "Terminal")
                  (generix.ui::tab-titles (find-id :tabs)))))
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

;;; ---------------------------------------------------------------------------
;;; Phase 3: the terminal
;;; ---------------------------------------------------------------------------

(defun vt (&rest parts)
  "Terminal output: ^ in a string stands for ESC and :CRLF for a line break."
  (apply #'concatenate 'string
         (loop for part in parts
               collect (if (eq part :crlf)
                           (coerce '(#\Return #\Newline) 'string)
                           (substitute (code-char 27) #\^ part)))))

(defun term-node () (find-id :terminal-view))
(defun shown-term () (mc::term-terminal (term-node)))
(defun term-id () (side2-object-id (shown-term)))
(defun term-info (key) (getf (side2-terminal-info (shown-term)) key))
(defun term-row (row) (side2-terminal-row-text (shown-term) row))
(defun term-key (index) (aref (mc::term-key (term-node)) index))
(defun term-status () (ui-label-text (find-id :term-status)))
(defun term-write (&rest parts)
  "Have the program in the shown terminal print PARTS and wait for the frame."
  (let ((frames (side2-terminal-frames (shown-term))))
    (mock-term-write *mock* (term-id) (apply #'vt parts))
    (wait-until "a terminal frame" (lambda () (> (side2-terminal-frames (shown-term)) frames)))
    (pump 2)))
(defun key (keysym &optional (mods 0))
  (hal-inject-key (session-backend *session*) 0 keysym mods 1) (pump)
  (hal-inject-key (session-backend *session*) 0 keysym mods 0) (pump))
(defun wheel (notches)
  "Turn the wheel over the terminal: positive NOTCHES scroll down."
  (let ((node (term-node)))
    (at (+ (ui-x node) 30) (+ (ui-y node) 30))
    (app-handle-scroll *app* *win* (session-engine *session*) 0 (* 15.0 notches) (* 120 notches))
    (pump 2)))
(defun mock-key-log () (mock-string (lambda (out cap) (%mock-key-log *mock* out cap))))
(defun mock-input-log () (mock-string (lambda (out cap) (%mock-input-log *mock* out cap))))

(defun canvas-pixel (x y)
  "The RGB of one pixel of the Mission Control window's canvas."
  (let ((canvas (native-window-canvas *win*)))
    (logand #xffffff (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y (canvas-width canvas))))))))
(defun cell-origin (row column)
  (values (+ (term-key mc::+tk-grid-x+) (* column (term-key mc::+tk-cell-w+)))
          (+ (term-key mc::+tk-grid-y+) (* row (term-key mc::+tk-cell-h+)))))
(defun cell-pixel (row column &optional (dx :middle) (dy :middle))
  (multiple-value-bind (x y) (cell-origin row column)
    (canvas-pixel (+ x (if (eq dx :middle) (floor (term-key mc::+tk-cell-w+) 2) dx))
                  (+ y (if (eq dy :middle) (floor (term-key mc::+tk-cell-h+) 2) dy)))))
(defun cell-inked-p (row column ground)
  "True when any pixel of the cell differs from GROUND."
  (multiple-value-bind (x y) (cell-origin row column)
    (loop for dy below (term-key mc::+tk-cell-h+)
            thereis (loop for dx below (term-key mc::+tk-cell-w+)
                            thereis (/= ground (canvas-pixel (+ x dx) (+ y dy)))))))
(defun grid-pixels ()
  "Every pixel of the grid area, to compare two ways of painting it."
  (let* ((sap (mc::term-view (term-node)))
         (x0 (sb-sys:signed-sap-ref-32 sap 32)) (y0 (sb-sys:signed-sap-ref-32 sap 36))
         (x1 (sb-sys:signed-sap-ref-32 sap 40)) (y1 (sb-sys:signed-sap-ref-32 sap 44))
         (pixels (make-array (* (- x1 x0) (- y1 y0)) :element-type '(unsigned-byte 32))) (i 0))
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (setf (aref pixels i) (canvas-pixel x y)) (incf i)))
    pixels))
(defun row-rect (first-row last-row)
  "The rectangle the painter reports for grid rows FIRST-ROW to LAST-ROW."
  (let* ((sap (mc::term-view (term-node))) (cell-h (term-key mc::+tk-cell-h+))
         (x (term-key mc::+tk-grid-x+))
         (top (max (sb-sys:signed-sap-ref-32 sap 36)
                   (+ (term-key mc::+tk-grid-y+) (* first-row cell-h))))
         (bottom (min (sb-sys:signed-sap-ref-32 sap 44)
                      (+ (term-key mc::+tk-grid-y+) (* (1+ last-row) cell-h))))
         (right (min (sb-sys:signed-sap-ref-32 sap 40)
                     (+ x (* (term-key mc::+tk-cols+) (term-key mc::+tk-cell-w+))))))
    (list x top (- right x) (- bottom top))))
(defun last-rect () (coerce (mc::term-last-rect (term-node)) 'list))
(defun theme-rgb (accessor) (ash (funcall accessor (generix.theme:active-theme)) -8))
(defun ansi (index)
  (svref (if (generix.theme:theme-well-light-p (generix.theme:active-theme))
             mc::*terminal-ansi-light* mc::*terminal-ansi-dark*)
         index))

(defun ghostty-header-keys ()
  "Key names and codes from the Ghostty header in the side2 tree, when it is there."
  (let ((header (loop for root in (list (uiop:getenv "SIDE2_DIR") "../side2d" "../../side2" "../side2")
                      for path = (and root (probe-file
                                            (format nil "~A/.tools/src/ghostty/include/ghostty/vt/key/event.h"
                                                    (string-right-trim "/" root))))
                      when path return path)))
    (when header
      (with-open-file (in header)
        (let ((keys nil) (next 0) (inside nil))
          (loop for line = (read-line in nil) while line
                for text = (string-trim '(#\Space #\Tab) line)
                do (cond ((and inside (plusp (length text)) (char= #\} (char text 0))) (return))
                         ;; The key enum follows the action and modifier enums.
                         ((and (eql 0 (search "GHOSTTY_KEY_" text))
                               (or inside (eql 0 (search "GHOSTTY_KEY_UNIDENTIFIED" text))))
                          (setf inside t)
                          (let* ((end (position-if (lambda (ch) (member ch '(#\, #\Space #\=))) text))
                                 (name (subseq text 12 end))
                                 (equals (position #\= text)))
                            ;; A sentinel set to another constant is not a key.
                            (let ((value (if equals
                                             (parse-integer text :start (1+ equals) :junk-allowed t)
                                             next)))
                              (when value
                                (push (cons name value) keys)
                                (setf next (1+ value))))))))
          keys)))))

(defun key-table-tests ()
  (check "Keysyms map to Ghostty key codes, text and modifiers"
    (and (equal '(20 45 20 6 15 58 53 64 120 78 75 76 77 71 69 74 73 68 72 121 132 63 0)
                (mapcar #'ghostty-key
                        '(#x61 #x7a #x41 #x30 #x39 #xff0d #xff08 #xff09 #xff1b #xff52 #xff54
                          #xff51 #xff53 #xff50 #xff57 #xff55 #xff56 #xffff #xff63 #xffbe #xffc9
                          #x20 #x21)))
         (equal '("a" "A" "!" "" "" "é" "λ")
                (mapcar #'keysym-text (list #x61 #x41 #x21 #xff0d #xffe1 #xe9 #x010003bb)))
         (equal '(0 1 2 4 8 15) (mapcar #'ghostty-mods '(0 1 4 8 #x40 #x4d)))))
  (let ((keys (ghostty-header-keys)))
    (if keys
        (check (format nil "The key table matches the ~D codes in side2's Ghostty header" (length keys))
          (and (= 175 (cdr (assoc "PASTE" keys :test #'string=)))
               (= 175 (reduce #'max keys :key #'cdr))
               (loop for (name keysym)
                       in '(("A" #x61) ("Z" #x7a) ("DIGIT_0" #x30) ("DIGIT_9" #x39) ("ENTER" #xff0d)
                            ("NUMPAD_ENTER" #xff8d) ("BACKSPACE" #xff08) ("TAB" #xff09)
                            ("ESCAPE" #xff1b) ("DELETE" #xffff) ("INSERT" #xff63) ("HOME" #xff50)
                            ("END" #xff57) ("PAGE_UP" #xff55) ("PAGE_DOWN" #xff56)
                            ("ARROW_LEFT" #xff51) ("ARROW_UP" #xff52) ("ARROW_RIGHT" #xff53)
                            ("ARROW_DOWN" #xff54) ("F1" #xffbe) ("F12" #xffc9) ("NUMPAD_0" #xffb0)
                            ("NUMPAD_9" #xffb9) ("SPACE" #x20) ("BACKQUOTE" #x60)
                            ("BACKSLASH" #x5c) ("BRACKET_LEFT" #x5b) ("BRACKET_RIGHT" #x5d)
                            ("COMMA" #x2c) ("EQUAL" #x3d) ("MINUS" #x2d) ("PERIOD" #x2e)
                            ("QUOTE" #x27) ("SEMICOLON" #x3b) ("SLASH" #x2f))
                     always (eql (cdr (assoc name keys :test #'string=)) (ghostty-key keysym)))))
        (format t "~&[SKIP] no Ghostty header found; the key table was not compared with it~%"))))

(defun terminal-attach-tests ()
  (check "Before the Terminal tab is shown nothing is attached"
    (and (zerop (mock-counter *mock* +attaches+)) (zerop (mock-term-attached *mock* 1))
         (null (side2-terminal-info (side2-find-terminal (daemon) 1)))
         (side2-terminals-available-p)))
  (click-tab mc::*terminal-tab*)
  (wait-until "the attached terminal" (lambda () (and (shown-term) (eq :live (term-info :state)))))
  (pump 4)
  (let ((node (term-node)) (terminal (shown-term)))
    (check "Showing the Terminal tab attaches session 1 as an observer: one TerminalAttach, no TerminalResize"
      (and (= 1 (side2-object-id terminal)) (side2-terminal-attached-p terminal)
           (= 1 (mock-counter *mock* +attaches+)) (= 1 (mock-counter *mock* +last-attach-session+))
           (= 1 (mock-term-attached *mock* 1))
           (zerop (mock-counter *mock* +resizes+)) (zerop (mock-counter *mock* +keys+))
           (zerop (mock-counter *mock* +inputs+)) (zerop (mock-counter *mock* +unexpected+))
           (eq :observer (generix.side2::endpoint-resize-policy *endpoint*))))
    (check "The grid keeps the size side2 gave it: 120x40, with the prompt and its colours"
      (and (= 120 (term-info :columns)) (= 40 (term-info :rows))
           (= 1 (term-info :full-frames)) (zerop (term-info :offset))
           (search "dev@generix" (term-row 0))
           (multiple-value-bind (code fg bg attributes) (side2-terminal-cell terminal 0 0)
             (and (= code (char-code #\d)) (equal fg '(:palette . 2)) (equal bg '(:default . 0))
                  (null attributes)))
           (null (term-row 40))))
    (check "The header names the session and its agent, and shows an observer at the live tail"
      (and (search "120x40 observer" (term-status)) (search "live tail" (term-status))
           (search (side2-agent-name (agent 1)) (ui-label-text (find-id :term-session)))
           (equal (list (agent 1) terminal) (mapcar #'ui-object (ui-children (find-id :term-chips))))
           (not (ui-value (find-id :claim-size))) (ui-value (find-id :follow-tail))
           ;; Every header control is on screen, whatever the status says.
           (every (lambda (id)
                    (let ((control (find-id id)))
                      (and (> (ui-w control) 40)
                           (<= (+ (ui-x control) (ui-w control)) (+ (ui-x node) (ui-w node))))))
                  '(:term-session :claim-size :follow-tail))
           (plusp (mc::term-full-paints node))
           ;; The question card gave its room to the terminal.
           (generix.ui::split-collapsed-p (find-id :right))))
    (check "The model describes the attachment: live, at the tail, nothing typed"
      (and (eq :live (term-info :state)) (zerop (term-info :input-errors))
           (string= "" (side2-terminal-error terminal))
           (= 1 (term-info :frames)) (= 1 (side2-terminal-frames terminal))))))

(defun terminal-paint-tests ()
  ;; Another side2 client makes the terminal small enough to show whole.
  (let ((node (term-node)) (resizes (mock-counter *mock* +resizes+)))
    (mock-term-reset *mock* 1 64 20)
    (wait-until "the resized grid" (lambda () (= 64 (term-info :columns))))
    (pump 3)
    (check "A resize by another client is followed, never answered: 64x20 and still no TerminalResize"
      (and (= 20 (term-info :rows)) (search "64x20 observer" (term-status))
           (= resizes (mock-counter *mock* +resizes+))
           (= 64 (term-key mc::+tk-cols+)) (= 20 (term-key mc::+tk-rows+))
           ;; The whole grid fits the view at this size.
           (equal (row-rect 0 19)
                  (list (term-key mc::+tk-grid-x+) (term-key mc::+tk-grid-y+)
                        (* 64 (term-key mc::+tk-cell-w+)) (* 20 (term-key mc::+tk-cell-h+))))))
    (term-write "^[2J^[H"
                "^[3;1H^[41m  ^[0m" "^[3;5H^[48;2;10;20;30m  ^[0m" "^[3;9H^[7m  ^[0m"
                (format nil "^[3;13H~C~C" (code-char #x2588) (code-char #x2500))
                "^[3;17H^[4m  ^[0m" "^[3;21H^[1;38;5;196mB^[0m"
                (format nil "^[3;25H~C" (code-char #x28FF))
                (format nil "^[7;1H~Ce~Cx" (code-char #x6F22) (code-char #x301))
                "^[5;1H$ ")
    (let* ((ground (theme-rgb #'generix.theme:theme-well-base))
           (ink (theme-rgb #'generix.theme:theme-well-fg))
           (cell-h (term-key mc::+tk-cell-h+)) (cell-w (term-key mc::+tk-cell-w+)))
      (check "Backgrounds paint in ANSI, truecolour and inverse; blank cells keep the well colour"
        (and (= (ansi 1) (cell-pixel 2 0)) (= (ansi 1) (cell-pixel 2 1 0 0))
             (= #x0a141e (cell-pixel 2 4)) (= ink (cell-pixel 2 8))
             (= ground (cell-pixel 2 2)) (= ground (cell-pixel 10 40))))
      (check "Box drawing and Braille are drawn by the painter, edge to edge of the cell"
        (and (= ink (cell-pixel 2 12 0 0)) (= ink (cell-pixel 2 12 (1- cell-w) (1- cell-h)))
             ;; The light horizontal line crosses the whole cell at mid height.
             (= ink (cell-pixel 2 13 0 :middle)) (= ink (cell-pixel 2 13 (1- cell-w) :middle))
             (= ground (cell-pixel 2 13 :middle 1))
             (cell-inked-p 2 24 ground) (= ground (cell-pixel 2 24 0 0))))
      (check "Underline, bold and 256-colour attributes reach the grid and the canvas"
        (and (multiple-value-bind (code fg bg attributes) (side2-terminal-cell (shown-term) 2 20)
               (declare (ignore bg))
               (and (= code (char-code #\B)) (equal fg '(:palette . 196))
                    (equal attributes '(:bold))))
             (equal '(:underline) (nth-value 3 (side2-terminal-cell (shown-term) 2 16)))
             ;; A blank underlined cell is only its underline, in the lower half.
             (cell-inked-p 2 16 ground)
             (multiple-value-bind (x y) (cell-origin 2 16)
               (loop for dy below (floor cell-h 2)
                     always (loop for dx below cell-w
                                  always (= ground (canvas-pixel (+ x dx) (+ y dy))))))
             (or (null generix.canvas::*font-regular*) (cell-inked-p 2 20 ground))))
      (check "A wide character takes two cells and a combining mark stays with its letter"
        (and (equal '(:wide) (nth-value 3 (side2-terminal-cell (shown-term) 6 0)))
             (= (char-code #\x) (side2-terminal-cell (shown-term) 6 3))
             (string= (format nil "~Ce~Cx" (code-char #x6F22) (code-char #x301)) (term-row 6))
             (= ground (cell-pixel 6 4))))
      (check "An unfocused terminal shows a hollow cursor where the program left it"
        (and (equal '(2 4) (subseq (term-info :cursor) 0 2))
             (= ink (cell-pixel 4 2 0 0)) (= ground (cell-pixel 4 2)))))
    (click node)
    (pump 3)
    (let ((ink (theme-rgb #'generix.theme:theme-well-fg))
          (ground (theme-rgb #'generix.theme:theme-well-base))
          (right (1- (term-key mc::+tk-cell-w+))) (bottom (1- (term-key mc::+tk-cell-h+))))
      (check "A click gives the terminal the keyboard and a solid cursor"
        (and (eq node (ui-focused-node (ui-app-root *app*)))
             (= ink (cell-pixel 4 2)) (= ink (cell-pixel 4 2 right 0))))
      (term-write "^[5 q")
      (check "A bar cursor is a bar at the left of its cell"
        (and (= 0 (fourth (term-info :cursor)))
             (= ink (cell-pixel 4 2 0 :middle)) (= ground (cell-pixel 4 2 right :middle))))
      (term-write "^[3 q")
      (check "An underline cursor is a line under its cell"
        (and (= 2 (fourth (term-info :cursor)))
             (= ink (cell-pixel 4 2 :middle bottom)) (= ground (cell-pixel 4 2 :middle 0))))
      (term-write "^[2 q"))
    ;; Dirty rows.
    (let* ((root (ui-app-root *app*)) (paints (ui-paint-count root))
           (full (mc::term-full-paints node)) (direct (mc::term-direct-paints node))
           (rows (mc::term-direct-rows node)))
      (term-write "ab")
      (check "One changed row is painted and uploaded alone: the dirty rectangle is exactly row 4"
        (and (= (1+ direct) (mc::term-direct-paints node)) (= (1+ rows) (mc::term-direct-rows node))
             (= full (mc::term-full-paints node)) (= paints (ui-paint-count root))
             (equal (row-rect 4 4) (last-rect))
             (= (fourth (last-rect)) (term-key mc::+tk-cell-h+))
             (string= "$ ab" (term-row 4)) (zerop (term-info :dirty-rows))))
      (term-write "^[10;1Hx^[20;5Hy")
      (check "Rows 4, 9 and 19 changed: three rows are painted and the rectangle bounds them"
        (and (= (+ 2 direct) (mc::term-direct-paints node)) (= (+ 4 rows) (mc::term-direct-rows node))
             (equal (row-rect 4 19) (last-rect))
             (string= "x" (term-row 9)) (string= "    y" (term-row 19))
             (= paints (ui-paint-count root))))
      (term-write "^[5;5H")
      (check "A cursor that only moves repaints the row it left and the row it reached"
        (and (= (+ 6 rows) (mc::term-direct-rows node)) (equal (row-rect 4 19) (last-rect))
             (= (theme-rgb #'generix.theme:theme-well-fg) (cell-pixel 4 4))))
      (let ((incremental (grid-pixels)))
        (ui-invalidate node)
        (pump 3)
        (check "Painting only dirty rows leaves the same pixels as a full render"
          (and (= (1+ full) (mc::term-full-paints node))
               (equalp incremental (grid-pixels))))))))

(defun terminal-wake-tests ()
  (let* ((counter (sb-alien:make-alien (sb-alien:unsigned 64) 1))
         (probe (sb-sys:find-foreign-symbol-address "gx_mock_wake_probe"))
         (address (sb-sys:sap-int (sb-alien:alien-sap counter))))
    (setf (sb-alien:deref counter 0) 0)
    (unwind-protect
         (let ((wakes (getf (endpoint-counters *endpoint*) :wakes)))
           (check "The wake callback is taken for one endpoint"
             (and probe (side2-set-wake-callback probe address *endpoint*)
                  (zerop (sb-alien:deref counter 0))))
           (term-write "c")
           (let ((after-frame (sb-alien:deref counter 0)))
             (mock-set-agent *mock* 2 +working+ "codex" "Wake me" "hook")
             (wait-until "the pushed status"
                         (lambda () (equal "Wake me" (side2-agent-detail (agent 2)))))
             (check "The I/O thread calls it for a terminal frame and again for a pushed event"
               (and (plusp after-frame) (> (sb-alien:deref counter 0) after-frame)
                    (> (getf (endpoint-counters *endpoint*) :wakes) wakes))))
           (side2-set-wake-callback 0 0 *endpoint*)
           (let ((before (sb-alien:deref counter 0)))
             (term-write "d")
             (check "Cleared, it is not called again; frames still arrive by polling"
               (and (= before (sb-alien:deref counter 0)) (string= "$ abcd" (term-row 4))))))
      (side2-set-wake-callback 0 0 *endpoint*)
      (sb-alien:free-alien counter))))

(defun terminal-input-tests ()
  (let ((node (term-node)) (terminal (shown-term)) (full (mc::term-full-paints (term-node)))
        (paints (ui-paint-count (ui-app-root *app*))))
    (term-write "^[2J^[H$ ")
    (key #x68) (key #x69)
    (wait-until "the echo" (lambda () (string= "$ hi" (term-row 0))))
    (check "Typed keys go out as TerminalKeyEvent and their echo comes back into the grid"
      (and (string= "27:0:h;28:0:i;" (mock-key-log)) (= 2 (mock-counter *mock* +keys+))
           (zerop (mock-counter *mock* +inputs+))
           ;; Echo is painted by dirty rows: neither the window nor the grid is
           ;; rendered again for a keystroke.
           (= full (mc::term-full-paints node)) (= paints (ui-paint-count (ui-app-root *app*)))))
    (key #xff08) (key #xff0d)
    (wait-until "the new prompt" (lambda () (string= "$" (term-row 1))))
    (check "Backspace erases and Enter starts a new prompt line"
      (and (string= "$ h" (term-row 0)) (equal '(2 1) (subseq (term-info :cursor) 0 2))
           (search "53:0:;58:0:;" (mock-key-log))))
    (let ((start (length (mock-key-log))))
      (key #x63 4)                      ; Ctrl+C
      (key #x62 8)                      ; Alt+b (Alt+x is the desktop's own palette chord)
      (key #x41 1)                      ; Shift+a
      (key #xe9)                        ; e acute
      (dolist (keysym '(#xff09 #xff1b #xff52 #xff54 #xff51 #xff53 #xff50 #xff57 #xff55 #xff56
                        #xffff #xffbe))
        (key keysym))
      (key #xffe1 1)                    ; Shift alone
      (wait-until "the last key" (lambda () (search "121:0:;" (mock-key-log) :start2 start)))
      (pump 2)
      (check "Ctrl, Alt, Shift, UTF-8, Tab, Escape, arrows, Home/End, PageUp/PageDown, Delete and F1 are encoded; modifiers alone and Super chords are not sent"
        (and (string= (format nil "22:2:c;21:4:b;20:1:A;0:0:~C;64:0:;120:0:;78:0:;75:0:;76:0:;~
                                   77:0:;71:0:;69:0:;74:0:;73:0:;68:0:;121:0:;" (code-char #xe9))
                      (subseq (mock-key-log) start))
             ;; Super chords belong to the desktop: the widget does not take them.
             (null (ui-handle-key node 0 #x61 #x40 1))
             (ui-repeatable-key-p node #x61 0) (not (ui-repeatable-key-p node #xffe1 1))))
      (check "Ctrl+C and the accented letter echo into the grid"
        (search (format nil "^CbA~C" (code-char #xe9)) (term-row 1))))
    (check "Raw text goes out as TerminalInputBytes, byte for byte"
      (and (side2-send-terminal-text terminal (format nil "echo ~C~C" (code-char #x3bb) #\Return))
           (progn (wait-until "the bytes" (lambda () (= 1 (mock-counter *mock* +inputs+)))) t)
           (string= (format nil "echo ~C~C" (code-char #x3bb) #\Return) (mock-input-log))))
    (let ((pastes (mock-counter *mock* +pastes+))
          (text (format nil "(area ~C)" (code-char #x3bb))))
      (backend-clipboard-set (session-backend *session*) text)
      (if (equal text (backend-clipboard-get (session-backend *session*)))
          (key #x56 5)                  ; Ctrl+Shift+V
          (side2-paste-to-terminal terminal text))
      (wait-until "the paste" (lambda () (= (1+ pastes) (mock-counter *mock* +pastes+))))
      (check "Ctrl+Shift+V pastes the clipboard as one TerminalPaste"
        (and (string= text (mock-last-paste))
             (= 1 (mock-counter *mock* +last-paste-session+)))))
    ;; Mouse drag selection + Ctrl+Shift+C copy (must NOT leak SIGINT) + middle/right-click paste
    (term-write "^[2J^[Hhello world from side2" :crlf "second line alpha_beta " :crlf)
    (pump 4)
    (let* ((key-arr (mc::term-key node))
           (root (ui-app-root *app*))
           (ox (generix.ui::root-origin-x root))
           (oy (generix.ui::root-origin-y root))
           (gx (- (aref key-arr mc::+tk-grid-x+) ox))
           (gy (- (aref key-arr mc::+tk-grid-y+) oy))
           (cw (aref key-arr mc::+tk-cell-w+))
           (ch (aref key-arr mc::+tk-cell-h+))
           (keys-before (mock-counter *mock* +keys+)))
      (flet ((cell-xy (r c) (values (+ gx (* c cw) (floor cw 2))
                                    (+ gy (* r ch) (floor ch 2)))))
        ;; 1. Drag-select "world" on row 0 (cols 6..10) and copy with Ctrl+Shift+C
        (multiple-value-bind (x0 y0) (cell-xy 0 6)
          (multiple-value-bind (x1 y1) (cell-xy 0 10)
            (let ((generix.ui::*captured-target* node))
              (ui-handle-pointer node :press x0 y0 272 0)
              (ui-handle-pointer node :motion x1 y1 272 0)
              (ui-handle-pointer node :release x1 y1 272 0))))
        (pump 2)
        (let ((selected-p (mc::term-sel-active node)))
          (key #x43 5) ; Ctrl+Shift+C
          (pump 2)
          (check "Drag selection + Ctrl+Shift+C copies exact text without sending SIGINT"
            (and selected-p
                 (string= "world" (backend-clipboard-get (session-backend *session*)))
                 (= keys-before (mock-counter *mock* +keys+)))))
        ;; 2. Middle-click pastes the copied text back as TerminalPaste
        (let ((pastes (mock-counter *mock* +pastes+)))
          (multiple-value-bind (mx my) (cell-xy 0 2)
            (ui-handle-pointer node :press mx my 274 0))
          (wait-until "middle-click paste" (lambda () (= (1+ pastes) (mock-counter *mock* +pastes+))))
          (check "Middle-click on Side2 terminal pastes clipboard text"
            (string= "world" (mock-last-paste))))
        ;; 3. Double-click selects word "alpha_beta" on row 1 and right-click copies it
        (multiple-value-bind (wx wy) (cell-xy 1 14)
          (setf (mc::term-last-click-ms node) 0 (mc::term-click-streak node) 0)
          (ui-handle-pointer node :press wx wy 272 0)
          (ui-handle-pointer node :release wx wy 272 0)
          (ui-handle-pointer node :press wx wy 272 0)
          (ui-handle-pointer node :release wx wy 272 0)
          (let ((word-sel (mc::term-sel-active node)))
            (ui-handle-pointer node :press wx wy 273 0)
            (check "Double-click selects word and right-click copies & clears selection"
              (and word-sel
                   (not (mc::term-sel-active node))
                   (string= "alpha_beta" (backend-clipboard-get (session-backend *session*)))))))
        ;; 4. Right-click with no active selection pastes the clipboard
        (let ((pastes (mock-counter *mock* +pastes+)))
          (multiple-value-bind (rx ry) (cell-xy 0 2)
            (ui-handle-pointer node :press rx ry 273 0))
          (wait-until "right-click paste" (lambda () (= (1+ pastes) (mock-counter *mock* +pastes+))))
          (check "Right-click with no selection pastes clipboard text"
            (string= "alpha_beta" (mock-last-paste))))
        ;; 5. Ctrl+Shift+Y copies full visible screen text without sending keys
        (let ((keys-now (mock-counter *mock* +keys+)))
          (key #x59 5) ; Ctrl+Shift+Y
          (pump 2)
          (let ((clip (backend-clipboard-get (session-backend *session*))))
            (check "Ctrl+Shift+Y copies full visible Side2 terminal screen to clipboard"
              (and (stringp clip)
                   (search "hello world from side2" clip)
                   (search "second line alpha_beta" clip)
                   (= keys-now (mock-counter *mock* +keys+))))))
        ;; 6. Ctrl+Shift+E opens keyboard Copy Mode with full terminal snapshot
        (let ((captured nil)
              (keys-now (mock-counter *mock* +keys+)))
          (let ((mc::*side2-copy-mode-fn* (lambda (term txt) (setf captured (list term txt)))))
            (key #x45 5) ; Ctrl+Shift+E
            (pump 2))
          (check "Ctrl+Shift+E invokes Copy Mode with terminal snapshot without sending keys"
            (and (eq terminal (first captured))
                 (stringp (second captured))
                 (search "hello world from side2" (second captured))
                 (search "second line alpha_beta" (second captured))
                 (= keys-now (mock-counter *mock* +keys+)))))
        ;; 7. HiDPI 2x selection highlight lands at scaled physical coordinates, not 1x logical Y
        (let* ((hi-canvas (generix.canvas:make-rgba-canvas
                           (canvas-width (native-window-canvas *win*))
                           (canvas-height (native-window-canvas *win*))
                           :scale-fp (* 2 generix.canvas:+canvas-scale-fp-one+)))
               (gx-phys (* 2 (aref key-arr mc::+tk-grid-x+)))
               (gy-phys (* 2 (aref key-arr mc::+tk-grid-y+)))
               (cw-phys (* 2 cw))
               (ch-phys (* 2 ch))
               (pw (generix.canvas:canvas-pixel-width hi-canvas)))
          (unwind-protect
               (progn
                 (generix.canvas:canvas-clear hi-canvas #x101010FF)
                 (setf (mc::term-sel-active node) t
                       (mc::term-sel-r0 node) 2 (mc::term-sel-c0 node) 0
                       (mc::term-sel-r1 node) 2 (mc::term-sel-c1 node) 4)
                 (mc::%side2-paint-selection node hi-canvas (generix.theme:active-theme))
                 (let* ((sap (generix.canvas:canvas-sap hi-canvas))
                        (hit-x (+ gx-phys (floor cw-phys 2)))
                        (hit-y (+ gy-phys (* 2 ch-phys) (floor ch-phys 2)))
                        (miss-y (+ (aref key-arr mc::+tk-grid-y+) (* 2 ch) (floor ch 2)))
                        (hit-px (sb-sys:sap-ref-32 sap (* 4 (+ hit-x (* hit-y pw)))))
                        (miss-px (sb-sys:sap-ref-32 sap (* 4 (+ hit-x (* miss-y pw))))))
                   (check "HiDPI 2x selection highlight paints at scaled physical Y, not unscaled logical Y"
                     (and (/= hit-px #xFF101010)
                          (= miss-px #xFF101010)))))
            (setf (mc::term-sel-active node) nil)
            (generix.canvas:destroy-rgba-canvas hi-canvas)))))
    (check "Input to an exited or detached terminal is refused before anything is sent"
      (let ((keys (mock-counter *mock* +keys+)) (other (side2-find-terminal (daemon) 2)))
        (and (null (side2-send-terminal-key other #x61 0))
             (null (side2-send-terminal-text other "x"))
             (null (side2-claim-terminal-size other 80 24))
             (null (side2-send-terminal-key terminal #xffe1 0))
             (= keys (mock-counter *mock* +keys+)) (zerop (mock-counter *mock* +resizes+)))))))

(defun terminal-claim-tests ()
  (let* ((node (term-node)) (toggle (find-id :claim-size)))
    (multiple-value-bind (cols rows cell-w cell-h) (mc::terminal-grid-size node)
      (click toggle)
      (wait-until "the claimed size" (lambda () (= cols (term-info :columns))))
      (pump 3)
      (check (format nil "CLAIM SIZE sends one TerminalResize for the view: ~Dx~D cells of ~Dx~D px"
                     cols rows cell-w cell-h)
        (and (= 1 (mock-counter *mock* +resizes+))
             (= cols (mock-counter *mock* +last-resize-cols+))
             (= rows (mock-counter *mock* +last-resize-rows+))
             (= (logior (ash cell-w 16) cell-h) (mock-counter *mock* +last-resize-cell+))
             (= rows (term-info :rows)) (ui-value toggle)
             (search (format nil "~Dx~D claimed" cols rows) (term-status))
             (> cols 64)))
      ;; A narrower view claims a narrower terminal.
      (let* ((outer (find-id :outer)) (sash (ui-sash-position outer)))
        (setf (ui-sash-position outer) (+ sash 96))
        (ui-invalidate outer :layout t)
        (wait-until "the size to follow the view" (lambda () (= 2 (mock-counter *mock* +resizes+))))
        (wait-until "the narrower grid"
                    (lambda () (= (term-info :columns) (mock-counter *mock* +last-resize-cols+))))
        (pump 3)
        (let ((narrow (term-info :columns)) (room (mc::terminal-grid-size node)))
          (setf (ui-sash-position outer) sash)
          (ui-invalidate outer :layout t)
          (wait-until "the size to follow the view back"
                      (lambda () (= 3 (mock-counter *mock* +resizes+))))
          (wait-until "the wider grid" (lambda () (= cols (term-info :columns))))
          (pump 3)
          (check "A claimed terminal follows the view when the layout changes"
            (and (< narrow cols) (= narrow room)
                 (= cols (mock-counter *mock* +last-resize-cols+))))))
      (click toggle)
      (wait-until "the size given back" (lambda () (= 64 (term-info :columns))))
      (pump 3)
      (check "Releasing the claim gives the terminal back the size it had: 64x20, and the keyboard"
        (and (= 4 (mock-counter *mock* +resizes+)) (= 64 (mock-counter *mock* +last-resize-cols+))
             (eq node (ui-focused-node (ui-app-root *app*)))
             (= 20 (mock-counter *mock* +last-resize-rows+)) (not (ui-value toggle))
             (search "64x20 observer" (term-status)) (null (mc::term-claim *app*)))))))

(defun tick-of (text)
  "The number in a scripted \"tick N\" line."
  (let ((at (search "tick " text)))
    (and at (parse-integer text :start (+ at 5) :junk-allowed t))))

(defun terminal-scrollback-tests ()
  (let ((terminal (shown-term)) (reads (mock-counter *mock* +history-reads+)))
    (term-write "^[2J^[H")
    ;; 960 steps print 60 lines: 41 of them leave the 20-row screen.
    (let ((frames (side2-terminal-frames terminal)))
      (mock-term-script *mock* 1 960)
      (wait-until "the scripted output"
                  (lambda () (= (+ frames 960) (side2-terminal-frames terminal)))))
    (pump 3)
    (let ((history (mock-term-history *mock* 1)))
      (check "With the view at the tail no scrollback is read, however much scrolls past"
        (and (= history 41) (zerop (term-info :offset))
             (= reads (mock-counter *mock* +history-reads+))
             (eql 959 (tick-of (term-row 18))) (string= "" (term-row 19))))
      (let ((keys (mock-counter *mock* +keys+)))
        (key #xff55 1)                  ; Shift+PageUp
        (wait-until "a page of scrollback"
                    (lambda () (and (= 19 (term-info :offset)) (not (term-info :history-waiting))
                                    (term-row 0))))
        (pump 3)
        (check "Shift+PageUp pages the view and is not typed into the terminal"
          (= keys (mock-counter *mock* +keys+))))
      (check "It shows the page above: 19 history lines, then the top of the screen"
        (and (= history (term-info :history))
             (> (mock-counter *mock* +history-reads+) reads)
             ;; Consecutive lines 16 ticks apart, across the history/screen seam.
             (loop for row below 19
                   always (eql (+ 16 (tick-of (term-row row))) (tick-of (term-row (1+ row)))))
             (eql (- 959 (* 16 37)) (tick-of (term-row 0)))
             (search "19 of" (term-status)) (not (ui-value (find-id :follow-tail)))))
      (wheel -1)
      (wait-until "three more lines" (lambda () (and (= 22 (term-info :offset)) (term-row 0))))
      (let ((top (tick-of (term-row 0))))
        (wheel 2)
        (wait-until "six lines forward" (lambda () (= 16 (term-info :offset))))
        (pump 2)
        (check "The wheel moves three lines a notch, back and forward"
          (and (eql (- 959 (* 16 40)) top)
               (eql (- 959 (* 16 34)) (tick-of (term-row 0))))))
      ;; Output arrives while the view is scrolled back.
      (let ((top (term-row 0)) (frames (side2-terminal-frames terminal)))
        (mock-term-script *mock* 1 16)
        (wait-until "a new line under the view"
                    (lambda () (and (= (+ frames 16) (side2-terminal-frames terminal))
                                    (= 17 (term-info :offset)) (not (term-info :history-waiting)))))
        (pump 2)
        (check "New output does not move a scrolled-back view: the same lines stay in place"
          (and (string= top (term-row 0)) (= (1+ history) (term-info :history))
               (= (1+ history) (mock-term-history *mock* 1)))))
      (side2-scroll-terminal terminal :top)
      (wait-until "the oldest line"
                  (lambda () (and (= (1+ history) (term-info :offset))
                                  (not (term-info :history-waiting)) (term-row 0))))
      (check "The top of the scrollback is the oldest line side2d holds"
        (and (eql 15 (tick-of (term-row 0))) (eql 31 (tick-of (term-row 1)))
             (= (1+ history) (side2-scroll-terminal terminal :pages 5))))
      (click (find-id :follow-tail))
      (pump 3)
      (check "FOLLOW TAIL returns to the live screen"
        (and (zerop (term-info :offset)) (ui-value (find-id :follow-tail))
             (search "live tail" (term-status)) (eql 975 (tick-of (term-row 18)))))
      (click (term-node))
      (key #xff55 1) (key #xff55 1)
      (wait-until "two pages back" (lambda () (= 38 (term-info :offset))))
      (let ((keys (mock-counter *mock* +keys+)))
        (key #x71)
        (wait-until "the key" (lambda () (= (1+ keys) (mock-counter *mock* +keys+))))
        (wait-until "its echo" (lambda () (string= "q" (term-row 19))))
        (check "A keypress snaps a scrolled-back view to the tail before it is sent"
          (and (zerop (term-info :offset)) (ui-value (find-id :follow-tail))
               (equal '(1 19) (subseq (term-info :cursor) 0 2))))))))

(defun wide-terminal-scrollback-tests ()
  (let ((terminal (shown-term)))
    (unwind-protect
         (progn
           (check "Oversized dimensions and cell counts are refused"
             (every (lambda (size) (null (apply #'side2-claim-terminal-size terminal size)))
                    '((513 1) (2 513) (512 65))))
           (assert (side2-claim-terminal-size terminal 200 80))
           (wait-until "200x80 grid" (lambda () (= (term-info :columns) 200)))
           (term-write (with-output-to-string (s)
                         (dotimes (i 600) (format s "wide-~D~C~%" i #\Return))))
           (side2-scroll-terminal terminal :lines 200)
           (wait-until "all 80 wide history rows"
                       (lambda () (and (= (term-info :offset) 200)
                                       (not (term-info :history-waiting))
                                       (term-row 79) (search "wide-" (term-row 79)))))
           (let ((reads (mock-counter *mock* +history-reads+)))
             (pump 12)
             (check "200x80 viewport loads every visible row and stops requesting pages"
               (and (loop for i below 80 always (search "wide-" (term-row i)))
                    (= reads (mock-counter *mock* +history-reads+))))))
      (side2-scroll-terminal terminal :tail)
      (side2-claim-terminal-size terminal 64 20)
      (wait-until "original terminal size" (lambda () (= 64 (term-info :columns)))))))

(defun stream-one-frame (terminal)
  "One scripted frame from the mock, taken all the way to the canvas."
  (let ((target (1+ (side2-terminal-frames terminal))) (spins 0))
    (declare (fixnum target spins))
    (mock-term-script *mock* 1 1)
    (loop until (>= (side2-terminal-frames terminal) target)
          do (session-step *session* :timeout-ms 0)
             (when (> (incf spins) 4000000) (error "A scripted frame never arrived")))
    (session-step *session* :timeout-ms 0)))

(defun terminal-stream-test ()
  (let* ((node (term-node)) (terminal (shown-term)) (root (ui-app-root *app*)))
    (term-write "^[2J^[H")
    (dotimes (i 96) (stream-one-frame terminal))
    (pump 40)
    (sb-ext:gc :full t)
    (let* ((frames (side2-terminal-frames terminal)) (direct (mc::term-direct-paints node))
           (rows (mc::term-direct-rows node)) (full (mc::term-full-paints node))
           (paints (ui-paint-count root)) (generation (side2-model-generation))
           (before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (stream-one-frame terminal))
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "~D B across 4096 streamed terminal frames, each painted and uploaded by dirty rows (~D rows)"
                       bytes (- (mc::term-direct-rows node) rows))
          (and (zerop bytes) (= (+ frames 4096) (side2-terminal-frames terminal))
               (= (+ direct 4096) (mc::term-direct-paints node))
               (>= (- (mc::term-direct-rows node) rows) 4096)
               (= full (mc::term-full-paints node)) (= paints (ui-paint-count root))
               (= generation (side2-model-generation))
               (zerop (term-info :dirty-rows)) (connected-and-synced-p)))))))

(defun terminal-session-tests ()
  (let ((node (term-node)) (first (shown-term)))
    (click-tab 0)
    (wait-until "the detach" (lambda () (zerop (mock-term-attached *mock* 1))))
    (check "Leaving the Terminal tab detaches: a terminal nobody looks at costs nothing"
      (and (not (side2-terminal-attached-p first)) (= 1 (mock-counter *mock* +detaches+))
           (null (side2-terminal-info first)) (eq first (shown-term))))
    ;; Picking a session anywhere chooses what the tab shows.
    (mc::describe-selection *app* (agent 2))
    (click-tab mc::*terminal-tab*)
    (wait-until "session 2" (lambda () (and (eql 2 (term-id)) (eq :live (term-info :state)))))
    (pump 3)
    (check "A session selected elsewhere is the one the tab attaches"
      (and (= 2 (mock-counter *mock* +attaches+)) (= 2 (mock-counter *mock* +last-attach-session+))
           (= 1 (mock-term-attached *mock* 2)) (zerop (mock-term-attached *mock* 1))
           (search "120x40 observer" (term-status))
           (equal (list (agent 2) (shown-term)) (mapcar #'ui-object (ui-children (find-id :term-chips))))))
    (click (find-id :term-session))
    (wait-until "session 3" (lambda () (and (eql 3 (term-id)) (eq :live (term-info :state)))))
    (click (find-id :term-session))
    (wait-until "session 1 again" (lambda () (and (eq first (shown-term)) (eq :live (term-info :state)))))
    (pump 3)
    (check "The session button cycles through the terminals, attaching one at a time"
      (and (= 4 (mock-counter *mock* +attaches+)) (= 3 (mock-counter *mock* +detaches+))
           (= 1 (mock-term-attached *mock* 1))
           (zerop (+ (mock-term-attached *mock* 2) (mock-term-attached *mock* 3)))
           (= 64 (term-info :columns))))
    ;; The link drops and comes back.
    (let ((hellos (mock-counter *mock* +hellos+)))
      (mock-drop-clients *mock*)
      (wait-until "the reattach" (lambda () (and (= 5 (mock-counter *mock* +attaches+))
                                                 (connected-and-synced-p)
                                                 (eq :live (term-info :state)))))
      (pump 3)
      (check "After a reconnect the shim attaches the shown terminal again by itself"
        (and (= (1+ hellos) (mock-counter *mock* +hellos+)) (side2-terminal-attached-p first)
             (= 1 (mock-term-attached *mock* 1)) (search "live tail" (term-status))
             (not (search "link lost" (term-status))))))
    ;; A hot reload of both side2 files with a terminal attached.
    (let ((attaches (mock-counter *mock* +attaches+)) (view (mc::term-view node)))
      (let ((*error-output* (make-broadcast-stream)))
        (load "apps/side2/side2-client.lisp")
        (load "apps/side2/side2-ui.lisp"))
      (sb-ext:gc :full t)
      (pump 16)
      (term-write "^[2J^[Hreloaded")
      (check "Reloading the side2 files keeps the attachment, the grid and the view"
        (and (= attaches (mock-counter *mock* +attaches+)) (eq node (term-node))
             (sb-sys:sap= view (mc::term-view node)) (string= "reloaded" (term-row 0))
             (side2-terminal-attached-p first))))
    ;; A terminal side2d does not have.
    (let ((ghost (make-instance 'side2-terminal :daemon (daemon) :id 99))
          (attaches (mock-counter *mock* +attaches+)))
      (side2-attach-terminal ghost)
      (wait-until "the refused attach"
                  (lambda () (eq :missing (getf (side2-terminal-info ghost) :state))))
      (check "An attach side2d refuses is reported with its reason and not retried"
        (and (search "unknown terminal" (side2-terminal-error ghost))
             (zerop (getf (side2-terminal-info ghost) :frames))
             (<= (mock-counter *mock* +attaches+) (1+ attaches))
             (null (side2-send-terminal-key ghost #x61 0))))
      (side2-detach-terminal ghost)
      (pump 4))
    (invoke-command 'inspect-anything first)
    (pump 3)
    (let ((inspector (session-inspector-win *session*)))
      (check "The inspector shows an attached terminal without a compositor fault"
        (and (eq first (apps:inspector-app-target (native-window-app inspector)))
             (getf (side2-terminal-info first) :generation)
             (zerop (session-fault-count *session*))))
      (window-close-request inspector (session-engine *session*)))
    (pump 4)
    (click node)
    (pump 3)))

(defun terminal-focus-tests ()
  "Focusing the Side2 terminal expands it to fill the full center workspace."
  (let* ((body (find-id :body))
         (outer (find-id :outer))
         (node (term-node))
         (focus-btn (find-id :term-focus))
         (sash-before (ui-sash-position outer))
         (w-before (ui-w node))
         (h-before (ui-h node))
         (resizes-before (mock-counter *mock* +resizes+)))
    (check "Terminal starts unfocused with FOCUS toggle visible and unchecked"
      (and focus-btn (not (mc:side2-terminal-focused-p *app*))
           (not (ui-value focus-btn))
           (ui-visible-p (find-id :toolbar))
           (ui-visible-p (find-id :hosts-bar))))
    ;; Click [ ] FOCUS -> hides chrome, left tree, bottom card, and tab strip.
    (click focus-btn)
    (pump 4)
    (check "Clicking FOCUS expands the terminal to fill the full Side2 workspace"
      (and (mc:side2-terminal-focused-p *app*)
           (ui-value focus-btn)
           (not (ui-visible-p (find-id :toolbar)))
           (not (ui-visible-p (find-id :hosts-bar)))
           (not (ui-visible-p (find-id :chips)))
           (> (ui-w node) (+ w-before 200))
           (> (ui-h node) (+ h-before 70))
           (= (ui-w (find-id :terminal)) (ui-w outer))
           (>= (ui-w node) (- (ui-w body) 20))
           (eq node (ui-focused-node (ui-app-root *app*)))
           ;; Observer policy stays intact: no TerminalResize sent unless claimed.
           (= resizes-before (mock-counter *mock* +resizes+))))
    ;; Claiming size while focused resizes side2d to the wider focused grid, then releases.
    (click (find-id :claim-size))
    (wait-until "focused claim resize" (lambda () (> (mock-counter *mock* +resizes+) resizes-before)))
    (pump 3)
    (let ((claimed-cols (term-info :columns)))
      (check "CLAIM SIZE while focused claims the expanded full-width terminal grid"
        (and (ui-value (find-id :claim-size)) (> claimed-cols 100)))
      (click (find-id :claim-size))
      (wait-until "release focused claim" (lambda () (= 64 (term-info :columns))))
      (pump 3))
    ;; 0 B idle allocation while focused!
    (idle-allocation-test "Side2 Terminal in Focus mode")
    ;; Ctrl+Shift+F restores the full Mission Control dashboard and exact sash position.
    (key #x46 5)
    (pump 4)
    (check "Ctrl+Shift+F exits Focus mode and restores chrome, tree, tab bar and sash"
      (and (not (mc:side2-terminal-focused-p *app*))
           (not (ui-value focus-btn))
           (ui-visible-p (find-id :toolbar))
           (ui-visible-p (find-id :hosts-bar))
           (ui-visible-p (find-id :chips))
           (= sash-before (ui-sash-position outer))
           (= w-before (ui-w node))
           (= h-before (ui-h node))))
    ;; Embedded Side2 Workbench view API also toggles Focus cleanly.
    (let ((wb-view (mc:make-side2-workbench-view)))
      (unwind-protect
           (check "toggle-side2-terminal-focus works on embedded make-side2-workbench-view"
             (and (not (mc:side2-terminal-focused-p wb-view))
                  (mc:toggle-side2-terminal-focus wb-view)
                  (mc:side2-terminal-focused-p wb-view)
                  (not (mc:toggle-side2-terminal-focus wb-view))
                  (not (mc:side2-terminal-focused-p wb-view))))
        (mc::retire-control wb-view)))))

(defun terminal-font-zoom-tests ()
  "Side2 terminal font resizing via API, keyboard shortcuts and CLAIM SIZE."
  (let ((node (term-node)))
    (unwind-protect
         (multiple-value-bind (cols-auto rows-auto cw-auto ch-auto) (mc::terminal-grid-size node)
           (declare (ignore rows-auto cw-auto))
           (check "Terminal font starts in :AUTO mode with compact zoom buttons on screen"
             (and (eq :auto (mc:side2-terminal-font-size))
                  (string= "AUTO" (ui-label-text (find-id :term-zoom-reset)))
                  (find-id :term-zoom-out) (find-id :term-zoom-in)))
           (mc:set-side2-terminal-font-size 16 *app*)
           (pump 3)
           (multiple-value-bind (cols-16 rows-16 cw-16 ch-16) (mc::terminal-grid-size node)
             (declare (ignore rows-16 cw-16))
             (check "set-side2-terminal-font-size 16 scales cell metrics and updates header label"
               (and (eql 16 (mc:side2-terminal-font-size))
                    (string= "16px" (ui-label-text (find-id :term-zoom-reset)))
                    (> ch-16 ch-auto)
                    (< cols-16 cols-auto)
                    (= ch-16 (term-key mc::+tk-cell-h+))))
             ;; Ctrl+= / Ctrl+- intercept before side2d (no TerminalKeyEvent sent).
             (click node)
             (pump 2)
             (let ((keys-before (mock-counter *mock* +keys+)))
               (key #x3d 4)             ; Ctrl+=
               (pump 2)
               (let ((after-plus (mc:side2-terminal-font-size)))
                 (key #x2d 4)           ; Ctrl+-
                 (pump 2)
                 (check "Ctrl+= and Ctrl+- zoom the terminal font without forwarding keys to side2d"
                   (and (eql 17 after-plus)
                        (eql 16 (mc:side2-terminal-font-size))
                        (= keys-before (mock-counter *mock* +keys+))))))
             ;; CLAIM SIZE at 16px, then zoom to 20px -> re-claims smaller grid, then release.
             (let ((resizes (mock-counter *mock* +resizes+)))
               (click (find-id :claim-size))
               (wait-until "claim at 16px" (lambda () (= (1+ resizes) (mock-counter *mock* +resizes+))))
               (wait-until "grid at 16px" (lambda () (= cols-16 (term-info :columns))))
               (mc:set-side2-terminal-font-size 20 *app*)
               (pump 3)
               (multiple-value-bind (cols-20 rows-20) (mc::terminal-grid-size node)
                 (declare (ignore rows-20))
                 (wait-until "reclaim at 20px" (lambda () (= (+ 2 resizes) (mock-counter *mock* +resizes+))))
                 (wait-until "grid at 20px" (lambda () (= cols-20 (term-info :columns))))
                 (check "Zooming while CLAIM SIZE is active re-claims the zoomed cols x rows"
                   (and (< cols-20 cols-16)
                        (= cols-20 (mock-counter *mock* +last-resize-cols+)))))
               (click (find-id :claim-size))
               (wait-until "release zoom claim" (lambda () (= (+ 3 resizes) (mock-counter *mock* +resizes+))))
               (wait-until "64x20 restored" (lambda () (= 64 (term-info :columns))))
               (pump 2))
             ;; Ctrl+0 resets to :AUTO.
             (click node)
             (key #x30 4)
             (pump 3)
             (check "Ctrl+0 restores :AUTO terminal font sizing"
               (and (eq :auto (mc:side2-terminal-font-size))
                    (string= "AUTO" (ui-label-text (find-id :term-zoom-reset)))))))
      (mc:set-side2-terminal-font-size :auto *app*)
      (pump 2))))

(defun compact-chrome-tests ()
  "Compact chrome hides redundant chip strips and collapses layout buttons behind LAYOUT toggle."
  (unwind-protect
       (progn
         (check "Standalone Mission Control starts with compact chrome off"
           (and (not (mc:side2-compact-chrome-p *app*))
                (find-id :compact-toggle)
                (ui-visible-p (find-id :chips))
                (ui-visible-p (find-id :term-chips))
                (ui-visible-p (find-id :layout-buttons))
                (not (ui-visible-p (find-id :layout-toggle)))))
         (mc:set-side2-compact-chrome *app* t)
         (pump 3)
         (check "Compact chrome hides :chips and :term-chips and collapses layout buttons behind :layout-toggle"
           (and (mc:side2-compact-chrome-p *app*)
                (not (ui-visible-p (find-id :chips)))
                (not (ui-visible-p (find-id :term-chips)))
                (not (ui-visible-p (find-id :layout-buttons)))
                (ui-visible-p (find-id :layout-toggle))))
         (click (find-id :layout-toggle))
         (pump 3)
         (check "Clicking :layout-toggle expands the layout buttons while staying in compact mode"
           (and (ui-visible-p (find-id :layout-buttons))
                (not (ui-visible-p (find-id :chips)))))
         (mc:set-side2-compact-chrome *app* nil)
         (pump 3)
         (check "Disabling compact chrome restores :chips, :term-chips and :layout-buttons"
           (and (not (mc:side2-compact-chrome-p *app*))
                (ui-visible-p (find-id :chips))
                (ui-visible-p (find-id :term-chips))
                (ui-visible-p (find-id :layout-buttons))
                (not (ui-visible-p (find-id :layout-toggle)))))
         (let ((wb-view (mc:make-side2-workbench-view)))
           (unwind-protect
                (check "Embedded Workbench Side2 view enables compact chrome by default"
                  (and (mc:side2-compact-chrome-p wb-view)
                       (eq :terminal (mc:side2-active-view wb-view))))
             (mc::retire-control wb-view))))
    (mc:set-side2-compact-chrome *app* nil)
    (pump 2)))

(defun master-detail-tests ()
  "Master-Detail UX in compact mode: View dropdown, Space/Tab scoping, clean tree, nav collapse, hosts drawer."
  (unwind-protect
       (let* ((spaces (side2-daemon-spaces (daemon)))
              (sp-gen (find "generix" spaces :key #'side2-space-name :test #'string=))
              (sp-side2 (find "side2" spaces :key #'side2-space-name :test #'string=))
              (all-agent-count 0))
         (mc:set-side2-compact-chrome *app* t)
         (pump 3)
         (check "Compact Master-Detail mode shows :view-bar, hides tab strip, :hosts-bar, :resnapshot and flattens split rows"
           (and (ui-visible-p (find-id :view-bar))
                (not (ui-visible-p (find-id :view-menu)))
                (mc::tab-strip-hidden-p (find-id :tabs))
                (not (ui-visible-p (find-id :hosts-bar)))
                (not (ui-visible-p (find-id :resnapshot)))
                (ui-visible-p (find-id :nav-toggle))
                (ui-visible-p (find-id :hosts-toggle))
                (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))))
         ;; Expanding LAYOUT shows flat shell action buttons and NEVER reveals split rows.
         (click (find-id :layout-toggle))
         (pump 3)
         (check "Expanding LAYOUT keeps zero split rows in the flat sidebar tree"
           (and (ui-visible-p (find-id :layout-buttons))
                (find-id :layout-add-shell)
                (find-id :layout-prev-shell)
                (find-id :layout-next-shell)
                (find-id :layout-close-shell)
                (null (find-id :layout-split-v))
                (null (find-id :layout-split-h))
                (null (find-id :layout-flip))
                (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))))
         (click (find-id :layout-toggle))
         (pump 3)
         ;; Open View dropdown and select Agents.
         (click (find-id :view-selector))
         (pump 2)
         (check "Clicking :view-selector opens the View dropdown menu"
           (ui-visible-p (find-id :view-menu)))
         (click (find-id :view-opt-agents))
         (pump 3)
         (setf all-agent-count (length (row-labels :agents)))
         (check "Selecting Agents switches active-view to :agents, closes menu, and shows all agents under Scope: All"
           (and (eq :agents (mc:side2-active-view *app*))
                (not (ui-visible-p (find-id :view-menu)))
                (eql 0 (ui-selected-index (find-id :tabs)))
                (null (mc:side2-scope-target *app*))
                (string= "Scope: All" (ui-label-text (find-id :scope-label)))
                (not (ui-visible-p (find-id :scope-clear)))
                (>= all-agent-count 2)))
         ;; Clicking a Space scopes the Agents view to that Space.
         (check "Mock has both generix and side2 spaces for scoping checks"
           (and sp-gen sp-side2))
         (when (and sp-gen sp-side2)
           (click (row-for :tree sp-gen))
           (pump 3)
           (let ((gen-agents (length (row-labels :agents))))
             (check "Clicking Space generix in the left tree scopes the Agents view to generix"
               (and (eq sp-gen (mc:side2-scope-target *app*))
                    (search "generix" (ui-label-text (find-id :scope-label)))
                    (ui-visible-p (find-id :scope-clear))
                    (plusp gen-agents)))
             (click (row-for :tree sp-side2))
             (pump 3)
             (let ((side2-agents (length (row-labels :agents))))
               (check "Clicking Space side2 re-scopes the Agents view to side2 (fewer agents than All)"
                 (and (eq sp-side2 (mc:side2-scope-target *app*))
                      (search "side2" (ui-label-text (find-id :scope-label)))
                      (< side2-agents all-agent-count)))))
           ;; Clicking [x] clears the scope back to All.
           (click (find-id :scope-clear))
           (pump 3)
           (check "Clicking :scope-clear restores Scope: All and all agents"
             (and (null (mc:side2-scope-target *app*))
                  (string= "Scope: All" (ui-label-text (find-id :scope-label)))
                  (= all-agent-count (length (row-labels :agents)))))
           ;; Clicking Space rows folded them in the tree; unfold them again for pane click + later tests.
           (click (row-for :tree sp-gen))
           (click (row-for :tree sp-side2))
           (mc:clear-side2-scope *app*)
           (pump 3))
         ;; Selecting Terminal in the dropdown and clicking an agent/pane shows that terminal.
         (click (find-id :view-selector))
         (pump 2)
         (click (find-id :view-opt-terminal))
         (pump 3)
         (let* ((pane2 (find-if (lambda (n)
                                  (and (typep (ui-object n) 'side2-pane)
                                       (side2-pane-terminal (ui-object n))
                                       (not (eq (shown-term) (side2-pane-terminal (ui-object n))))))
                                (ui-children (find-id :tree))))
                (want-term (and pane2 (side2-pane-terminal (ui-object pane2)))))
           (when pane2
             (let ((pane2-obj (ui-object pane2)))
               (click pane2)
               (wait-until "clicked shell terminal attached and active"
                           (lambda () (and (eq want-term (shown-term))
                                           (eq :live (term-info :state))
                                           (side2-pane-active-p pane2-obj))))
               (pump 2)
               (check "Clicking a shell in the left tree switches the single active viewport and selects it on side2d"
                 (and (eq :terminal (mc:side2-active-view *app*))
                      (eq want-term (shown-term))
                      (side2-pane-active-p pane2-obj)
                      (eql (side2-object-id (side2-pane-tab pane2-obj))
                           (side2-space-active-tab-id (side2-tab-space (side2-pane-tab pane2-obj)))))))))
         ;; Restore session 1 for clean Chat switch test via dropdown.
         (setf (mc::term-choice *app*) (side2-find-terminal (daemon) 1))
         (mc::refresh-terminal *app*)
         (wait-until "session 1 restored"
                     (lambda () (and (eql 1 (term-id)) (eq :live (term-info :state)))))
         (let ((w-before (mock-counter *mock* +transcript-watches+)))
           (mc:set-side2-active-view *app* :chat)
           (wait-until "View dropdown Chat watch"
                       (lambda () (> (mock-counter *mock* +transcript-watches+) w-before)))
           (pump 2)
           (check "Selecting :chat view shows :chat-pane and updates the View selector"
             (and (eq :chat (mc:side2-active-view *app*))
                  (eq :chat (mc:side2-terminal-view-mode *app*))
                  (ui-visible-p (find-id :chat-pane))
                  (search "Chat" (ui-label-text (find-id :view-selector)))))
           (mc:set-side2-active-view *app* :terminal)
           (wait-until "View dropdown Terminal unwatch"
                       (lambda () (= (mock-counter *mock* +transcript-watches+)
                                     (mock-counter *mock* +transcript-unwatches+))))
           (pump 2))
         ;; Collapsing the left nav sidebar leaves an 8px clickable reopen sash.
         (click (find-id :nav-toggle))
         (pump 3)
         (let ((outer (find-id :outer)))
           (check "Clicking :nav-toggle collapses left sidebar and shows 8px reopen sash"
             (and (not (mc:side2-nav-open-p *app*))
                  (eq :second (mc::split-only-child outer))
                  (mc::split-reopen-strip-p outer)))
           ;; Click inside the 8px reopen sash at left edge of outer.
           (drop-stale-toast-boxes)
           (at (+ (ui-x outer) 3) (+ (ui-y outer) 80))
           (press 272 1)
           (press 272 0)
           (pump 3)
           (check "Clicking the 8px left reopen sash expands the navigation sidebar again"
             (and (mc:side2-nav-open-p *app*)
                  (null (mc::split-only-child outer))
                  (not (mc::split-reopen-strip-p outer)))))
         ;; Clicking + HOST toggles the Hosts bar drawer on and off.
         (click (find-id :hosts-toggle))
         (pump 2)
         (check "Clicking :hosts-toggle opens :hosts-bar in compact mode"
           (ui-visible-p (find-id :hosts-bar)))
         (click (find-id :hosts-toggle))
         (pump 2)
         (check "Clicking :hosts-toggle again closes :hosts-bar"
           (not (ui-visible-p (find-id :hosts-bar))))
         ;; 0 B idle allocation gate in Master-Detail compact mode.
         (idle-allocation-test "Master-Detail compact mode on Terminal view"))
    (mc:clear-side2-scope *app*)
    (mc:set-side2-active-view *app* :terminal)
    (mc:set-side2-compact-chrome *app* nil)
    (wait-until "session 1 live after master-detail"
                (lambda () (and (shown-term) (eq :live (term-info :state)))))
    (pump 3)))

(defun terminal-file-jump-tests ()
  "Ctrl+click on a file:line:col token in Side2 Terminal extracts and opens the target file."
  (term-write "^[2J^[HCheck apps/side2/side2-ui.lisp:123:4 here")
  (multiple-value-bind (path line col) (mc:side2-terminal-path-at-cell (shown-term) 0 10)
    (check "side2-terminal-path-at-cell resolves repo-relative file:line:col from rendered cells"
      (and (stringp path) (search "apps/side2/side2-ui.lisp" path)
           (eql 123 line) (eql 4 col))))
  (let ((opened nil))
    (let ((mc:*side2-open-file-fn* (lambda (p &optional ln cl) (setf opened (list p ln cl)))))
      (multiple-value-bind (cx cy) (cell-origin 0 10)
        (let* ((root (ui-app-root *app*))
               (lx (- cx (generix.ui::root-origin-x root)))
               (ly (- cy (generix.ui::root-origin-y root))))
          (at (+ lx 2) (+ ly 2))
          (press 272 1 4)               ; Ctrl+left-click
          (press 272 0 4)
          (pump 2))))
    (check "Ctrl+click on a rendered file:line:col cell invokes *side2-open-file-fn*"
      (and opened (search "apps/side2/side2-ui.lisp" (first opened))
           (eql 123 (second opened)) (eql 4 (third opened))))))

(defun terminal-chat-mode-tests ()
  "Side2 Chat mode: ABI 5 TranscriptFind/Watch/Update/Unwatch, JSONL parser, composer, and 0 B idle."
  (check "ABI 5 shim exposes transcript streaming and decodes transcript wire fixtures"
    (and (side2-transcript-available-p)
         (>= (getf (side2-protocol-info) :abi) 5)
         (equal '(:kind :transcript-path :full nil :request 61 :path "/tmp/claude-7.jsonl"
                  :harness "claude" :external-session-id "ext-7")
                (side2-decode-frame (side2-wire-fixture "transcript-path")))
         (equal :transcript-chunk (getf (side2-decode-frame (side2-wire-fixture "transcript-chunk")) :kind))
         (equal :transcript-update (getf (side2-decode-frame (side2-wire-fixture "transcript-update")) :kind))))
  (let ((parsed (mc:parse-transcript-jsonl
                 (format nil "~A~%~A~%~A~%"
                         "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":\"Fix lisp/session.lisp:12\"}}"
                         "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Inspecting now\"},{\"type\":\"tool_use\",\"name\":\"Read\",\"input\":{\"file_path\":\"lisp/session.lisp\"}}]}}"
                         "{\"type\":\"event_msg\",\"payload\":{\"type\":\"agent_message\",\"message\":\"Done\"}}"))))
    (check "parse-transcript-jsonl turns Claude Code and Codex JSONL entries into chat-message structs"
      (and (= 4 (length parsed))
           (equal '(:user :assistant :tool :assistant) (mapcar #'mc:chat-message-role parsed))
           (string= "Read" (mc:chat-message-tool-name (third parsed)))
           (string= "lisp/session.lisp" (mc:chat-message-tool-detail (third parsed)))
           (plusp (length (mc:chat-message-file-refs (first parsed)))))))
  (unwind-protect
       (let ((finds (mock-counter *mock* +transcript-finds+))
             (watches (mock-counter *mock* +transcript-watches+)))
         (mc:set-side2-terminal-view-mode *app* :chat)
         (wait-until "TranscriptFind + TranscriptWatch initial render"
                     (lambda ()
                       (and (> (mock-counter *mock* +transcript-finds+) finds)
                            (> (mock-counter *mock* +transcript-watches+) watches)
                            (>= (length (mc::chat-messages-data *app*)) 3))))
         (pump 3)
         (check "Switching to Chat mode runs TranscriptFind -> TranscriptWatch and renders initial JSONL"
           (and (eq :chat (mc:side2-terminal-view-mode *app*))
                (not (ui-visible-p (find-id :terminal-view)))
                (ui-visible-p (find-id :chat-pane))
                (string= "/tmp/mock-claude-1.jsonl" (mc::chat-watch-path *app*))
                (>= (length (ui-children (find-id :chat-messages))) 3)))
         ;; Live pushed TranscriptUpdate via gx_mock_push_transcript
         (mock-push-transcript
          *mock* "/tmp/mock-claude-1.jsonl"
          "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"content\":\"Patched lisp/session.lisp:42 cleanly.\"}}")
         (wait-until "live pushed TranscriptUpdate"
                     (lambda () (>= (length (mc::chat-messages-data *app*)) 4)))
         (pump 3)
         (let ((last-msg (car (last (mc::chat-messages-data *app*)))))
           (check "Live gx_mock_push_transcript streams TranscriptUpdate into the retained Chat view"
             (and (eq :assistant (mc:chat-message-role last-msg))
                  (search "Patched lisp/session.lisp:42" (mc:chat-message-text last-msg))
                  (plusp (length (mc:chat-message-file-refs last-msg))))))
         ;; Composer sends input via TerminalPaste + Return and clears input
         (let ((pastes (mock-counter *mock* +pastes+))
               (input (find-id :chat-input)))
           (setf (ui-value input) "continue with tests")
           (ui-focus (ui-app-root *app*) input)
           (key #xff0d 0)
           (wait-until "Chat composer paste" (lambda () (= (1+ pastes) (mock-counter *mock* +pastes+))))
           (pump 3)
           (check "Chat composer pastes message + Return to active terminal and clears input"
             (and (string= "continue with tests" (mock-last-paste))
                  (string= "" (ui-value input)))))
         ;; 0 B idle allocation gate in Chat mode!
         (idle-allocation-test "Terminal tab in Chat mode watching live transcript")
         ;; Switching to a plain shell (session 3) shows graceful fallback and unwatches session 1.
         (let ((unwatches (mock-counter *mock* +transcript-unwatches+)))
           (setf (mc::term-choice *app*) (side2-find-terminal (daemon) 3))
           (mc::refresh-terminal *app*)
           (wait-until "plain shell fallback and unwatch"
                       (lambda ()
                         (and (> (mock-counter *mock* +transcript-unwatches+) unwatches)
                              (search "No agent transcript" (ui-label-text (find-id :chat-status))))))
           (pump 2)
           (check "Plain shell without a transcript shows fallback status and unwatches prior path"
             (and (null (mc::chat-watch-path *app*))
                  (search "No agent transcript" (ui-label-text (find-id :chat-status))))))
         ;; Switch back to session 1, wait for watch, then switch back to :PTY -> calls TranscriptUnwatch.
         (let ((w-before (mock-counter *mock* +transcript-watches+)))
           (setf (mc::term-choice *app*) (side2-find-terminal (daemon) 1))
           (mc::refresh-terminal *app*)
           (wait-until "re-watch session 1"
                       (lambda () (and (> (mock-counter *mock* +transcript-watches+) w-before)
                                       (string= "/tmp/mock-claude-1.jsonl" (mc::chat-watch-path *app*)))))
           (mc:set-side2-terminal-view-mode *app* :pty)
           (wait-until "TranscriptUnwatch on return to PTY"
                       (lambda () (= (mock-counter *mock* +transcript-watches+)
                                     (mock-counter *mock* +transcript-unwatches+))))
           (wait-until "session 1 live again"
                       (lambda () (and (eql 1 (term-id)) (eq :live (term-info :state)))))
           (pump 3)
           (check "Returning to :PTY calls TranscriptUnwatch and restores the live terminal grid"
             (and (eq :pty (mc:side2-terminal-view-mode *app*))
                  (ui-visible-p (find-id :terminal-view))
                  (not (ui-visible-p (find-id :chat-pane)))
                  (= (mock-counter *mock* +transcript-watches+)
                     (mock-counter *mock* +transcript-unwatches+))))))
    (mc:set-side2-terminal-view-mode *app* :pty)
    (pump 2)))

(defun chat-agy-and-catchup-tests ()
  "Antigravity (agy) JSONL parser, truncation clearing, error surfacing, and Chat layout."
  ;; 1. Antigravity JSONL entries
  (let* ((jsonl
           (format nil "~{~A~%~}"
                   (list
                    "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>\\nFix apps/side2/side2-ui.lisp:12 please\\n</USER_REQUEST>\"}"
                    "{\"type\":\"PLANNER_RESPONSE\",\"content\":\"Reading apps/side2/side2-ui.lisp:12 now.\",\"tool_calls\":[{\"name\":\"read_file\",\"args\":{\"Path\":\"\\\"apps/side2/side2-ui.lisp\\\"\"}},{\"name\":\"run_command\",\"args\":{\"CommandLine\":\"make test-side2\"}}]}"
                    "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"content\":\"noisy tool result\"}"
                    "{\"type\":\"VIEW_FILE\",\"source\":\"MODEL\",\"status\":\"ERROR\",\"error\":\"permission denied on apps/side2/side2-ui.lisp\"}"
                    "{\"type\":\"SYSTEM_MESSAGE\",\"content\":\"<SYSTEM_MESSAGE>Session resumed</SYSTEM_MESSAGE>\"}"
                    "{\"type\":\"ERROR_MESSAGE\",\"error\":\"rate limit exceeded\"}"
                    "{\"type\":\"CHECKPOINT\",\"summary\":\"compacted\"}")))
         (msgs (mc:parse-transcript-jsonl jsonl)))
    (check "parse-transcript-jsonl parses Antigravity USER_INPUT, PLANNER_RESPONSE (content + tool_calls), SYSTEM/ERROR/CHECKPOINT, and skips noisy GENERIC rows"
      (and (= 8 (length msgs))
           (equal '(:user :assistant :tool :tool :system :system :system :system)
                  (mapcar #'mc:chat-message-role msgs))
           (string= "Fix apps/side2/side2-ui.lisp:12 please" (mc:chat-message-text (nth 0 msgs)))
           (plusp (length (mc:chat-message-file-refs (nth 0 msgs))))
           (string= "Reading apps/side2/side2-ui.lisp:12 now." (mc:chat-message-text (nth 1 msgs)))
           (string= "read_file" (mc:chat-message-tool-name (nth 2 msgs)))
           (string= "apps/side2/side2-ui.lisp" (mc:chat-message-tool-detail (nth 2 msgs)))
           (plusp (length (mc:chat-message-file-refs (nth 2 msgs))))
           (string= "run_command" (mc:chat-message-tool-name (nth 3 msgs)))
           (string= "make test-side2" (mc:chat-message-tool-detail (nth 3 msgs)))
           (search "permission denied" (mc:chat-message-text (nth 4 msgs)))
           (string= "Session resumed" (mc:chat-message-text (nth 5 msgs)))
           (string= "Error: rate limit exceeded" (mc:chat-message-text (nth 6 msgs)))
           (string= "Context compacted" (mc:chat-message-text (nth 7 msgs))))))
  ;; Verify CHECKPOINT alone produces "Context compacted"
  (let ((cp (mc:parse-transcript-jsonl (format nil "{\"type\":\"CHECKPOINT\"}~%"))))
    (check "Antigravity CHECKPOINT emits :system \"Context compacted\""
      (and (= 1 (length cp))
           (eq :system (mc:chat-message-role (first cp)))
           (string= "Context compacted" (mc:chat-message-text (first cp))))))
  ;; 2. Truncation clearing & drop-first-line & error surfacing & Chat flex-scroll-view layout
  (let ((scratch (make-instance 'mc::mission-control-app)))
    (unwind-protect
         (progn
           (check "Chat scroll container is a flex-scroll-view so tall transcripts never starve the composer"
             (typep (mc::widget scratch :chat-scroll) 'mc::flex-scroll-view))
           (setf (mc::chat-pending-line scratch) "{\"partial")
           (mc::ingest-chat-transcript-chunk
            scratch
            (list :data (format nil "{\"type\":\"USER_INPUT\",\"content\":\"First turn\"}~%")
                  :next-offset 45 :file-size 45 :truncated t))
           (check "ingest-chat-transcript-chunk with :truncated T clears pending line and prior messages before ingesting"
             (and (= 1 (length (mc::chat-messages-data scratch)))
                  (string= "First turn" (mc:chat-message-text (first (mc::chat-messages-data scratch))))
                  (string= "" (mc::chat-pending-line scratch))))
           ;; Ingesting a second truncated chunk replaces the first completely
           (mc::ingest-chat-transcript-chunk
            scratch
            (list :data (format nil "{\"type\":\"USER_INPUT\",\"content\":\"After truncate\"}~%")
                  :next-offset 50 :file-size 50 :truncated t))
           (check "A subsequent :truncated chunk clears prior chat messages and widget children"
             (and (= 1 (length (mc::chat-messages-data scratch)))
                  (= 1 (length (ui-children (mc::widget scratch :chat-messages))))
                  (string= "After truncate" (mc:chat-message-text (first (mc::chat-messages-data scratch))))))
           ;; :drop-first-line skips a partial leading line when jumping to tail
           (mc::ingest-chat-transcript-chunk
            scratch
            (list :data (format nil "broken-partial-json\"}~%{\"type\":\"CHECKPOINT\"}~%")
                  :next-offset 100 :file-size 100 :truncated nil)
            :drop-first-line t)
           (check ":drop-first-line drops the partial first line cleanly and parses following lines"
             (and (= 2 (length (mc::chat-messages-data scratch)))
                  (string= "Context compacted"
                           (mc:chat-message-text (second (mc::chat-messages-data scratch))))))
           ;; Error surfacing sets :chat-status cleanly
           (mc::%chat-surface-error scratch "transcript file unreadable" "fallback")
           (check "%chat-surface-error surfaces transcript errors in :chat-status"
             (string= "transcript file unreadable"
                      (ui-label-text (mc::widget scratch :chat-status)))))
      (mc::close-reviewer scratch)
      (mc::close-terminal scratch))))

(defun status-dot-tests ()
  "Colored status dots on side2-nav-tree, priority roll-up to Tab/Space, done-unread transitions, and 0 B idle."
  (let* ((d (daemon))
         (t1 (side2-find-terminal d 1))
         (t2 (side2-find-terminal d 2))
         (t3 (side2-find-terminal d 3))
         (tab1 (side2-find-tab d 1))
         (sp-gen (find "generix" (side2-daemon-spaces d) :key #'side2-space-name :test #'string=))
         (sp-side2 (find "side2" (side2-daemon-spaces d) :key #'side2-space-name :test #'string=)))
    (unwind-protect
         (progn
           ;; Start from clean state (earlier tests leave t2 :working / unread).
           (mock-set-agent *mock* 1 +working+ "claude" "Editing lisp/session.lisp" "hook")
           (mock-set-agent *mock* 2 +idle+ "codex" "" "screen")
           (mock-terminal-status *mock* 2 0 0 1 -1)
           (mock-terminal-status *mock* 3 0 0 1 -1)
           (wait-until "clean initial dot states"
                       (lambda ()
                         (and (eq :working (side2-agent-state (agent 1)))
                              (eq :idle (side2-agent-state (agent 2)))
                              (not (side2-terminal-unread-p t2))
                              (not (side2-terminal-unread-p t3)))))
           (clrhash mc::*terminal-done-unread*)
           (clrhash mc::*terminal-unread-cleared*)
           (pump 2)
           (check "Left tree is a side2-nav-tree subclass of ui-tree"
             (and (typep (find-id :tree) 'mc:side2-nav-tree)
                  (typep (find-id :tree) 'ui-tree)))
           (check "Initial status dots: t1 :working, t2 :idle, roll-up to tab1 and generix space, NIL on daemon/endpoint"
             (and (eq :working (mc:side2-node-status-dot t1))
                  (eq :idle (mc:side2-node-status-dot t2))
                  (eq :working (mc:side2-node-status-dot tab1))
                  (eq :working (mc:side2-node-status-dot sp-gen))
                  (null (mc:side2-node-status-dot d))
                  (null (mc:side2-node-status-dot *endpoint*))))
           ;; Transition non-visible t2: :idle -> :working -> :idle => :done-unread!
           (mock-set-agent *mock* 2 +working+ "codex" "Running tests" "hook")
           (wait-until "t2 working" (lambda () (eq :working (side2-agent-state (agent 2)))))
           (pump 2)
           (mock-set-agent *mock* 2 +idle+ "codex" "Tests finished" "hook")
           (wait-until "t2 idle" (lambda () (eq :idle (side2-agent-state (agent 2)))))
           (pump 2)
           (check "Non-visible terminal transitioning :working -> :idle becomes :done-unread"
             (eq :done-unread (mc:side2-node-status-dot t2)))
           ;; Transition currently-visible t1: :working -> :idle => stays :idle (NOT :done-unread)!
           ;; Tab1 & Space generix now roll up t2's :done-unread.
           (mock-set-agent *mock* 1 +idle+ "claude" "Done" "hook")
           (wait-until "t1 idle" (lambda () (eq :idle (side2-agent-state (agent 1)))))
           (pump 2)
           (check "Visible terminal going :working -> :idle stays :idle while non-visible t2 rolls :done-unread up to Tab and Space"
             (and (eq :idle (mc:side2-node-status-dot t1))
                  (eq :done-unread (mc:side2-node-status-dot t2))
                  (eq :done-unread (mc:side2-node-status-dot tab1))
                  (eq :done-unread (mc:side2-node-status-dot sp-gen))))
           ;; :blocked has highest priority over :working / :done-unread / :idle
           (mock-set-agent *mock* 2 +blocked+ "codex" "Needs approval" "hook")
           (wait-until "t2 blocked" (lambda () (eq :blocked (side2-agent-state (agent 2)))))
           (pump 2)
           (check ":blocked outranks all other states on terminal, tab, and space"
             (and (eq :blocked (mc:side2-node-status-dot t2))
                  (eq :blocked (mc:side2-node-status-dot tab1))
                  (eq :blocked (mc:side2-node-status-dot sp-gen))))
           ;; Return t2 :working -> :idle => :done-unread again, then view t2 to clear it!
           (mock-set-agent *mock* 2 +working+ "codex" "Working again" "hook")
           (wait-until "t2 working again" (lambda () (eq :working (side2-agent-state (agent 2)))))
           (pump 2)
           (mock-set-agent *mock* 2 +idle+ "codex" "Done again" "hook")
           (wait-until "t2 idle again" (lambda () (eq :idle (side2-agent-state (agent 2)))))
           (pump 2)
           (check "t2 is :done-unread before viewing"
             (eq :done-unread (mc:side2-node-status-dot t2)))
           (setf (mc::term-choice *app*) t2)
           (mc::refresh-terminal *app*)
           (wait-until "t2 viewed and attached"
                       (lambda () (and (eq t2 (shown-term)) (eq :live (term-info :state)))))
           (pump 3)
           (check "Viewing t2 clears its :done-unread dot back to :idle on terminal, tab, and space"
             (and (eq :idle (mc:side2-node-status-dot t2))
                  (eq :idle (mc:side2-node-status-dot tab1))
                  (eq :idle (mc:side2-node-status-dot sp-gen))))
           ;; side2d unread flag on t3 also shows :done-unread and rolls up to side2 space
           (mock-terminal-status *mock* 3 0 1 1 -1)
           (wait-until "t3 unread set" (lambda () (side2-terminal-unread-p t3)))
           (pump 2)
           (check "side2-terminal-unread-p on idle terminal yields :done-unread and rolls up to its Space"
             (and (eq :done-unread (mc:side2-node-status-dot t3))
                  (eq :done-unread (mc:side2-node-status-dot sp-side2))))
           (mock-terminal-status *mock* 3 0 0 1 -1)
           (wait-until "t3 unread cleared" (lambda () (not (side2-terminal-unread-p t3))))
           (pump 2)
           ;; Restore t1 as active working terminal and verify 0 B idle allocation with status dots!
           (setf (mc::term-choice *app*) t1)
           (mock-set-agent *mock* 1 +working+ "claude" "Editing lisp/session.lisp" "hook")
           (mc::refresh-terminal *app*)
           (wait-until "t1 restored and live"
                       (lambda () (and (eq t1 (shown-term))
                                       (eq :live (term-info :state))
                                       (eq :working (side2-agent-state (agent 1))))))
           (pump 3)
           ;; Verify Unicode font-stack status glyphs & Braille spinner advancement
           (check "Unicode status glyphs return ◆ blocked, Braille working frames, λ done-unread, ○ idle"
             (and (string= "◆" (mc:side2-status-glyph :blocked))
                  (string= "⠋" (mc:side2-status-glyph :working 0))
                  (string= "⠙" (mc:side2-status-glyph :working 1))
                  (string= "⠋" (mc:side2-status-glyph :working 10))
                  (string= "λ" (mc:side2-status-glyph :done-unread))
                  (string= "○" (mc:side2-status-glyph :idle))
                  (null (mc:side2-status-glyph nil))))
           (let ((mc:*status-spinner-animate-p* t)
                 (saved-frame mc::*status-spinner-frame*)
                 (saved-next mc::*status-spinner-next-tick*))
             (unwind-protect
                  (progn
                    (setf mc::*status-spinner-frame* 0
                          mc::*status-spinner-next-tick* 0)
                    (let* ((t0 1000000)
                           (ticked1 (mc:side2-tick-status-spinner *app* t0))
                           (g1 (mc:side2-status-glyph :working))
                           (ticked-early (mc:side2-tick-status-spinner *app* (1+ t0)))
                           (ticked2 (mc:side2-tick-status-spinner
                                     *app* (+ t0 internal-time-units-per-second)))
                           (g2 (mc:side2-status-glyph :working)))
                      (check "Braille spinner advances on interval elapse and stays steady between ticks"
                        (and ticked1 (string= "⠙" g1)
                             (not ticked-early)
                             ticked2 (string= "⠹" g2)))))
               (setf mc::*status-spinner-frame* saved-frame
                     mc::*status-spinner-next-tick* saved-next)))
           (pump 3)
           (idle-allocation-test "Side2 nav-tree with Unicode status glyphs and Braille spinner"))
      (mock-terminal-status *mock* 3 0 0 1 -1)
      (mock-set-agent *mock* 1 +working+ "claude" "Editing lisp/session.lisp" "hook")
      (mock-set-agent *mock* 2 +idle+ "codex" "" "screen")
      (setf (mc::term-choice *app*) t1)
      (mc::refresh-terminal *app*)
      (wait-until "t1 back after status-dot-tests"
                  (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
      (pump 2))))

;;; ---------------------------------------------------------------------------
;;; Phase 4: workspace edits, remote hosts, hooks and Activity pairing
;;; ---------------------------------------------------------------------------
;;;
;;; These run against a second mock side2d, the lab, so the first one's
;;; workspace stays as every other scenario expects it. Remote hosts are more
;;; mocks on private sockets; the tunnel to each is a FAKE-TUNNEL struct.

(defvar *lab* nil "The mock side2d whose workspace the Phase 4 scenarios edit.")
(defvar *lab-endpoint* nil)
(defvar *remote-mocks* nil "Mocks standing in for side2d on other hosts.")
(defvar *hook-log* nil "What the recording hooks saw, newest first.")
(defvar *main-mock* nil "The first mock, while *MOCK* is bound to the lab.")

(defmacro with-lab (&body body)
  "Run BODY with the harness helpers pointed at the lab."
  `(let ((*mock* *lab*) (*endpoint* *lab-endpoint*)) ,@body))

(defun workspace-lines (&optional (mock *mock*))
  (uiop:split-string (mock-string (lambda (out cap) (%mock-workspace-text mock out cap)))
                     :separator '(#\Newline)))
(defun workspace-line-p (line) (and (find line (workspace-lines) :test #'string=) t))
(defun tab-text (tab-id)
  "The mock's lines for one tab: its header and its nodes."
  (let* ((lines (workspace-lines))
         (start (position-if (lambda (line)
                               (eql 0 (search (format nil "tab ~D " tab-id) line)))
                             lines)))
    (and start
         (cons (nth start lines)
               (loop for line in (nthcdr (1+ start) lines)
                     while (and (plusp (length line)) (char= #\Space (char line 0)))
                     collect line)))))
(defun space-named (name) (find name (side2-daemon-spaces (daemon)) :key #'side2-space-name
                                                                    :test #'string=))
(defun tab-of (id) (side2-find-tab (daemon) id))
(defun pane-of (tab-id index) (side2-tab-node (tab-of tab-id) index))
(defun pane-sessions (tab-id)
  (mapcar (lambda (pane)
            (and (side2-pane-terminal pane) (side2-object-id (side2-pane-terminal pane))))
          (side2-tab-panes (tab-of tab-id))))
(defun layout-flags ()
  (enabled-flags :layout-add-tab :layout-close-tab :layout-select :layout-add-shell
                 :layout-prev-shell :layout-next-shell :layout-close-shell))
(defun layout-status () (ui-label-text (find-id :layout-status)))
(defun pick (object) (mc::pick-tree-row *app* object) (pump 2))
(defun edit-counters (&optional (mock *mock*))
  (loop for which in (list +space-creates+ +space-updates+ +space-selects+ +tab-creates+
                           +tab-updates+ +tab-closes+ +tab-selects+ +terminal-creates+)
        collect (mock-counter mock which)))
(defmacro awaiting ((what result problem) request &body checks)
  "Send REQUEST, which takes a continuation, and wait for its reply."
  (let ((done (gensym "DONE")) (sent (gensym "SENT")))
    `(let* ((,result nil) (,problem nil) (,done nil)
            (,sent (funcall ,request (lambda (r p) (setf ,result r ,problem p ,done t)))))
       (declare (ignorable ,sent ,result ,problem))
       (wait-until ,what (lambda () ,done))
       (pump 2)
       ,@checks)))

(defun layout-function-tests ()
  "Flat shell list arithmetic, with no daemon."
  (flet ((leaf (origin) (generix.side2::make-layout-node :origin origin))
         (split (vertical first second &optional (ratio 500))
           (generix.side2::make-layout-node :split-p t :vertical-p vertical :ratio ratio
                                            :first first :second second))
         (origins (layout)
           (map 'list #'generix.side2::layout-node-origin layout)))
    (let ((two (vector (leaf 1) (leaf 2))))
      (check "A flat shell layout is valid iff it holds 1..64 non-split leaf nodes"
        (and (side2-layout-valid-p two)
             (equal '(0 1) (side2-layout-leaves two))
             (side2-layout-valid-p (vector (leaf 0)))
             ;; Split nodes and empty vectors are rejected.
             (not (side2-layout-valid-p (vector (split t 1 2) (leaf 1) (leaf 2))))
             (not (side2-layout-valid-p (vector)))
             (null (side2-layout-leaves (vector (split t 0 1) (leaf 1))))))
      (multiple-value-bind (three new) (side2-layout-append two (leaf -1))
        (check "Appending a shell adds a flat leaf at the end and preserves the original vector"
          (and (= 2 new) (side2-layout-valid-p three)
               (equal '(1 2 -1) (origins three))
               (equal '(0 1 2) (side2-layout-leaves three))
               (equal '(1 2) (origins two))
               (null (side2-layout-append two (split t 0 1)))))
        (multiple-value-bind (closed active) (side2-layout-remove three 0 2)
          (check "Removing a shell before active shifts active index down cleanly"
            (and (equal '(2 -1) (origins closed)) (= 1 active)
                 (side2-layout-valid-p closed))))
        (multiple-value-bind (closed active) (side2-layout-close three 2 2)
          (check "Removing the last active shell clamps active to the new last shell"
            (and (equal '(1 2) (origins closed)) (= 1 active))))
        (check "A tab's sole shell cannot be removed out of its layout, and a 64-shell tab cannot grow"
          (and (null (side2-layout-close (vector (leaf 0)) 0))
               (null (side2-layout-remove three 9 0))
               (let ((layout (vector (leaf 0))))
                 (loop repeat 63
                       do (setf layout (side2-layout-append layout (leaf -1))))
                 (and (= 64 (length layout)) (side2-layout-valid-p layout)
                      (null (side2-layout-append layout (leaf -1)))))))))))

(defun lab-connect ()
  (setf *main-mock* *mock*
        *lab* (mock-start (socket-path "lab") *revision* 7007)
        *lab-endpoint* (side2-connect :socket-path (socket-path "lab") :name "lab"
                                      :backoff-min-ms 20 :backoff-max-ms 200))
  (wait-until "the lab daemon" (lambda () (connected-and-synced-p *lab-endpoint*)))
  (pump 2))

(defun workspace-edit-tests ()
  (let ((main-edits-before (edit-counters *main-mock*)))
    (with-lab
      (check "Legacy split TabState from side2d is auto-flattened into flat shells on read (zero split rows)"
        (and (= 20 (length (row-labels :tree)))
             (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))
             (equal (tab-text 1)
                    '("tab 1 space=1 \"agents\" pinned=0 leaf=1 labels=pane.home.terminal.1=1 meta={\"icon\":\"robot\"}"
                      " 0 split v 500 1 2"
                      " 1 terminal session=1 buffer=0 name=\"\" keep=1 tpl=\"claude\" cwd=\"/home/dev/generix\" argv=claude|--resume harness=\"claude\" ext=\"ext-claude-1\""
                      " 2 terminal session=2 buffer=0 name=\"\" keep=0 tpl=\"\" cwd=\"\" argv= harness=\"codex\" ext=\"\""))
             (let ((tab (tab-of 1)))
               (and (side2-tab-editable-p tab)
                    (= 2 (length (side2-tab-nodes tab)))
                    (= 2 (length (side2-tab-shells tab)))
                    (= 0 (side2-tab-active-leaf tab))
                    (= 1 (side2-tab-active-session-id tab))
                    (every (lambda (n) (typep n 'side2-pane)) (side2-tab-nodes tab))
                    (eq (pane-of 1 0) (side2-tab-active-pane tab))
                    (eq (pane-of 1 0) (side2-tab-active-shell tab))
                    (side2-pane-active-p (pane-of 1 0))
                    (not (side2-pane-active-p (pane-of 1 1)))))
             (every #'zerop (edit-counters))))
    ;; Spaces
    (awaiting ("SpaceCreate" space problem)
        (lambda (k) (side2-create-space *endpoint* "notes" :cwd "/home/dev/notes" :continuation k))
      (check "side2-create-space adds a Space; side2d does not switch to it"
        (and (typep space 'side2-space) (null problem) (eq space (space-named "notes"))
             (= 3 (side2-object-id space)) (equal "/home/dev/notes" (side2-space-cwd space))
             (= 1 (side2-daemon-active-space-id (daemon)))
             (workspace-line-p "space 3 \"notes\" cwd=\"/home/dev/notes\" tab=0 order= labels= meta=")
             (equal '(1 0 0 0 0 0 0 0) (edit-counters)))))
    (check "A name side2d would refuse never leaves Generix"
      (and (equal '(nil "the Space name is empty")
                  (multiple-value-list (side2-create-space *endpoint* "   ")))
           (null (side2-create-space *endpoint* (make-string 300 :initial-element #\a)))
           (null (side2-create-space *endpoint* "x" :cwd "relative"))
           (null (side2-rename-space (space-named "notes") ""))
           (equal '(1 0 0 0 0 0 0 0) (edit-counters))
           (zerop (mock-counter *mock* +workspace-refusals+))))
    (awaiting ("SpaceUpdate" space problem)
        (lambda (k) (side2-rename-space (space-named "generix") "generix-next" k))
      (check "side2-rename-space keeps the Space's directory, labels, metadata and active tab"
        (and (typep space 'side2-space) (equal "generix-next" (side2-space-name space))
             (workspace-line-p "space 1 \"generix-next\" cwd=\"/home/dev/generix\" tab=1 order=1,2 labels=host=local meta={\"hue\":210}")
             (= 1 (mock-counter *mock* +space-updates+)))))
    (awaiting ("the name put back" space problem)
        (lambda (k) (side2-rename-space (space-named "generix-next") "generix" k))
      (check "A Space can be renamed back" (and space (space-named "generix"))))
    (awaiting ("SpaceSelect" result problem)
        (lambda (k) (side2-select-space (space-named "side2") k))
      (check "side2-select-space makes it the daemon's active Space"
        (and result (null problem) (= 2 (side2-daemon-active-space-id (daemon)))
             (eq (space-named "side2") (side2-daemon-active-space (daemon)))
             (equal "rev 5 active 2" (first (workspace-lines)))
             (= 1 (mock-counter *mock* +space-selects+)))))
    (awaiting ("SpaceSelect back" result problem)
        (lambda (k) (side2-select-space (space-named "generix") k))
      (check "And back" (= 1 (side2-daemon-active-space-id (daemon)))))
    ;; Tabs
    (let ((detaches (mock-counter *mock* +detaches+)))
      (awaiting ("TabCreate" tab problem)
          (lambda (k) (side2-create-tab (space-named "notes") :continuation k))
        (check "side2-create-tab starts a shell in the Space's directory and gives it a tab"
          (and (typep tab 'side2-tab) (null problem) (= 4 (side2-object-id tab))
               (eq (space-named "notes") (side2-tab-space tab))
               (equal "shell" (side2-tab-title tab))
               (equal '(4) (pane-sessions 4))
               (equal (tab-text 4)
                      '("tab 4 space=3 \"shell\" pinned=0 leaf=0 labels= meta="
                        " 0 terminal session=4 buffer=0 name=\"\" keep=1 tpl=\"shell\" cwd=\"/home/dev/notes\" argv= harness=\"\" ext=\"\""))
               (= 1 (mock-counter *mock* +terminal-creates+))
               (= 1 (mock-counter *mock* +tab-creates+))))
        (wait-until "the new terminal's frames to be given back"
                    (lambda () (= (1+ detaches) (mock-counter *mock* +detaches+))))
        (check "Generix does not keep watching a terminal it only created"
          (and (zerop (mock-term-attached *mock* 4))
               (find 4 (side2-daemon-terminals (daemon)) :key #'side2-object-id)
               (not (side2-terminal-attached-p (side2-find-terminal (daemon) 4)))))))
    ;; Picking the active shell (flat index 0) enables flat shell actions without sending redundant RPCs.
    (pick (pane-of 1 0))
    (check "Picking a shell in a multi-shell tab enables + SHELL, < SHELL, SHELL >, and CLOSE SHELL"
      (and (equal '(t t t t t t t) (layout-flags))
           (equal "Shell claude #1  WORKING in agents" (layout-status))
           (zerop (mock-counter *mock* +tab-updates+))))
    ;; + SHELL button appends a flat leaf (is_split = false) to tab.nodes and makes it active!
    (click (find-id :layout-add-shell))
    (wait-until "the + SHELL round trip"
                (lambda () (and (= 3 (length (side2-tab-panes (tab-of 1))))
                                (typep (mc::layout-target *app*) 'side2-pane)
                                (eq (tab-of 1) (side2-pane-tab (mc::layout-target *app*)))
                                (= 2 (side2-pane-index (mc::layout-target *app*))))))
    (pump 2)
    (check "+ SHELL starts a shell, auto-flattens legacy nodes into flat leaves (is_split = false), and preserves kept metadata"
      (and (equal (tab-text 1)
                  '("tab 1 space=1 \"agents\" pinned=0 leaf=2 labels=pane.home.terminal.1=1 meta={\"icon\":\"robot\"}"
                    " 0 terminal session=1 buffer=0 name=\"\" keep=1 tpl=\"claude\" cwd=\"/home/dev/generix\" argv=claude|--resume harness=\"claude\" ext=\"ext-claude-1\""
                    " 1 terminal session=2 buffer=0 name=\"\" keep=0 tpl=\"\" cwd=\"\" argv= harness=\"codex\" ext=\"\""
                    " 2 terminal session=5 buffer=0 name=\"\" keep=1 tpl=\"shell\" cwd=\"/home/dev/generix\" argv= harness=\"\" ext=\"\""))
           (equal '(1 2 5) (pane-sessions 1))
           (= 2 (side2-tab-active-leaf (tab-of 1)))
           (= 5 (side2-tab-active-session-id (tab-of 1)))
           (= 2 (mock-counter *mock* +terminal-creates+))
           (= 1 (mock-counter *mock* +tab-updates+))
           (equal "" (mc::layout-note *app*))))
    (check "The sidebar tree shows the new flat shell with zero split rows, and selection moved to it"
      (let ((labels (row-labels :tree)))
        (and (not (some (lambda (lbl) (search "split  " lbl)) labels))
             (find "shell #5  --" labels :test #'string=)
             (eq (pane-of 1 2) (mc::layout-target *app*))
             (equal "Shell shell #5  -- in agents" (layout-status)))))
    ;; Ctrl+Shift+T keybind appends a fourth flat shell to the active tab!
    (key #x54 5)
    (wait-until "Ctrl+Shift+T + SHELL round trip"
                (lambda () (and (= 4 (length (side2-tab-panes (tab-of 1))))
                                (eq (pane-of 1 3) (mc::layout-target *app*)))))
    (pump 2)
    (check "Ctrl+Shift+T appends another flat shell to the active tab and activates it"
      (and (= 3 (side2-tab-active-leaf (tab-of 1)))
           (= 6 (side2-tab-active-session-id (tab-of 1)))
           (equal '(1 2 5 6) (pane-sessions 1))
           (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))))
    ;; Previous / Next Shell buttons and Ctrl+Shift+[ / Ctrl+Shift+] keybinds cycle inside the active tab!
    (click (find-id :layout-prev-shell))
    (wait-until "< SHELL previous shell" (lambda () (= 2 (side2-tab-active-leaf (tab-of 1)))))
    (pump 2)
    (check "< SHELL moves to the previous shell in the active tab"
      (and (= 2 (side2-tab-active-leaf (tab-of 1)))
           (eq (pane-of 1 2) (side2-tab-active-pane (tab-of 1)))
           (eq (pane-of 1 2) (mc::layout-target *app*))))
    (key #x7b 5) ; Ctrl+Shift+[ -> index 1 (codex #2)
    (wait-until "Ctrl+Shift+[ previous shell" (lambda () (= 1 (side2-tab-active-leaf (tab-of 1)))))
    (pump 2)
    (check "Ctrl+Shift+[ switches to the previous shell in the active tab"
      (and (= 1 (side2-tab-active-leaf (tab-of 1)))
           (eq (pane-of 1 1) (side2-tab-active-pane (tab-of 1)))
           (side2-pane-active-p (pane-of 1 1))))
    (key #x7d 5) ; Ctrl+Shift+] -> index 2 (shell #5)
    (wait-until "Ctrl+Shift+] next shell" (lambda () (= 2 (side2-tab-active-leaf (tab-of 1)))))
    (pump 2)
    (check "Ctrl+Shift+] switches to the next shell in the active tab"
      (and (= 2 (side2-tab-active-leaf (tab-of 1)))
           (eq (pane-of 1 2) (side2-tab-active-pane (tab-of 1)))))
    ;; Clicking a shell in the sidebar tree selects it AND sets active_leaf on side2d!
    (pick (pane-of 1 1))
    (wait-until "picking shell 1 updates active_leaf" (lambda () (= 1 (side2-tab-active-leaf (tab-of 1)))))
    (pump 2)
    (check "Picking a shell in the sidebar tree sets it as the tab's active shell"
      (and (search "leaf=1 " (first (tab-text 1)))
           (side2-pane-active-p (pane-of 1 1))
           (eq (pane-of 1 1) (side2-tab-active-pane (tab-of 1)))))
    ;; CLOSE SHELL removes a flat leaf while keeping the closed terminal alive and active shell valid!
    (let ((updates (mock-counter *mock* +tab-updates+)))
      (setf (mc::layout-target *app*) (pane-of 1 3))
      (mc::refresh-layout *app*)
      (click (find-id :layout-close-shell))
      (wait-until "the shell to close" (lambda () (= 3 (length (side2-tab-panes (tab-of 1))))))
      (pump 2)
      (check "CLOSE SHELL removes the flat shell; remaining shells stay flat and the terminal keeps running"
        (and (equal (rest (tab-text 1))
                    '(" 0 terminal session=1 buffer=0 name=\"\" keep=1 tpl=\"claude\" cwd=\"/home/dev/generix\" argv=claude|--resume harness=\"claude\" ext=\"ext-claude-1\""
                      " 1 terminal session=2 buffer=0 name=\"\" keep=0 tpl=\"\" cwd=\"\" argv= harness=\"codex\" ext=\"\""
                      " 2 terminal session=5 buffer=0 name=\"\" keep=1 tpl=\"shell\" cwd=\"/home/dev/generix\" argv= harness=\"\" ext=\"\""))
             ;; The codex shell (index 1) was active and still is!
             (search "leaf=1 " (first (tab-text 1)))
             (= (1+ updates) (mock-counter *mock* +tab-updates+))
             (find 6 (side2-daemon-terminals (daemon)) :key #'side2-object-id)
             (side2-terminal-alive-p (side2-find-terminal (daemon) 6))
             (eq (pane-of 1 1) (mc::layout-target *app*)))))
    ;; An edit worked out from a workspace that has since changed
    (let* ((tab (tab-of 1)) (layout (side2-tab-layout tab))
           (updates (mock-counter *mock* +tab-updates+)))
      (mock-rename-tab *mock* 2 "session")
      (sleep 0.3)                       ; the shim has the new revision; Lisp has not polled
      (check "An edit worked out from a replaced workspace revision is refused before it is sent"
        (and (equal '(nil "the side2 workspace changed; try again")
                    (multiple-value-list (side2-update-tab-layout tab layout :active-leaf 2)))
             (= updates (mock-counter *mock* +tab-updates+))))
      (wait-until "the rename" (lambda () (equal "session" (side2-tab-title (tab-of 2)))))
      (awaiting ("the edit tried again" result problem)
          (lambda (k) (side2-update-tab-layout (tab-of 1) (side2-tab-layout (tab-of 1))
                                               :active-leaf 2 :continuation k))
        (check "Tried again from the current workspace it goes through"
          (and (typep result 'side2-tab) (= 2 (side2-tab-active-leaf (tab-of 1)))
               (= (1+ updates) (mock-counter *mock* +tab-updates+))))))
    (check "A layout with split nodes, out-of-range active-leaf, or empty title is refused here"
      (let ((tab (tab-of 1)) (updates (mock-counter *mock* +tab-updates+)))
        (and (null (side2-update-tab-layout tab (vector (generix.side2::make-layout-node :split-p t :first 1 :second 2)
                                                        (generix.side2::make-layout-node :origin 0)
                                                        (generix.side2::make-layout-node :origin 1))))
             (null (side2-update-tab-layout tab (side2-tab-layout tab) :active-leaf 9))
             (null (side2-update-tab-layout tab (side2-tab-layout tab) :title ""))
             (= updates (mock-counter *mock* +tab-updates+)))))
    ;; + TAB and CLOSE TAB from the buttons
    (pick (space-named "notes"))
    (check "Picking a Space enables + TAB and SELECT only"
      (equal '(t nil t nil nil nil nil) (layout-flags)))
    (click (find-id :layout-add-tab))
    (wait-until "+ TAB" (lambda () (and (tab-of 5) (eq (tab-of 5) (mc::layout-target *app*)))))
    (pump 2)
    (check "+ TAB adds a shell tab to the picked Space and selects it (single shell disables prev/next)"
      (and (equal '(4 5) (mapcar #'side2-object-id (side2-space-tabs (space-named "notes"))))
           (equal '(7) (pane-sessions 5))
           (workspace-line-p "space 3 \"notes\" cwd=\"/home/dev/notes\" tab=5 order=4,5 labels= meta=")
           (equal '(t t t t nil nil t) (layout-flags))
           (equal "Tab shell: 1 shell" (layout-status))))
    (awaiting ("TabSelect" result problem)
        (lambda (k) (side2-select-tab (tab-of 4) k))
      (check "side2-select-tab makes it the Space's active tab"
        (and result (= 4 (side2-space-active-tab-id (space-named "notes")))
             (eq (tab-of 4) (side2-space-active-tab (space-named "notes")))
             (= 1 (mock-counter *mock* +tab-selects+)))))
    ;; Picking a shell inside non-active tab 5 selects tab 5 AND activates that shell!
    (pick (pane-of 5 0))
    (wait-until "picking shell in non-active tab selects tab 5"
                (lambda () (= 5 (side2-space-active-tab-id (space-named "notes")))))
    (pump 2)
    (check "Clicking a shell in a non-active tab selects that tab AND sets its active shell"
      (and (= 5 (side2-space-active-tab-id (space-named "notes")))
           (eq (pane-of 5 0) (side2-tab-active-pane (tab-of 5)))))
    (pick (tab-of 5))
    (click (find-id :layout-close-tab))
    (wait-until "CLOSE TAB" (lambda () (null (tab-of 5))))
    (pump 2)
    (check "CLOSE TAB closes the tab; its shell keeps running and the selection falls to the Space"
      (and (equal '(4) (mapcar #'side2-object-id (side2-space-tabs (space-named "notes"))))
           (null (tab-text 5)) (= 1 (mock-counter *mock* +tab-closes+))
           (find 7 (side2-daemon-terminals (daemon)) :key #'side2-object-id)
           (eq (space-named "notes") (mc::layout-target *app*))))
    ;; side2d says no
    (let ((tab (tab-of 4)) (first-reply nil) (second-reply nil))
      (side2-close-tab tab (lambda (r p) (setf first-reply (list r p))))
      (side2-close-tab tab (lambda (r p) (setf second-reply (list r p))))
      (wait-until "both replies" (lambda () (and first-reply second-reply)))
      (pump 2)
      (check "A refusal from side2d reaches the caller with side2d's reason"
        (and (equal '(t nil) first-reply) (null (first second-reply))
             (stringp (second second-reply)) (plusp (length (second second-reply)))
             (= 1 (mock-counter *mock* +workspace-refusals+))
             (null (tab-of 4)) (null (side2-space-tabs (space-named "notes"))))))
    (check "Closing the sole shell of a tab closes the tab"
      (let ((closes (mock-counter *mock* +tab-closes+)) (done nil))
        (side2-close-shell (pane-of 3 0) (lambda (r p) (declare (ignore p)) (setf done r)))
        (wait-until "the tab to go" (lambda () done))
        (pump 2)
        (and (null (tab-of 3)) (= (1+ closes) (mock-counter *mock* +tab-closes+)))))
    (check "Every flat Space/Tab/Shell edit is a typed command (and split commands are removed)"
      (and (every #'find-command
                  '(create-side2-space rename-side2-space select-side2-space create-side2-tab
                    select-side2-tab close-side2-tab add-side2-shell select-side2-shell
                    close-side2-shell focus-side2-pane close-side2-pane
                    reconnect-side2-host disconnect-side2-host))
           (member 'add-side2-shell
                   (mapcar #'command-name (find-commands-for-type 'side2-tab)))
           (subsetp '(select-side2-shell close-side2-shell focus-side2-pane close-side2-pane)
                    (mapcar #'command-name (find-commands-for-type 'side2-pane)))
           (null (find-symbol "SPLIT-SIDE2-PANE-RIGHT" :generix.side2))
           (null (find-symbol "SPLIT-SIDE2-PANE-DOWN" :generix.side2))
           (null (find-symbol "FLIP-SIDE2-SPLIT" :generix.side2))))
    (check "The lab daemon was sent nothing it does not serve, and the first daemon received no edit from lab tests"
      (and (zerop (mock-counter *mock* +unexpected+))
           (equal main-edits-before (edit-counters *main-mock*)))))))

;;; Hooks ----------------------------------------------------------------------

(defun hook-entries (event) (reverse (remove event *hook-log* :key #'first :test-not #'eq)))
(defun hook-runs (name) (side2-hook-runs (find-side2-hook name)))

(defun hook-tests ()
  (with-lab
    (check "No hook is registered until the user defines one"
      (and (null (list-side2-hooks))
           (equal '(:on-agent-state-change :on-prompt-open :on-prompt-close
                    :on-proposal-arrived :on-space-change :on-endpoint-state)
                  (side2-hook-events))))
    (define-side2-hook log-agent (:on-agent-state-change agent previous)
      "Record each agent state change."
      (push (list :on-agent-state-change agent previous (side2-agent-state agent)) *hook-log*))
    (define-side2-hook log-prompt-open (:on-prompt-open prompt agent)
      (push (list :on-prompt-open prompt agent) *hook-log*))
    (define-side2-hook log-prompt-close (:on-prompt-close prompt status)
      (push (list :on-prompt-close prompt status) *hook-log*))
    (define-side2-hook log-proposal (:on-proposal-arrived proposal buffer)
      (push (list :on-proposal-arrived proposal buffer) *hook-log*))
    (define-side2-hook log-space (:on-space-change space previous)
      (push (list :on-space-change space previous) *hook-log*))
    (define-side2-hook log-endpoint (:on-endpoint-state endpoint previous)
      (push (list :on-endpoint-state endpoint previous (endpoint-state endpoint)) *hook-log*))
    (check "define-side2-hook registers inspectable hooks, in order, each on its event"
      (let ((hooks (list-side2-hooks)))
        (and (equal '(log-agent log-prompt-open log-prompt-close log-proposal log-space
                      log-endpoint)
                    (mapcar #'side2-hook-name hooks))
             (equal (list (find-side2-hook 'log-space)) (list-side2-hooks :on-space-change))
             (equal "Record each agent state change."
                    (side2-hook-documentation (find-side2-hook 'log-agent)))
             (null (side2-hook-documentation (find-side2-hook 'log-space)))
             (every (lambda (hook)
                      (and (zerop (side2-hook-runs hook)) (zerop (side2-hook-fault-count hook))
                           (not (side2-hook-tripped-p hook)) (null (side2-hook-last-error hook))))
                    hooks)
             (search "LOG-AGENT" (nth-value 1 (present-object (find-side2-hook 'log-agent))))
             (handler-case (progn (register-side2-hook 'nope :on-nothing #'list) nil)
               (error () t))
             (= 6 (length (list-side2-hooks))))))
    ;; Agent
    (mock-set-agent *mock* 2 +blocked+ "codex" "Needs approval" "hook")
    (wait-until "the blocked lab agent" (lambda () (eq :blocked (side2-agent-state (agent 2)))))
    (pump 2)
    (check ":on-agent-state-change runs with the agent and the state it had"
      (and (equal (list (list :on-agent-state-change (agent 2) :idle :blocked))
                  (hook-entries :on-agent-state-change))
           (= 1 (hook-runs 'log-agent))))
    (mock-set-agent *mock* 2 +blocked+ "codex" "Still needs approval" "hook")
    (wait-until "the new detail"
                (lambda () (equal "Still needs approval" (side2-agent-detail (agent 2)))))
    (check "An update that leaves the state alone runs no hook"
      (= 1 (hook-runs 'log-agent)))
    ;; Prompt
    (let ((prompt (open-prompt 2 "Run the migration?" '("Yes" "No"))))
      (check ":on-prompt-open runs with the prompt and the agent asking"
        (equal (list (list :on-prompt-open prompt (agent 2))) (hook-entries :on-prompt-open)))
      (side2-send-prompt-answer prompt 0)
      (wait-until "the answer" (lambda () (null (side2-open-prompts))))
      (pump 2)
      (check ":on-prompt-close runs once with the prompt and how it ended"
        (equal (list (list :on-prompt-close prompt "answered"))
               (hook-entries :on-prompt-close))))
    ;; Proposal
    (propose 1 0 "tidy" "(and session t)" "(not (null session))")
    (wait-hunks 1 1)
    (let ((buffer (buf 1)))
      (check ":on-proposal-arrived runs with the new proposal and its buffer"
        (and (equal (list (list :on-proposal-arrived (first (side2-buffer-proposals buffer))
                                buffer))
                    (hook-entries :on-proposal-arrived))
             (equal "tidy" (side2-proposal-label (first (side2-buffer-proposals buffer))))))
      (propose 1 (side2-object-id (first (side2-buffer-proposals buffer))) "tidy"
               "(defun session-ready-p" "(defun session-live-p")
      (wait-hunks 1 2)
      (check "A second hunk of the same proposal is not a new proposal"
        (= 1 (hook-runs 'log-proposal))))
    ;; Space
    (let ((before (side2-daemon-active-space (daemon))))
      (mock-select-space *mock* 2)
      (wait-until "the Space switch made in side2"
                  (lambda () (= 2 (side2-daemon-active-space-id (daemon)))))
      (pump 2)
      (check ":on-space-change runs with the new active Space and the one before"
        (equal (list :on-space-change (space-named "side2") before)
               (first (last (hook-entries :on-space-change)))))
      (mock-select-space *mock* 1)
      (wait-until "the Space switched back"
                  (lambda () (= 1 (side2-daemon-active-space-id (daemon))))))
    ;; Endpoint
    (setf *hook-log* (remove :on-endpoint-state *hook-log* :key #'first))
    (mock-drop-clients *mock*)
    (wait-until "the lab link to drop and come back"
                (lambda () (and (connected-and-synced-p)
                                (find :connected (hook-entries :on-endpoint-state)
                                      :key #'fourth))))
    (pump 2)
    (check ":on-endpoint-state runs with the endpoint and its previous link state"
      (let ((entries (hook-entries :on-endpoint-state)))
        (and (equal (list :on-endpoint-state *endpoint* :connected)
                    (subseq (first entries) 0 3))
             (not (eq :connected (fourth (first entries))))
             (eq :connected (fourth (first (last entries))))
             (every (lambda (entry) (eq *endpoint* (second entry))) entries)
             (every (lambda (entry) (not (eq (third entry) (fourth entry)))) entries))))
    ;; A hook that signals
    (let ((faults (generix.side2::endpoint-decode-faults *endpoint*)) (seen nil))
      (define-side2-hook exploding (:on-agent-state-change agent previous)
        "A user hook with a bug in it."
        (error "boom: ~A was ~A" (side2-agent-name agent) previous))
      (define-side2-hook after-exploding (:on-agent-state-change agent previous)
        (push (side2-agent-state agent) seen))
      (mock-set-agent *mock* 2 +working+ "codex" "Running the migration" "hook")
      (wait-until "the update a hook choked on"
                  (lambda () (eq :working (side2-agent-state (agent 2)))))
      (pump 4)
      (check "A hook that signals is cut out; the model, the later hooks and the link carry on"
        (let ((hook (find-side2-hook 'exploding)))
          (and (side2-hook-tripped-p hook) (= 1 (side2-hook-fault-count hook))
               (equal "boom: codex #2 was BLOCKED" (side2-hook-last-error hook))
               (equal '(:working) seen)
               (= 2 (hook-runs 'log-agent))
               (equal "Running the migration" (side2-agent-detail (agent 2)))
               (connected-and-synced-p)
               (= faults (generix.side2::endpoint-decode-faults *endpoint*))
               (search "tripped" (prin1-to-string hook)))))
      (mock-set-agent *mock* 2 +idle+ "codex" "" "screen")
      (wait-until "the next update" (lambda () (eq :idle (side2-agent-state (agent 2)))))
      (pump 2)
      (check "Once tripped it stays out of service: no second fault, the rest still run"
        (let ((hook (find-side2-hook 'exploding)))
          (and (= 1 (side2-hook-fault-count hook)) (= 2 (side2-hook-runs hook))
               (equal '(:idle :working) seen) (= 3 (hook-runs 'log-agent)))))
      ;; Redefining is the fix.
      (define-side2-hook exploding (:on-agent-state-change agent previous)
        (push (list :fixed previous) seen))
      (mock-set-agent *mock* 2 +working+ "codex" "Again" "hook")
      (wait-until "the update after the fix"
                  (lambda () (eq :working (side2-agent-state (agent 2)))))
      (pump 2)
      (check "Defining the hook again puts it back in service, in its old place"
        (let ((hook (find-side2-hook 'exploding)))
          (and (not (side2-hook-tripped-p hook))
               (equal '(:working (:fixed :idle)) (subseq seen 0 2))
               (equal '(log-agent exploding after-exploding)
                      (mapcar #'side2-hook-name
                              (list-side2-hooks :on-agent-state-change))))))
      ;; A new definition that fails falls back to the one it replaced.
      (define-side2-hook exploding (:on-agent-state-change agent previous)
        (funcall 'no-such-side2-function agent previous))
      (mock-set-agent *mock* 2 +idle+ "codex" "" "screen")
      (wait-until "the update a bad redefinition met"
                  (lambda () (eq :idle (side2-agent-state (agent 2)))))
      (pump 2)
      (check "A redefinition that signals falls back to the definition it replaced"
        (let ((hook (find-side2-hook 'exploding)))
          (and (side2-hook-tripped-p hook) (= 2 (side2-hook-fault-count hook))
               (equal '(:idle (:fixed :working)) (subseq seen 0 2)))))
      (check "reset-side2-hook and remove-side2-hook work by name"
        (and (eq (find-side2-hook 'exploding) (reset-side2-hook 'exploding))
             (not (side2-hook-tripped-p (find-side2-hook 'exploding)))
             (remove-side2-hook 'exploding) (remove-side2-hook 'after-exploding)
             (not (remove-side2-hook 'exploding))
             (null (find-side2-hook 'exploding))
             (= 6 (length (list-side2-hooks)))))
      (let ((count (length seen)))
        (mock-set-agent *mock* 2 +working+ "codex" "Once more" "hook")
        (wait-until "an update after the removal"
                    (lambda () (eq :working (side2-agent-state (agent 2)))))
        (pump 2)
        (check "A removed hook is not called again"
          (and (= count (length seen)) (= 6 (hook-runs 'log-agent))))))
    (check "Through all of it the lab daemon saw nothing unexpected and no toast is a hook's fault"
      (and (zerop (mock-counter *mock* +unexpected+))
           (notany (lambda (note) (search "hook" (notification-summary note)))
                   (list-notifications))))))

;;; Remote hosts -----------------------------------------------------------------

(defun start-remote (name daemon-id)
  "A mock side2d listening where the tunnel for the host NAME would end."
  (let ((mock (mock-start (default-forward-socket name) *revision* daemon-id)))
    (push (cons name mock) *remote-mocks*)
    mock))
(defun remote-mock (name) (cdr (assoc name *remote-mocks* :test #'string=)))
(defun host-chips () (ui-children (find-id :hosts)))
(defun host-chip (name)
  (find name (host-chips) :key (lambda (chip) (endpoint-name (ui-object chip))) :test #'string=))
(defun host-labels () (mapcar #'ui-label-text (host-chips)))
(defun host-status () (ui-label-text (find-id :host-status)))
(defun host-up-p (endpoint)
  (and (connected-and-synced-p endpoint) (eq :up (endpoint-tunnel-state endpoint))))

(defun remote-host-tests ()
  (check "No ssh can run from this file: the tunnel starter, stopper and probe are test doubles"
    (and (eq *ssh-tunnel-starter* 'fake-tunnel-starter)
         (eq *ssh-tunnel-stopper* 'fake-tunnel-stopper)
         (eq *ssh-tunnel-alive-p* 'fake-tunnel-alive-p)
         (equal *directory* *side2-forward-directory*) (null *tunnels*)))
  (check "The tunnel Generix would run is one ssh, with no shell, no password prompt and both sockets"
    (let ((endpoint (make-instance 'side2-forwarded-endpoint
                                   :name "chungus2" :ssh-host "dev@chungus2"
                                   :remote-socket "/run/user/1000/side2/side2d.sock"
                                   :socket-path "/run/user/1000/generix/side2-chungus2.sock")))
      (and (equal (ssh-tunnel-command endpoint)
                  '("ssh" "-N" "-T" "-o" "BatchMode=yes" "-o" "ExitOnForwardFailure=yes"
                    "-o" "StreamLocalBindUnlink=yes" "-o" "ServerAliveInterval=15"
                    "-o" "ServerAliveCountMax=3" "-L"
                    "/run/user/1000/generix/side2-chungus2.sock:/run/user/1000/side2/side2d.sock"
                    "--" "dev@chungus2"))
           ;; One made by hand is not Generix's to start or stop.
           (not (endpoint-managed-p endpoint)) (eq :external (endpoint-tunnel-state endpoint))
           (equal (format nil "~A/side2-chungus2.sock" *directory*)
                  (default-forward-socket "chungus2")))))
  (check "A host name ssh could take for an option, or a socket path that would confuse -L, starts nothing"
    (and (every (lambda (host) (null (side2-connect-remote-host host)))
                '("-oProxyCommand=id" "host;id" "two words" "" "@host" "a@b@c" "host$(id)" 7))
         (equal '(nil "that is not a host name ssh accepts")
                (multiple-value-list (side2-connect-remote-host "-oProxyCommand=id")))
         (null (side2-connect-remote-host "chungus2" :remote-socket "relative.sock"))
         (null (side2-connect-remote-host "chungus2" :remote-socket "/run/a:b.sock"))
         (null (side2-connect-remote-host "chungus2" :local-socket "/tmp/with space.sock"))
         (null (side2-connect-remote-host "chungus2" :name "lab"))
         (every #'valid-ssh-host-p '("chungus2" "dev@chungus2.lan" "10.0.0.7" "fe80::1%eth0"))
         (null *tunnels*) (null (side2-remote-hosts))))
  (let* ((remote (start-remote "chungus2" 8008))
         (endpoint (side2-connect-remote-host
                    "chungus2" :remote-socket "/run/user/1000/side2/side2d.sock"
                    :backoff-min-ms 20 :backoff-max-ms 200))
         (tunnel (first *tunnels*)))
    (check "side2-connect-remote-host starts one tunnel and returns a forwarded endpoint"
      (and (typep endpoint 'side2-forwarded-endpoint) (endpoint-managed-p endpoint)
           (equal "chungus2" (endpoint-ssh-host endpoint))
           (equal "chungus2" (endpoint-remote-host endpoint))
           (equal "/run/user/1000/side2/side2d.sock" (endpoint-remote-socket endpoint))
           (equal (default-forward-socket "chungus2") (endpoint-local-forward-socket endpoint))
           (= 1 (length *tunnels*)) (eq tunnel (endpoint-ssh-process endpoint))
           (eq endpoint (fake-tunnel-endpoint tunnel))
           (eq :starting (endpoint-tunnel-state endpoint))
           (endpoint-auto-reconnect-p endpoint)
           (member endpoint (side2-endpoints))
           (equal (list endpoint) (side2-remote-hosts))
           (eq endpoint (side2-find-endpoint "chungus2"))))
    (wait-until "the remote daemon through its tunnel" (lambda () (host-up-p endpoint)))
    (pump 2)
    (check "Through the tunnel it is one more daemon beside the local ones"
      (and (= 8008 (side2-daemon-id (endpoint-daemon endpoint)))
           (equal "chungus2 (ssh chungus2)" (endpoint-label endpoint))
           (= 3 (length (side2-daemon-agents (endpoint-daemon endpoint))))
           (= 3 (length (side2-daemons)))
           (= 1 (mock-live-clients remote))
           (zerop (endpoint-tunnel-attempts endpoint))))
    (check "With several daemons on screen an agent's row says whose it is"
      (and (equal "claude #1  @chungus2"
                  (first (row-cells :agents (side2-find-agent (endpoint-daemon endpoint) 1))))
           (equal "claude #1  @local"
                  (first (row-cells :agents (side2-find-agent
                                             (endpoint-daemon (first (side2-endpoints))) 1))))
           (search "@chungus2"
                   (first (row-cells :terminals
                                     (side2-find-terminal (endpoint-daemon endpoint) 1))))))
    (check "The Hosts bar shows local and remote daemons side by side, each with a light"
      (and (equal '("local  LIVE" "lab  LIVE" "chungus2  LIVE") (host-labels))
           (every (lambda (chip) (eql mc::*led-on* (mc::chip-led chip))) (host-chips))
           (equal '("+ ADD HOST" "RECONNECT" "DISCONNECT")
                  (mapcar (lambda (id) (ui-label-text (find-id id)))
                          '(:host-add :host-reconnect :host-disconnect)))
           (typep (find-id :host-name) 'ui-text-input)))
    ;; The tunnel dies
    (let ((starts (length *tunnels*)))
      (setf (fake-tunnel-alive tunnel) nil)
      (mock-drop-clients remote)
      (wait-until "the dead tunnel to be noticed"
                  (lambda () (eq :failed (endpoint-tunnel-state endpoint))))
      (check "A tunnel that exits is noticed and shown"
        (and (equal "the ssh tunnel exited" (endpoint-tunnel-message endpoint))
             (null (endpoint-ssh-process endpoint)) (fake-tunnel-stopped tunnel)
             (= starts (length *tunnels*))
             (progn (pump 2) (equal "chungus2  NO TUNNEL" (ui-label-text (host-chip "chungus2"))))
             (eql mc::*led-fault* (mc::chip-led (host-chip "chungus2")))))
      (wait-until "the tunnel started again by itself" (lambda () (host-up-p endpoint)))
      (pump 2)
      (check "With auto-reconnect it is started again after a pause, and the daemon comes back"
        (and (= (1+ starts) (length *tunnels*))
             (eq (first *tunnels*) (endpoint-ssh-process endpoint))
             (= 8008 (side2-daemon-id (endpoint-daemon endpoint)))
             (equal "chungus2  LIVE" (ui-label-text (host-chip "chungus2")))
             (find (list endpoint :connected) (hook-entries :on-endpoint-state)
                   :key (lambda (entry) (list (second entry) (fourth entry))) :test #'equal))))
    ;; Without auto-reconnect it waits for the user
    (let ((starts (length *tunnels*)))
      (setf (endpoint-auto-reconnect-p endpoint) nil
            (fake-tunnel-alive (endpoint-ssh-process endpoint)) nil)
      (mock-drop-clients remote)
      (wait-until "the second dead tunnel"
                  (lambda () (eq :failed (endpoint-tunnel-state endpoint))))
      (loop repeat 260 do (pump) (sleep 0.005))
      (check "Without auto-reconnect a dead tunnel stays down"
        (and (eq :failed (endpoint-tunnel-state endpoint)) (= starts (length *tunnels*))))
      (check "side2-reconnect-remote-host starts it again on request"
        (and (eq endpoint (side2-reconnect-remote-host endpoint))
             (= (1+ starts) (length *tunnels*))
             (eq :starting (endpoint-tunnel-state endpoint))))
      (wait-until "the requested reconnect" (lambda () (host-up-p endpoint)))
      (setf (endpoint-auto-reconnect-p endpoint) t))
    ;; + ADD HOST, with a tunnel that will not start
    (push "bazzite" *tunnel-refusals*)
    (let ((starts (length *tunnels*)))
      (setf (ui-value (find-id :host-name)) "   ")
      (click (find-id :host-add))
      (pump 2)
      (check "+ ADD HOST with no name asks for one"
        (and (search "Type a host name" (host-status)) (= 3 (length (host-chips)))))
      (setf (ui-value (find-id :host-name)) "-oProxyCommand=id")
      (click (find-id :host-add))
      (pump 2)
      (check "+ ADD HOST shows why a name was refused"
        (and (search "not a host name ssh accepts" (host-status)) (= 3 (length (host-chips)))))
      ;; This time with Enter in the field instead of the button.
      (setf (ui-value (find-id :host-name)) "bazzite")
      (generix.ui::notify-control (find-id :host-name))
      (pump 2)
      (let ((bazzite (side2-find-endpoint "bazzite")))
        (check "+ ADD HOST adds the host; a tunnel that cannot start shows a red light and the reason"
          (and (typep bazzite 'side2-forwarded-endpoint) (eq :failed (endpoint-tunnel-state bazzite))
               (equal "ssh: connect to host bazzite: no route to host"
                      (endpoint-tunnel-message bazzite))
               (equal '("local  LIVE" "lab  LIVE" "chungus2  LIVE" "bazzite  NO TUNNEL")
                      (host-labels))
               (eql mc::*led-fault* (mc::chip-led (host-chip "bazzite")))
               (eq bazzite (mc::selected-host *app*))
               (mc::chip-selected-p (host-chip "bazzite"))
               (search "no route to host" (host-status))
               (equal "" (ui-value (find-id :host-name)))
               (= starts (length *tunnels*))))
        (wait-until "a second try by itself"
                    (lambda () (>= (endpoint-tunnel-attempts bazzite) 2)))
        (check "It is tried again by itself, without piling up processes"
          (and (eq :failed (endpoint-tunnel-state bazzite)) (= starts (length *tunnels*))
               (null (endpoint-ssh-process bazzite))))
        ;; The host comes up; RECONNECT does not wait for the next try.
        (setf *tunnel-refusals* nil)
        (start-remote "bazzite" 8009)
        (click (host-chip "bazzite"))
        (click (find-id :host-reconnect))
        (wait-until "bazzite after RECONNECT" (lambda () (host-up-p bazzite)))
        (pump 2)
        (check "RECONNECT starts the picked host's tunnel now"
          (and (equal "bazzite  LIVE" (ui-label-text (host-chip "bazzite")))
               (eql mc::*led-on* (mc::chip-led (host-chip "bazzite")))
               (= 8009 (side2-daemon-id (endpoint-daemon bazzite)))
               (search "bazzite (ssh bazzite): CONNECTED rev 4" (host-status))
               (search "tunnel up" (host-status))
               (= 4 (length (side2-daemons)))))
        ;; Clicking a host selects it
        (click (host-chip "local"))
        (pump 2)
        (check "Clicking a host's light selects it"
          (and (eq (first (side2-endpoints)) (mc::selected-host *app*))
               (search "local: CONNECTED rev 4" (host-status))
               (mc::chip-selected-p (host-chip "local"))
               (not (mc::chip-selected-p (host-chip "bazzite")))))
        ;; DISCONNECT, RECONNECT, FORGET
        (let ((tunnel (endpoint-ssh-process bazzite)) (starts (length *tunnels*)))
          (click (host-chip "bazzite"))
          (click (find-id :host-disconnect))
          (wait-until "bazzite's side2d to see us leave"
                      (lambda () (zerop (mock-live-clients (remote-mock "bazzite")))))
          (pump 2)
          (check "DISCONNECT closes the link and stops the tunnel; the host stays in the bar, dark"
            (and (fake-tunnel-stopped tunnel) (null (endpoint-ssh-process bazzite))
                 (eq :closed (endpoint-state bazzite))
                 (eq :stopped (endpoint-tunnel-state bazzite))
                 (not (member bazzite (side2-endpoints)))
                 (member bazzite (side2-remote-hosts))
                 (equal "bazzite  OFF" (ui-label-text (host-chip "bazzite")))
                 (eql mc::*led-off* (mc::chip-led (host-chip "bazzite")))
                 (equal "FORGET" (ui-label-text (find-id :host-disconnect)))
                 (= 3 (length (side2-daemons)))))
          (loop repeat 260 do (pump) (sleep 0.005))
          (check "A disconnected host is left alone: no tunnel is started behind the user's back"
            (and (= starts (length *tunnels*)) (eq :stopped (endpoint-tunnel-state bazzite))))
          (click (find-id :host-reconnect))
          (wait-until "bazzite again" (lambda () (host-up-p bazzite)))
          (pump 2)
          (check "RECONNECT brings a disconnected host back"
            (and (= (1+ starts) (length *tunnels*)) (member bazzite (side2-endpoints))
                 (equal "bazzite  LIVE" (ui-label-text (host-chip "bazzite")))
                 (equal "DISCONNECT" (ui-label-text (find-id :host-disconnect)))))
          (check "side2-disconnect-remote-host takes the endpoint or its name"
            (and (eq bazzite (side2-disconnect-remote-host "bazzite"))
                 (fake-tunnel-stopped (first *tunnels*))
                 (null (side2-disconnect-remote-host "no-such-host"))
                 (null (side2-disconnect-remote-host "local"))
                 (= 3 (length (side2-endpoints)))))
          (pump 2)
          (click (host-chip "bazzite"))
          (click (find-id :host-disconnect))
          (pump 2)
          (check "FORGET drops a disconnected host from the bar"
            (and (equal '("local  LIVE" "lab  LIVE" "chungus2  LIVE") (host-labels))
                 (equal (list endpoint) (side2-remote-hosts))
                 (null (side2-find-endpoint "bazzite")))))))
    (check "Every tunnel this run started was a test double, and every one but chungus2's is stopped"
      (and (every #'fake-tunnel-p *tunnels*)
           (= 1 (count-if #'fake-tunnel-alive *tunnels*))
           (eq (endpoint-ssh-process endpoint) (find-if #'fake-tunnel-alive *tunnels*))
           (zerop (mock-counter remote +unexpected+))))))

;;; Activities -------------------------------------------------------------------

(defun active-activity () (engine-active-activity (session-engine *session*)))
(defun activity-p (name) (and (engine-find-activity (session-engine *session*) name) t))
(defun go-to-activity (name) (invoke-command 'switch-activity name) (pump 2))
(defun settle () (loop repeat 40 do (pump) (sleep 0.005)))

(defun activity-sync-tests ()
  (with-lab
    (let ((selects (mock-counter *mock* +space-selects+)))
      (check "Activity pairing is off unless asked for, and names map predictably"
        (and (null *side2-sync-activities-p*) (not (ui-value (find-id :sync-activities)))
             (eq :dev (active-activity))
             (eq :generix (side2-space-activity-name "generix"))
             (eq :generix-next (side2-space-activity-name "Generix  next"))
             (eq :a-b-c (side2-space-activity-name "/a/b c/"))
             (null (side2-space-activity-name " -- "))))
      (setf *side2-sync-endpoint* *endpoint*)
      ;; Off: nothing follows anything.
      (mock-select-space *mock* 2)
      (wait-until "a Space switch with pairing off"
                  (lambda () (= 2 (side2-daemon-active-space-id (daemon)))))
      (settle)
      (check "Off: a Space switch in side2 leaves the Activities alone"
        (and (eq :dev (active-activity)) (not (activity-p :side2)) (not (activity-p :generix))))
      (go-to-activity :scratch)
      (settle)
      (check "Off: an Activity switch sends side2d nothing"
        (and (eq :scratch (active-activity))
             (null (side2-on-activity-switched :generix))
             (= selects (mock-counter *mock* +space-selects+))
             (= 2 (side2-daemon-active-space-id (daemon)))))
      (go-to-activity :dev)
      ;; The checkbox turns it on.
      (click (find-id :sync-activities))
      (pump 2)
      (check "The SYNC ACTIVITIES checkbox turns pairing on"
        (and (eq t *side2-sync-activities-p*) (ui-value (find-id :sync-activities))
             (equal "[x] SYNC ACTIVITIES"
                    (generix.ui::control-label (find-id :sync-activities)))))
      (settle)
      (check "Turning it on moves nothing by itself"
        (and (eq :dev (active-activity)) (= 2 (side2-daemon-active-space-id (daemon)))
             (not (activity-p :side2))
             (= selects (mock-counter *mock* +space-selects+))))
      ;; side2 -> Generix
      (mock-select-space *mock* 1)
      (wait-until "the Activity to follow the Space" (lambda () (eq :generix (active-activity))))
      (settle)
      (check "On: selecting a Space in side2 creates its Activity and switches to it, with no echo"
        (and (activity-p :generix) (= 1 (side2-daemon-active-space-id (daemon)))
             (= selects (mock-counter *mock* +space-selects+))))
      (mock-select-space *mock* 3)
      (wait-until "the second Activity" (lambda () (eq :notes (active-activity))))
      (mock-select-space *mock* 1)
      (wait-until "back to an Activity that exists" (lambda () (eq :generix (active-activity))))
      (settle)
      (check "An Activity that exists is switched to, not created again"
        (and (= 1 (count :generix (engine-activities (session-engine *session*))))
             (= 1 (count :notes (engine-activities (session-engine *session*))))
             (= selects (mock-counter *mock* +space-selects+))))
      ;; Generix -> side2
      (go-to-activity :notes)
      (wait-until "the Space to follow the Activity"
                  (lambda () (= 3 (side2-daemon-active-space-id (daemon)))))
      (settle)
      (check "On: switching Activity selects its Space once, and the answer sets nothing off"
        (and (eq :notes (active-activity))
             (= (1+ selects) (mock-counter *mock* +space-selects+))
             (search " active 3" (first (workspace-lines)))))
      ;; The session may also say so itself: still one request.
      (go-to-activity :generix)
      (check "side2-on-activity-switched may be called as well as the watch: one request"
        (null (side2-on-activity-switched :generix)))
      (wait-until "the Space to follow again"
                  (lambda () (= 1 (side2-daemon-active-space-id (daemon)))))
      (settle)
      (check "Called for an Activity whose Space is already active it sends nothing"
        (and (= (+ 2 selects) (mock-counter *mock* +space-selects+))
             (null (side2-on-activity-switched :generix))
             (= (+ 2 selects) (mock-counter *mock* +space-selects+))
             (eq :generix (active-activity))))
      ;; An Activity with no Space of its name
      (go-to-activity :scratch)
      (settle)
      (check "An Activity with no Space of its name leaves side2 where it was"
        (and (eq :scratch (active-activity)) (= 1 (side2-daemon-active-space-id (daemon)))
             (= (+ 2 selects) (mock-counter *mock* +space-selects+))
             (null (space-named "scratch"))))
      ;; Two switches before side2d answers the first
      (go-to-activity :generix)
      (settle)
      (let ((engine (session-engine *session*)) (before (mock-counter *mock* +space-selects+)))
        (engine-set-activity engine :side2)
        (side2-on-activity-switched :side2)
        (engine-set-activity engine :notes)
        (side2-on-activity-switched :notes)
        (wait-until "both selections answered"
                    (lambda () (and (= (+ 2 before) (mock-counter *mock* +space-selects+))
                                    (= 3 (side2-daemon-active-space-id (daemon))))))
        (settle)
        (check "Two quick switches end on the last one: the first answer does not pull the desktop back"
          (and (eq :notes (active-activity)) (= 3 (side2-daemon-active-space-id (daemon)))
               (= (+ 2 before) (mock-counter *mock* +space-selects+))
               (zerop generix.side2::*pending-space-selects*))))
      (check "Each Space change also reached the :on-space-change hook"
        (let ((entries (hook-entries :on-space-change)))
          (and (eq (space-named "notes") (second (first (last entries))))
               (every (lambda (entry) (typep (second entry) 'side2-space)) entries))))
      ;; Off again
      (go-to-activity :dev)
      (settle)
      (let ((before (mock-counter *mock* +space-selects+)))
        (click (find-id :sync-activities))
        (pump 2)
        (mock-select-space *mock* 1)
        (wait-until "a Space switch with pairing off again"
                    (lambda () (= 1 (side2-daemon-active-space-id (daemon)))))
        (settle)
        (check "Unchecking it stops both directions"
          (and (null *side2-sync-activities-p*) (not (ui-value (find-id :sync-activities)))
               (eq :dev (active-activity))
               (progn (go-to-activity :notes) (settle) (go-to-activity :dev) (settle) t)
               (= before (mock-counter *mock* +space-selects+))
               (= 1 (side2-daemon-active-space-id (daemon))))))
      (check "No Space was created, renamed or closed for an Activity's sake"
        (and (equal '("generix" "side2" "notes")
                    (mapcar #'side2-space-name (side2-daemon-spaces (daemon))))
             (= 1 (mock-counter *mock* +space-creates+))
             (zerop (mock-counter *mock* +unexpected+)))))))

(defun phase4-idle-test ()
  "Every hook registered, a remote host up behind a managed tunnel and Activity
pairing on: an idle frame still allocates nothing and runs no hook."
  (setf *side2-sync-activities-p* t)
  (pump 4)
  (let ((runs (mapcar #'side2-hook-runs (list-side2-hooks))) (starts (length *tunnels*)))
    (idle-allocation-test
     "Six hooks registered, a managed remote host up and Activity pairing on")
    (check "Across those idle frames no hook ran, no tunnel was touched and no Activity moved"
      (and (= 6 (length (list-side2-hooks)))
           (equal runs (mapcar #'side2-hook-runs (list-side2-hooks)))
           (= starts (length *tunnels*)) (eq :dev (active-activity))
           (host-up-p (side2-find-endpoint "chungus2"))
           (connected-and-synced-p *lab-endpoint*))))
  (setf *side2-sync-activities-p* nil)
  (pump 2))

(defun phase4-cleanup ()
  "Leave the first daemon alone on screen, as the closing scenarios expect."
  (let ((chungus2 (side2-find-endpoint "chungus2")))
    (side2-forget-remote-host chungus2)
    (check "Forgetting the last remote host stops its tunnel"
      (and (null (side2-remote-hosts)) (notany #'fake-tunnel-alive *tunnels*)
           (every #'fake-tunnel-stopped *tunnels*)
           (null generix.side2::*forwarded-endpoints*))))
  (mapc #'remove-side2-hook (mapcar #'side2-hook-name (list-side2-hooks)))
  (setf *side2-sync-endpoint* nil)
  (let ((space (first (side2-daemon-spaces (endpoint-daemon *lab-endpoint*))))
        (edits (edit-counters *lab*)) (reply nil))
    (side2-disconnect *lab-endpoint*)
    (wait-until "the lab to see us leave" (lambda () (zerop (mock-live-clients *lab*))))
    (check "An edit for a daemon that is not connected is refused with the reason"
      (and (equal '(nil "side2d is not connected")
                  (multiple-value-list
                   (side2-select-space space (lambda (r p) (setf reply (list r p))))))
           (equal '(nil "side2d is not connected") reply)
           (null (side2-create-tab space))
           (equal edits (edit-counters *lab*)))))
  (dolist (entry *remote-mocks*) (mock-stop (cdr entry)))
  (mock-stop *lab*)
  (setf *remote-mocks* nil *lab* nil)
  (pump 4)
  (dismiss-notification :all)
  (check "With the lab and the remote hosts gone the first daemon is all that is on screen"
    (and (equal (list *endpoint*) (side2-endpoints)) (= 10 (length (row-labels :tree)))
         (equal '("local  LIVE") (host-labels)) (null (list-side2-hooks))
         (connected-and-synced-p)))
  (check "A picked row that left the tree is no longer the layout buttons' target"
    (and (null (mc::layout-target *app*))
         (equal '(nil nil nil nil nil nil nil) (layout-flags))
         (equal "Pick a Space, tab or shell." (layout-status)))))

(defun retrofit-test ()
  "A Mission Control built before the Hosts bar and the layout buttons existed
gets both the next time it refreshes, as one left open across reload-generix does."
  (let* ((app (make-instance 'mc::mission-control-app))
         (widgets (mc::widgets app))
         (main (first (ui-children (ui-app-root app))))
         (toolbar (first (ui-children main)))
         (outer (gethash :outer widgets))
         (left (first (ui-children outer)))
         (scroll (second (ui-children left)))
         (tree (gethash :tree widgets)))
    ;; Take it back to the Phase 3 shape: toolbar, chips, and the tree's scroll
    ;; view directly in the split.
    (ui-rebuild-children main (remove (gethash :hosts-bar widgets) (ui-children main)))
    (ui-rebuild-children outer (list scroll (second (ui-children outer))))
    (ui-rebuild-children toolbar (remove-if (lambda (n)
                                              (member (ui-id n) '(:nav-toggle :side2-find-btn
                                                                  :side2-add-btn :side2-rename-btn
                                                                  :side2-delete-btn
                                                                  :sync-activities
                                                                  :hosts-toggle :compact-toggle)))
                                            (ui-children toolbar)))
    (dolist (id '(:hosts-bar :hosts :host-name :host-add :host-reconnect :host-disconnect
                  :nav-toggle :side2-find-btn :side2-add-btn :side2-rename-btn :side2-delete-btn
                  :sync-activities :hosts-toggle :compact-toggle :host-status
                  :view-bar :view-selector :view-menu :scope-bar :scope-label :scope-clear
                  :view-opt-terminal :view-opt-chat :view-opt-agents :view-opt-reviewer
                  :view-opt-status :view-opt-prompts
                  :layout-bar :layout-toggle
                  :layout-buttons :layout-add-tab :layout-close-tab
                  :layout-select :layout-add-shell :layout-prev-shell :layout-next-shell
                  :layout-close-shell :layout-status))
      (remhash id widgets))
    (check "The stand-in is the old shape: three rows, no Hosts bar, no layout buttons, no checkbox"
      (and (= 3 (length (ui-children main))) (eq scroll (first (ui-children outer)))
           (= 4 (length (ui-children toolbar)))
           (null (find-id :sync-activities (ui-app-root app)))
           (null (find-id :compact-toggle (ui-app-root app)))
           (null (find-id :hosts-bar (ui-app-root app)))
           (null (find-id :layout-bar (ui-app-root app)))))
    (mc::refresh app)
    (check "Refreshing it adds the Hosts bar under the toolbar, Master-Detail and layout controls, and the checkbox"
      (let ((rows (ui-children main)) (left (first (ui-children outer))))
        (and (= 4 (length rows)) (eq (second rows) (gethash :hosts-bar widgets))
             (eq toolbar (first rows))
             (eq (gethash :sync-activities widgets) (fourth (ui-children toolbar)))
             (equal '(:nav-toggle :reconnect :resnapshot :sync-activities :hosts-toggle
                      :link :detail :compact-toggle)
                    (mapcar #'ui-id (ui-children toolbar)))
             (eq (gethash :hosts-bar widgets) (find-id :hosts-bar (ui-app-root app)))
             (eq outer (fourth rows))
             (equal (list (gethash :view-bar widgets) scroll (gethash :layout-bar widgets))
                    (ui-children left))
             (eq tree (find-id :tree (ui-app-root app)))
             (= 2 (length (ui-children outer)))
             (every (lambda (id) (find-id id (ui-app-root app)))
                    '(:host-add :host-reconnect :host-disconnect :sync-activities
                      :layout-add-tab :layout-close-tab :layout-add-shell
                      :layout-prev-shell :layout-next-shell :layout-close-shell))
             (equal (host-labels)
                    (mapcar #'ui-label-text (ui-children (gethash :hosts widgets)))))))
    (mc::close-reviewer app)
    (mc::close-terminal app)))

(defun phase4-inspector-test ()
  (with-lab
    (let* ((eng (session-engine *session*)) (faults (session-fault-count *session*))
           (host (side2-find-endpoint "chungus2"))
           (first-daemon (endpoint-daemon (first (side2-endpoints))))
           (shell (side2-tab-node (side2-find-tab first-daemon 1) 0))
           (rows (length (row-labels :tree))))
      (click (row-for :tree shell) 273 #x40)
      (pump 4)
      (let ((inspector (session-inspector-win *session*)))
        (check "Super+right-click on a flat shell row opens the shell in the Object Inspector"
          (and (native-window-live-p inspector)
               (eq shell (apps:inspector-app-target (native-window-app inspector)))
               (eq 'side2-pane (apps:inspector-app-target-type (native-window-app inspector)))
               (= rows (length (row-labels :tree)))))
        (dolist (object (list (pane-of 1 0) (tab-of 1)
                              (space-named "notes") (find-side2-hook 'log-agent) host))
          (invoke-command 'inspect-anything object)
          (pump 3))
        (check "The Inspector renders a shell, a tab and a Space with their flat shell actions, a hook and a remote host"
          (and (eq host (apps:inspector-app-target (native-window-app inspector)))
               (eq 'side2-forwarded-endpoint
                   (apps:inspector-app-target-type (native-window-app inspector)))
               (= faults (session-fault-count *session*))))
        (window-close-request inspector eng))
      (pump 4)
      (invoke-command 'open-side2-mission-control nil)
      (pump 4))))

(defun remote-host-persistence-tests ()
  "Connected and disconnected Side2 remote hosts persist atomically and restore on startup; FORGET drops them."
  (let* ((hosts-file (merge-pathnames "side2-hosts-test.sexp" (uiop:ensure-directory-pathname *directory*)))
         (*side2-hosts-path* hosts-file)
         (*side2-hosts-persist-p* t)
         (generix.side2::*side2-saved-hosts-loaded-p* nil)
         (*ssh-tunnel-starter* #'fake-tunnel-starter)
         (*ssh-tunnel-stopper* #'fake-tunnel-stopper)
         (*ssh-tunnel-alive-p* #'fake-tunnel-alive-p)
         (*side2-forward-directory* *directory*))
    (unwind-protect
         (progn
           ;; Connect two remote hosts ("persist-a" stays live, "persist-b" is disconnected).
           (let ((ep-a (side2-connect-remote-host "persist-a"))
                 (ep-b (side2-connect-remote-host "persist-b")))
             (check "Connecting remote hosts with persistence enabled writes side2-hosts.sexp"
               (and ep-a ep-b (probe-file hosts-file)))
             (side2-disconnect-remote-host ep-b)
             ;; Simulate process restart: clear in-memory remote hosts and reload from disk.
             (let ((saved-rem (copy-list (side2-remote-hosts))))
               (dolist (ep saved-rem)
                 (when (member ep (side2-endpoints)) (side2-disconnect ep))
                 (generix.side2::%stop-tunnel ep)))
             (setf generix.side2::*remote-hosts* nil
                   generix.side2::*forwarded-endpoints* nil
                   generix.side2::*side2-saved-hosts-loaded-p* nil)
             (let ((restored (side2-load-saved-hosts hosts-file :force t)))
               (let ((ra (side2-find-endpoint "persist-a"))
                     (rb (side2-find-endpoint "persist-b")))
                 (check "side2-load-saved-hosts reconnects active hosts and remembers disconnected hosts as :closed"
                   (and (= 2 (length restored))
                        (typep ra 'side2-forwarded-endpoint)
                        (not (eq :closed (endpoint-state ra)))
                        (typep rb 'side2-forwarded-endpoint)
                        (eq :closed (endpoint-state rb))))
                 ;; FORGET permanently drops the host from side2-hosts.sexp.
                 (side2-forget-remote-host rb)
                 (side2-forget-remote-host ra)
                 (let ((reloaded (with-open-file (in hosts-file)
                                   (let ((*read-eval* nil)) (read in nil nil)))))
                   (check "side2-forget-remote-host removes forgotten hosts from side2-hosts.sexp"
                     (and (listp reloaded)
                          (eq :generix-side2-hosts (getf reloaded :schema))
                          (null (getf reloaded :hosts)))))))))
      (dolist (name '("persist-a" "persist-b"))
        (let ((ep (side2-find-endpoint name)))
          (when ep (side2-forget-remote-host ep))))
      (dolist (entry *remote-mocks*) (mock-stop (cdr entry)))
      (setf *remote-mocks* nil)
      (ignore-errors (delete-file hosts-file))
      (pump 3))))

(defun phase4-tests ()
  (lab-connect)
  (workspace-edit-tests)
  (hook-tests)
  (remote-host-tests)
  (activity-sync-tests)
  (phase4-inspector-test)
  (retrofit-test)
  (phase4-idle-test)
  (phase4-cleanup)
  (remote-host-persistence-tests))

(defun terminal-close-checks (node terminal)
  "After Mission Control closed with NODE showing TERMINAL."
  (wait-until "the closing detach" (lambda () (zerop (mock-term-attached *mock* 1))))
  (check "Closing Mission Control detaches the terminal and frees its view"
    (and (not (side2-terminal-attached-p terminal)) (null (mc::term-view node))
         (null (mc::term-terminal node))
         ;; Every attach was detached, but for the one the dropped link ended.
         (= (mock-counter *mock* +attaches+) (1+ (mock-counter *mock* +detaches+)))
         (null (side2-terminal-info terminal)))))

(defun close-tests ()
  (let ((app *app*) (buffer (buf *geo*)) (node (term-node)) (terminal (shown-term))
        (resizes (mock-counter *mock* +resizes+)))
    ;; Close with a size claimed: the claim must not outlive the window.
    (click (find-id :claim-size))
    (wait-until "the claim before closing" (lambda () (= (1+ resizes) (mock-counter *mock* +resizes+))))
    (pump 2)
    (window-close-request *win* (session-engine *session*))
    (pump 4)
    (wait-until "the size given back on close" (lambda () (= (+ 2 resizes) (mock-counter *mock* +resizes+))))
    (check "Closing with a claimed size gives the terminal back the size it had"
      (and (= 64 (mock-counter *mock* +last-resize-cols+))
           (= 20 (mock-counter *mock* +last-resize-rows+)) (null (mc::term-claim app))))
    (terminal-close-checks node terminal)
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
  (check "A reopened Mission Control shows the current model and attaches no terminal"
    (and (equal '("aider #3" "BLOCKED" "Merge conflict") (row-cells :agents (agent 3)))
         (zerop (+ (mock-term-attached *mock* 1) (mock-term-attached *mock* 2)
                   (mock-term-attached *mock* 3)))
         (= (mock-counter *mock* +attaches+) (1+ (mock-counter *mock* +detaches+)))))
  (check "Across every scenario side2d saw only reads, shell selection, prompt answers, hunk resolves, five pastes, one open, transcript watches, the keys typed into the attached terminal and the thirteen explicit resizes"
    (and (zerop (mock-counter *mock* +unexpected+))
         ;; Only flat shell selection (TabUpdate) reached the main daemon; workspace creation/deletion all went to lab.
         (zerop (mock-counter *mock* +space-creates+))
         (zerop (mock-counter *mock* +space-updates+))
         (zerop (mock-counter *mock* +space-selects+))
         (zerop (mock-counter *mock* +tab-creates+))
         (zerop (mock-counter *mock* +tab-closes+))
         (zerop (mock-counter *mock* +terminal-creates+))
         (zerop (mock-counter *mock* +workspace-refusals+))
         (= 1 (mock-counter *mock* +buffer-opens+))
         (= 5 (mock-counter *mock* +pastes+)) ; includes Chat composer + middle/right-click pastes
         (= 13 (mock-counter *mock* +resizes+)) ; includes 200x80 scrollback + focused + zoomed claim/release
         (= 1 (mock-counter *mock* +inputs+))
         (plusp (mock-counter *mock* +transcript-finds+))
         (plusp (mock-counter *mock* +transcript-watches+))
         (= (mock-counter *mock* +transcript-watches+) (mock-counter *mock* +transcript-unwatches+))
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
  (capture-session-png *session* png))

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
  ;; Two remote hosts, one of which cannot be reached, a pane split from here
  ;; and Activity pairing switched on. The hosts are mocks behind fake tunnels.
  (setf *revision* (getf (side2-protocol-info) :revision))
  (start-remote "chungus2" 9002)
  (push "bazzite" *tunnel-refusals*)
  (let ((chungus2 (side2-connect-remote-host "chungus2" :backoff-min-ms 20 :backoff-max-ms 200)))
    (side2-connect-remote-host "bazzite")
    (wait-until "the remote daemon" (lambda () (host-up-p chungus2))))
  (pick (pane-of 1 0))
  (click (find-id :layout-add-shell))
  (wait-until "the flat shell added from Generix"
              (lambda () (and (= 3 (length (side2-tab-panes (tab-of 1))))
                              (typep (mc::layout-target *app*) 'side2-pane)
                              (= 2 (side2-pane-index (mc::layout-target *app*))))))
  (click (find-id :sync-activities))
  (loop repeat 8 do (pump) (sleep .02))
  (save-capture "build/side2-mission-control.png")
  (check "Captured headless wlroots Mission Control to build/side2-mission-control.png"
    (with-open-file (in "build/side2-mission-control.png" :element-type '(unsigned-byte 8))
      (> (file-length in) 4096)))
  (check "The capture shows three hosts with their lights, a flat shell added from Generix (zero splits) and pairing on"
    (and (equal '("local  LIVE" "chungus2  LIVE" "bazzite  NO TUNNEL") (host-labels))
         (equal (list mc::*led-on* mc::*led-on* mc::*led-fault*)
                (mapcar #'mc::chip-led (host-chips)))
         (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))
         (find "shell #4  --" (row-labels :tree) :test #'string=)
         (equal "Shell shell #4  -- in agents" (layout-status))
         (eq t *side2-sync-activities-p*)
         (equal "[x] SYNC ACTIVITIES" (generix.ui::control-label (find-id :sync-activities)))
         (every #'fake-tunnel-p *tunnels*)))
  ;; The other two captures show the first daemon alone, as before.
  (click (find-id :sync-activities))
  (mapc #'side2-forget-remote-host (side2-remote-hosts))
  (dolist (entry *remote-mocks*) (mock-stop (cdr entry)))
  (setf *remote-mocks* nil *tunnel-refusals* nil)
  (pump 4)
  (capture-reviewer-demo)
  (capture-terminal-demo)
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

(defun capture-terminal-demo ()
  "A coding agent's terminal in the Terminal tab, for build/side2-terminal.png."
  (flet ((box (code) (string (code-char code))))
    (let* ((bar (make-string 46 :initial-element (code-char #x2500)))
           (braille (map 'string #'code-char '(#x28FF #x28F7 #x28E7 #x28C7 #x2887 #x2807 #x2803 #x2801)))
           (shade (map 'string #'code-char '(#x2591 #x2592 #x2593 #x2588 #x2584 #x2580 #x258C #x2590))))
      (mock-set-agent *mock* 1 +working+ "claude" "Editing lisp/session.lisp" "hook")
      (let ((t1 (side2-find-terminal (daemon) 1)))
        (when t1 (setf (mc::term-choice *app*) t1)))
      (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*)
      (mc::refresh-terminal *app*)
      (wait-until "the attached terminal" (lambda () (and (shown-term) (eq :live (term-info :state)))))
      (mock-term-reset *mock* 1 96 30)
      (wait-until "the demo size" (lambda () (= 96 (term-info :columns))))
      ;; A hundred lines of earlier output, so there is scrollback behind the screen.
      (mock-term-script *mock* 1 1600)
      (term-write "^[2J^[H"
                  "^[32mdev@generix^[0m:^[34m~/generix^[0m$ claude" :crlf
                  "^[38;5;208m" (box #x256D) bar (box #x256E) "^[0m" :crlf
                  "^[38;5;208m" (box #x2502) "^[0m ^[1mClaude Code^[0m  ^[2mside2 session #1^[0m"
                  "^[3;48H^[38;5;208m" (box #x2502) "^[0m" :crlf
                  "^[38;5;208m" (box #x2570) bar (box #x256F) "^[0m" :crlf :crlf
                  "^[1;36m>^[0m Wire hal_wake into the side2 reader thread" :crlf :crlf
                  "^[32m" (box #x25CF) "^[0m ^[1mRead^[0m(lisp/session.lisp)" :crlf
                  "  ^[2m" (box #x2514) " 2143 lines^[0m" :crlf
                  "^[32m" (box #x25CF) "^[0m ^[1mUpdate^[0m(c/hal_wlroots.c)" :crlf
                  "  ^[2m" (box #x2514) "^[0m ^[41;97m - poll(fds, 2, timeout_ms); ^[0m" :crlf
                  "    ^[42;30m + poll(fds, 3, timeout_ms); ^[0m" :crlf :crlf
                  "  ^[4munderline^[0m  ^[21mdouble^[0m  ^[3mitalic^[0m  ^[1mbold^[0m  "
                  "^[7m inverse ^[0m  ^[9mstrike^[0m  ^[2mfaint^[0m" :crlf
                  "  ^[38;2;255;140;0mtruecolour^[0m ^[48;2;40;60;120m 24-bit ground ^[0m  "
                  "^[30;103m bright ^[0m ^[97;44m blue ^[0m" :crlf
                  "  16: ^[40m  ^[41m  ^[42m  ^[43m  ^[44m  ^[45m  ^[46m  ^[47m  "
                  "^[100m  ^[101m  ^[102m  ^[103m  ^[104m  ^[105m  ^[106m  ^[107m  ^[0m" :crlf
                  "  256: "
                  (format nil "~{^[48;5;~Dm ~}" (loop for i from 16 below 88 collect i)) "^[0m" :crlf
                  "  " (box #x250C) (box #x2500) (box #x252C) (box #x2500) (box #x2510) "  "
                  (box #x2554) (box #x2550) (box #x2566) (box #x2550) (box #x2557) "  " shade
                  "  " braille :crlf
                  "  " (box #x251C) (box #x2500) (box #x253C) (box #x2500) (box #x2524) "  "
                  (box #x2560) (box #x2550) (box #x256C) (box #x2550) (box #x2563) :crlf
                  "  " (box #x2514) (box #x2500) (box #x2534) (box #x2500) (box #x2518) "  "
                  (box #x255A) (box #x2550) (box #x2569) (box #x2550) (box #x255D) :crlf :crlf
                  "^[33m" (box #x2733) "^[0m Compiling" (box #x2026) " ^[2m(esc to interrupt)^[0m" :crlf :crlf
                  "^[1;36m>^[0m make test-side2 ")
      (click (term-node))
      (loop repeat 12 do (pump) (sleep .02))
      (save-capture "build/side2-terminal.png")
      (check "Captured a live side2 terminal with colours, box drawing and a cursor to build/side2-terminal.png"
        (and (with-open-file (in "build/side2-terminal.png" :element-type '(unsigned-byte 8))
               (> (file-length in) 4096))
             (= 96 (term-info :columns)) (zerop (mock-counter *mock* +resizes+))
             (search "96x30 observer" (term-status))
             (plusp (mock-term-history *mock* 1))))
      ;; Also capture Terminal Focus mode filling the full Side2 workspace!
      (mc:set-side2-terminal-focus *app* t)
      (loop repeat 8 do (pump) (sleep .02))
      (save-capture "build/side2-terminal-focused.png")
      (check "Captured Side2 Terminal Focus mode to build/side2-terminal-focused.png"
        (and (mc:side2-terminal-focused-p *app*)
             (with-open-file (in "build/side2-terminal-focused.png" :element-type '(unsigned-byte 8))
               (> (file-length in) 4096))))
      (mc:set-side2-terminal-focus *app* nil)
      (pump 4)
      ;; Capture compact Master-Detail Workbench layout (Terminal view + View dropdown + clean tree).
      (mc:set-side2-compact-chrome *app* t)
      (mc:set-side2-active-view *app* :terminal)
      (loop repeat 8 do (pump) (sleep .02))
      (save-capture "build/side2-workbench-compact.png")
      (check "Captured Master-Detail compact Terminal view to build/side2-workbench-compact.png"
        (and (mc:side2-compact-chrome-p *app*)
             (with-open-file (in "build/side2-workbench-compact.png" :element-type '(unsigned-byte 8))
               (> (file-length in) 4096))))
      ;; Capture compact Master-Detail layout with View dropdown open and Agents scoped to generix.
      (let ((sp-gen (find "generix" (side2-daemon-spaces (daemon))
                          :key #'side2-space-name :test #'string=)))
        (mc:set-side2-active-view *app* :agents)
        (when sp-gen (mc:set-side2-scope-target *app* sp-gen))
        (setf (mc::view-menu-open-p *app*) t)
        (mc::apply-chrome-visibility *app*)
        (loop repeat 8 do (pump) (sleep .02))
        (save-capture "build/side2-workbench-agents.png")
        (check "Captured Master-Detail scoped Agents view with View dropdown to build/side2-workbench-agents.png"
          (with-open-file (in "build/side2-workbench-agents.png" :element-type '(unsigned-byte 8))
            (> (file-length in) 4096))))
      (mc:clear-side2-scope *app*)
      ;; Capture Moshi-style Chat view with Antigravity Markdown/code/diff, collapsible tool cards,
      ;; thinking card, real decoded inline PNG image, FIND toolbar button, Unread (1) sidebar section,
      ;; Prompt Minimap rail, contextual header, larger readable left tree, and + SPACE in LAYOUT.
      (let* ((d (daemon))
             (t1 (side2-find-terminal d 1))
             (preview-path (namestring (merge-pathnames "side2-capture-preview.png"
                                                        (uiop:ensure-directory-pathname *directory*)))))
        ;; Generate a crisp 160x80 RGBA PNG with gradient + border for inline image showcase
        (let* ((pw 160) (ph 80)
               (rgba (make-array (* 4 pw ph) :element-type '(unsigned-byte 8))))
          (dotimes (py ph)
            (dotimes (px pw)
              (let* ((off (* 4 (+ px (* py pw))))
                     (border (or (< px 3) (>= px (- pw 3)) (< py 3) (>= py (- ph 3))))
                     (grid (or (zerop (mod px 16)) (zerop (mod py 16)))))
                (cond
                  (border
                   (setf (aref rgba off) 245 (aref rgba (+ off 1)) 158
                         (aref rgba (+ off 2)) 11 (aref rgba (+ off 3)) 255))
                  (grid
                   (setf (aref rgba off) 139 (aref rgba (+ off 1)) 92
                         (aref rgba (+ off 2)) 246 (aref rgba (+ off 3)) 255))
                  (t
                   (setf (aref rgba off) (min 255 (+ 24 (floor (* px 140) pw)))
                         (aref rgba (+ off 1)) (min 255 (+ 40 (floor (* py 160) ph)))
                         (aref rgba (+ off 2)) (min 255 (+ 110 (floor (* (- pw px) 130) pw)))
                         (aref rgba (+ off 3)) 255))))))
          (generix.image:write-rgba-png preview-path rgba pw ph))
        (mock-set-agent *mock* 1 +working+ "claude" "Polishing Side2" "hook")
        (mock-set-agent *mock* 2 +blocked+ "codex" "Needs approval to deploy" "hook")
        (mock-terminal-status *mock* 3 0 1 1 -1)
        (wait-until "capture status dots ready"
                    (lambda () (and (eq :blocked (side2-agent-state (agent 2)))
                                    (side2-terminal-unread-p (side2-find-terminal d 3)))))
        (mc:side2-rename-terminal t1 "AgY Polish" :sync-tab nil)
        (setf (mc::layout-bar-open-p *app*) t)
        (mc::apply-chrome-visibility *app*)
        (mc:set-side2-active-view *app* :chat)
        (wait-until "capture chat watch ready"
                    (lambda () (and (stringp (mc::chat-watch-path *app*))
                                    (>= (length (mc::chat-messages-data *app*)) 3))))
        (mock-push-transcript
         *mock* "/tmp/mock-claude-1.jsonl"
         "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Upgrade Side2 Chat with inline PNG images, thinking cards, fuzzy finder, and Unread sidebar in apps/side2/side2-ui.lisp:392</USER_REQUEST>\"}")
        (mock-push-transcript
         *mock* "/tmp/mock-claude-1.jsonl"
         (format nil "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-4-neon-high\",\"thinking\":\"Checking inline BGRA32 blit clip bounds and Unread sidebar tree state before rendering.\",\"content\":\"## Moshi Chat v3\\nHere is **bold**, *italic*, `inline-code`, and a decoded inline PNG preview:\\n\\n![Render Preview](~A)\\n\\n```diff\\n@@ -12,2 +12,3 @@\\n- (old-chat-badge msg)\\n+ (build-moshi-chat-message-widget msg)\\n+ (chat-inline-image spec)\\n```\",\"tool_calls\":[{\"name\":\"edit_file\",\"args\":{\"Path\":\"\\\"apps/side2/side2-chat-ui.lisp\\\"\",\"Target\":\"\\\"(old-chat-badge msg)\\\"\",\"Replacement\":\"\\\"(build-moshi-chat-message-widget msg)\\\"\"}}]}"
                 preview-path))
        (mock-push-transcript
         *mock* "/tmp/mock-claude-1.jsonl"
         "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"output\":\"Decoded 160x80 PNG at 0 B idle\"}")
        (mock-push-transcript
         *mock* "/tmp/mock-claude-1.jsonl"
         "{\"type\":\"CHECKPOINT\"}")
        (wait-until "capture agy messages ingested"
                    (lambda () (>= (length (mc::chat-messages-data *app*)) 8)))
        ;; Expand the thinking card and edit_file tool card so the capture showcases all 4 features cleanly!
        (let* ((box (find-id :chat-messages))
               (think-card (find-if (lambda (kid) (typep kid 'mc:chat-thinking-card))
                                    (ui-children box)))
               (edit-card (find-if (lambda (kid)
                                     (and (typep kid 'mc:chat-tool-card)
                                          (string-equal "edit_file"
                                                        (mc:chat-message-tool-name
                                                         (mc::tool-card-message kid)))))
                                   (ui-children box))))
          (when think-card
            (mc:toggle-chat-thinking-card think-card t))
          (when edit-card
            (mc:toggle-chat-tool-card edit-card t)))
        (loop repeat 10 do (pump) (sleep .02))
        ;; Populate a 2-line draft in the auto-expanding composer so the capture shows vertical growth!
        (let ((cin (find-id :chat-input)))
          (when cin
            (setf (ui-value cin)
                  (format nil "Press Ctrl+K or FIND to jump across threads.~%Inline PNG + Thinking + Unread ready!"))
            (ui-focus (ui-app-root *app*) cin)
            (pump 4)))
        (save-capture "build/side2-chat-dots.png")
        (let ((cin (find-id :chat-input)))
          (when cin (setf (ui-value cin) "") (pump 2)))
        ;; Also capture the Add Space/Tab/Agent dialog and Delete confirmation dialog!
        (mc:side2-open-add-dialog *app* :kind :shell :template "claude")
        (setf (ui-value (find-id :side2-add-name)) "Refactor Agent")
        (pump 4)
        (save-capture "build/side2-add-dialog.png")
        (mc:side2-open-delete-dialog *app* :kind :shell)
        (pump 4)
        (save-capture "build/side2-delete-dialog.png")
        (mc:side2-close-delete-dialog *app*)
        (pump 2)
        (check "Captured Moshi Chat v3 + Add & Delete dialogs to build/side2-{chat-dots,add-dialog,delete-dialog}.png"
          (and (eq :chat (mc:side2-active-view *app*))
               (eq :blocked (mc:side2-node-status-dot (side2-find-tab d 1)))
               (eq :done-unread (mc:side2-node-status-dot (side2-find-tab d 3)))
               (plusp (length (mc:side2-unread-terminals)))
               (ui-visible-p (find-id :side2-find-btn))
               (ui-visible-p (find-id :side2-add-btn))
               (ui-visible-p (find-id :side2-delete-btn))
               (ui-visible-p (find-id :chat-thinking-toggle))
               (ui-visible-p (find-id :layout-add-space))
               (typep (find-id :chat-minimap) 'mc:chat-minimap-rail)
               (with-open-file (in "build/side2-chat-dots.png" :element-type '(unsigned-byte 8))
                 (> (file-length in) 4096))
               (with-open-file (in "build/side2-add-dialog.png" :element-type '(unsigned-byte 8))
                 (> (file-length in) 4096))
               (with-open-file (in "build/side2-delete-dialog.png" :element-type '(unsigned-byte 8))
                 (> (file-length in) 4096))))
        (setf (mc::layout-bar-open-p *app*) nil)
        (mc::apply-chrome-visibility *app*)
        (mc:side2-rename-terminal t1 "" :sync-tab nil)
        (mock-terminal-status *mock* 3 0 0 1 -1)
        (mock-set-agent *mock* 2 +idle+ "codex" "" "screen"))
      (mc:set-side2-active-view *app* :terminal)
      (mc:set-side2-compact-chrome *app* nil)
      (pump 4))))

(defun side2-polish-live-tests ()
  "End-to-end tests on a fresh mock for:
  1) Large transcript catch-up (>256 KiB) & huge transcript tail-skip (>768 KiB) over ABI 5,
  2) Auto-claim ON by default in compact/Workbench mode vs observer-only standalone,
  3) Terminal rename persistence, ext-session-id lookup, sole-pane tab sync without touching pane_name, and inline rename bar."
  (let* ((names-file (merge-pathnames "side2-names-test.sexp" (uiop:ensure-directory-pathname *directory*)))
         (pmock (mock-start (socket-path "polish") *revision* 8008))
         (*mock* pmock)
         (*endpoint* (side2-connect :socket-path (socket-path "polish")
                                    :name "polish" :backoff-min-ms 20 :backoff-max-ms 200)))
    (unwind-protect
         (progn
           (wait-until "polish mock connected" #'connected-and-synced-p)
           (pump 4)
           (let* ((d (daemon))
                  (t1 (side2-find-terminal d 1))
                  (t2 (side2-find-terminal d 2))
                  (t3 (side2-find-terminal d 3))
                  (tab1 (side2-find-tab d 1))
                  (tab3 (side2-find-tab d 3)))
             ;; --- Deliverable 3: Auto-claim defaults & live switching ---
             (let ((wb-view (mc:make-side2-workbench-view))
                   (compact-app (make-instance 'mc::mission-control-app :compact-chrome-p t)))
               (unwind-protect
                    (check "Auto-claim defaults ON in Workbench/compact mode and OFF in standalone classic mode"
                      (and (not (mc:side2-auto-claim-p *app*))
                           (mc:side2-auto-claim-p wb-view)
                           (mc:side2-auto-claim-p compact-app)))
                 (mc::retire-control wb-view)
                 (mc::close-reviewer compact-app)
                 (mc::close-terminal compact-app)))
             (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*)
             (setf (mc::term-choice *app*) t1)
             (mc::refresh-terminal *app*)
             (wait-until "polish t1 live observer"
                         (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
             (pump 3)
             (check "Standalone mode attaches t1 as observer with 0 resizes"
               (and (not (mc:side2-auto-claim-p *app*))
                    (zerop (mock-counter *mock* +resizes+))
                    (null (mc::term-claim *app*))))
             ;; Enable auto-claim -> immediately claims t1!
             (mc:set-side2-auto-claim *app* t)
             (wait-until "auto-claim resizes t1"
                         (lambda () (and (eq t1 (mc::term-claim *app*))
                                         (plusp (mock-counter *mock* +resizes+)))))
             (pump 2)
             (let ((resizes-after-t1 (mock-counter *mock* +resizes+)))
               ;; Switch to t2 -> releases t1 and auto-claims t2!
               (setf (mc::term-choice *app*) t2)
               (mc::refresh-terminal *app*)
               (wait-until "auto-claim switches to t2"
                           (lambda () (and (eq t2 (shown-term))
                                           (eq t2 (mc::term-claim *app*))
                                           (> (mock-counter *mock* +resizes+) resizes-after-t1))))
               (pump 2)
               (check "With auto-claim ON, browsing to another terminal automatically claims & resizes it"
                 (and (mc:side2-auto-claim-p *app*)
                      (eq t2 (mc::term-claim *app*))
                      (ui-value (find-id :claim-size))))
               ;; Unchecking CLAIM SIZE disables auto-claim and releases claim!
               (click (find-id :claim-size))
               (wait-until "uncheck releases claim"
                           (lambda () (null (mc::term-claim *app*))))
               (pump 2)
               (let ((resizes-paused (mock-counter *mock* +resizes+)))
                 (setf (mc::term-choice *app*) t1)
                 (mc::refresh-terminal *app*)
                 (wait-until "t1 attached observer while paused"
                             (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
                 (pump 3)
                 (check "Unchecking CLAIM SIZE pauses auto-claim and switches back to observer-only"
                   (and (not (mc:side2-auto-claim-p *app*))
                        (null (mc::term-claim *app*))
                        (= resizes-paused (mock-counter *mock* +resizes+))))
                 ;; Re-checking CLAIM SIZE resumes auto-claim!
                 (click (find-id :claim-size))
                 (wait-until "recheck resumes auto-claim"
                             (lambda () (and (mc:side2-auto-claim-p *app*)
                                             (eq t1 (mc::term-claim *app*))
                                             (> (mock-counter *mock* +resizes+) resizes-paused))))
                 (pump 2)
                 (mc:set-side2-auto-claim *app* nil)
                 (pump 2)))

             ;; --- Deliverable 1 (live ABI 5): Large transcript catch-up & huge tail-skip ---
             ;; Push ~320 KiB into /tmp/mock-claude-1.jsonl (medium-large: chains TranscriptTail to EOF)
             (let ((pad (make-string 16000 :initial-element #\x)))
               (dotimes (i 20)
                 (mock-push-transcript
                  *mock* "/tmp/mock-claude-1.jsonl"
                  (format nil "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"content\":\"~A\"}" pad)))
               (mock-push-transcript
                *mock* "/tmp/mock-claude-1.jsonl"
                "{\"type\":\"PLANNER_RESPONSE\",\"content\":\"REACHED_320KB_TAIL_MARKER\"}"))
             ;; Push ~880 KiB into /tmp/mock-codex-2.jsonl (huge > 768 KiB: skips straight to last 256 KiB)
             (let ((pad (make-string 16000 :initial-element #\y)))
               (dotimes (i 55)
                 (mock-push-transcript
                  *mock* "/tmp/mock-codex-2.jsonl"
                  (format nil "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"content\":\"~A\"}" pad)))
               (mock-push-transcript
                *mock* "/tmp/mock-codex-2.jsonl"
                "{\"type\":\"PLANNER_RESPONSE\",\"content\":\"REACHED_880KB_SKIP_MARKER\"}"))
             (let ((tails-before (mock-counter *mock* +transcript-tails+)))
               (setf (mc::term-choice *app*) t1)
               (mc::refresh-terminal *app*)
               (mc:set-side2-terminal-view-mode *app* :chat)
               (wait-until "320 KiB transcript catch-up"
                           (lambda ()
                             (some (lambda (m)
                                     (search "REACHED_320KB_TAIL_MARKER" (mc:chat-message-text m)))
                                   (mc::chat-messages-data *app*))))
               (pump 3)
               (check "Large transcript (>256 KiB) chains TranscriptTail to EOF and renders final agy message"
                 (and (> (mock-counter *mock* +transcript-tails+) tails-before)
                      (plusp (ui-h (find-id :chat-input)))
                      (plusp (ui-h (find-id :chat-messages)))))
               ;; Now switch to t2 (880 KiB huge transcript -> skips straight to last 256 KiB!)
               (let ((tails-before-huge (mock-counter *mock* +transcript-tails+)))
                 (setf (mc::term-choice *app*) t2)
                 (mc::refresh-terminal *app*)
                 (wait-until "880 KiB transcript tail-skip"
                             (lambda ()
                               (some (lambda (m)
                                       (search "REACHED_880KB_SKIP_MARKER" (mc:chat-message-text m)))
                                     (mc::chat-messages-data *app*))))
                 (pump 3)
                 (check "Huge transcript (>768 KiB) skips straight to tail 256 KiB and renders latest agy message"
                   (> (mock-counter *mock* +transcript-tails+) tails-before-huge)))
               (mc:set-side2-terminal-view-mode *app* :pty)
               (setf (mc::term-choice *app*) t1)
               (mc::refresh-terminal *app*)
               (wait-until "back to t1 pty"
                           (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
               (pump 2))

             ;; --- Deliverable 4: Terminal Rename, Persistence, Sole-Pane Tab Sync & Inline Bar ---
             (let ((mc:*side2-names-path* names-file)
                   (mc:*side2-names-persist-p* t))
               (clrhash mc::*side2-names-table*)
               (setf mc::*side2-names-loaded-path* :unloaded)
               ;; 1) Rename t1 (in 2-pane split tab1): persists, updates header/tree/Agents/Status, does NOT update tab1 title!
               (let ((tab-updates-before (mock-counter *mock* +tab-updates+)))
                 (mc:side2-rename-terminal t1 "Build Runner")
                 (pump 3)
                 (check "Renaming split-pane terminal persists name, updates header/tree/Agents/Status, and leaves split tab title alone"
                   (and (probe-file names-file)
                        (string= "Build Runner" (mc:side2-terminal-custom-name t1))
                        (string= "Build Runner" (mc:side2-terminal-display-name t1))
                        (= tab-updates-before (mock-counter *mock* +tab-updates+))
                        (string= "agents" (side2-tab-title tab1))
                        (search "Build Runner" (ui-label-text (find-id :term-session)))
                        (some (lambda (lbl) (search "Build Runner" lbl)) (row-labels :tree))
                        (string= "Build Runner (claude #1)" (first (row-cells :agents (agent 1))))
                        (string= "Build Runner" (first (row-cells :terminals t1))))))
               ;; 2) Rename t3 (sole pane of tab3): ALSO syncs tab3 title without touching pane_name!
               (let ((tab-updates-before (mock-counter *mock* +tab-updates+)))
                 (mc:side2-rename-terminal t3 "Ops Shell")
                 (wait-until "sole-pane tab title synced"
                             (lambda () (string= "Ops Shell" (side2-tab-title tab3))))
                 (pump 3)
                 (let ((t3-lines (tab-text 3)))
                   (check "Renaming sole-pane terminal updates tab title via side2-update-tab-layout without touching pane_name"
                     (and (= (1+ tab-updates-before) (mock-counter *mock* +tab-updates+))
                          (string= "Ops Shell" (side2-tab-title tab3))
                          (search "name=\"\"" (second t3-lines))))))
               ;; 3) Persistence across simulated restart (including lookup by external-session-id!)
               (clrhash mc::*side2-names-table*)
               (setf mc::*side2-names-loaded-path* :unloaded)
               (check "Custom terminal names reload from *side2-names-path* after clearing in-memory table"
                 (and (string= "Build Runner" (mc:side2-terminal-custom-name t1))
                      (string= "Ops Shell" (mc:side2-terminal-custom-name t3))
                      ;; Remove direct session-id entry and verify external-session-id fallback!
                      (progn
                        (remhash (cons (mc::%terminal-host-key t1) (side2-object-id t1))
                                 mc::*side2-names-table*)
                        (string= "Build Runner" (mc:side2-terminal-custom-name t1)))))
               ;; 4) Inline rename bar UI: REN button -> Escape cancels -> REN -> Enter saves!
               (click (find-id :term-rename-btn))
               (pump 3)
               (let ((bar (find-id :term-rename-bar))
                     (input (find-id :term-rename-input)))
                 (check "Clicking REN opens inline rename bar pre-populated with current name and focused"
                   (and bar input
                        (ui-visible-p bar)
                        (string= "Build Runner" (ui-value input))
                        (eq input (ui-focused-node (ui-app-root *app*)))))
                 (setf (ui-value input) "Should Cancel")
                 (key #xff1b 0)        ; Escape cancels
                 (pump 3)
                 (check "Pressing Escape in inline rename bar cancels without saving and refocuses terminal"
                   (and (not (ui-visible-p bar))
                        (string= "Build Runner" (mc:side2-terminal-custom-name t1))
                        (eq (term-node) (ui-focused-node (ui-app-root *app*)))))
                 (mc:side2-begin-rename-terminal *app* t1)
                 (pump 2)
                 (setf (ui-value input) "Release Bot")
                 (key #xff0d 0)        ; Enter saves
                 (pump 3)
                 (check "Pressing Enter in inline rename bar saves new name, hides bar, updates UI, and refocuses terminal"
                   (and (not (ui-visible-p bar))
                        (string= "Release Bot" (mc:side2-terminal-custom-name t1))
                        (search "Release Bot" (ui-label-text (find-id :term-session)))
                        (string= "Release Bot (claude #1)" (first (row-cells :agents (agent 1))))
                        (eq (term-node) (ui-focused-node (ui-app-root *app*))))))
               ;; 5) Clearing custom name with blank string restores default display names
               (mc:side2-rename-terminal t1 "   ")
               (pump 2)
               (check "Renaming to blank clears custom name and restores default display name"
                 (and (null (mc:side2-terminal-custom-name t1))
                      (string= "claude #1" (mc:side2-terminal-display-name t1))
                      (string= "claude #1" (first (row-cells :agents (agent 1)))))))))
      (ignore-errors (mc:set-side2-auto-claim *app* nil))
      (ignore-errors (mc:set-side2-terminal-view-mode *app* :pty))
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop pmock))
      (clrhash mc::*side2-names-table*)
      (setf mc::*side2-names-loaded-path* :unloaded)
      (ignore-errors (delete-file names-file))
      (pump 3))))

(defun side2-moshi-ux-tests ()
  "End-to-end tests on a fresh mock for:
  1) Moshi Chat View (enriched JSONL model/diff/output/turns, Markdown & diff code blocks,
     collapsible tool cards, chat-toggle-all-tools, Prompt Minimap rail & turn jump,
     contextual header + STOP Ctrl+C, 0 B idle allocation),
  2) Larger readable Side2 left-hand sidebar tree font & row height + scaling,
  3) Working -> Idle desktop notifications (custom name, space, click action, suppression),
  4) + SPACE button and inline Add Space bar in LAYOUT."
  ;; --- 1a. Pure enriched JSONL parser checks (Antigravity + Claude) ---
  (let* ((agy-jsonl
           (format nil "~{~A~%~}"
                   (list
                    "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Turn one: edit apps/side2/side2-ui.lisp:10</USER_REQUEST>\"}"
                    "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-4-neon-high\",\"content\":\"## Plan\\n- Update header\\n```diff\\n@@ -1,1 +1,1 @@\\n- old\\n+ new\\n```\",\"tool_calls\":[{\"id\":\"tc-1\",\"name\":\"edit_file\",\"args\":{\"Path\":\"\\\"apps/side2/side2-ui.lisp\\\"\",\"Target\":\"\\\"(old-call)\\\"\",\"Replacement\":\"\\\"(new-call)\\\"\"}},{\"id\":\"tc-2\",\"name\":\"run_command\",\"args\":{\"CommandLine\":\"make test-side2\"}}]}"
                    "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"tool_call_id\":\"tc-1\",\"output\":\"Applied 1 edit cleanly\"}"
                    "{\"type\":\"RUN_COMMAND\",\"source\":\"MODEL\",\"status\":\"ERROR\",\"tool_call_id\":\"tc-2\",\"error\":\"exit status 2\"}"
                    "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Turn two: verify</USER_REQUEST>\"}")))
         (agy-msgs (mc:parse-transcript-jsonl agy-jsonl))
         (u1 (nth 0 agy-msgs))
         (a1 (nth 1 agy-msgs))
         (ed (nth 2 agy-msgs))
         (rc (nth 3 agy-msgs))
         (u2 (car (last agy-msgs))))
    (check "Enriched Antigravity JSONL extracts model, turn-index, edit_file mini-diff, paired tool output, and error state"
      (and (eql 1 (mc:chat-message-turn-index u1))
           (eql 2 (mc:chat-message-turn-index u2))
           (string= "gemini-4-neon-high" (mc:chat-message-model a1))
           (eq :tool (mc:chat-message-role ed))
           (equal '((:del . "(old-call)") (:add . "(new-call)")) (mc:chat-message-tool-diff ed))
           (string= "Applied 1 edit cleanly" (mc:chat-message-tool-output ed))
           (not (mc:chat-message-tool-error-p ed))
           (eq :tool (mc:chat-message-role rc))
           (mc:chat-message-tool-error-p rc)
           (search "exit status 2" (mc:chat-message-tool-output rc)))))
  (let* ((claude-jsonl
           (format nil "~{~A~%~}"
                   (list
                    "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":\"Refactor chat\"}}"
                    "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"model\":\"claude-opus-4\",\"content\":[{\"type\":\"text\",\"text\":\"Editing now\"},{\"type\":\"tool_use\",\"id\":\"tu-9\",\"name\":\"Edit\",\"input\":{\"file_path\":\"apps/side2/side2-chat-ui.lisp\",\"old_string\":\"(foo)\",\"new_string\":\"(bar)\"}}]}}"
                    "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"tu-9\",\"content\":\"Updated 1 occurrence\",\"is_error\":false}]}}")))
         (cmsgs (mc:parse-transcript-jsonl claude-jsonl))
         (asst (second cmsgs))
         (tool (third cmsgs)))
    (check "Enriched Claude JSONL extracts message.model, Edit old_string/new_string mini-diff, and pairs tool_result without extra rows"
      (and (= 3 (length cmsgs))
           (string= "claude-opus-4" (mc:chat-message-model asst))
           (equal '((:del . "(foo)") (:add . "(bar)")) (mc:chat-message-tool-diff tool))
           (string= "Updated 1 occurrence" (mc:chat-message-tool-output tool))
           (not (mc:chat-message-tool-error-p tool)))))

  ;; --- Live mock tests for Moshi Chat UI, Tree Readability, Idle Notifications, and + SPACE ---
  (let* ((mmock (mock-start (socket-path "moshi") *revision* 8012))
         (*mock* mmock)
         (*endpoint* (side2-connect :socket-path (socket-path "moshi")
                                    :name "moshi" :backoff-min-ms 20 :backoff-max-ms 200)))
    (unwind-protect
         (progn
           (wait-until "moshi mock connected" #'connected-and-synced-p)
           (pump 4)
           (let* ((d (daemon))
                  (t1 (side2-find-terminal d 1))
                  (t2 (side2-find-terminal d 2))
                  (tree (find-id :tree)))
             ;; --- Deliverable 2: Larger readable Side2 tree font & row height ---
             (let ((saved-ui-sz generix.canvas:*ui-font-size*)
                   (saved-tree-sz mc:*side2-tree-font-size*))
               (unwind-protect
                    (progn
                      (mc:set-side2-tree-font-size :auto)
                      (pump 3)
                      (let* ((default-px (mc:side2-tree-font-size))
                             (default-rh (mc::side2-tree-row-height))
                             (first-row (first (ui-children tree))))
                        (check "Side2 nav-tree uses >= 14px font and >= 28px row height by default"
                          (and (>= default-px 14)
                               (>= default-rh 28)
                               first-row
                               (>= (ui-h first-row) 28))))
                      ;; Scales automatically with *ui-font-size*
                      (let ((generix.canvas:*ui-font-size* 16))
                        (check "Side2 nav-tree auto font scales with *ui-font-size*"
                          (and (= 17 (mc:side2-tree-font-size))
                               (>= (mc::side2-tree-row-height) 29))))
                      ;; Explicit override works and relayouts rows
                      (mc:set-side2-tree-font-size 18)
                      (pump 3)
                      (let ((first-row (first (ui-children tree))))
                        (check "set-side2-tree-font-size applies explicit size and updates row heights"
                          (and (= 18 (mc:side2-tree-font-size))
                               (>= (mc::side2-tree-row-height) 30)
                               first-row
                               (>= (ui-h first-row) 30))))
                      (mc:set-side2-tree-font-size :auto)
                      (pump 3)
                      (idle-allocation-test "Larger readable Side2 nav-tree"))
                 (setf generix.canvas:*ui-font-size* saved-ui-sz)
                 (mc:set-side2-tree-font-size saved-tree-sz)
                 (pump 2)))

             ;; --- Deliverable 3: Working -> Idle desktop notifications ---
             (let ((mc:*side2-names-persist-p* nil))
               (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*)
               (setf (mc::term-choice *app*) t1)
               (mc::refresh-terminal *app*)
               (wait-until "moshi t1 shown"
                           (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
               (pump 2)
               (mc:side2-rename-terminal t2 "Build Bot" :sync-tab nil)
               (dismiss-notification :all)
               (mock-set-agent *mock* 2 +working+ "codex" "Running tests" "hook")
               (wait-until "moshi t2 working" (lambda () (eq :working (side2-agent-state (agent 2)))))
               (pump 2)
               (dismiss-notification :all)
               (mock-set-agent *mock* 2 +idle+ "codex" "42 checks green" "hook")
               (wait-until "moshi t2 finished toast"
                           (lambda () (toast "Build Bot finished")))
               (pump 2)
               (let ((note (toast "Build Bot finished")))
                 (check "Non-visible agent going :working -> :idle raises desktop toast with custom display name and Space"
                   (and note
                        (equal "side2" (notification-app-name note))
                        (eq :normal (notification-urgency note))
                        (search "generix" (notification-body note))
                        (search "42 checks green" (notification-body note))
                        (functionp (generix.notifications::notification-action-fn note))))
                 ;; Clicking the toast selects t2 in Mission Control!
                 (when (and note (generix.notifications::notification-action-fn note))
                   (funcall (generix.notifications::notification-action-fn note))
                   (wait-until "toast click selects t2" (lambda () (eq t2 (shown-term))))
                   (pump 2)
                   (check "Clicking the finished notification focuses and selects that terminal"
                     (eq t2 (shown-term)))))
               ;; Currently visible terminal (now t2!) going :working -> :idle must NOT notify!
               (dismiss-notification :all)
               (mock-set-agent *mock* 2 +working+ "codex" "Busy while viewed" "hook")
               (wait-until "t2 working while viewed" (lambda () (eq :working (side2-agent-state (agent 2)))))
               (pump 2)
               (mock-set-agent *mock* 2 +idle+ "codex" "Done while viewed" "hook")
               (wait-until "t2 idle while viewed" (lambda () (eq :idle (side2-agent-state (agent 2)))))
               (pump 2)
               (check "Visible terminal transitioning :working -> :idle does not raise a finished toast"
                 (null (toast "Build Bot finished")))
               ;; Switch back to t1 and verify *side2-notify-on-idle-p* = NIL suppresses toast!
               (setf (mc::term-choice *app*) t1)
               (mc::refresh-terminal *app*)
               (wait-until "t1 shown again" (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
               (pump 2)
               (let ((mc:*side2-notify-on-idle-p* nil))
                 (dismiss-notification :all)
                 (mock-set-agent *mock* 2 +working+ "codex" "Silent work" "hook")
                 (wait-until "t2 silent working" (lambda () (eq :working (side2-agent-state (agent 2)))))
                 (pump 2)
                 (mock-set-agent *mock* 2 +idle+ "codex" "Silent done" "hook")
                 (wait-until "t2 silent idle" (lambda () (eq :idle (side2-agent-state (agent 2)))))
                 (pump 2)
                 (check "Setting *side2-notify-on-idle-p* to NIL suppresses Working -> Idle notifications"
                   (null (toast "Build Bot finished"))))
               (mc:side2-rename-terminal t2 "" :sync-tab nil)
               (dismiss-notification :all))

             ;; --- Deliverable 1: Moshi Chat View live UI, cards, collapsible tools, minimap, STOP, 0 B idle ---
             (mc:side2-rename-terminal t1 "AgY Polish" :sync-tab nil)
             (mock-set-agent *mock* 1 +working+ "claude" "Building Moshi chat" "hook")
             (wait-until "moshi t1 working" (lambda () (eq :working (side2-agent-state (agent 1)))))
             (mc:set-side2-terminal-view-mode *app* :chat)
             (wait-until "moshi chat initial transcript"
                         (lambda () (and (stringp (mc::chat-watch-path *app*))
                                         (>= (length (mc::chat-messages-data *app*)) 3))))
             (mock-push-transcript
              *mock* "/tmp/mock-claude-1.jsonl"
              "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Build Moshi cards and minimap</USER_REQUEST>\"}")
             (mock-push-transcript
              *mock* "/tmp/mock-claude-1.jsonl"
              "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-4-neon-high\",\"content\":\"## Moshi Cards\\n- Clean visual hierarchy\\n```diff\\n@@ -1,1 +1,1 @@\\n- old\\n+ new\\n```\",\"tool_calls\":[{\"id\":\"m1\",\"name\":\"read_file\",\"args\":{\"Path\":\"\\\"apps/side2/side2-ui.lisp\\\"\"}},{\"id\":\"m2\",\"name\":\"edit_file\",\"args\":{\"Path\":\"\\\"apps/side2/side2-chat-ui.lisp\\\"\",\"Target\":\"\\\"(old)\\\"\",\"Replacement\":\"\\\"(new)\\\"\"}}]}")
             (mock-push-transcript
              *mock* "/tmp/mock-claude-1.jsonl"
              "{\"type\":\"GENERIC\",\"source\":\"MODEL\",\"status\":\"DONE\",\"tool_call_id\":\"m1\",\"output\":\"Read OK\"}")
             (mock-push-transcript
              *mock* "/tmp/mock-claude-1.jsonl"
              "{\"type\":\"CHECKPOINT\"}")
             (wait-until "moshi chat enriched messages ingested"
                         (lambda () (>= (length (mc::chat-messages-data *app*)) 8)))
             (pump 4)
             (let* ((box (find-id :chat-messages))
                    (kids (ui-children box))
                    (tool-cards (remove-if-not (lambda (k) (typep k 'mc:chat-tool-card)) kids))
                    (msg-cards (remove-if-not (lambda (k) (typep k 'mc::chat-message-card)) kids))
                    (cp-div (find-if (lambda (k) (typep k 'mc::chat-checkpoint-divider)) kids))
                    (pill (find-id :chat-session-pill))
                    (minimap (find-id :chat-minimap))
                    (stop-btn (find-id :chat-stop-btn))
                    (tools-btn (find-id :chat-tools-toggle)))
               (check "Moshi Chat builds elevated cards, checkpoint divider, collapsed tool cards, contextual header, and 16px minimap"
                 (and (>= (length msg-cards) 2)
                      (>= (length tool-cards) 2)
                      cp-div
                      (every (lambda (c) (not (mc:chat-tool-card-expanded-p c))) tool-cards)
                      (every (lambda (c) (not (ui-visible-p (mc::tool-card-drawer c)))) tool-cards)
                      pill
                      (search "AgY Polish" (mc::pill-title pill))
                      (search "gemini-4-neon-high" (mc::pill-meta pill))
                      (search "Turn" (mc::pill-turns pill))
                      (typep minimap 'mc:chat-minimap-rail)
                      (= 16 (ui-w minimap))
                      stop-btn (ui-visible-p stop-btn) (ui-enabled-p stop-btn)
                      tools-btn (search "TOOLS" (ui-label-text tools-btn))))
               ;; Expand a single tool card -> reveals drawer (args / mini-diff / OPEN button)
               (let ((first-tool (first tool-cards)))
                 (mc:toggle-chat-tool-card first-tool)
                 (pump 2)
                 (check "toggle-chat-tool-card expands and reveals the tool detail drawer"
                   (and (mc:chat-tool-card-expanded-p first-tool)
                        (ui-visible-p (mc::tool-card-drawer first-tool))))
                 (mc:toggle-chat-tool-card first-tool)
                 (pump 2))
               ;; chat-toggle-all-tools expands all, then collapses all!
               (let ((st1 (mc:chat-toggle-all-tools *app*)))
                 (pump 2)
                 (check "chat-toggle-all-tools expands all tool cards in the session"
                   (and st1
                        (every #'mc:chat-tool-card-expanded-p tool-cards)
                        (search "▴" (ui-label-text tools-btn)))))
               (let ((st2 (mc:chat-toggle-all-tools *app*)))
                 (pump 2)
                 (check "Calling chat-toggle-all-tools again collapses all tool cards"
                   (and (not st2)
                        (every (lambda (c) (not (mc:chat-tool-card-expanded-p c))) tool-cards)
                        (search "▾" (ui-label-text tools-btn)))))
               ;; Prompt Minimap jump to Turn 1
               (let ((jumped (mc:chat-jump-to-turn *app* 1)))
                 (pump 2)
                 (check "chat-jump-to-turn locates Turn 1 user card and scrolls cleanly"
                   (and (typep jumped 'mc::chat-message-card)
                        (eq :user (mc::card-role jumped)))))
               ;; STOP button sends Ctrl+C key event to active terminal
               (let ((keys-before (mock-counter *mock* +keys+)))
                 (mc:chat-stop-agent *app*)
                 (wait-until "STOP sends Ctrl+C key"
                             (lambda () (> (mock-counter *mock* +keys+) keys-before)))
                 (pump 2)
                 (check "chat-stop-agent sends Ctrl+C key event to active terminal"
                   (> (mock-counter *mock* +keys+) keys-before)))

               ;; --- Rich Markdown rendering (inline spans, blockquote, table, HR, link click) ---
               (let ((runs (mc:parse-inline-markdown
                            "Use **bold**, *ital*, foo_bar_baz, `code`, ~~old~~, and [doc](file:///tmp/a.lisp#L42).")))
                 (check "parse-inline-markdown extracts bold, italic, code pill, strike, link and preserves foo_bar_baz"
                   (and (member '(:bold "bold") runs :test #'equal)
                        (member '(:italic "ital") runs :test #'equal)
                        (member '(:code "code") runs :test #'equal)
                        (member '(:strike "old") runs :test #'equal)
                        (member '(:link "doc" "file:///tmp/a.lisp#L42") runs :test #'equal)
                        (some (lambda (r) (and (eq (first r) :text) (search "foo_bar_baz" (second r)))) runs))))
               (let* ((md (format nil "~{~A~%~}"
                                  '("# Title H1"
                                    "## Subtitle H2"
                                    "A **bold** word, `inline` code, and [open](file:///src/demo.lisp#L19)."
                                    "- [x] Checked item"
                                    "- [ ] Open item"
                                    "1. First numbered item"
                                    "> Quoted **note** with `fn`"
                                    "---"
                                    "| Col A | Col B |"
                                    "| --- | --- |"
                                    "| Alpha | Beta |")))
                      (ws (mc::%build-moshi-markdown-widgets md))
                      (tbl (find-if (lambda (w) (typep w 'mc:chat-md-table)) ws))
                      (bq (find-if (lambda (w) (typep w 'mc:chat-blockquote)) ws))
                      (hr (find-if (lambda (w) (typep w 'mc:chat-hr)) ws))
                      (rich-with-link (find-if (lambda (w)
                                                 (and (typep w 'mc:chat-rich-text)
                                                      (some (lambda (r) (eq (first r) :link))
                                                            (mc::rich-runs w))))
                                               ws)))
                 (check "Rich Markdown builds H1/H2 chat-rich-text, checklists, blockquote, HR, and GFM table"
                   (and tbl bq hr rich-with-link
                        (equal '("Col A" "Col B") (mc::md-table-headers tbl))
                        (equal '(("Alpha" "Beta")) (mc::md-table-rows tbl))))
                 ;; Clicking a Markdown file:// link dispatches *side2-open-file-fn* with exact path & line
                 (let ((opened nil))
                   (let ((mc:*side2-open-file-fn* (lambda (p &optional ln cl) (setf opened (list p ln cl)))))
                     (mc::%chat-open-url-or-file "file:///src/demo.lisp#L19"))
                   (check "Markdown file:// link opens exact path and line via *side2-open-file-fn*"
                     (equal '("/src/demo.lisp" 19 0) opened))))

               ;; --- Auto-expanding multi-line chat composer input ---
               (let* ((cin (find-id :chat-input))
                      (h1 (ui-h cin)))
                 (check "Chat composer input is a chat-composer-input subclass of ui-text-input"
                   (and (typep cin 'mc:chat-composer-input)
                        (typep cin 'ui-text-input)
                        (= 1 (mc:chat-composer-line-count cin))))
                 ;; Long text wraps automatically and expands vertically!
                 (setf (ui-value cin)
                       "This is a deliberately long chat prompt that should soft-wrap across multiple visual lines inside the chat composer input so the user can organize text cleanly without scrolling horizontally.")
                 (pump 3)
                 (let ((h-wrap (ui-h cin))
                       (n-wrap (mc:chat-composer-line-count cin)))
                   (check "Soft-wrapping long input increases line count and expands composer height vertically"
                     (and (>= n-wrap 2) (> h-wrap h1))))
                 ;; Shift+Enter and Ctrl+J insert literal newlines and stack lines vertically
                 (setf (ui-value cin) "Line 1")
                 (ui-focus (ui-app-root *app*) cin)
                 (generix.ui::text-move cin (length (ui-value cin)) nil)
                 (pump 2)
                 (key #xff0d 1) ; Shift+Enter
                 (key #x41 0)   ; 'A'
                 (key #x6a 4)   ; Ctrl+J
                 (key #x42 0)   ; 'B'
                 (pump 3)
                 (check "Shift+Enter and Ctrl+J insert newlines and grow composer to 3 lines"
                   (and (string= (format nil "Line 1~%A~%B") (ui-value cin))
                        (= 3 (mc:chat-composer-line-count cin))
                        (> (ui-h cin) h1)))
                 ;; Up arrow moves caret onto previous line cleanly
                 (let ((pos-before (generix.ui::text-cursor cin)))
                   (key #xff52 0) ; Up
                   (pump 1)
                   (check "Up arrow navigates cursor to previous line in multi-line composer"
                     (< (generix.ui::text-cursor cin) pos-before)))
                 ;; Height caps at *chat-input-max-lines* when > 6 lines are entered
                 (setf (ui-value cin)
                       (format nil "L1~%L2~%L3~%L4~%L5~%L6~%L7~%L8~%L9"))
                 (pump 3)
                 (let ((h-cap (ui-h cin)))
                   (check "Composer caps visual height at *chat-input-max-lines* while holding 9 lines"
                     (and (= 9 (mc:chat-composer-line-count cin))
                          (<= h-cap (+ (* mc:*chat-input-max-lines* (mc::composer-line-h cin)) 16)))))
                 ;; Plain Enter sends message, clears input, and shrinks height back to 1 line!
                 (let ((pastes-before (mock-counter *mock* +pastes+)))
                   (setf (ui-value cin) (format nil "Hello~%World"))
                   (pump 2)
                   (key #xff0d 0) ; Plain Enter -> Send
                   (wait-until "composer Enter sends multi-line paste"
                               (lambda () (> (mock-counter *mock* +pastes+) pastes-before)))
                   (pump 3)
                   (check "Plain Enter sends multi-line draft, clears input, and collapses composer back to 1 line"
                     (and (string= "" (ui-value cin))
                          (= 1 (mc:chat-composer-line-count cin))
                          (<= (ui-h cin) (+ h1 2))))))

               ;; 0 B idle allocation gate in Moshi Chat mode!
               (idle-allocation-test "Moshi Chat mode with rich Markdown, tool drawers, composer, and Prompt Minimap rail"))
             (mc:set-side2-terminal-view-mode *app* :pty)
             (mc:side2-rename-terminal t1 "" :sync-tab nil)
             (pump 2)

             ;; --- Deliverable 4: + SPACE button & inline Add Space bar in LAYOUT ---
             (let ((add-btn (find-id :layout-add-space))
                   (spaces-before (mock-counter *mock* +space-creates+)))
               (check "+ SPACE button exists in LAYOUT bar and is enabled when a live daemon is connected"
                 (and add-btn
                      (string= "+ SPACE" (ui-label-text add-btn))
                      (ui-enabled-p add-btn)))
               (click add-btn)
               (pump 3)
               (let ((bar (find-id :layout-space-bar))
                     (name-in (find-id :layout-space-name))
                     (cwd-in (find-id :layout-space-cwd)))
                 (check "Clicking + SPACE opens inline Add Space bar, focuses name input, and pre-fills absolute CWD"
                   (and bar name-in cwd-in
                        (ui-visible-p bar)
                        (eq name-in (ui-focused-node (ui-app-root *app*)))
                        (plusp (length (ui-value cwd-in)))
                        (char= #\/ (char (ui-value cwd-in) 0))))
                 ;; Escape cancels without creating a Space
                 (setf (ui-value name-in) "cancel-space")
                 (key #xff1b 0)
                 (pump 3)
                 (check "Pressing Escape in Add Space bar cancels and hides the bar without calling side2-create-space"
                   (and (not (ui-visible-p bar))
                        (= spaces-before (mock-counter *mock* +space-creates+))))
                 ;; Begin again, enter name + cwd, press Enter -> creates and selects the new Space!
                 (mc:side2-begin-add-space *app*)
                 (pump 2)
                 (setf (ui-value name-in) "moshi-lab"
                       (ui-value cwd-in) "/tmp")
                 (key #xff0d 0)
                 (wait-until "moshi-lab space created"
                             (lambda () (find "moshi-lab" (side2-daemon-spaces (daemon))
                                              :key #'side2-space-name :test #'string=)))
                 (pump 3)
                 (let ((created (find "moshi-lab" (side2-daemon-spaces (daemon))
                                      :key #'side2-space-name :test #'string=)))
                   (check "Submitting Add Space bar calls side2-create-space, selects the new Space, closes bar, and updates status"
                     (and created
                          (= (1+ spaces-before) (mock-counter *mock* +space-creates+))
                          (eq created (mc::layout-target *app*))
                          (not (ui-visible-p bar))
                          (search "moshi-lab" (layout-status)))))))))
      (ignore-errors (mc:set-side2-terminal-view-mode *app* :pty))
      (ignore-errors (mc:side2-cancel-add-space *app*))
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop mmock))
      (clrhash mc::*side2-names-table*)
      (setf mc::*side2-names-loaded-path* :unloaded)
      (dismiss-notification :all)
      (pump 3))))

(defun side2-terminal-rename-protocol-tests ()
  "Protocol Rev 7 TerminalRename tests:
  1) Wire fixture encoding & rev 4..6 compatibility/gating (returns -5 on < 7 daemons),
  2) Mock rev 7 default advertisement, single-pane & multi-pane round-trip + clear to \"\",
  3) Protocol pane_name precedence over *side2-names-table* & remote client rename/clear,
  4) Inline rename bar over rev 7 & 0 B idle allocation gate."
  ;; 1) Wire fixture for TerminalRename
  (let* ((octets (side2-wire-fixture "terminal-rename"))
         (reader (and octets (frame-reader octets))))
    (check "TerminalRename wire fixture encodes session_id and name in protocol.hpp order"
      (and octets
           (= 65 (aref octets 13))
           (= (- (length octets) 4) (+ (ash (aref octets 2) 8) (aref octets 3)))
           (equal '(7 "Build Runner" t) (read-fields reader :u64 :string :end)))))
  ;; 2) Rev 6 daemon negotiates cleanly and rejects TerminalRename locally without touching the wire
  (let* ((m6 (mock-start (socket-path "rename-rev6") 6 8026))
         (ep6 (side2-connect :socket-path (socket-path "rename-rev6")
                             :name "rev6" :backoff-min-ms 20 :backoff-max-ms 200)))
    (unwind-protect
         (progn
           (wait-until "rev 6 mock connected" (lambda () (connected-and-synced-p ep6)))
           (pump 2)
           (let* ((d6 (endpoint-daemon ep6))
                  (t1 (side2-find-terminal d6 1))
                  (reply :pending))
             (multiple-value-bind (ok reason)
                 (side2-rename-terminal-protocol t1 "Blocked"
                                                 (lambda (res err) (setf reply (list res err))))
               (let ((raw-rc (generix.side2::%terminal-rename
                              (generix.side2::endpoint-handle ep6) 999 1 "Blocked")))
                 (check "Rev 6 daemon connects cleanly, refuses TerminalRename with -5 / clear error, and sees 0 unexpected opcodes"
                   (and (= 6 (side2-daemon-version d6))
                        (side2-terminal-rename-available-p)
                        (not (side2-terminal-rename-available-p d6))
                        (null ok)
                        (stringp reason) (search "revision 7" reason)
                        (equal (list nil reason) reply)
                        (= -5 raw-rc)
                        (zerop (mock-counter m6 +terminal-renames+))
                        (zerop (mock-counter m6 +unexpected+))))))))
      (ignore-errors (side2-disconnect ep6))
      (ignore-errors (mock-stop m6))
      (pump 2)))
  ;; 3) Rev 7 mock (0 = default terminal_rename_server_revision)
  (let* ((rmock (mock-start (socket-path "rename-rev7") 0 8027))
         (*mock* rmock)
         (*endpoint* (side2-connect :socket-path (socket-path "rename-rev7")
                                    :name "rev7" :backoff-min-ms 20 :backoff-max-ms 200)))
    (unwind-protect
         (progn
           (wait-until "rev 7 mock connected" #'connected-and-synced-p)
           (pump 4)
           (let* ((d (daemon))
                  (t1 (side2-find-terminal d 1))
                  (t2 (side2-find-terminal d 2))
                  (t3 (side2-find-terminal d 3))
                  (tab1 (side2-find-tab d 1))
                  (tab3 (side2-find-tab d 3)))
             (clrhash mc::*side2-names-table*)
             (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*
                   (mc::term-choice *app*) t1)
             (mc::refresh-terminal *app*)
             (wait-until "rev 7 t1 attached"
                         (lambda () (and (eq t1 (shown-term)) (eq :live (term-info :state)))))
             (pump 2)
             (check "Default mock advertises rev 7 and enables side2-terminal-rename-available-p"
               (and (= 7 (side2-daemon-version d))
                    (side2-terminal-rename-available-p d)))
             ;; Multi-pane tab: rename t1 and t2 via TerminalRename
             (let ((ack1 :pending)
                   (ack2 :pending)
                   (tab-updates-before (mock-counter *mock* +tab-updates+))
                   (renames-before (mock-counter *mock* +terminal-renames+)))
               (mc:side2-rename-terminal t1 "Build Runner"
                                         :continuation (lambda (ok err) (setf ack1 (list ok err))))
               (mc:side2-rename-terminal t2 "Review Codex"
                                         :continuation (lambda (ok err) (setf ack2 (list ok err))))
               (wait-until "multi-pane TerminalRename round-trip"
                           (lambda ()
                             (and (equal '(t nil) ack1)
                                  (equal '(t nil) ack2)
                                  (string= "Build Runner" (side2-pane-name (side2-terminal-pane t1)))
                                  (string= "Review Codex" (side2-pane-name (side2-terminal-pane t2))))))
               (pump 3)
               (let ((t1-lines (tab-text 1)))
                 (check "Multi-pane TerminalRename updates pane_name for both leaves, preserves keep specs, sends 0 TabUpdates, and refreshes UI"
                   (and (= (+ 2 renames-before) (mock-counter *mock* +terminal-renames+))
                        (= tab-updates-before (mock-counter *mock* +tab-updates+))
                        (string= "agents" (side2-tab-title tab1))
                        (some (lambda (l) (and (search "session=1" l) (search "name=\"Build Runner\"" l)
                                               (search "keep=1" l)))
                              t1-lines)
                        (some (lambda (l) (and (search "session=2" l) (search "name=\"Review Codex\"" l)))
                              t1-lines)
                        (string= "Build Runner" (mc:side2-terminal-custom-name t1))
                        (string= "Build Runner" (mc:side2-terminal-display-name t1))
                        (string= "Review Codex" (mc:side2-terminal-custom-name t2))
                        (search "Build Runner" (ui-label-text (find-id :term-session)))
                        (some (lambda (lbl) (search "Build Runner" lbl)) (row-labels :tree))
                        (string= "Build Runner (claude #1)" (first (row-cells :agents (agent 1))))
                        (string= "Review Codex (codex #2)" (first (row-cells :agents (agent 2))))
                        (string= "Build Runner" (first (row-cells :terminals t1)))))))
             ;; Single-pane tab: rename t3 via TerminalRename (NOT TabUpdate)
             (let ((ack3 :pending)
                   (tab-updates-before (mock-counter *mock* +tab-updates+))
                   (renames-before (mock-counter *mock* +terminal-renames+)))
               (mc:side2-rename-terminal t3 "Ops Shell"
                                         :continuation (lambda (ok err) (setf ack3 (list ok err))))
               (wait-until "single-pane TerminalRename round-trip"
                           (lambda ()
                             (and (equal '(t nil) ack3)
                                  (string= "Ops Shell" (side2-pane-name (side2-terminal-pane t3))))))
               (pump 3)
               (let ((t3-lines (tab-text 3)))
                 (check "Single-pane TerminalRename updates pane_name without TabUpdate and refreshes display names"
                   (and (= (1+ renames-before) (mock-counter *mock* +terminal-renames+))
                        (= tab-updates-before (mock-counter *mock* +tab-updates+))
                        (string= "shell" (side2-tab-title tab3))
                        (search "name=\"Ops Shell\"" (second t3-lines))
                        (string= "Ops Shell" (mc:side2-terminal-custom-name t3))
                        (string= "Ops Shell" (mc:side2-terminal-display-name t3))
                        (string= "Ops Shell" (first (row-cells :terminals t3)))))))
             ;; Clearing to "" via side2-rename-terminal on both multi-pane and single-pane
             (let ((ack-clear1 :pending)
                   (ack-clear3 :pending))
               (mc:side2-rename-terminal t1 "   "
                                         :continuation (lambda (ok err) (setf ack-clear1 (list ok err))))
               (mc:side2-rename-terminal t3 ""
                                         :continuation (lambda (ok err) (setf ack-clear3 (list ok err))))
               (wait-until "TerminalRename clear round-trip"
                           (lambda ()
                             (and (equal '(t nil) ack-clear1)
                                  (equal '(t nil) ack-clear3)
                                  (string= "" (side2-pane-name (side2-terminal-pane t1)))
                                  (string= "" (side2-pane-name (side2-terminal-pane t3))))))
               (pump 3)
               (check "Clearing via TerminalRename clears pane_name and restores default display names"
                 (and (null (mc:side2-terminal-custom-name t1))
                      (null (mc:side2-terminal-custom-name t3))
                      (string= "claude #1" (mc:side2-terminal-display-name t1))
                      (string= "shell #3" (mc:side2-terminal-display-name t3))
                      (string= "claude #1" (first (row-cells :agents (agent 1))))
                      (search "claude #1" (ui-label-text (find-id :term-session))))))
             ;; Protocol pane_name takes precedence over *side2-names-table* and remote clear drops stale local override
             (let* ((host (mc::%terminal-host-key t1))
                    (sid-key (cons host (side2-object-id t1)))
                    (ext-key (list host :ext (mc::%terminal-ext-id t1))))
               (setf (gethash sid-key mc::*side2-names-table*) "Stale Local"
                     (gethash ext-key mc::*side2-names-table*) "Stale Local")
               (check "Local override applies when protocol pane_name is empty"
                 (string= "Stale Local" (mc:side2-terminal-custom-name t1)))
               ;; Remote client (e.g. phone/CADRLET) renames t1
               (mock-rename-terminal *mock* 1 "Phone Label")
               (wait-until "remote TerminalRename push"
                           (lambda () (string= "Phone Label" (side2-pane-name (side2-terminal-pane t1)))))
               (pump 3)
               (check "Protocol pane_name from remote WorkspaceStateUpdated takes precedence over local override and refreshes Mission Control"
                 (and (string= "Phone Label" (mc:side2-terminal-custom-name t1))
                      (string= "Phone Label" (mc:side2-terminal-display-name t1))
                      (search "Phone Label" (ui-label-text (find-id :term-session)))
                      (some (lambda (lbl) (search "Phone Label" lbl)) (row-labels :tree))
                      (string= "Phone Label (claude #1)" (first (row-cells :agents (agent 1))))
                      (string= "Phone Label" (first (row-cells :terminals t1)))))
               ;; Remote client clears t1's pane_name to "" -> must clear stale local override too!
               (mock-rename-terminal *mock* 1 "")
               (wait-until "remote TerminalRename clear push"
                           (lambda () (string= "" (side2-pane-name (side2-terminal-pane t1)))))
               (pump 3)
               (check "Remote WorkspaceStateUpdated clearing pane_name drops stale local overrides and restores default name"
                 (and (null (gethash sid-key mc::*side2-names-table*))
                      (null (gethash ext-key mc::*side2-names-table*))
                      (null (mc:side2-terminal-custom-name t1))
                      (string= "claude #1" (mc:side2-terminal-display-name t1))
                      (search "claude #1" (ui-label-text (find-id :term-session)))
                      (string= "claude #1" (first (row-cells :agents (agent 1)))))))
             ;; Inline rename bar on rev 7 daemon
             (mc:side2-begin-rename-terminal *app* t1)
             (pump 2)
             (let ((input (find-id :term-rename-input)))
               (setf (ui-value input) "Inline Rev7")
               (key #xff0d 0)
               (wait-until "inline rename bar rev 7 round-trip"
                           (lambda () (string= "Inline Rev7" (side2-pane-name (side2-terminal-pane t1)))))
               (pump 3)
               (check "Inline rename bar submits TerminalRename on rev 7 daemon and updates pane_name"
                 (and (string= "Inline Rev7" (mc:side2-terminal-custom-name t1))
                      (zerop (mock-counter *mock* +unexpected+)))))
             ;; 0 B idle allocation gate with rev 7 daemon and renamed terminals
             (idle-allocation-test "Rev 7 connected side2d with protocol-renamed terminals")))
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop rmock))
      (clrhash mc::*side2-names-table*)
      (setf mc::*side2-names-loaded-path* :unloaded)
      (dismiss-notification :all)
      (pump 3))))

(defun %test-encode-base64 (octets)
  "Pure-CL base64 encoder helper for test fixtures."
  (let* ((alpha "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
         (n (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below n by 3 do
        (let* ((b0 (aref octets i))
               (b1 (if (< (+ i 1) n) (aref octets (+ i 1)) 0))
               (b2 (if (< (+ i 2) n) (aref octets (+ i 2)) 0))
               (triple (logior (ash b0 16) (ash b1 8) b2)))
          (write-char (char alpha (logand #x3F (ash triple -18))) out)
          (write-char (char alpha (logand #x3F (ash triple -12))) out)
          (write-char (if (< (+ i 1) n) (char alpha (logand #x3F (ash triple -6))) #\=) out)
          (write-char (if (< (+ i 2) n) (char alpha (logand #x3F triple)) #\=) out))))))

(defun %make-test-rgba (w h r g b &optional (a 255))
  (let ((buf (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (i (* w h) buf)
      (let ((off (* 4 i)))
        (setf (aref buf off) r
              (aref buf (+ off 1)) g
              (aref buf (+ off 2)) b
              (aref buf (+ off 3)) a)))))

(defun side2-chat-v3-tests ()
  "Comprehensive tests for:
  1) Inline image decoding/caching/rendering (base64 PNG, local file, agy media, Claude image, Markdown, fallback),
  2) Thinking cards across agy/Claude/Codex + THINK (N) toggle,
  3) Inline fuzzy finder (FIND button, Ctrl+K, ranking, Up/Down/Enter jump, Escape close),
  4) Unread section in left sidebar tree (auto-expand, green lambda, click-to-jump & clear, disappear when empty),
  5) 0 B idle allocation gate with images, thinking cards, and Unread section active."
  ;; --- 1. Pure parsing & widget unit tests for inline images & thinking ---
  (let* ((small-png (generix.image:encode-rgba-png (%make-test-rgba 24 16 40 200 120 255) 24 16))
         (small-b64 (%test-encode-base64 small-png))
         (wide-png (generix.image:encode-rgba-png (%make-test-rgba 880 440 20 120 240 200) 880 440))
         (wide-b64 (%test-encode-base64 wide-png))
         (disk-path (namestring (merge-pathnames "chat-v3-test.png"
                                                 (uiop:ensure-directory-pathname *directory*))))
         (missing-path (namestring (merge-pathnames "chat-v3-does-not-exist.png"
                                                    (uiop:ensure-directory-pathname *directory*)))))
    (generix.image:write-rgba-png disk-path (%make-test-rgba 32 20 220 90 40 255) 32 20)
    ;; Base64 round-trip & PNG decode
    (let* ((decoded (mc::%decode-base64-octets small-b64))
           (b64-img (mc::make-chat-inline-image
                     (list :kind :base64 :data small-b64 :alt "Tiny" :mime "image/png")))
           (wide-img (mc::make-chat-inline-image
                      (list :kind :base64 :data wide-b64 :alt "Wide" :mime "image/png")))
           (disk-img (mc::make-chat-inline-image
                      (list :kind :path :path disk-path :alt "Disk" :mime "image/png")))
           (miss-img (mc::make-chat-inline-image
                      (list :kind :path :path missing-path :alt "Missing" :mime "image/png")))
           (remote-img (mc::make-chat-inline-image
                        (list :kind :path :path "https://example.com/pic.png" :alt "Remote" :mime "image/png")))
           (bad-b64-img (mc::make-chat-inline-image
                         (list :kind :base64 :data "!!!not-base64!!!" :alt "Corrupt" :mime "image/png"))))
      (multiple-value-bind (sw sh sdw sdh) (mc:chat-inline-image-dimensions b64-img)
        (multiple-value-bind (ww wh wdw wdh) (mc:chat-inline-image-dimensions wide-img)
          (multiple-value-bind (dw dh) (mc:chat-inline-image-dimensions disk-img)
            (check "Inline image decodes base64 PNG & local PNG, scales wide images preserving aspect ratio, and degrades safely on missing/remote/bad data"
              (and (= (length decoded) (length small-png))
                   (mc:chat-inline-image-loaded-p b64-img)
                   (= sw 24) (= sh 16) (= sdw 24) (= sdh 16)
                   (mc:chat-inline-image-loaded-p wide-img)
                   (= ww 880) (= wh 440) (= wdw 440) (= wdh 220)
                   (mc:chat-inline-image-loaded-p disk-img)
                   (= dw 32) (= dh 20)
                   (not (mc:chat-inline-image-loaded-p miss-img))
                   (not (mc:chat-inline-image-loaded-p remote-img))
                   (not (mc:chat-inline-image-loaded-p bad-b64-img))
                   (search "unavailable" (mc::inline-image-placeholder miss-img)))))))
      ;; Clicking a local file chat-inline-image invokes *side2-open-file-fn*
      (let* ((opened nil)
             (mc:*side2-open-file-fn* (lambda (p l c) (setf opened (list p l c)))))
        (ui-handle-pointer disk-img :press 10 10 272 0)
        (check "Clicking local chat-inline-image opens its path via *side2-open-file-fn*"
          (and opened (string= disk-path (first opened))))))
    ;; JSONL parsing: Antigravity media + thinking, Claude image + thinking, Codex reasoning
    (let* ((jsonl
             (format nil
                     "~A~%~A~%~A~%~A~%~A~%~A~%~A~%~A"
                     (format nil "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Inspect shot</USER_REQUEST>\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"file://~A\"}]}" disk-path)
                     "{\"type\":\"THINKING\",\"summary\":\"Comparing pixel buffers first.\"}"
                     (format nil "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-pro\",\"thinking\":\"Step 1: verify layout.\",\"content\":\"Looks good!\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"data:image/png;base64,~A\"}],\"tool_calls\":[{\"name\":\"read_file\",\"args\":{\"Path\":\"\\\"/tmp/a.png\\\"\"}}]}" small-b64)
                     (format nil "{\"type\":\"VIEW_FILE\",\"source\":\"MODEL\",\"status\":\"DONE\",\"output\":\"ok\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"~A\"}]}" disk-path)
                     (format nil "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"Claude screenshot\"},{\"type\":\"image\",\"source\":{\"type\":\"base64\",\"media_type\":\"image/png\",\"data\":\"~A\"}},{\"type\":\"image\",\"source\":{\"type\":\"url\",\"url\":\"file://~A\"}}]}}" small-b64 disk-path)
                     "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"model\":\"claude-opus\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"Tracing Claude chain of thought.\"},{\"type\":\"text\",\"text\":\"Claude answer.\"}]}}"
                     "{\"type\":\"response_item\",\"payload\":{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Codex reasoning summary.\"}]}}"
                     "{\"type\":\"response_item\",\"payload\":{\"type\":\"reasoning\",\"summary\":\"Codex plain summary.\"}}"))
           (msgs (mc:parse-transcript-jsonl jsonl))
           (thinks (remove-if-not (lambda (m) (eq :thinking (mc:chat-message-role m))) msgs))
           (tools (remove-if-not (lambda (m) (eq :tool (mc:chat-message-role m))) msgs))
           (agy-user (first msgs))
           (claude-user (find-if (lambda (m) (and (eq :user (mc:chat-message-role m))
                                                  (search "Claude screenshot" (mc:chat-message-text m))))
                                 msgs)))
      (check "JSONL parser extracts agy/Claude/Codex thinking blocks and agy/Claude/tool-step images"
        (and (= 5 (length thinks))
             (search "Comparing pixel buffers" (mc:chat-message-text (first thinks)))
             (search "Step 1: verify layout" (mc:chat-message-text (second thinks)))
             (search "Tracing Claude" (mc:chat-message-text (third thinks)))
             (search "Codex reasoning summary" (mc:chat-message-text (fourth thinks)))
             (search "Codex plain summary" (mc:chat-message-text (fifth thinks)))
             ;; agy PLANNER_RESPONSE.thinking precedes its assistant message
             (< (position (second thinks) msgs)
                (position-if (lambda (m) (and (eq :assistant (mc:chat-message-role m))
                                              (search "Looks good!" (mc:chat-message-text m))))
                             msgs))
             ;; Images attached to agy USER_INPUT, agy tool-step, and Claude user message
             (= 1 (length (mc:chat-message-images agy-user)))
             (eq :path (getf (first (mc:chat-message-images agy-user)) :kind))
             (= 1 (length tools))
             (= 1 (length (mc:chat-message-images (first tools))))
             claude-user
             (= 2 (length (mc:chat-message-images claude-user)))
             (eq :base64 (getf (first (mc:chat-message-images claude-user)) :kind))
             (eq :path (getf (second (mc:chat-message-images claude-user)) :kind)))))
    ;; Markdown inline image extraction (and ignoring inline code)
    (let* ((md (format nil "Before~%![Chart](~A)~%Literal `![ignored](~A)` here~%![URI](file://~A)"
                       disk-path disk-path disk-path))
           (widgets (mc::%build-moshi-markdown-widgets md))
           (img-widgets (remove-if-not (lambda (w) (typep w 'mc:chat-inline-image)) widgets)))
      (check "Markdown inline image parser emits chat-inline-image for path and file:// while skipping backtick code"
        (and (= 2 (length img-widgets))
             (every #'mc:chat-inline-image-loaded-p img-widgets))))

    ;; --- 2. Live Mission Control tests: Unread tree, Thinking cards + THINK(N), Images, Fuzzy Finder, 0 B idle ---
    (let* ((vmock (mock-start (socket-path "v3") *revision* 8010))
           (*mock* vmock)
           (*endpoint* (side2-connect :socket-path (socket-path "v3")
                                      :name "v3" :backoff-min-ms 20 :backoff-max-ms 200)))
      (unwind-protect
           (progn
             (wait-until "v3 mock connected" #'connected-and-synced-p)
             (pump 4)
             (let* ((d (daemon))
                    (t1 (side2-find-terminal d 1))
                    (t2 (side2-find-terminal d 2))
                    (t3 (side2-find-terminal d 3))
                    (tab1 (side2-find-tab d 1)))
               ;; Set up distinct states: t1 working, t2 blocked, t3 unread!
               (mock-set-agent *mock* 1 +working+ "claude" "Building images" "hook")
               (mock-set-agent *mock* 2 +blocked+ "codex" "Needs review" "hook")
               (mock-terminal-status *mock* 3 0 1 1 -1)
               (wait-until "v3 states synced"
                           (lambda () (and (eq :blocked (side2-agent-state (agent 2)))
                                           (side2-terminal-unread-p t3))))
               (mc:side2-rename-terminal t1 "Alpha Renderer" :sync-tab nil)
               (mc:side2-rename-terminal t2 "Bravo Reviewer" :sync-tab nil)
               (mc:side2-rename-terminal t3 "Gamma Unread" :sync-tab nil)
               (pump 3)

               ;; --- Deliverable 4: Unread section in left sidebar tree ---
               (let* ((tree (find-id :tree))
                      (rows (ui-rows tree))
                      (top (first rows))
                      (sec (first top))
                      (entries (cddr top))
                      (entry (first (first entries))))
                 (check "Unread section appears auto-expanded at top of left tree with green lambda glyphs"
                   (and (= 1 (length (mc:side2-unread-terminals)))
                        (eq t3 (first (mc:side2-unread-terminals)))
                        (typep sec 'mc:side2-unread-section)
                        (string= "Unread (1)" (second top))
                        (member sec (generix.ui::tree-expanded tree) :test #'eq)
                        (eq :done-unread (mc:side2-node-status-dot sec))
                        (typep entry 'mc:side2-unread-entry)
                        (eq t3 (mc:unread-entry-terminal entry))
                        (eq :done-unread (mc:side2-node-status-dot entry))
                        (search "Gamma Unread" (second (first entries)))))
                 ;; Clicking *side2-unread-section* does not corrupt layout-target or scope-target
                 (setf (mc::layout-target *app*) tab1)
                 (mc::pick-tree-row *app* sec)
                 (pump 2)
                 (check "Clicking Unread section header leaves layout-target intact"
                   (eq tab1 (mc::layout-target *app*)))

                 ;; Switch to Chat mode on t1 first to test thinking + images + 0 B idle while t3 is STILL unread!
                 (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*
                       (mc::term-choice *app*) t1)
                 (mc::refresh-terminal *app*)
                 (mc:set-side2-terminal-view-mode *app* :chat)
                 (wait-until "v3 chat ready"
                             (lambda () (and (stringp (mc::chat-watch-path *app*))
                                             (>= (length (mc::chat-messages-data *app*)) 3))))
                 (mock-push-transcript
                  *mock* "/tmp/mock-claude-1.jsonl"
                  (format nil "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-4-neon\",\"thinking\":\"First thought block with several analytical words.\",\"content\":\"See inline PNG below:\\n![InlineShot](~A)\"}" disk-path))
                 (mock-push-transcript
                  *mock* "/tmp/mock-claude-1.jsonl"
                  "{\"type\":\"THINKING\",\"summary\":\"Second thought block verifying toggle-all.\"}")
                 (wait-until "v3 thinking & image ingested"
                             (lambda ()
                               (>= (count-if (lambda (m) (eq :thinking (mc:chat-message-role m)))
                                             (mc::chat-messages-data *app*))
                                   2)))
                 (pump 4)
                 (let* ((box (find-id :chat-messages))
                        (tcards (remove-if-not (lambda (k) (typep k 'mc:chat-thinking-card))
                                               (ui-children box)))
                        (think-btn (find-id :chat-thinking-toggle))
                        (has-img (some (lambda (k)
                                         (and (typep k 'mc::chat-message-card)
                                              (some (lambda (sub)
                                                      (and (typep sub 'mc:chat-inline-image)
                                                           (mc:chat-inline-image-loaded-p sub)))
                                                    (ui-children k))))
                                       (ui-children box))))
                   (check "Thinking cards start collapsed, THINK (2) button is visible, and inline PNG rendered in chat card"
                     (and (= 2 (length tcards))
                          (not mc:*chat-thinking-default-expanded-p*)
                          (every (lambda (c) (not (mc:chat-thinking-card-expanded-p c))) tcards)
                          think-btn
                          (ui-visible-p think-btn)
                          (ui-enabled-p think-btn)
                          (string= "THINK (2) ▾" (ui-label-text think-btn))
                          has-img))
                   ;; Click first thinking header -> dismiss blocked-agent toast, scroll into viewport & click!
                   (dismiss-notification :all)
                   (let* ((scroll (find-id :chat-scroll))
                          (hdr (mc::thinking-card-header (first tcards)))
                          (target-y (max 0 (+ (ui-scroll-y scroll)
                                              (- (ui-y hdr) (ui-y scroll) 12)))))
                     (ui-scroll-to scroll :y target-y)
                     (pump 2)
                     (click hdr)
                     (pump 3))
                   (check "Clicking chat-thinking-header expands that card and updates THINK header toggle"
                     (and (mc:chat-thinking-card-expanded-p (first tcards))
                          (not (mc:chat-thinking-card-expanded-p (second tcards)))
                          (string= "THINK (2) ▴" (ui-label-text think-btn))))
                   ;; chat-toggle-all-thinking expands all, then collapses all!
                   (mc:chat-toggle-all-thinking *app* t)
                   (pump 2)
                   (check "chat-toggle-all-thinking expands all thinking cards"
                     (every #'mc:chat-thinking-card-expanded-p tcards))
                   (mc:chat-toggle-all-thinking *app* nil)
                   (pump 2)
                   (check "chat-toggle-all-thinking collapses all thinking cards and resets button to ▾"
                     (and (every (lambda (c) (not (mc:chat-thinking-card-expanded-p c))) tcards)
                          (string= "THINK (2) ▾" (ui-label-text think-btn))))

                   ;; --- 0 B Idle Allocation Gate with Images + Thinking + Unread Section! ---
                   (idle-allocation-test "Side2 Chat v3 with inline PNG image, thinking cards, and Unread tree section")

                   ;; --- Deliverable 3: Inline Fuzzy Finder ---
                   (let* ((empty-cands (mc:side2-finder-candidates ""))
                          (by-name (mc:side2-finder-candidates "bravo"))
                          (by-harness (mc:side2-finder-candidates "codex"))
                          (by-space (mc:side2-finder-candidates "generix"))
                          (by-status (mc:side2-finder-candidates "unread"))
                          (find-btn (find-id :side2-find-btn)))
                     (check "side2-finder-candidates ranks blocked > unread > working and matches name, harness, space, and status"
                       (and (>= (length empty-cands) 3)
                            (eq t2 (getf (first empty-cands) :terminal))
                            (eq t3 (getf (second empty-cands) :terminal))
                            (eq t1 (getf (third empty-cands) :terminal))
                            (eq t2 (getf (first by-name) :terminal))
                            (eq t2 (getf (first by-harness) :terminal))
                            (plusp (length by-space))
                            (eq t3 (getf (first by-status) :terminal))
                            find-btn
                            (ui-visible-p find-btn)))
                     ;; Clicking FIND button opens finder and focuses input
                     (click find-btn)
                     (pump 3)
                     (check "Clicking FIND opens fuzzy finder overlay and focuses :side2-finder-input"
                       (and (mc:side2-finder-open-p *app*)
                            (eq (find-id :side2-finder-input) (ui-focused-node (ui-app-root *app*)))))
                     ;; Escape closes finder cleanly
                     (key #xff1b 0)
                     (pump 3)
                     (check "Pressing Escape closes fuzzy finder cleanly"
                       (not (mc:side2-finder-open-p *app*)))
                     ;; Ctrl+K opens finder from Chat composer!
                     (mc::focus-chat-input *app*)
                     (pump 2)
                     (key #x6b 4) ; Ctrl+K
                     (pump 3)
                     (check "Ctrl+K opens fuzzy finder from Chat composer"
                       (and (mc:side2-finder-open-p *app*)
                            (eq (find-id :side2-finder-input) (ui-focused-node (ui-app-root *app*)))))
                     ;; Down arrow selects second item (t3), Up returns to first (t2), Enter jumps to t2 preserving :chat!
                     (let ((panel (find-id :side2-finder-panel)))
                       (key #xff54 0) ; Down -> index 1
                       (pump 2)
                       (let ((after-down (mc::finder-panel-selected-index panel)))
                         (key #xff52 0) ; Up -> index 0 (t2)
                         (pump 2)
                         (key #xff0d 0) ; Enter -> jump to t2!
                         (pump 4)
                         (check "Up/Down/Enter navigates fuzzy finder and jumps to matched terminal preserving :chat mode"
                           (and (= 1 after-down)
                                (not (mc:side2-finder-open-p *app*))
                                (eq t2 (shown-term))
                                (eq :chat (mc:side2-terminal-view-mode *app*)))))
                       ;; Universal fuzzy finder: tabs, spaces, hosts, prefix filters & multi-token search
                       (let* ((only-agents (mc:side2-finder-candidates "@"))
                              (only-tabs   (mc:side2-finder-candidates "#"))
                              (only-spaces (mc:side2-finder-candidates "/"))
                              (only-hosts  (mc:side2-finder-candidates ":"))
                              (multi-tok   (mc:side2-finder-candidates "generix codex")))
                         (check "Universal fuzzy finder indexes agents, tabs, spaces, and hosts with @/#/:/ prefix filters and multi-token match"
                           (and (>= (length only-agents) 3)
                                (every (lambda (c) (eq :agent (getf c :kind))) only-agents)
                                (plusp (length only-tabs))
                                (every (lambda (c) (eq :tab (getf c :kind))) only-tabs)
                                (plusp (length only-spaces))
                                (every (lambda (c) (eq :space (getf c :kind))) only-spaces)
                                (plusp (length only-hosts))
                                (every (lambda (c) (eq :host (getf c :kind))) only-hosts)
                                (eq t2 (getf (first multi-tok) :terminal)))))
                       ;; Tab cycles category filters and Enter on a :tab candidate jumps cleanly
                       (mc:open-side2-finder *app*)
                       (pump 2)
                       (key #xff09 0) ; Tab -> :agent
                       (pump 2)
                       (let ((f-agent (mc::finder-panel-filter panel)))
                         (key #xff09 0) ; Tab -> :shell
                         (key #xff09 0) ; Tab -> :tab
                         (pump 2)
                         (let ((f-tab (mc::finder-panel-filter panel))
                               (first-tab-cand (first (mc::finder-panel-candidates panel))))
                           (idle-allocation-test "Universal Side2 fuzzy finder open and idle")
                           (key #xff0d 0) ; Enter -> jump to tab
                           (pump 3)
                           (check "Tab cycles finder categories and Enter jumps to matched :tab candidate"
                             (and (eq :agent f-agent)
                                  (eq :tab f-tab)
                                  (eq :tab (getf first-tab-cand :kind))
                                  (not (mc:side2-finder-open-p *app*)))))))))

                 ;; --- Clicking Unread entry jumps to t3 and clears Unread section! ---
                 (mc::pick-tree-row *app* entry)
                 (pump 4)
                 (check "Clicking Unread entry jumps to unread terminal, clears it, and removes empty Unread section"
                   (and (eq t3 (shown-term))
                        (eq :chat (mc:side2-terminal-view-mode *app*))
                        (null (mc:side2-unread-terminals))
                        (not (typep (first (first (ui-rows tree))) 'mc:side2-unread-section)))))))
        (ignore-errors (mc:close-side2-finder *app* :focus nil))
        (ignore-errors (mc:set-side2-terminal-view-mode *app* :pty))
        (ignore-errors (side2-disconnect-all))
        (ignore-errors (mock-stop vmock))
        (clrhash mc::*side2-names-table*)
        (setf mc::*side2-names-loaded-path* :unloaded)
        (dismiss-notification :all)
        (pump 3)))))

(defun side2-add-delete-dialog-tests ()
  "End-to-end tests for:
  1) SpaceDelete, TerminalClose, and TerminalCreate(argv) wire fixtures & Lisp client RPCs,
  2) Add Space / Tab / Shell-or-Agent (shell, claude, codex, agy) dialog with fleet Host picker,
  3) Delete Shell / Tab / Space dialog with explicit confirmation prompt (0 RPCs until confirmed),
  4) Ctrl+N / Ctrl+Shift+D / Escape shortcuts and 0 B idle allocation."
  (check "SpaceDelete, TerminalClose, and TerminalCreate(argv) wire fixtures encode cleanly"
    (and (plusp (length (side2-wire-fixture "space-delete")))
         (plusp (length (side2-wire-fixture "terminal-close")))
         (plusp (length (side2-wire-fixture "terminal-create-argv")))
         (side2-delete-available-p)
         (null (side2-template-argv "shell"))
         (equal '("claude") (side2-template-argv "claude"))
         (equal '("codex") (side2-template-argv "codex"))
         (equal '("agy") (side2-template-argv "agy"))))
  (let* ((m1 (mock-start (socket-path "dlg-local") 7 9101))
         (m2 (mock-start (socket-path "dlg-remote") 7 9102))
         (*mock* m1)
         (ep1 (side2-connect :socket-path (socket-path "dlg-local")
                             :name "local" :backoff-min-ms 20 :backoff-max-ms 200))
         (ep2 (side2-connect
               :endpoint (make-instance 'side2-forwarded-endpoint
                                        :name "chungus2" :remote-host "chungus2"
                                        :remote-socket "/run/user/1000/side2/side2d.sock"
                                        :socket-path (socket-path "dlg-remote"))))
         (*endpoint* ep1))
    (unwind-protect
         (progn
           (wait-until "dlg fleet connected"
                       (lambda ()
                         (and (connected-and-synced-p ep1)
                              (connected-and-synced-p ep2)
                              (side2-fleet-mesh-available-p ep1)
                              (side2-fleet-mesh-available-p ep2))))
           (pump 4)
           (dismiss-notification :all)
           (let* ((d1 (endpoint-daemon ep1))
                  (d2 (endpoint-daemon ep2))
                  (add-btn (find-id :side2-add-btn))
                  (del-btn (find-id :side2-delete-btn))
                  (add-dlg (find-id :side2-add-dialog))
                  (del-dlg (find-id :side2-delete-dialog)))
             (check "Side2 toolbar exposes + NEW and DELETE buttons with dialogs hidden by default"
               (and add-btn del-btn add-dlg del-dlg
                    (ui-visible-p add-btn) (ui-enabled-p add-btn)
                    (ui-visible-p del-btn) (ui-enabled-p del-btn)
                    (not (ui-visible-p add-dlg))
                    (not (ui-visible-p del-dlg))))
             ;; Idle 0 B check with both dialogs mounted & hidden!
             (idle-allocation-test "Side2 with Add & Delete dialog panels mounted (hidden)")

             ;; 1. Clicking + NEW opens Add dialog, shows Fleet Host picker (>1 live host), Escape closes with 0 RPCs
             (let ((sc-before (mock-counter m1 +space-creates+))
                   (tc-before (mock-counter m1 +tab-creates+))
                   (tm-before (mock-counter m1 +terminal-creates+)))
               (click add-btn)
               (pump 3)
               (check "Clicking + NEW opens Add dialog with fleet Host picker visible and focuses name input"
                 (and (ui-visible-p add-dlg)
                      (ui-visible-p (find-id :side2-add-host-row))
                      (eq (find-id :side2-add-name) (ui-focused-node (ui-app-root *app*)))))
               (mc:side2-add-dialog-cycle-host *app*)
               (pump 2)
               (check "Cycling Host in fleet mode switches target endpoint to chungus2"
                 (and (eq ep2 (mc::add-dialog-endpoint add-dlg))
                      (search "chungus2" (ui-label-text (find-id :side2-add-host-btn)))))
               ;; Escape closes cleanly without sending any RPC
               (key #xff1b 0)
               (pump 2)
               (check "Pressing Escape closes Add dialog cleanly without sending RPCs"
                 (and (not (ui-visible-p add-dlg))
                      (= sc-before (mock-counter m1 +space-creates+))
                      (= tc-before (mock-counter m1 +tab-creates+))
                      (= tm-before (mock-counter m1 +terminal-creates+)))))

             ;; 2. Add Space on remote host chungus2 with starter template 'claude'
             (let ((sc2 (mock-counter m2 +space-creates+))
                   (tc2 (mock-counter m2 +tab-creates+))
                   (tm2 (mock-counter m2 +terminal-creates+)))
               (mc:side2-open-add-dialog *app* :kind :space :template "claude" :host ep2)
               (setf (ui-value (find-id :side2-add-name)) "cadrlet"
                     (ui-value (find-id :side2-add-cwd)) "/src/cadrlet")
               (pump 2)
               (mc:side2-commit-add-dialog *app*)
               (wait-until "new Space + claude tab on chungus2"
                           (lambda ()
                             (let ((sp (find "cadrlet" (side2-daemon-spaces d2)
                                             :key #'side2-space-name :test #'string=)))
                               (and sp (plusp (length (side2-space-tabs sp)))))))
               (pump 3)
               (let* ((sp (find "cadrlet" (side2-daemon-spaces d2)
                                :key #'side2-space-name :test #'string=))
                      (tb (first (side2-space-tabs sp))))
                 (check "Add Space dialog sends SpaceCreate + TabCreate + TerminalCreate(claude) on chosen fleet host and updates sidebar"
                   (and (not (ui-visible-p add-dlg))
                        (= (1+ sc2) (mock-counter m2 +space-creates+))
                        (= (1+ tc2) (mock-counter m2 +tab-creates+))
                        (= (1+ tm2) (mock-counter m2 +terminal-creates+))
                        (string= "claude" (mock-last-terminal-argv m2))
                        sp tb (string= "claude" (side2-tab-title tb))
                        (some (lambda (lbl) (search "cadrlet" lbl)) (row-labels :tree))))))

             ;; 3. Add Tab on local host with starter template 'codex'
             (let* ((sp1 (side2-find-space d1 1))
                    (tc1 (mock-counter m1 +tab-creates+))
                    (tm1 (mock-counter m1 +terminal-creates+)))
               (setf (mc::layout-target *app*) sp1)
               (mc:side2-open-add-dialog *app* :kind :tab :template "codex" :host ep1)
               (setf (ui-value (find-id :side2-add-name)) "codex-review"
                     (ui-value (find-id :side2-add-cwd)) "/home/dev/generix")
               (pump 2)
               (mc:side2-commit-add-dialog *app*)
               (wait-until "new codex tab on local"
                           (lambda ()
                             (find "codex-review" (side2-space-tabs sp1)
                                   :key #'side2-tab-title :test #'string=)))
               (pump 3)
               (check "Add Tab dialog sends TerminalCreate(codex) + TabCreate and updates sidebar live"
                 (and (not (ui-visible-p add-dlg))
                      (= (1+ tc1) (mock-counter m1 +tab-creates+))
                      (= (1+ tm1) (mock-counter m1 +terminal-creates+))
                      (string= "codex" (mock-last-terminal-argv m1))
                      (some (lambda (lbl) (search "codex-review" lbl)) (row-labels :tree)))))

             ;; 4. Add Shell/Agent (agy) via flat Current Tab (TerminalCreate + flat TabUpdate) + optional TerminalRename!
             (let* ((tab1 (side2-find-tab d1 1))
                    (pane1 (first (side2-tab-panes tab1)))
                    (panes-before (length (side2-tab-panes tab1)))
                    (tu1 (mock-counter m1 +tab-updates+))
                    (tm1 (mock-counter m1 +terminal-creates+))
                    (rn1 (mock-counter m1 +terminal-renames+)))
               (setf (mc::layout-target *app*) pane1)
               (mc:side2-open-add-dialog *app* :kind :shell :template "agy" :host ep1)
               (mc:side2-add-dialog-set-place-mode *app* :current-tab)
               (setf (ui-value (find-id :side2-add-name)) "Agy Worker")
               (pump 2)
               (mc:side2-commit-add-dialog *app*)
               (wait-until "flat add shell agy + rename"
                           (lambda ()
                             (and (> (length (side2-tab-panes tab1)) panes-before)
                                  (> (mock-counter m1 +terminal-renames+) rn1))))
               (pump 3)
               (check "Add Shell/Agent dialog appends flat shell with agy argv, renames via TerminalRename, and updates sidebar live"
                 (and (not (ui-visible-p add-dlg))
                      (= (1+ tm1) (mock-counter m1 +terminal-creates+))
                      (= (1+ tu1) (mock-counter m1 +tab-updates+))
                      (string= "agy" (mock-last-terminal-argv m1))
                      (= (1+ panes-before) (length (side2-tab-panes tab1)))
                      (not (some (lambda (lbl) (search "split  " lbl)) (row-labels :tree)))
                      (some (lambda (lbl) (search "Agy Worker" lbl)) (row-labels :tree)))))

             ;; 5. Delete Confirmation Dialog — Safety: opening & canceling sends ZERO destructive RPCs!
             (let* ((tab1 (side2-find-tab d1 1))
                    (target-pane (side2-tab-active-pane tab1))
                    (target-term (and target-pane (side2-pane-terminal target-pane)))
                    (tc-before (mock-counter m1 +terminal-closes+))
                    (tabc-before (mock-counter m1 +tab-closes+))
                    (sd-before (mock-counter m1 +space-deletes+)))
               (setf (mc::layout-target *app*) target-pane
                     (mc::term-choice *app*) target-term)
               (click del-btn)
               (pump 3)
               (check "Opening Delete dialog shows explicit confirmation prompt, focuses CANCEL, and sends 0 destructive RPCs"
                 (and (ui-visible-p del-dlg)
                      (search "Confirm permanent deletion" (ui-label-text (find-id :side2-delete-warning)))
                      (search "TerminalClose" (ui-label-text (find-id :side2-delete-warning)))
                      (eq (find-id :side2-delete-cancel) (ui-focused-node (ui-app-root *app*)))
                      (= tc-before (mock-counter m1 +terminal-closes+))
                      (= tabc-before (mock-counter m1 +tab-closes+))
                      (= sd-before (mock-counter m1 +space-deletes+))))
               ;; Click CANCEL -> closes safely with 0 destructive RPCs
               (click (find-id :side2-delete-cancel))
               (pump 2)
               (check "Clicking CANCEL in Delete dialog aborts safely with 0 destructive RPCs"
                 (and (not (ui-visible-p del-dlg))
                      (= tc-before (mock-counter m1 +terminal-closes+))
                      (= tabc-before (mock-counter m1 +tab-closes+))
                      (= sd-before (mock-counter m1 +space-deletes+))))

               ;; 6. Confirm Delete Shell -> sends TerminalClose + removes pane from tab!
               (let ((panes-before (length (side2-tab-panes tab1))))
                 (mc:side2-open-delete-dialog *app* :kind :shell)
                 (pump 2)
                 (click (find-id :side2-delete-confirm))
                 (wait-until "shell deleted via TerminalClose"
                             (lambda ()
                               (and (> (mock-counter m1 +terminal-closes+) tc-before)
                                    (< (length (side2-tab-panes tab1)) panes-before))))
                 (pump 3)
                 (check "Confirming Delete Shell sends TerminalClose, closes terminal, removes pane, and updates sidebar"
                   (and (not (ui-visible-p del-dlg))
                        (= (1+ tc-before) (mock-counter m1 +terminal-closes+))
                        (= (side2-object-id target-term) (mock-counter m1 +last-close-session+))
                        (not (side2-terminal-alive-p target-term))
                        (= (1- panes-before) (length (side2-tab-panes tab1)))))))

             ;; 7. Confirm Delete Tab -> sends TabClose and removes tab from sidebar!
             (let* ((sp1 (side2-find-space d1 1))
                    (codex-tab (find "codex-review" (side2-space-tabs sp1)
                                     :key #'side2-tab-title :test #'string=))
                    (tabc-before (mock-counter m1 +tab-closes+)))
               (setf (mc::layout-target *app*) codex-tab)
               (mc:side2-open-delete-dialog *app* :kind :tab)
               (pump 2)
               (check "Delete Tab confirmation names exact tab and mentions TabClose"
                 (and (search "codex-review" (ui-label-text (find-id :side2-delete-warning)))
                      (search "TabClose" (ui-label-text (find-id :side2-delete-warning)))))
               (mc:side2-confirm-delete-dialog *app*)
               (wait-until "codex-review tab deleted"
                           (lambda ()
                             (and (> (mock-counter m1 +tab-closes+) tabc-before)
                                  (null (find "codex-review" (side2-space-tabs sp1)
                                              :key #'side2-tab-title :test #'string=)))))
               (pump 3)
               (check "Confirming Delete Tab sends TabClose and removes tab from sidebar tree"
                 (and (not (ui-visible-p del-dlg))
                      (= (1+ tabc-before) (mock-counter m1 +tab-closes+))
                      (not (some (lambda (lbl) (search "codex-review" lbl)) (row-labels :tree))))))

             ;; 8. Confirm Delete Space -> sends SpaceDelete and removes Space + its tabs!
             (let* ((sp-del (find "cadrlet" (side2-daemon-spaces d2)
                                  :key #'side2-space-name :test #'string=))
                    (sd2-before (mock-counter m2 +space-deletes+)))
               (setf (mc::layout-target *app*) sp-del)
               (mc:side2-open-delete-dialog *app* :kind :space)
               (pump 2)
               (check "Delete Space confirmation warns about permanent SpaceDelete and its tabs"
                 (and (search "cadrlet" (ui-label-text (find-id :side2-delete-warning)))
                      (search "SpaceDelete" (ui-label-text (find-id :side2-delete-warning)))))
               (mc:side2-confirm-delete-dialog *app*)
               (wait-until "cadrlet space deleted via SpaceDelete"
                           (lambda ()
                             (and (> (mock-counter m2 +space-deletes+) sd2-before)
                                  (null (find "cadrlet" (side2-daemon-spaces d2)
                                              :key #'side2-space-name :test #'string=)))))
               (pump 3)
               (check "Confirming Delete Space sends SpaceDelete on target host and removes Space from sidebar"
                 (and (not (ui-visible-p del-dlg))
                      (= (1+ sd2-before) (mock-counter m2 +space-deletes+))
                      (not (some (lambda (lbl) (search "cadrlet" lbl)) (row-labels :tree))))))

             ;; 9. Keyboard shortcuts Ctrl+N (Add) and Ctrl+Shift+D (Delete) + Escape
             (key #x6e 4) ;; Ctrl+N
             (pump 2)
             (let ((opened-add (ui-visible-p add-dlg)))
               (key #x44 5) ;; Ctrl+Shift+D switches cleanly to Delete dialog!
               (pump 2)
               (let ((switched-del (and (not (ui-visible-p add-dlg)) (ui-visible-p del-dlg))))
                 (key #xff1b 0) ;; Escape closes Delete dialog!
                 (pump 2)
                 (check "Ctrl+N opens Add dialog, Ctrl+Shift+D switches to Delete dialog, Escape closes cleanly"
                   (and opened-add switched-del (not (ui-visible-p del-dlg)))))))

           ;; 10. 2-way read/unread sync via TerminalClearFlags (Workbench <-> side2d <-> cadrlet)
           (let* ((d1 (endpoint-daemon ep1))
                  (t1 (side2-find-terminal d1 1))
                  (t2 (side2-find-terminal d1 2))
                  (t3 (side2-find-terminal d1 3))
                  (tree (find-id :tree))
                  (cf-before (mock-counter m1 +terminal-clear-flags+)))
             (check "TerminalClearFlags wire fixture encodes cleanly and client export is live"
               (and (plusp (length (side2-wire-fixture "terminal-clear-flags")))
                    (side2-clear-flags-available-p)))
             ;; Ensure t1 is currently viewed in Terminal tab so t3 and t2 are background threads
             (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*
                   (mc::term-choice *app*) t1)
             (mc::refresh-terminal *app*)
             (pump 3)
             ;; Direction A: side2d marks t3 unread+attention -> viewing t3 in Workbench sends TerminalClearFlags once
             (mock-terminal-status m1 3 1 1 1 -1)
             (wait-until "t3 unread+attention synced"
                         (lambda () (and (side2-terminal-unread-p t3)
                                         (side2-terminal-attention-p t3))))
             (pump 2)
             (let ((in-unread (member t3 (mc:side2-unread-terminals) :test #'eq))
                   (cf-while-bg (mock-counter m1 +terminal-clear-flags+)))
               ;; Switch Workbench to view t3 -> triggers side2-mark-terminal-viewed -> TerminalClearFlags!
               (setf (mc::term-choice *app*) t3)
               (mc::refresh-terminal *app*)
               (wait-until "TerminalClearFlags clears t3 on side2d and broadcasts back"
                           (lambda () (and (> (mock-counter m1 +terminal-clear-flags+) cf-before)
                                           (not (side2-terminal-unread-p t3))
                                           (not (side2-terminal-attention-p t3)))))
               (pump 6)
               (check "Viewing an unread terminal in Workbench sends TerminalClearFlags once and clears daemon flags"
                 (and in-unread
                      (= cf-before cf-while-bg)
                      (= (1+ cf-before) (mock-counter m1 +terminal-clear-flags+))
                      (= 3 (mock-counter m1 +last-clear-flags-session+))
                      (not (side2-terminal-unread-p t3))
                      (not (side2-terminal-attention-p t3))
                      (not (member t3 (mc:side2-unread-terminals) :test #'eq)))))
             ;; Direction B: remote client (cadrlet) clears unread -> clears Workbench local *terminal-done-unread* & λ badge!
             (mock-set-agent m1 2 +working+ "codex" "Running tests" "hook")
             (wait-until "t2 working" (lambda () (eq :working (side2-agent-state (side2-terminal-agent t2)))))
             (pump 2)
             (mock-set-agent m1 2 +idle+ "codex" "Tests finished" "hook")
             (mock-terminal-status m1 2 0 1 1 -1)
             (wait-until "t2 done-unread + remote unread"
                         (lambda () (and (eq :idle (side2-agent-state (side2-terminal-agent t2)))
                                         (side2-terminal-unread-p t2)
                                         (gethash t2 mc::*terminal-done-unread*))))
             (pump 3)
             (let ((was-unread-dot (eq :done-unread (mc:side2-node-status-dot t2)))
                   (was-in-tree (typep (first (first (ui-rows tree))) 'mc:side2-unread-section)))
               ;; Simulate cadrlet reading t2 -> side2d broadcasts TerminalStatusUpdate{2, false, false, true, -1}
               (mock-terminal-status m1 2 0 0 1 -1)
               (wait-until "remote clear propagates to Workbench"
                           (lambda () (and (not (side2-terminal-unread-p t2))
                                           (not (gethash t2 mc::*terminal-done-unread*)))))
               (pump 3)
               (check "Remote TerminalStatusUpdate{unread:false} from cadrlet clears local *terminal-done-unread* and Unread tree section"
                 (and was-unread-dot
                      was-in-tree
                      (not (side2-terminal-unread-p t2))
                      (not (gethash t2 mc::*terminal-done-unread*))
                      (eq :idle (mc:side2-node-status-dot t2))
                      (null (mc:side2-unread-terminals))
                      (not (typep (first (first (ui-rows tree))) 'mc:side2-unread-section)))))
             ;; 0 B idle gate after 2-way unread sync
             (idle-allocation-test "Side2 after 2-way read/unread TerminalClearFlags sync"))

           ;; 11. Non-MCP :blocked TUI questions (screen:question / screen:approval) toast + waiting card
           (let* ((d1 (endpoint-daemon ep1))
                  (t1 (side2-find-terminal d1 1))
                  (t2 (side2-find-terminal d1 2)))
             ;; Put Workbench on t1 in :chat mode so we prove notification & Jump to Terminal switch to t2 in :pty!
             (setf (ui-selected-index (find-id :tabs)) mc::*terminal-tab*
                   (mc::term-choice *app*) t1)
             (mc::refresh-terminal *app*)
             (mc:set-side2-terminal-view-mode *app* :chat)
             (mock-set-agent m1 1 +working+ "claude" "Thinking" "hook")
             (mock-set-agent m1 2 +working+ "codex" "Planning" "hook")
             (wait-until "both agents working before screen:question"
                         (lambda () (and (eq :working (side2-agent-state (side2-terminal-agent t1)))
                                         (eq :working (side2-agent-state (side2-terminal-agent t2))))))
             (pump 3)
             (dismiss-notification :all)
             ;; 11a. screen:question -> :critical urgency, "~A asks" summary, clicking toast jumps to t2 in :pty!
             (mock-set-agent m1 2 +blocked+ "codex" "Question 1/5: Which renderer?" "screen:question")
             (wait-until "t2 blocked on screen:question"
                         (lambda () (and (eq :blocked (side2-agent-state (side2-terminal-agent t2)))
                                         (toast "codex #2 asks"))))
             (pump 3)
             (let ((qnote (toast "codex #2 asks"))
                   (jump-btn (find-id '(:jump-blocked 2))))
               (check "screen:question blocked agent raises :critical '~A asks' toast and populates waiting card with Jump to Terminal"
                 (and qnote
                      (eq :critical (notification-urgency qnote))
                      (equal "Question 1/5: Which renderer?" (notification-body qnote))
                      (functionp (generix.notifications::notification-action-fn qnote))
                      (not (equal "No agent is waiting on you." (first (card-texts))))
                      (some (lambda (txt) (search "Question 1/5: Which renderer?" txt)) (card-texts))
                      jump-btn
                      (string= "Jump to Terminal" (ui-label-text jump-btn))))
               ;; Clicking the notification jumps straight to t2 in PTY mode!
               (funcall (generix.notifications::notification-action-fn qnote))
               (wait-until "notification click jumps to t2 PTY"
                           (lambda () (and (eq t2 (shown-term))
                                           (eq :pty (mc:side2-terminal-view-mode *app*)))))
               (pump 2)
               (check "Clicking screen:question notification focuses blocked terminal directly in PTY mode"
                 (and (eq t2 (shown-term))
                      (eq :pty (mc:side2-terminal-view-mode *app*)))))
             ;; 11b. Switch back to t1 in :chat mode and click Jump to Terminal button on the card!
             (setf (mc::term-choice *app*) t1)
             (mc:set-side2-terminal-view-mode *app* :chat)
             (mc::refresh *app*)
             (pump 2)
             (dismiss-notification :all)
             (let ((jump-btn (find-id '(:jump-blocked 2))))
               (click jump-btn)
               (wait-until "Jump to Terminal button focuses t2 PTY"
                           (lambda () (and (eq t2 (shown-term))
                                           (eq :pty (mc:side2-terminal-view-mode *app*)))))
               (pump 2)
               (check "Clicking Jump to Terminal on waiting-agent card focuses blocked terminal in PTY mode"
                 (and (eq t2 (shown-term))
                      (eq :pty (mc:side2-terminal-view-mode *app*)))))
             ;; 11c. Non-question screen:approval keeps "~A is blocked" & :normal, still jumps directly to terminal!
             (dismiss-notification :all)
             (mock-set-agent m1 1 +blocked+ "claude" "Allow shell command?" "screen:approval")
             (wait-until "t1 blocked on screen:approval"
                         (lambda () (and (eq :blocked (side2-agent-state (side2-terminal-agent t1)))
                                         (toast "claude #1 is blocked"))))
             (pump 2)
             (let ((anote (toast "claude #1 is blocked")))
               (funcall (generix.notifications::notification-action-fn anote))
               (wait-until "screen:approval toast jumps to t1 PTY"
                           (lambda () (eq t1 (shown-term))))
               (pump 2)
               (check "Non-question screen:approval keeps :normal '~A is blocked' toast and focuses blocked terminal on click"
                 (and anote
                      (eq :normal (notification-urgency anote))
                      (eq t1 (shown-term))
                      (eq :pty (mc:side2-terminal-view-mode *app*)))))
             ;; 11d. 0 B idle gate with waiting-agent card rendered, then resume both -> calm idle card returns!
             (idle-allocation-test "Side2 waiting-agent card for screen:question / screen:approval")
             (mock-set-agent m1 1 +working+ "claude" "Resumed" "hook")
             (mock-set-agent m1 2 +idle+ "codex" "" "hook")
             (wait-until "both agents unblocked"
                         (lambda () (and (eq :working (side2-agent-state (side2-terminal-agent t1)))
                                         (eq :idle (side2-agent-state (side2-terminal-agent t2))))))
             (pump 3)
             (check "Clearing all blocked agents restores 'No agent is waiting on you.' on the card"
               (and (equal "No agent is waiting on you." (first (card-texts)))
                    (null (find-id '(:jump-blocked 2)))))))
      (ignore-errors (mc:side2-close-add-dialog *app*))
      (ignore-errors (mc:side2-close-delete-dialog *app*))
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop m1))
      (ignore-errors (mock-stop m2))
      (clrhash mc::*side2-names-table*)
      (setf mc::*side2-names-loaded-path* :unloaded)
      (dismiss-notification :all)
      (pump 3))))

(defun side2-v5-v6-fleet-mesh-tests ()
  "End-to-end verification of:
  1) Wire v5 ClientNegotiate + ServerCapabilities + 0 unexpected opcodes,
  2) Daemon-owned FleetMesh (FleetPeersList, FleetPeerUpdated, auto-FleetBind with 0 SSH tunnels,
     MESH + rtt_ms chips, Hosts bar preferring FleetPeerUpsert / FleetPeerReconnect / FleetPeerRemove),
  3) Protocol Rev 6 ImageFetch over FleetBind into Chat inline image cards,
  4) Unified Space & Tab Rename UI (SpaceUpdate & TabUpdate :title + F2 shortcut),
  5) 0 B idle allocation gate with FleetMesh + remote image + rename bar."
  (check "Wire fixtures encode v5/v6/FleetMesh messages cleanly"
    (every (lambda (name)
             (let ((bytes (side2-wire-fixture name)))
               (and bytes (> (length bytes) 4))))
           '("client-negotiate" "image-fetch" "fleet-peers-list"
             "fleet-peer-upsert" "fleet-peer-remove" "fleet-peer-reconnect" "fleet-bind")))
  (let* ((local-sock (socket-path "mesh-local"))
         (remote-sock (socket-path "mesh-remote"))
         (m-local (mock-start local-sock 7 9301))
         (m-remote (mock-start remote-sock 7 9302))
         (remote-png (generix.image:encode-rgba-png (%make-test-rgba 18 12 60 180 240 255) 18 12))
         (remote-img-path "/remote-only/mesh-shots/chart.png")
         (ssh-starts-before (length *tunnels*)))
    (unwind-protect
         (progn
           (mock-set-image m-remote remote-img-path remote-png "image/png")
           (let ((ep-local (side2-connect :socket-path local-sock :name "local"
                                          :backoff-min-ms 20 :backoff-max-ms 100)))
             (wait-until "local rev 7 mock connected, synced & negotiated"
                         (lambda ()
                           (and (connected-and-synced-p ep-local)
                                (side2-fleet-mesh-available-p ep-local))))
             (pump 3)
             (check "Rev 7 connection negotiates v5 capabilities + FleetPeersList with 0 unexpected opcodes"
               (and (>= (mock-counter m-local +client-negotiates+) 1)
                    (>= (mock-counter m-local +fleet-peers-lists+) 1)
                    (zerop (mock-counter m-local +unexpected+))
                    (endpoint-has-capability-p ep-local +wire-cap-compact-frames+)
                    (endpoint-has-capability-p ep-local +wire-cap-event-replay+)
                    (endpoint-has-capability-p ep-local +wire-cap-fleet-mesh+)
                    (endpoint-has-capability-p ep-local +wire-cap-heartbeat+)
                    (endpoint-has-capability-p ep-local +wire-cap-image-fetch+)
                    (endpoint-has-capability-p ep-local +wire-cap-terminal-rename+)
                    (eq ep-local (side2-primary-fleet-endpoint))))
             ;; 2. Register FleetMesh peer on local side2d -> auto-bind via FleetBind (0 SSH tunnels!)
             (mock-add-fleet-peer m-local "chungus2" "chungus2" "dev@chungus2" 14 remote-sock)
             (wait-until "FleetMesh peer auto-bound via FleetBind and synced"
                         (lambda ()
                           (let ((ep (side2-find-endpoint "chungus2")))
                             (and (typep ep 'side2-fleet-endpoint)
                                  (connected-and-synced-p ep)
                                  (endpoint-daemon ep)
                                  (= 9302 (side2-daemon-id (endpoint-daemon ep)))))))
             (pump 4)
             (let ((ep-mesh (side2-find-endpoint "chungus2")))
               (check "FleetMesh peer auto-binds over FleetBind with 0 SSH tunnels and shows MESH 14ms"
                 (and (typep ep-mesh 'side2-fleet-endpoint)
                      (>= (mock-counter m-local +fleet-binds+) 1)
                      (= ssh-starts-before (length *tunnels*))
                      (= 9302 (side2-daemon-id (endpoint-daemon ep-mesh)))
                      (>= (length (side2-daemon-spaces (endpoint-daemon ep-mesh))) 2)
                      (equal "chungus2  MESH 14ms" (ui-label-text (host-chip "chungus2")))
                      (eql mc::*led-on* (mc::chip-led (host-chip "chungus2")))))
               ;; 3. Protocol Rev 6 ImageFetch over FleetBind into Chat inline image card!
               (let* ((r-daemon (endpoint-daemon ep-mesh))
                      (r-term (first (side2-daemon-terminals r-daemon))))
                 (setf (mc::term-choice *app*) r-term)
                 (mc:set-side2-terminal-view-mode *app* :chat)
                 (let ((tabs (find-id :tabs)))
                   (when tabs (setf (ui-selected-index tabs) mc::*terminal-tab*)))
                 (mc::show-terminal *app* r-term)
                 (mc::refresh *app*)
                 (pump 3)
                 (clrhash mc::*chat-image-cache*)
                 (clrhash mc::*chat-remote-image-inflight*)
                 (mc::append-moshi-chat-messages
                  *app*
                  (list (mc::make-chat-message
                         :role :assistant
                         :text (format nil "Remote render:~%![RemoteChart](~A)" remote-img-path))))
                 (labels ((find-img-widget (node)
                            (when node
                              (cond ((typep node 'mc:chat-inline-image) node)
                                    ((typep node 'ui-container)
                                     (some #'find-img-widget (ui-children node)))
                                    (t nil)))))
                   (wait-until "remote chat image fetched via Rev 6 ImageFetch over FleetBind"
                               (lambda ()
                                 (let ((w (find-img-widget (find-id :chat-messages))))
                                   (and w (mc:chat-inline-image-loaded-p w)))))
                   (pump 3)
                   (let ((img-w (find-img-widget (find-id :chat-messages))))
                     (multiple-value-bind (ow oh dw dh) (mc:chat-inline-image-dimensions img-w)
                       (check "Remote chat image fetches via ImageFetch over FleetBind and decodes exact dimensions"
                         (and (>= (mock-counter m-remote +image-fetches+) 1)
                              (mc:chat-inline-image-loaded-p img-w)
                              (= ow 18) (= oh 12) (= dw 18) (= dh 12)))))))
               ;; 4. Hosts bar prefers FleetMesh for ADD HOST, RECONNECT, and DISCONNECT!
               (setf (ui-value (find-id :host-name)) "dev@bazzite")
               (click (find-id :host-add))
               (wait-until "ADD HOST routes to FleetPeerUpsert when FleetMesh is advertised"
                           (lambda () (>= (mock-counter m-local +fleet-peer-upserts+) 1)))
               (pump 2)
               (check "Hosts bar ADD HOST prefers daemon-owned FleetPeerUpsert with 0 SSH tunnels"
                 (and (>= (mock-counter m-local +fleet-peer-upserts+) 1)
                      (= ssh-starts-before (length *tunnels*))
                      (find "bazzite" (side2-fleet-peers ep-local)
                            :key #'fleet-peer-id :test #'string=)))
               (click (host-chip "chungus2"))
               (click (find-id :host-reconnect))
               (wait-until "RECONNECT on mesh peer sends FleetPeerReconnect"
                           (lambda () (>= (mock-counter m-local +fleet-peer-reconnects+) 1)))
               (pump 2)
               (check "Hosts bar RECONNECT on FleetMesh peer sends FleetPeerReconnect"
                 (>= (mock-counter m-local +fleet-peer-reconnects+) 1))
               (click (host-chip "chungus2"))
               (click (find-id :host-disconnect))
               (wait-until "DISCONNECT on mesh peer sends FleetPeerRemove and drops FleetBind endpoint"
                           (lambda ()
                             (and (>= (mock-counter m-local +fleet-peer-removes+) 1)
                                  (null (side2-find-endpoint "chungus2")))))
               (pump 2)
               (check "Hosts bar DISCONNECT on FleetMesh peer removes peer via FleetPeerRemove"
                 (and (>= (mock-counter m-local +fleet-peer-removes+) 1)
                      (null (side2-find-endpoint "chungus2")))))
             ;; 5. Unified Space & Tab Rename UI (SpaceUpdate & TabUpdate :title + F2 shortcut)
             (let* ((l-daemon (endpoint-daemon ep-local))
                    (sp (first (side2-daemon-spaces l-daemon)))
                    (tb (first (side2-space-tabs sp)))
                    (sp-updates-before (mock-counter m-local +space-updates+))
                    (tb-updates-before (mock-counter m-local +tab-updates+)))
               ;; Rename Space via unified inline rename bar
               (setf (mc::layout-target *app*) sp)
               (mc:side2-begin-rename-target *app*)
               (pump 1)
               (let ((rbar (find-id :target-rename-bar))
                     (rinp (find-id :target-rename-input)))
                 (check "Unified rename bar opens for Space with current name"
                   (and rbar (ui-visible-p rbar)
                        rinp (equal (side2-space-name sp) (ui-value rinp))))
                 (setf (ui-value rinp) "generix-mesh")
                 (mc:side2-commit-rename-target *app*)
                 (wait-until "Space rename committed via SpaceUpdate"
                             (lambda ()
                               (and (> (mock-counter m-local +space-updates+) sp-updates-before)
                                    (equal "generix-mesh" (side2-space-name sp)))))
                 (pump 2)
                 (check "Space rename updates live workspace via SpaceUpdate and hides bar"
                   (and (not (ui-visible-p rbar))
                        (equal "generix-mesh" (side2-space-name sp)))))
               ;; Rename Tab via unified inline rename bar
               (setf (mc::layout-target *app*) tb)
               (click (find-id :side2-rename-btn))
               (pump 1)
               (let ((rbar (find-id :target-rename-bar))
                     (rinp (find-id :target-rename-input)))
                 (check "RENAME toolbar button opens unified rename bar for Tab with current title"
                   (and rbar (ui-visible-p rbar)
                        rinp (equal (side2-tab-title tb) (ui-value rinp))))
                 (setf (ui-value rinp) "agents-mesh")
                 (mc:side2-commit-rename-target *app*)
                 (wait-until "Tab rename committed via TabUpdate"
                             (lambda ()
                               (and (> (mock-counter m-local +tab-updates+) tb-updates-before)
                                    (equal "agents-mesh" (side2-tab-title tb)))))
                 (pump 2)
                 (check "Tab rename updates live workspace via TabUpdate :title"
                   (and (not (ui-visible-p rbar))
                        (equal "agents-mesh" (side2-tab-title tb)))))
               ;; F2 shortcut opens rename bar and Escape cancels cleanly
               (mc::side2-handle-dialog-shortcut *app* #xffbf 0 1)
               (pump 1)
               (let ((rbar (find-id :target-rename-bar)))
                 (check "F2 opens unified rename bar and Escape cancels it cleanly"
                   (and rbar (ui-visible-p rbar)
                        (progn
                          (mc::side2-handle-dialog-shortcut *app* #xff1b 0 1)
                          (pump 1)
                          (not (ui-visible-p rbar)))))))
             ;; 6. 0 B idle allocation gate with FleetMesh + remote image + rename bar
             (side2-remove-fleet-peer "bazzite" :endpoint ep-local)
             (mock-add-fleet-peer m-local "chungus2" "chungus2" "dev@chungus2" 14 remote-sock)
             (wait-until "FleetMesh peer re-bound for idle gate"
                         (lambda ()
                           (let ((ep (side2-find-endpoint "chungus2")))
                             (and (typep ep 'side2-fleet-endpoint)
                                  (connected-and-synced-p ep)
                                  (null (find "bazzite" (side2-fleet-peers ep-local)
                                              :key #'fleet-peer-id :test #'string=))))))
             (dismiss-notification :all)
             (pump 6)
             (let ((*mock* m-local)
                   (*endpoint* ep-local))
               (idle-allocation-test "Rev 7 FleetMesh + remote ImageFetch + unified rename bar"))))
      (ignore-errors (mc:side2-cancel-rename-target *app* :focus nil))
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop m-local))
      (ignore-errors (mock-stop m-remote))
      (clrhash mc::*chat-image-cache*)
      (clrhash mc::*chat-remote-image-inflight*)
      (dismiss-notification :all)
      (pump 3))))

(defun builtin-workbench-mode-tests ()
  "Verify built-in :SIDE2 Super-Workbench mode cold start, shortcuts, daemon-absent lifecycle, and plugin coexistence."
  (let ((builtin (wb:find-workbench-mode :side2))
        (orig-auto mc:*side2-auto-connect*))
    (unwind-protect
         (progn
           (setf mc:*side2-auto-connect* nil)
           (check "Cold start with no personal plugin registers built-in :side2 Workbench mode"
             (and builtin
                  (wb:workbench-builtin-mode-p :side2)
                  (eq builtin (gethash :side2 wb::*builtin-modes*))
                  (string= "Side2" (wb:extension-label builtin))
                  (eq :side2 (wb:workbench-mode-icon builtin))
                  (= 60 (wb:extension-order builtin))
                  (string-equal "Ctrl+Alt+S" (wb::extension-key-chord builtin))
                  (not (null (wb::extension-badge-fn builtin)))
                  (not (null (wb::extension-header-builder builtin)))
                  (not (null (wb::extension-body-builder builtin)))
                  (not (null (wb::extension-on-enter builtin)))
                  (not (null (wb::extension-poll-fn builtin)))))
           (let* ((modes (wb:list-workbench-modes))
                  (chords (remove nil (mapcar #'wb::extension-key-chord modes))))
             (check "All registered Workbench modes have unique, non-overlapping key-chords and documented Ctrl+Alt+S"
               (and (= (length chords) (length (remove-duplicates chords :test #'string-equal)))
                    (find "Ctrl+Alt+S" wb::*shortcut-rows* :key #'second :test #'string-equal))))
           ;; Daemon-absent cold start, shortcut dispatch, two Workbenches, and final cleanup.
           (let ((app1 (make-instance 'wb:workbench-app))
                 (app2 (make-instance 'wb:workbench-app)))
             (unwind-protect
                  (progn
                    (ui-layout (ui-app-root app1) 0 0 1200 780)
                    (ui-layout (ui-app-root app2) 0 0 1200 780)
                    (check "Ctrl+Alt+S dispatches to built-in :side2 while Ctrl+5 and Ctrl+6 keep glish and Logs"
                      (and (eq :code (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\5) #x04 1)
                           (eq :lisp-shell (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\6) #x04 1)
                           (eq :logs (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\s) #x0c 1)
                           (eq :side2 (wb:workbench-mode app1))))
                    (wb:select-mode app2 :side2)
                    (ui-layout (ui-app-root app1) 0 0 1200 780)
                    (ui-layout (ui-app-root app2) 0 0 1200 780)
                    (wb:workbench-sync app1 nil)
                    (wb:workbench-sync app2 nil)
                    (check "Two Workbenches mount embedded :side2 views cleanly when daemon is absent"
                      (and (string= "OFF" (mc:side2-workbench-badge))
                           (>= (length mc::*mounted-controls*) 2)
                           (not (null (wb::%workbench-mounted-side2-mc app1)))
                           (not (null (wb::%workbench-mounted-side2-mc app2)))
                           (not (eq (wb::%workbench-mounted-side2-mc app1)
                                    (wb::%workbench-mounted-side2-mc app2)))
                           (not (null (ui-find-node (ui-app-root app1) :side2-pop-out))))))
               (app-window-closing app1 nil)
               (app-window-closing app2 nil)))
           (check "Closing both Workbenches retires all mounted embedded Side2 controls"
             (null mc::*mounted-controls*))
           ;; Plugin override + unload restores built-in :side2.
           (unwind-protect
                (progn
                  (plugins:define-generix-plugin :test-side2-override
                    :version "0.1.0"
                    :on-load (lambda ()
                               (wb:define-workbench-mode :side2
                                 :label "Side2 Override"
                                 :order 60
                                 :icon :side2
                                 :key-chord "Ctrl+Alt+S"
                                 :body-builder (lambda (app)
                                                 (declare (ignore app))
                                                 (make-instance 'ui-label :text "Override")))))
                  (let ((override (wb:find-workbench-mode :side2)))
                    (check "Plugin override replaces active :side2 descriptor while keeping built-in backup"
                      (and override
                           (not (eq builtin override))
                           (string= "Side2 Override" (wb:extension-label override))
                           (wb:workbench-builtin-mode-p :side2))))
                  (plugins:unload-generix-plugin :test-side2-override)
                  (check "Unloading an overriding plugin restores the built-in :side2 descriptor"
                    (and (eq builtin (wb:find-workbench-mode :side2))
                         (wb:workbench-builtin-mode-p :side2))))
             (ignore-errors (plugins:unload-generix-plugin :test-side2-override)))
           ;; Plugin skip-registration + tracked-ownership reload/unload preserves built-in :side2.
           (let ((owned nil))
             (unwind-protect
                  (flet ((install-coexist ()
                           (plugins:define-generix-plugin :test-personal-coexist
                             :version "0.2.0"
                             :on-load (lambda ()
                                        (setf owned nil)
                                        (unless (wb:workbench-builtin-mode-p :side2)
                                          (wb:define-workbench-mode :side2 :label "Fallback Side2" :order 60)
                                          (pushnew :side2 owned :test #'eq))
                                        (wb:define-workbench-mode :test-fleet
                                          :label "Fleet"
                                          :order 70
                                          :icon :fleet
                                          :key-chord "Ctrl+Alt+Y"
                                          :body-builder (lambda (app)
                                                          (declare (ignore app))
                                                          (make-instance 'ui-label :text "Fleet")))
                                        (pushnew :test-fleet owned :test #'eq)
                                        (wb:refresh-workbench-extensions))
                             :on-unload (lambda ()
                                          (let ((mine (shiftf owned nil)))
                                            (dolist (id mine)
                                              (wb:remove-workbench-mode id)))
                                          (wb:refresh-workbench-extensions)))))
                    (install-coexist)
                    (let* ((modes (wb:list-workbench-modes))
                           (chords (remove nil (mapcar #'wb::extension-key-chord modes))))
                      (check "Coexisting plugin skips built-in :side2, mounts Fleet, and keeps zero chord collisions"
                        (and (eq builtin (wb:find-workbench-mode :side2))
                             (equal owned '(:test-fleet))
                             (wb:find-workbench-mode :test-fleet)
                             (= (length chords) (length (remove-duplicates chords :test #'string-equal))))))
                    ;; Reload redefinition cycle
                    (install-coexist)
                    (check "Reloading coexisting plugin keeps built-in :side2 untouched and Fleet live"
                      (and (eq builtin (wb:find-workbench-mode :side2))
                           (wb:find-workbench-mode :test-fleet)))
                    ;; Unload removes only plugin-owned Fleet, never built-in :side2
                    (plugins:unload-generix-plugin :test-personal-coexist)
                    (check "Unloading coexisting plugin removes Fleet and does NOT delete built-in :side2"
                      (and (null (wb:find-workbench-mode :test-fleet))
                           (eq builtin (wb:find-workbench-mode :side2))
                           (wb:workbench-builtin-mode-p :side2)
                           (null owned))))
               (ignore-errors (plugins:unload-generix-plugin :test-personal-coexist))
               (when (wb:find-workbench-mode :test-fleet)
                 (wb:remove-workbench-mode :test-fleet)))))
      (setf mc:*side2-auto-connect* orig-auto))))

(defun builtin-workbench-live-integration-tests ()
  "Exercise built-in :SIDE2 Workbench mode with a live mock daemon: badge polling, jump/marginalia, pop-out, focus, approvals, and cleanup."
  (let* ((sock (socket-path "wb-builtin-live"))
         (m (mock-start sock 7 707))
         (ep nil)
         (wb-win nil)
         (mc-win nil))
    (unwind-protect
         (progn
           (setf ep (side2-connect :socket-path sock :name "wb-live"))
           (wait-until "wb-live mock connected"
             (lambda () (and (side2-poll) (eq :connected (endpoint-state ep)))))
           (setf wb-win (invoke-command 'wb:toggle-super-workbench nil))
           (pump 4)
           (let ((wb-app (and wb-win (native-window-app wb-win))))
             (check "Super-Workbench opens and switches to built-in :side2 mode on live mock"
               (and wb-win wb-app
                    (wb:select-mode wb-app :side2)
                    (eq :side2 (wb:workbench-mode wb-app))))
             (pump 6)
             (let ((emb-mc (wb::%workbench-mounted-side2-mc wb-app))
                   (jump-mc (wb::%find-side2-mc-app wb-app)))
               (check "Workbench jump and marginalia resolve the mounted embedded Side2 Mission Control"
                 (and emb-mc
                      (eq emb-mc jump-mc)
                      (eq emb-mc (wb::%open-side2-workspace wb-app))
                      (integerp (mc:side2-marginalia-signature emb-mc))
                      (listp (mc:side2-current-marginalia-context emb-mc))))
               ;; Badge updates through 1 RUN -> 1 BLK on live mock transitions
               (let* ((d (first (side2-daemons)))
                      (term (first (side2-daemon-terminals d)))
                      (tid (and term (side2-object-id term))))
                 (mock-set-agent m tid +working+ "claude" "Editing workbench" "hook")
                 (wait-until "badge sees working agent"
                   (lambda ()
                     (side2-poll)
                     (wb:workbench-sync wb-app nil)
                     (string= "1 RUN" (mc:side2-workbench-badge))))
                 (let ((pid (mock-open-prompt m tid "Approve workbench patch?"
                                              (format nil "Approve~%Skip"))))
                   (mock-set-agent m tid +blocked+ "claude" "Approve change?" "prompt")
                   (wait-until "badge sees blocked agent and prompt"
                     (lambda ()
                       (side2-poll)
                       (wb:workbench-sync wb-app nil)
                       (and (string= "1 BLK" (mc:side2-workbench-badge))
                            (find pid (side2-daemon-prompts d) :key #'side2-object-id))))
                   (check "Built-in :side2 badge polls live agent transitions (1 RUN -> 1 BLK) into rail"
                     (and (string= "1 BLK" (mc:side2-workbench-badge))
                          (search "1 BLK" (ui-label-text (wb::widget wb-app :rail-side2)))))
                   ;; Pop-out opens standalone Mission Control alongside embedded Workbench view
                   (let ((pop-btn (ui-find-node (ui-app-root wb-app) :side2-pop-out)))
                     (check "Header DETACH button pops out standalone Mission Control while keeping embedded view"
                       (and pop-btn
                            (progn (setf mc-win (mc::%pop-out-side2-mission-control))
                                   (pump 4)
                                   (and mc-win (native-window-live-p mc-win)
                                        (eq emb-mc (wb::%workbench-mounted-side2-mc wb-app)))))))
                   ;; Terminal focus toggle on embedded view
                   (check "Focus mode toggles cleanly on built-in embedded :side2 view"
                     (and (not (mc:side2-terminal-focused-p emb-mc))
                          (mc:toggle-side2-terminal-focus emb-mc)
                          (mc:side2-terminal-focused-p emb-mc)
                          (not (mc:toggle-side2-terminal-focus emb-mc))))
                   ;; Answer pending approval prompt from live daemon model
                   (let ((p (find pid (side2-daemon-prompts d) :key #'side2-object-id)))
                     (invoke-command 'side2-answer-prompt p 0)
                     (wait-until "prompt answered"
                       (lambda ()
                         (side2-poll)
                         (plusp (mock-counter m +prompt-answers+))))
                     (check "Prompt approval succeeds with built-in :side2 Workbench mode active"
                       (plusp (mock-counter m +prompt-answers+)))
                     (dismiss-notification :all)
                     (pump 6)
                     (let ((*mock* m)
                           (*endpoint* ep))
                       (idle-allocation-test "Built-in :side2 Workbench mode + pop-out open"))))))))
      (when (and mc-win (native-window-live-p mc-win))
        (ignore-errors (window-close-request mc-win (session-engine *session*))))
      (when (and wb-win (native-window-live-p wb-win))
        (ignore-errors (window-close-request wb-win (session-engine *session*))))
      (pump 4)
      (ignore-errors (side2-disconnect-all))
      (ignore-errors (mock-stop m))
      (dismiss-notification :all)
      (pump 2))
    (check "Live Workbench + pop-out teardown leaves zero lingering mounted Side2 controls"
      (null mc::*mounted-controls*))))

;;; ---------------------------------------------------------------------------
;;; Phase 2.3: Thin C ABI Grid/Painter Adapter, Opt-In cl-side2 Backend,
;;; Dual-Run Parity & Zero-Alloc Benchmarks
;;; ---------------------------------------------------------------------------

(defun %make-test-term-view-sap (width height &key (fg #xE2E8F0) (bg #x11171F) (cursor #xF59E0B)
                                                   (focused t))
  "Allocate and populate a 160-byte gx_term_view + 16-byte out_rect off-heap buffer."
  (let* ((buf (sb-alien:make-alien (sb-alien:unsigned 8) 176))
         (sap (sb-alien:alien-sap buf))
         (face (or (car (last (mc::terminal-fonts)))
                   (list nil nil 8 16 12)))
         (font-sap (first face))
         (bold-sap (or (second face) font-sap))
         (cell-w (third face))
         (cell-h (fourth face))
         (ascent (fifth face))
         (draw-addr (if font-sap
                        (or (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped") 0)
                        0)))
    (dotimes (i 176) (setf (sb-sys:sap-ref-8 sap i) 0))
    (setf (sb-sys:sap-ref-64 sap 0) (if font-sap (sb-sys:sap-int font-sap) 0)
          (sb-sys:sap-ref-64 sap 8) (if bold-sap (sb-sys:sap-int bold-sap) 0)
          (sb-sys:sap-ref-64 sap 16) draw-addr
          (sb-sys:signed-sap-ref-32 sap 24) 0
          (sb-sys:signed-sap-ref-32 sap 28) 0
          (sb-sys:signed-sap-ref-32 sap 32) 0
          (sb-sys:signed-sap-ref-32 sap 36) 0
          (sb-sys:signed-sap-ref-32 sap 40) width
          (sb-sys:signed-sap-ref-32 sap 44) height
          (sb-sys:signed-sap-ref-32 sap 48) 0
          (sb-sys:signed-sap-ref-32 sap 52) 0
          (sb-sys:signed-sap-ref-32 sap 56) width
          (sb-sys:signed-sap-ref-32 sap 60) height
          (sb-sys:signed-sap-ref-32 sap 64) cell-w
          (sb-sys:signed-sap-ref-32 sap 68) cell-h
          (sb-sys:signed-sap-ref-32 sap 72) ascent
          (sb-sys:sap-ref-32 sap 76) (if focused 1 0)
          (sb-sys:sap-ref-32 sap 80) fg
          (sb-sys:sap-ref-32 sap 84) bg
          (sb-sys:sap-ref-32 sap 88) cursor)
    (let ((ansi #(#x1E293B #xEF4444 #x22C55E #xEAB308 #x3B82F6 #xA855F7 #x06B6D4 #xE2E8F0
                  #x64748B #xF87171 #x4ADE80 #xFACC15 #x60A5FA #xC084FC #x22D3EE #xF8FAFC)))
      (dotimes (i 16)
        (setf (sb-sys:sap-ref-32 sap (+ 92 (* i 4))) (svref ansi i))))
    (values buf sap)))

(defun %canvases-pixel-equal-p (c1 c2)
  (and (= (canvas-width c1) (canvas-width c2))
       (= (canvas-height c1) (canvas-height c2))
       (let ((s1 (canvas-sap c1))
             (s2 (canvas-sap c2))
             (n (* (canvas-width c1) (canvas-height c1))))
         (loop for i below n
               always (= (sb-sys:sap-ref-32 s1 (* i 4))
                         (sb-sys:sap-ref-32 s2 (* i 4)))))))

(defun side2-grid-cabi-tests ()
  "Verify thin versioned C ABI grid/painter adapter (libgenerix_side2_grid.so):
S2F2 snapshot/diff/repeat/wide/combining/bounds rejection, per-view damage isolation,
pixel-for-pixel painting, and 0 B steady-state allocation across 1,024 frames."
  (check "libgenerix_side2_grid.so loads and reports SIDE2_GRID_CABI_VERSION = 1"
    (and (side2-grid-cabi-available-p)
         (= +side2-grid-cabi-expected-version+ (side2-grid-cabi-version))))
  #+generix-cl-side2
  (let* ((grid (side2-grid-create 40 12))
         (c1 (make-rgba-canvas 640 384))
         (c2 (make-rgba-canvas 640 384)))
    (canvas-fill-rect c1 0 0 640 384 #x11171FFF)
    (canvas-fill-rect c2 0 0 640 384 #x11171FFF)
    (multiple-value-bind (vbuf vsap) (%make-test-term-view-sap 640 384)
      (unwind-protect
           (let* ((s2f2-snap
                    (cl-side2:encode-s2f2-frame
                     :snapshot t :cols 40 :rows 12 :cursor-x 4 :cursor-y 1
                     :cursor-visible t :cursor-style 1 :session-id 42 :generation 10
                     :dirty-rows
                     (list
                      (cons 0 (list (list :fg-tag 1 :fg-r 196 :bg-tag 2 :bg-r 10 :bg-g 20 :bg-b 30
                                          :attrs 1 :underline 1 :text "Hello")
                                    (list :bg-tag 2 :bg-r 40 :bg-g 50 :bg-b 60 :repeat 5)
                                    (list :text "World")))
                      (cons 1 (list (list :text "$ ls")))
                      (cons 2 (list (list :wide 1 :text (string (code-char #x6F22)))
                                    (list :text (format nil "e~Cx" (code-char #x301))))))))
                  (rc-snap (side2-grid-apply-s2f2 grid s2f2-snap)))
             (check "S2F2 snapshot decodes into native grid with dims, generation, repeat runs, wide & combining UTF-8"
               (multiple-value-bind (gc gr) (side2-grid-dims grid)
                 (multiple-value-bind (cp0 fg0 bg0 attrs0) (side2-grid-read-cell grid 0 0)
                   (multiple-value-bind (cp-sp fg-sp bg-sp attrs-sp) (side2-grid-read-cell grid 0 7)
                     (declare (ignore fg-sp attrs-sp))
                     (multiple-value-bind (cp-w fg-w bg-w attrs-w) (side2-grid-read-cell grid 2 0)
                       (declare (ignore fg-w bg-w))
                       (and (zerop rc-snap)
                            (= gc 40) (= gr 12)
                            (= 42 (side2-grid-session-id grid))
                            (= 10 (side2-grid-generation grid))
                            (= cp0 (char-code #\H))
                            (equal fg0 '(:palette . 196))
                            (equal bg0 '(:rgb . #x0A141E))
                            (equal attrs0 '(:bold :underline))
                            (= cp-sp 32)
                            (equal bg-sp '(:rgb . #x28323C))
                            (string= "Hello     World" (side2-grid-read-text grid 0))
                            (string= "$ ls" (side2-grid-read-text grid 1))
                            (= cp-w #x6F22)
                            (equal attrs-w '(:wide))
                            (= (char-code #\x) (side2-grid-read-cell grid 2 3))
                            (string= (format nil "~Ce~Cx" (code-char #x6F22) (code-char #x301))
                                     (side2-grid-read-text grid 2))))))))
             ;; Bounds & corrupt frame rejection BEFORE mutating grid!
             (let* ((short-buf (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
                    (bad-magic (copy-seq s2f2-snap))
                    (bad-dims (copy-seq s2f2-snap))
                    (bad-row-y (copy-seq s2f2-snap))
                    (trunc-buf (subseq s2f2-snap 0 (- (length s2f2-snap) 3)))
                    (bad-utf8 (cl-side2:encode-s2f2-frame
                               :snapshot nil :cols 40 :rows 12 :session-id 42 :generation 99
                               :dirty-rows (list (cons 0 (list (list :text "ABCD")))))))
               (setf (aref bad-magic 3) #x31) ; S2F1
               (setf (aref bad-dims 6) 0 (aref bad-dims 7) 0) ; cols = 0
               (setf (aref bad-row-y 32) 99 (aref bad-row-y 33) 0) ; row_y = 99 >= 12
               ;; Corrupt last 2 UTF-8 bytes of bad-utf8 payload to invalid sequence #xFF #xFE
               (setf (aref bad-utf8 (- (length bad-utf8) 2)) #xFF
                     (aref bad-utf8 (- (length bad-utf8) 1)) #xFE)
               (check "Corrupt, truncated, out-of-bounds, and invalid-UTF-8 S2F2 frames are rejected without mutating grid"
                 (and (< (side2-grid-apply-s2f2 grid short-buf) 0)
                      (< (side2-grid-apply-s2f2 grid bad-magic) 0)
                      (< (side2-grid-apply-s2f2 grid bad-dims) 0)
                      (< (side2-grid-apply-s2f2 grid bad-row-y) 0)
                      (< (side2-grid-apply-s2f2 grid trunc-buf) 0)
                      (< (side2-grid-apply-s2f2 grid bad-utf8) 0)
                      (= 10 (side2-grid-generation grid))
                      (string= "Hello     World" (side2-grid-read-text grid 0)))))
             ;; Per-view damage isolation: view 1 (Workbench) vs view 2 (pop-out)
             (let* ((vaddr (sb-sys:sap-int vsap))
                    (raddr (+ vaddr 160))
                    (p1 (side2-grid-paint grid 1 (sb-sys:sap-int (canvas-sap c1)) 640 384 vaddr nil raddr))
                    (d1-after-p1 (side2-grid-dirty-count grid 1))
                    (d2-after-p1 (side2-grid-dirty-count grid 2))
                    (p2 (side2-grid-paint grid 2 (sb-sys:sap-int (canvas-sap c2)) 640 384 vaddr nil raddr))
                    (d2-after-p2 (side2-grid-dirty-count grid 2)))
               (check "Per-view damage isolation: painting view 1 clears view 1 without stealing view 2's dirty rows; pixels match 100%"
                 (and (= p1 12) (= d1-after-p1 0)
                      (= d2-after-p1 12)
                      (= p2 12) (= d2-after-p2 0)
                      (%canvases-pixel-equal-p c1 c2)))
               ;; Single-row dirty diff updates ONLY row 1 on BOTH views independently
               (let* ((s2f2-diff
                        (cl-side2:encode-s2f2-frame
                         :snapshot nil :cols 40 :rows 12 :cursor-x 10 :cursor-y 1
                         :cursor-visible t :cursor-style 1 :session-id 42 :generation 11
                         :dirty-rows (list (cons 1 (list (list :text "$ ls -la"))))))
                      (rc-diff (side2-grid-apply-s2f2 grid s2f2-diff))
                      (d1-before (side2-grid-dirty-count grid 1))
                      (d2-before (side2-grid-dirty-count grid 2))
                      (p1-diff (side2-grid-paint grid 1 (sb-sys:sap-int (canvas-sap c1)) 640 384 vaddr nil raddr))
                      (d1-mid (side2-grid-dirty-count grid 1))
                      (d2-mid (side2-grid-dirty-count grid 2))
                      (p2-diff (side2-grid-paint grid 2 (sb-sys:sap-int (canvas-sap c2)) 640 384 vaddr nil raddr))
                      (d2-end (side2-grid-dirty-count grid 2)))
                 (check "Incremental S2F2 diff marks 1 dirty row per view; view 1 and view 2 paint independently with pixel parity"
                   (and (zerop rc-diff)
                        (= 11 (side2-grid-generation grid))
                        (string= "Hello     World" (side2-grid-read-text grid 0))
                        (string= "$ ls -la" (side2-grid-read-text grid 1))
                        (= d1-before 1) (= d2-before 1)
                        (= p1-diff 1) (= d1-mid 0) (= d2-mid 1)
                        (= p2-diff 1) (= d2-end 0)
                        (%canvases-pixel-equal-p c1 c2)))
                 ;; Release view 2 cleanly
                 (check "side2-grid-release-view releases closed pop-out view slot cleanly"
                   (zerop (side2-grid-release-view grid 2)))
                 ;; Zero-allocation steady-state benchmark: 1,024 S2F2 apply + paint frames!
                 (let ((px-addr (sb-sys:sap-int (canvas-sap c1)))
                       (n-frames 1024)
                       (s2f2-len (length s2f2-diff)))
                   ;; Warm up once
                   (side2-grid-apply-s2f2 grid s2f2-diff s2f2-len)
                   (side2-grid-paint grid 1 px-addr 640 384 vaddr nil raddr)
                   (sb-ext:gc :full t)
                   (let* ((t0 (get-internal-real-time))
                          (b0 (sb-ext:get-bytes-consed)))
                     (dotimes (i n-frames)
                       (side2-grid-apply-s2f2 grid s2f2-diff s2f2-len)
                       (side2-grid-paint grid 1 px-addr 640 384 vaddr nil raddr))
                     (let* ((bytes (- (sb-ext:get-bytes-consed) b0))
                            (dt-ms (/ (* 1000.0d0 (- (get-internal-real-time) t0))
                                      internal-time-units-per-second))
                            (us-per-frame (/ (* dt-ms 1000.0d0) n-frames)))
                       (format t "~&[BENCH] S2F2 apply+paint (~D frames): ~D B consed, ~,2F ms total (~,2F us/frame)~%"
                               n-frames bytes dt-ms us-per-frame)
                       (check (format nil "1024 steady-state S2F2 apply+paint frames allocate 0 B in Lisp (actual: ~D B)" bytes)
                         (zerop bytes))))))))
        (sb-alien:free-alien vbuf)
        (destroy-rgba-canvas c1)
        (destroy-rgba-canvas c2)
        (side2-grid-destroy grid)))))

(defun side2-cl-backend-parity-and-lifecycle-tests ()
  "Verify opt-in :CL-SIDE2 backend selection, dual-run read-only parity against :SHIM mock daemon,
object identity across refreshes, side2.v2 lifecycle events, TranscriptStream RUNNING->DONE upserts,
and 0 B across 4,096 idle session-step calls with :CL-SIDE2 active."
  (check "Backend switch defaults to :SHIM and supports dynamic :CL-SIDE2 selection"
    (and (eq :shim (side2-active-backend))
         (let ((*side2-backend* :cl-side2))
           (eq :cl-side2 (side2-active-backend)))
         (side2-cl-backend-available-p)))
  #+generix-cl-side2
  (let* ((shim-sock (socket-path "dual-parity-shim"))
         (m (mock-start shim-sock 7 909))
         (shim-ep nil)
         (tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+ :auto-open-p t))
         (cl-ep nil)
         (mc-win nil))
    (unwind-protect
         (progn
           ;; 1. Start :SHIM mock daemon and wait for sync
           (setf shim-ep (side2-connect :socket-path shim-sock :name "parity-shim" :backend :shim))
           (wait-until "parity-shim connected"
             (lambda ()
               (side2-poll)
               (and (eq :connected (endpoint-state shim-ep))
                    (endpoint-synced-p shim-ep))))
           (let* ((sd (endpoint-daemon shim-ep))
                  (sterm (first (side2-daemon-terminals sd)))
                  (sid (side2-object-id sterm)))
             (mock-set-agent m sid +working+ "claude" "Running parity check" "hook")
             (let ((pid (mock-open-prompt m sid "Approve parity test?" (format nil "Yes~%No"))))
               (wait-until "parity-shim sees working agent and prompt"
                 (lambda ()
                   (side2-poll)
                   (and (eq :working (side2-agent-state (side2-terminal-agent sterm)))
                        (find pid (side2-daemon-prompts sd) :key #'side2-object-id))))
               ;; 2. Connect :CL-SIDE2 mock-transport fed equivalent side2.v2 Welcome JSON!
               (setf cl-ep (side2-connect :name "parity-cl" :backend :cl-side2 :transport tr))
               (let* ((shim-snap (side2-daemon-parity-snapshot sd))
                      (sp-list (getf shim-snap :spaces))
                      (tm-list (getf shim-snap :terminals))
                      (pr-list (getf shim-snap :prompts))
                      (tabs-vec
                        (coerce
                         (loop for sp in sp-list
                               append (loop for tb in (getf sp :tabs)
                                            collect (cl-side2:jhash
                                                     "tab_id" (format nil "~D" (getf tb :id))
                                                     "space_id" (format nil "~D" (getf sp :id))
                                                     "title" (getf tb :title)
                                                     "pinned" (if (getf tb :pinned) :true :false)
                                                     "panes" (coerce
                                                              (loop for psid in (getf tb :pane-sids)
                                                                    collect (cl-side2:jhash
                                                                             "kind" "terminal"
                                                                             "session_id" (format nil "~D" psid)))
                                                              'vector))))
                         'vector))
                      (spaces-vec
                        (coerce
                         (loop for sp in sp-list
                               collect (cl-side2:jhash
                                        "space_id" (format nil "~D" (getf sp :id))
                                        "name" (getf sp :name)
                                        "cwd" (getf sp :cwd)
                                        "active_tab_id" (format nil "~D" (getf sp :active-tab-id))
                                        "tab_order" (coerce
                                                     (loop for tb in (getf sp :tabs)
                                                           collect (format nil "~D" (getf tb :id)))
                                                     'vector)))
                         'vector))
                      (terms-vec
                        (coerce
                         (loop for tm in tm-list
                               collect (cl-side2:jhash
                                        "session_id" (format nil "~D" (getf tm :id))
                                        "cols" (getf tm :cols)
                                        "rows" (getf tm :rows)
                                        "alive" (if (getf tm :alive) :true :false)
                                        "exit_status" (getf tm :exit-status)
                                        "attention" (if (getf tm :attention) :true :false)
                                        "unread" (if (getf tm :unread) :true :false)
                                        "agent" (cl-side2:jhash
                                                 "harness" (getf tm :agent-harness)
                                                 "state" (string-downcase (symbol-name (getf tm :agent-state)))
                                                 "detail" (getf tm :agent-detail))))
                         'vector))
                      (qs-vec
                        (coerce
                         (loop for pr in pr-list
                               collect (cl-side2:jhash
                                        "prompt_id" (format nil "~D" (getf pr :id))
                                        "prompt_epoch" (format nil "~D" (getf pr :epoch))
                                        "session_id" (format nil "~D" (getf pr :session-id))
                                        "question" (getf pr :question)
                                        "options" (coerce (getf pr :options) 'vector)))
                         'vector))
                      (welcome-json
                        (cl-side2:json-stringify
                         (cl-side2:jhash
                          "type" "welcome"
                          "protocol" cl-side2:+ws-subprotocol-v2+
                          "peer_id" "parity-local"
                          "daemon_id" "9909"
                          "boot_id" "boot-9909"
                          "epoch" "1"
                          "cursor" "10"
                          "active_space_id" (format nil "~D" (getf shim-snap :active-space-id))
                          "spaces" spaces-vec
                          "tabs" tabs-vec
                          "terminals" terms-vec
                          "questions" qs-vec))))
                 (cl-side2:mock-transport-inject-text tr welcome-json)
                 (side2-poll)
                 (let* ((cd (endpoint-daemon cl-ep))
                        (cl-snap (side2-daemon-parity-snapshot cd)))
                   (unless (equal shim-snap cl-snap)
                     (format t "~&[DEBUG] shim-snap=~S~%[DEBUG] cl-snap=~S~%" shim-snap cl-snap))
                   (check "Dual-run read-only parity: :SHIM and :CL-SIDE2 project identical spaces, tabs, sessions, statuses & prompts"
                     (and (eq :connected (endpoint-state cl-ep))
                          (endpoint-synced-p cl-ep)
                          (equal shim-snap cl-snap)))
                   ;; 3. Object identity preserved across workspace.updated refresh!
                   (let* ((sp-before (first (side2-daemon-spaces cd)))
                          (tb-before (first (side2-space-tabs sp-before)))
                          (tm-before (first (side2-daemon-terminals cd))))
                     (cl-side2:mock-transport-inject-text
                      tr (cl-side2:json-stringify
                          (cl-side2:jhash "type" "event" "event" "workspace.updated"
                                          "epoch" "1" "cursor" "11"
                                          "data" (cl-side2:jhash "workspace_rev" "2"
                                                                 "active_space_id" (format nil "~D" (getf shim-snap :active-space-id))
                                                                 "spaces" spaces-vec
                                                                 "tabs" tabs-vec))))
                     (side2-poll)
                     (check "cl-side2 backend preserves space, tab, and terminal EQ identity across workspace.updated refreshes"
                       (and (eq sp-before (first (side2-daemon-spaces cd)))
                            (eq tb-before (first (side2-space-tabs sp-before)))
                            (eq tm-before (first (side2-daemon-terminals cd)))
                            (= 2 (side2-daemon-workspace-rev cd))
                            (side2-tab-editable-p tb-before)
                            (= (length (side2-tab-panes tb-before)) (length (side2-tab-shells tb-before)))))
                     ;; 3b. :CL-SIDE2 flat shell RPCs: side2-add-shell -> "tab.add_shell", side2-select-shell -> "tab.select_shell"
                     (let* ((sent-before (length (cl-side2:mock-transport-sent-messages tr)))
                            (pane2 (second (side2-tab-panes tb-before)))
                            (add-reply nil)
                            (sel-reply nil))
                       (side2-add-shell tb-before :template "claude" :cwd "/home/dev/generix"
                                                  :continuation (lambda (r p) (setf add-reply (list r p))))
                       (when pane2
                         (side2-select-shell pane2 :select-tab t
                                                   :continuation (lambda (r p) (setf sel-reply (list r p)))))
                       (let* ((sent-new (loop for msg in (subseq (cl-side2:mock-transport-sent-messages tr) sent-before)
                                              when (eq (car msg) :text) collect (cdr msg)))
                              (parsed (mapcar #'cl-side2:json-parse sent-new))
                              (add-req (find "tab.add_shell" parsed
                                             :key (lambda (ht) (gethash "type" ht)) :test #'equal))
                              (sel-req (find "tab.select_shell" parsed
                                             :key (lambda (ht) (gethash "type" ht)) :test #'equal)))
                         (when add-req
                           (cl-side2:mock-transport-inject-text
                            tr (cl-side2:json-stringify
                                (cl-side2:jhash "type" "response" "ok" :true "id" (gethash "id" add-req)))))
                         (when sel-req
                           (cl-side2:mock-transport-inject-text
                            tr (cl-side2:json-stringify
                                (cl-side2:jhash "type" "response" "ok" :true "id" (gethash "id" sel-req)
                                                "result" (cl-side2:jhash "tab_id" (format nil "~D" (side2-object-id tb-before))
                                                                         "active_shell_index" 1)))))
                         (side2-poll)
                         (check ":CL-SIDE2 backend sends tab.add_shell and tab.select_shell RPCs and updates active shell"
                           (and add-req
                                (equal "claude" (gethash "name" add-req))
                                (equal "/home/dev/generix" (gethash "cwd" add-req))
                                (eq tb-before (first add-reply))
                                (null (second add-reply))
                                (or (null pane2)
                                    (and sel-req
                                         (eql 1 (gethash "index" sel-req))
                                         (eq tb-before (first sel-reply))
                                         (= 1 (side2-tab-active-leaf tb-before))
                                         (side2-pane-active-p pane2))))))))
                   ;; 4. side2.v2 lifecycle events: created -> detached -> exited -> removed
                    (cl-side2:mock-transport-inject-text
                     tr (cl-side2:json-stringify
                         (cl-side2:jhash "type" "event" "event" "terminal.created" "epoch" "1" "cursor" "12"
                                         "data" (cl-side2:jhash "session_id" "777" "cols" 80 "rows" 24
                                                                "alive" :true "harness" "codex" "state" "idle"))))
                   (side2-poll)
                   (let ((t777 (side2-find-terminal cd 777)))
                     (check "terminal.created interns an active terminal with lifecycle :ACTIVE"
                       (and t777 (side2-terminal-alive-p t777) (eq :active (side2-terminal-lifecycle t777))))
                     (cl-side2:mock-transport-inject-text
                      tr (cl-side2:json-stringify
                          (cl-side2:jhash "type" "event" "event" "terminal.detached" "epoch" "1" "cursor" "13"
                                          "data" (cl-side2:jhash "session_id" "777"))))
                     (side2-poll)
                     (check "terminal.detached keeps terminal in daemon list with lifecycle :DETACHED"
                       (and (eq t777 (side2-find-terminal cd 777))
                            (eq :detached (side2-terminal-lifecycle t777))))
                     (cl-side2:mock-transport-inject-text
                      tr (cl-side2:json-stringify
                          (cl-side2:jhash "type" "event" "event" "terminal.exited" "epoch" "1" "cursor" "14"
                                          "data" (cl-side2:jhash "session_id" "777" "alive" :false "exit_status" 0))))
                     (side2-poll)
                     (check "terminal.exited preserves retained session with alive=NIL, exit_status=0, lifecycle :EXITED"
                       (and (eq t777 (side2-find-terminal cd 777))
                            (not (side2-terminal-alive-p t777))
                            (zerop (side2-terminal-exit-status t777))
                            (eq :exited (side2-terminal-lifecycle t777))
                            (eq :exited (side2-agent-state (side2-terminal-agent t777)))))
                     (cl-side2:mock-transport-inject-text
                      tr (cl-side2:json-stringify
                          (cl-side2:jhash "type" "event" "event" "terminal.removed" "epoch" "1" "cursor" "15"
                                          "data" (cl-side2:jhash "session_id" "777"))))
                     (side2-poll)
                     (check "terminal.removed tombstones and removes session from daemon terminals"
                       (and (null (side2-find-terminal cd 777))
                            (eq :removed (side2-terminal-lifecycle t777)))))
                   ;; 5. Attach terminal + S2F2 binary frame over cl-side2 transport + TranscriptStream RUNNING->DONE
                   (let* ((cterm (first (side2-daemon-terminals cd)))
                          (csid (side2-object-id cterm)))
                     (check "cl-side2 attach-terminal sends observer attach with binary_frames=true"
                       (side2-attach-terminal cterm))
                     (let ((bin-frame (cl-side2:encode-s2f2-frame
                                       :snapshot t :cols 80 :rows 24 :cursor-x 2 :cursor-y 0
                                       :session-id csid :generation 5
                                       :dirty-rows (list (cons 0 (list (list :text "cl-side2 live!")))))))
                       (cl-side2:mock-transport-inject-binary tr bin-frame)
                       (side2-poll)
                       (check "S2F2 binary WS frame routes directly into native C ABI grid with matching text & geometry"
                         (multiple-value-bind (gc gr gstate) (side2-terminal-geometry cterm)
                           (and (= gc 80) (= gr 24) (= gstate 2)
                                (= 1 (side2-terminal-frames cterm))
                                (string= "cl-side2 live!" (side2-terminal-row-text cterm 0))))))
                     ;; TranscriptStream monotonic rev upsert RUNNING -> DONE in side2-chat-ui!
                     (setf mc-win (invoke-command 'open-side2-mission-control nil))
                     (pump 4)
                     (let ((mc-app (and mc-win (native-window-app mc-win))))
                       (cl-side2:mock-transport-inject-text
                        tr (cl-side2:json-stringify
                            (cl-side2:jhash
                             "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "20"
                             "data" (cl-side2:jhash
                                     "session_id" (format nil "~D" csid)
                                     "epoch" "1" "change_cursor" "20"
                                     "entries" (vector
                                                (cl-side2:jhash "uid" "u1" "display_pos" 1 "rev" 1
                                                                "role" "user" "status" "complete"
                                                                "text" "Run unit tests")
                                                (cl-side2:jhash "uid" "t1" "display_pos" 2 "rev" 1
                                                                "role" "tool" "kind" "tool" "status" "running"
                                                                "tool_name" "run_command" "detail" "make test"
                                                                "text" ""))))))
                       (side2-poll)
                       (mc::clear-moshi-chat-messages mc-app)
                       (mc:apply-transcript-stream-entries mc-app (side2-terminal-transcript-entries cterm))
                       (let* ((msgs1 (mc::chat-messages-data mc-app))
                              (tool1 (second msgs1)))
                         (check "TranscriptStream rev=1 projects user message and RUNNING tool card into chat-ui"
                           (and (= 2 (length msgs1))
                                (eq :user (mc::chat-message-role (first msgs1)))
                                (eq :tool (mc::chat-message-role tool1))
                                (eq :running (mc::chat-message-status tool1))
                                (= 1 (mc::chat-message-rev tool1))
                                (null (mc::chat-message-tool-output tool1))))
                         ;; Now deliver rev=2 DONE update!
                         (cl-side2:mock-transport-inject-text
                          tr (cl-side2:json-stringify
                              (cl-side2:jhash
                               "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "21"
                               "data" (cl-side2:jhash
                                       "session_id" (format nil "~D" csid)
                                       "epoch" "1" "change_cursor" "21"
                                       "entries" (vector
                                                  (cl-side2:jhash "uid" "t1" "display_pos" 2 "rev" 2
                                                                  "role" "tool" "kind" "tool" "status" "complete"
                                                                  "tool_name" "run_command" "detail" "make test"
                                                                  "text" "All checks passed" "exit_code" 0))))))
                         (side2-poll)
                         (mc:apply-transcript-stream-entries mc-app (side2-terminal-transcript-entries cterm))
                         ;; Deliver stale delayed rev=1 — must NOT overwrite rev=2!
                         (mc:apply-transcript-stream-entries
                          mc-app (list (list :uid "t1" :rev 1 :role "tool" :status "running"
                                             :tool-name "run_command" :detail "make test" :text "")))
                         (check "TranscriptStream RUNNING->DONE revises tool entry in place (EQ) and ignores stale rev=1"
                           (and (= 2 (length (mc::chat-messages-data mc-app)))
                                (eq tool1 (second (mc::chat-messages-data mc-app)))
                                (= 2 (mc::chat-message-rev tool1))
                                (eq :complete (mc::chat-message-status tool1))
                                (string= "All checks passed" (mc::chat-message-tool-output tool1))
                                (not (mc::chat-message-tool-error-p tool1))))))
                     ;; 6. Strict 0 B idle allocation gate with :CL-SIDE2 backend active!
                     ;; Disconnect :SHIM first so we measure :CL-SIDE2 cleanly on 4,096 idle session-step calls.
                     (side2-disconnect shim-ep)
                     (setf shim-ep nil)
                     (dismiss-notification :all)
                     (pump 40)
                     (sb-ext:gc :full t)
                     (let ((before (sb-ext:get-bytes-consed))
                           (gen (side2-model-generation)))
                       (pump 4096)
                       (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                         (format t "~&[BENCH] cl-side2 backend idle (4096 session-step calls): ~D B consed~%" bytes)
                         (check (format nil ":CL-SIDE2 backend allocates 0 B across 4096 idle session-step calls (actual: ~D B)" bytes)
                           (and (zerop bytes)
                                (= gen (side2-model-generation))
                                (eq :connected (endpoint-state cl-ep))))))))))))
      (when (and mc-win (native-window-live-p mc-win))
        (ignore-errors (window-close-request mc-win (session-engine *session*))))
      (pump 4)
      (when cl-ep (ignore-errors (side2-disconnect cl-ep)))
      (when shim-ep (ignore-errors (side2-disconnect shim-ep)))
      (ignore-errors (mock-stop m))
      (dismiss-notification :all)
      (pump 2))))

;;; ---------------------------------------------------------------------------

(defun cleanup ()
  (ignore-errors (side2-disconnect-all))
  (when *mock* (ignore-errors (mock-stop *mock*)) (setf *mock* nil))
  (dolist (file (directory (format nil "~A/*.*" *directory*))) (ignore-errors (delete-file file)))
  (ignore-errors (sb-posix:rmdir *directory*)))

(with-checks ("Side2 client")
  (cond
    ((not (and (probe-file "build/libgenerix_side2.so") (probe-file "build/libgenerix_side2_mock.so")))
     (when (equal "1" (uiop:getenv "SIDE2_REQUIRE_NATIVE"))
       (check "SIDE2_REQUIRE_NATIVE=1 requires built libgenerix_side2.so and libgenerix_side2_mock.so"
         nil))
     (unless (uiop:getenvp "GENERIX_SIDE2_CAPTURE")
       (builtin-workbench-mode-tests))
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
            (unless capture
              (mock-socket-ownership-test) (lazy-wake-tests) (wire-tests) (workspace-wire-tests) (layout-function-tests) (key-table-tests))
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
                           (terminal-attach-tests) (terminal-paint-tests)
                           (terminal-wake-tests) (terminal-input-tests)
                           (terminal-claim-tests) (terminal-scrollback-tests)
                           (wide-terminal-scrollback-tests)
                           (terminal-session-tests)
                           (terminal-focus-tests)
                           (idle-allocation-test
                            "Terminal tab attached to a live session, focused")
                           (terminal-stream-test)
                           (terminal-font-zoom-tests)
                           (compact-chrome-tests)
                           (master-detail-tests)
                           (terminal-file-jump-tests)
                           (terminal-chat-mode-tests)
                           (chat-agy-and-catchup-tests)
                           (status-dot-tests)
                           (phase4-tests)
                           (close-tests)
                           (side2-polish-live-tests)
                           (side2-moshi-ux-tests)
                           (side2-terminal-rename-protocol-tests)
                           (side2-chat-v3-tests)
                           (side2-add-delete-dialog-tests)
                           (side2-v5-v6-fleet-mesh-tests)
                           (builtin-workbench-live-integration-tests)
                           (side2-grid-cabi-tests)
                           (side2-cl-backend-parity-and-lifecycle-tests))))
                (destroy-desktop-session *session*)))
            (unless capture
              (builtin-workbench-mode-tests)))
       (cleanup)))))
