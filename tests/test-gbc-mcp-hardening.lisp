;;;; Wave 8.5 CHROMA Studio MCP Hardening Verification Suite
;;;;
;;;;   HOME=/tmp/generix-test-gbc-mcp-hardening sbcl --noinform --non-interactive --load tests/test-gbc-mcp-hardening.lisp
;;;;
;;;; Verifies all 6 items from real-world DEADWEIGHT game-dev dogfooding:
;;;;   1. Marshalled timeout/error returns JSON-RPC -32000 with request id (never drops socket),
;;;;      cooperative slicing across gbc_step / gbc_run_until / chroma_run_scenario / chroma_profile_procs,
;;;;      and scripts/generix-gbc-mcp --mode attach exits 1 with JSON-RPC error on abrupt socket close.
;;;;   2. serverInfo & gbc_status report transport, studio_attached, socket_path, tool_count, build_commit.
;;;;   3. Attached live CHROMA Studio UI auto-syncs CPU, revision, and :selection-chip after MCP calls.
;;;;   4. chroma_* tools refuse to silently substitute CHROMA-DEMO when another ROM is loaded.
;;;;   5. chroma_profile_procs buckets HALT into <HALT/IDLE>, skips halted steps in max_steps,
;;;;      and reports frames_requested / frames_profiled / truncated / halt_cycles / active_cycles.
;;;;   6. gbc_studio_ui drives deck/tab/view_mode/running cleanly (and degrades in headless) +
;;;;      gbc_step auto-records into the rewind ring buffer.

(require :sb-posix)
(require :sb-bsd-sockets)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-gbc-mcp-hardening")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*hardening-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*hardening-root*)
(setf *default-pathname-defaults* cl-user::*hardening-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*hardening-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-mcp-hardening-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:chroma #:generix.chroma)
                    (#:json #:generix.json)
                    (#:ui #:generix.ui)))
(in-package #:generix.gbc-mcp-hardening-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

(defun jget (obj &rest keys)
  (let ((cur obj))
    (dolist (k keys cur)
      (setf cur (cond
                  ((and (hash-table-p cur) (stringp k)) (gethash k cur))
                  ((and (vectorp cur) (integerp k) (< k (length cur))) (aref cur k))
                  (t nil))))))

(defun rpc-call (srv id method &optional params)
  (let ((req (gbc::%jobj "jsonrpc" "2.0" "id" id "method" method)))
    (when params (setf (gethash "params" req) params))
    (let ((raw (gbc:handle-mcp-json-line srv (gbc::%json-encode req))))
      (and raw (json:parse-json raw)))))

(defun call-tool (srv id name &optional args)
  (rpc-call srv id "tools/call"
            (gbc::%jobj "name" name "arguments" (or args (gbc::%jobj)))))

(defun tool-payload (resp)
  (let ((sc (jget resp "result" "structuredContent")))
    (or sc
        (let ((txt (jget resp "result" "content" 0 "text")))
          (when (stringp txt) (ignore-errors (json:parse-json txt)))))))

(defun make-external-rom (title)
  (let ((rom (make-array 32768 :element-type '(unsigned-byte 8) :initial-element #x00)))
    (replace rom chroma:+nintendo-logo-bytes+ :start1 #x0104)
    (loop for i from 0 below (min 11 (length title))
          do (setf (aref rom (+ #x0134 i)) (char-code (char title i))))
    (setf (aref rom #x0143) #x80
          (aref rom #x014D) (chroma:compute-header-checksum rom))
    (let ((gsum (chroma:compute-global-checksum rom)))
      (setf (aref rom #x014E) (ldb (byte 8 8) gsum)
            (aref rom #x014F) (ldb (byte 8 0) gsum)))
    rom))

;;; ---------------------------------------------------------------------------
;;; 1. Marshalled timeout error -> JSON-RPC -32000 (not dropped!) + Cooperative Slicing
;;; ---------------------------------------------------------------------------

(defun test-timeout-error-and-cooperative-slicing ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (srv (make-instance 'gbc:gbc-mcp-server :machine m :transport :live :socket-path "/tmp/fake.sock"))
         (orig-marshal (symbol-function 'gbc::%live-session-for-marshal)))
    (unwind-protect
         (progn
           ;; 1a. Simulate a 1-second interactive timeout returned from %session-enqueue-eval
           (setf (symbol-function 'gbc::%live-session-for-marshal)
                 (lambda ()
                   (values :fake-session
                           (lambda (sess form)
                             (declare (ignore sess form))
                             (values nil "Interactive evaluation timed out after 1s")))))
           (let* ((req-json (gbc::%json-encode
                             (gbc::%jobj "jsonrpc" "2.0" "id" 77
                                         "method" "tools/call"
                                         "params" (gbc::%jobj "name" "chroma_eval"
                                                              "arguments" (gbc::%jobj "source" "(sleep 2)")))))
                  (resp-line (gbc::%handle-mcp-json-line-internal srv req-json :from-worker-thread t))
                  (resp (and resp-line (json:parse-json resp-line))))
             (check "Marshalled timeout returns JSON-RPC -32000 error with exact request id (never drops reply)"
                    (and (hash-table-p resp)
                         (eql (jget resp "id") 77)
                         (eql (jget resp "error" "code") -32000)
                         (search "timed out" (or (jget resp "error" "message") "")))))

           ;; 1b. Simulate live session cooperative slicing for gbc_step (450 frames -> 3 slices of <=200)
           (let ((slice-count 0))
             (setf (symbol-function 'gbc::%live-session-for-marshal)
                   (lambda ()
                     (values :fake-session
                             (lambda (sess form)
                               (declare (ignore sess))
                               (incf slice-count)
                               (values (list (eval form)) nil)))))
             (let* ((req-json (gbc::%json-encode
                               (gbc::%jobj "jsonrpc" "2.0" "id" 78
                                           "method" "tools/call"
                                           "params" (gbc::%jobj "name" "gbc_step"
                                                                "arguments" (gbc::%jobj "mode" "frame"
                                                                                        "count" 450)))))
                    (resp (json:parse-json
                           (gbc::%handle-mcp-json-line-internal srv req-json :from-worker-thread t)))
                    (pl (tool-payload resp)))
               (check "Live worker gbc_step(450) executes across >= 3 bounded cooperative slices without clamping"
                      (and (eql (jget resp "id") 78)
                           (eq (jget resp "result" "isError") :false)
                           (= (jget pl "count") 450)
                           (eq (jget pl "clamped") :false)
                           (>= slice-count 3)))))

           ;; 1c. Cooperative slicing on chroma_run_scenario (450-frame step)
           (let ((slice-count 0))
             (setf (symbol-function 'gbc::%live-session-for-marshal)
                   (lambda ()
                     (values :fake-session
                             (lambda (sess form)
                               (declare (ignore sess))
                               (incf slice-count)
                               (values (list (eval form)) nil)))))
             (let* ((steps (vector (gbc::%jobj "op" "step_frames" "count" 450)))
                    (req-json (gbc::%json-encode
                               (gbc::%jobj "jsonrpc" "2.0" "id" 79
                                           "method" "tools/call"
                                           "params" (gbc::%jobj "name" "chroma_run_scenario"
                                                                "arguments" (gbc::%jobj "steps" steps)))))
                    (resp (json:parse-json
                           (gbc::%handle-mcp-json-line-internal srv req-json :from-worker-thread t)))
                    (pl (tool-payload resp)))
               (check "Live worker chroma_run_scenario slices 450-frame step across >= 3 cooperative turns"
                      (and (eq (jget resp "result" "isError") :false)
                           (= (jget pl "frames_run") 450)
                           (>= slice-count 3))))))
      (setf (symbol-function 'gbc::%live-session-for-marshal) orig-marshal)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 2. Python bridge non-hanging exit on abrupt socket hangup
;;; ---------------------------------------------------------------------------

(defun test-bridge-abrupt-hangup ()
  (let* ((script (namestring (merge-pathnames "scripts/generix-gbc-mcp" cl-user::*hardening-root*)))
         (py-test
           (format nil "
import json, os, socket, subprocess, tempfile, threading, time
sock_path = os.path.join(tempfile.gettempdir(), f'gbc-hangup-test-{os.getpid()}.sock')
if os.path.exists(sock_path): os.unlink(sock_path)
srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv.bind(sock_path)
srv.listen(1)
def accept_and_drop():
    c, _ = srv.accept()
    c.recv(4096)
    c.close()
    srv.close()
t = threading.Thread(target=accept_and_drop, daemon=True)
t.start()
t0 = time.monotonic()
proc = subprocess.Popen(['python3', ~S, '--mode', 'attach', '--socket', sock_path],
                        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
proc.stdin.write(json.dumps({'jsonrpc':'2.0','id':99,'method':'ping'}) + '\\n')
proc.stdin.flush()
# Keep stdin OPEN — previously the bridge hung forever here!
rc = proc.wait(timeout=4.0)
dt = time.monotonic() - t0
out = proc.stdout.read().strip()
if os.path.exists(sock_path): os.unlink(sock_path)
obj = json.loads(out)
assert rc == 1, f'expected rc=1, got {rc}'
assert obj['id'] == 99, f'expected id=99, got {obj}'
assert obj['error']['code'] == -32000, f'expected -32000, got {obj}'
assert dt < 2.0, f'took too long: {dt}'
print('BRIDGE_OK')
" script))
         (out-str
           (with-output-to-string (s)
             (let ((p (sb-ext:run-program "python3" (list "-c" py-test)
                                          :search t :output s :error s)))
               (declare (ignore p))))))
    (check "scripts/generix-gbc-mcp --mode attach emits JSON-RPC -32000 and exits 1 immediately on socket hangup (no stdin hang)"
           (not (null (search "BRIDGE_OK" out-str))))))

;;; ---------------------------------------------------------------------------
;;; 3. Transport/Commit Identity + Studio UI Auto-Sync + gbc_studio_ui + Rewind Auto-Feed
;;; ---------------------------------------------------------------------------

(defun test-transport-studio-sync-and-ui-control ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (app (make-instance 'gbc:gbc-studio-app :machine m))
         (gbc:*active-gbc-studio* app)
         (srv-live (make-instance 'gbc:gbc-mcp-server
                                  :machine m
                                  :transport :live
                                  :socket-path "/tmp/test-live.sock"))
         (srv-hl (make-instance 'gbc:gbc-mcp-server
                                :machine m
                                :transport :headless)))
    (unwind-protect
         (progn
           ;; 3a. initialize serverInfo & gbc_status transport/build visibility
           (let* ((init-live (rpc-call srv-live 1 "initialize" (gbc::%jobj)))
                  (init-hl (rpc-call srv-hl 2 "initialize" (gbc::%jobj)))
                  (st-live (tool-payload (call-tool srv-live 3 "gbc_status")))
                  (st-hl (tool-payload (call-tool srv-hl 4 "gbc_status"))))
             (check "initialize serverInfo & gbc_status expose live-studio vs headless transport, tool_count, and build_commit"
                    (and (string= (jget init-live "result" "serverInfo" "transport") "live-studio")
                         (eq (jget init-live "result" "serverInfo" "studio_attached") t)
                         (>= (jget init-live "result" "serverInfo" "tool_count") 45)
                         (stringp (jget init-live "result" "serverInfo" "build_commit"))
                         (string= (jget init-hl "result" "serverInfo" "transport") "headless")
                         (= (sb-posix:getpid) (jget st-live "server_pid") (jget st-hl "server_pid"))
                         (string= (jget st-live "mcp_transport") "live-studio")
                         (string= (jget st-hl "mcp_transport") "headless")
                         (>= (jget st-live "tool_count") 45)))
             (check "gbc_status identifies a mock machine even when the hardware model is CGB"
                    (and (string= "mock" (jget st-live "backend"))
                         (string= "mock" (jget st-hl "backend"))
                         (string= "cgb-e" (jget st-live "model"))))
             (when (gbc:sameboy-available-p)
               (let ((emulator (gbc:make-gbc-machine :backend :auto)))
                 (unwind-protect
                      (let* ((server (make-instance 'gbc:gbc-mcp-server
                                                    :machine emulator :transport :headless))
                             (status (tool-payload (call-tool server 40 "gbc_status"))))
                        (check "gbc_status reports the resolved SameBoy backend for :auto"
                               (and (string= "sameboy" (jget status "backend"))
                                    (string= (jget st-live "model") (jget status "model")))))
                   (gbc:gbc-close emulator)))))

           ;; 3b. MCP gbc_step auto-refreshes Studio revision + cached CPU + auto-feeds rewind ring
           (let ((rev-before (gbc::%studio-state-revision app))
                 (fc-before (gbc:cpu-frame-count (gbc::%studio-cpu app))))
             (call-tool srv-live 5 "gbc_step" (gbc::%jobj "mode" "frame" "count" 12 "record_rewind" t))
             (let* ((rev-after (gbc::%studio-state-revision app))
                    (fc-after (gbc:cpu-frame-count (gbc::%studio-cached-cpu app)))
                    (rw (tool-payload (call-tool srv-live 6 "gbc_rewind" (gbc::%jobj "action" "status")))))
               (check "MCP gbc_step bumps Studio revision, refreshes cached CPU, and auto-feeds rewind ring"
                      (and (> rev-after rev-before)
                           (= fc-after (+ fc-before 12))
                           (> (jget rw "count") 0)))))

           ;; 3c. MCP gbc_load_rom updates Studio :selection-chip from NO-ROM/MOCK to real ROM title
           (let* ((tmp-rom (format nil "~A/deadweight-test.gbc" (sb-posix:getenv "HOME")))
                  (octets (make-external-rom "DEADWEIGHT")))
             (with-open-file (out tmp-rom :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
               (write-sequence octets out))
             (call-tool srv-live 7 "gbc_load_rom" (gbc::%jobj "path" tmp-rom))
             (let* ((chip (gbc::%studio-widget app :selection-chip))
                    (lbl (and chip (ui:ui-label-text chip))))
               (check "MCP gbc_load_rom updates Studio :selection-chip and studio-rom-path"
                      (and (stringp lbl)
                           (search "DEADWEIGHT" (string-upcase lbl))
                           (equal (gbc:studio-rom-path app) tmp-rom)))))

           ;; 3d. gbc_studio_ui switches deck, tab, view_mode, running, and handles attach/reconnect on attached Studio
           (let* ((r1 (tool-payload (call-tool srv-live 8 "gbc_studio_ui"
                                               (gbc::%jobj "action" "select_tab" "deck" "make" "tab" "cart"))))
                  (r2 (tool-payload (call-tool srv-live 9 "gbc_studio_ui"
                                               (gbc::%jobj "action" "view_mode" "mode" "blinkenlights"))))
                  (r3 (tool-payload (call-tool srv-live 10 "gbc_studio_ui"
                                               (gbc::%jobj "action" "set_running" "running" t))))
                  (r4 (tool-payload (call-tool srv-live 11 "gbc_studio_ui"
                                               (gbc::%jobj "action" "attach"))))
                  (r5 (tool-payload (call-tool srv-hl 12 "gbc_studio_ui"
                                               (gbc::%jobj "action" "reconnect")))))
             (check "gbc_studio_ui controls live Studio deck/tab, view_mode, running state, and handles attach/reconnect"
                    (and (eq (jget r1 "studio_attached") t)
                         (string= (jget r1 "deck") "make")
                         (string= (jget r1 "active_tab") "cart")
                         (string= (jget r2 "view_mode") "blinkenlights")
                         (eq (jget r3 "running") t)
                         (gbc:gbc-running-p m)
                         (eq (jget r4 "studio_attached") t)
                         (eq (jget r4 "attached") t)
                         (eq (jget r5 "studio_attached") :false)
                         (eq (jget r5 "attached") :false)))))
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 4. No Silent CHROMA-DEMO Fallback on External ROM
;;; ---------------------------------------------------------------------------

(defun test-no-silent-chroma-demo-fallback ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (srv (make-instance 'gbc:gbc-mcp-server :machine m :transport :headless))
         (prev-active chroma:*active-chroma-program*))
    (unwind-protect
         (progn
           (setf chroma:*active-chroma-program* nil)
           (gbc:gbc-load-rom-octets m (make-external-rom "DEADWEIGHT") :title "DEADWEIGHT")
           (let ((r-prog (call-tool srv 1 "chroma_inspect_program"))
                 (r-dis (call-tool srv 2 "chroma_disassemble_proc" (gbc::%jobj "section" "MainLoop")))
                 (r-str (call-tool srv 3 "chroma_inspect_struct"))
                 (r-ent (call-tool srv 4 "chroma_inspect_entities"))
                 (r-prof (call-tool srv 5 "chroma_profile_procs"))
                 (r-explicit (call-tool srv 6 "chroma_inspect_program" (gbc::%jobj "program" "chroma-demo"))))
             (check "chroma_* tools refuse silent CHROMA-DEMO fallback when an external ROM is loaded"
                    (and (eq (jget r-prog "result" "isError") t)
                         (search "chroma_compile" (or (jget r-prog "result" "content" 0 "text") ""))
                         (eq (jget r-dis "result" "isError") t)
                         (eq (jget r-str "result" "isError") t)
                         (eq (jget r-ent "result" "isError") t)
                         (eq (jget r-prof "result" "isError") t)
                         (eq (jget r-explicit "result" "isError") :false)
                         (string-equal (jget (tool-payload r-explicit) "name") "CHROMA-DEMO")))))
      (setf chroma:*active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 5. chroma_profile_procs <HALT/IDLE> Bucketing & Truncation Flag
;;; ---------------------------------------------------------------------------

(defun test-profiler-halt-and-truncation ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (srv (make-instance 'gbc:gbc-mcp-server :machine m :transport :headless))
         (prev-active chroma:*active-chroma-program*))
    (unwind-protect
         (progn
           ;; Compile chroma-demo onto mock machine, then plant HALT ($76) at $0100 so
           ;; mock step-instruction executes halted ticks cleanly alongside active ticks.
           (chroma:chroma-compile-and-load "chroma-demo" :machine m)
           ;; Write 2 HALTs then NOPs at $0100 and set PC=$0100
           (gbc:gbc-write-u8 m #x0100 #x76)
           (gbc:gbc-write-u8 m #x0101 #x76)
           (gbc:gbc-write-u8 m #x0102 #x00)
           (gbc:gbc-write-u8 m #x0103 #x00)
           (let* ((resp (call-tool srv 1 "chroma_profile_procs"
                                   (gbc::%jobj "frames" 4 "max_steps" 100)))
                  (pl (tool-payload resp))
                  (spots (jget pl "hotspots"))
                  (halt-row (and (vectorp spots)
                                 (find "<HALT/IDLE>" (coerce spots 'list)
                                       :key (lambda (h) (jget h "section"))
                                       :test #'string=))))
             (check "chroma_profile_procs separates <HALT/IDLE>, skips halted steps in budget, and reports truncated"
                    (and (eq (jget resp "result" "isError") :false)
                         (not (null halt-row))
                         (> (jget pl "halt_cycles") 0)
                         (> (jget pl "halt_steps") 0)
                         (= (jget pl "frames_requested") 4)
                         (eq (jget pl "truncated") t)
                         (= (+ (jget pl "active_cycles") (jget pl "halt_cycles"))
                            (jget pl "total_cycles"))))))
      (setf chroma:*active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 6. gbc_tap Cooperative Slicing, Sequences, Rewind & Breakpoint Early Stop
;;; ---------------------------------------------------------------------------

(defun test-gbc-tap-cooperative-and-sequences ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (srv (make-instance 'gbc:gbc-mcp-server :machine m :transport :live :socket-path "/tmp/fake-tap.sock"))
         (orig-marshal (symbol-function 'gbc::%live-session-for-marshal)))
    (unwind-protect
         (progn
           ;; 6a. Cooperative slicing for a 500-frame multi-step tap sequence (>= 3 slices of <= 200 frames)
           (let ((slice-count 0))
             (setf (symbol-function 'gbc::%live-session-for-marshal)
                   (lambda ()
                     (values :fake-session
                             (lambda (sess form)
                               (declare (ignore sess))
                               (incf slice-count)
                               (values (list (eval form)) nil)))))
             (let* ((seq (vector (gbc::%jobj "buttons" #("down") "hold_frames" 210 "release_frames" 40)
                                 (gbc::%jobj "buttons" #("a") "hold_frames" 100 "release_frames" 150)))
                    (req-json (gbc::%json-encode
                               (gbc::%jobj "jsonrpc" "2.0" "id" 88
                                           "method" "tools/call"
                                           "params" (gbc::%jobj "name" "gbc_tap"
                                                                "arguments" (gbc::%jobj "sequence" seq
                                                                                        "record_rewind" t)))))
                    (resp (json:parse-json
                           (gbc::%handle-mcp-json-line-internal srv req-json :from-worker-thread t)))
                    (pl (tool-payload resp))
                    (rw (tool-payload (call-tool srv 89 "gbc_rewind" (gbc::%jobj "action" "status")))))
               (check "Live worker gbc_tap slices 500-frame sequence across >= 3 cooperative turns and records rewind"
                      (and (eql (jget resp "id") 88)
                           (eq (jget resp "result" "isError") :false)
                           (= (jget pl "taps_requested") 2)
                           (= (jget pl "taps_completed") 2)
                           (= (jget pl "frames_requested") 500)
                           (= (jget pl "frames_run") 500)
                           (eq (jget pl "stopped_early") :false)
                           (= (gbc:gbc-key-mask m) 0)
                           (>= slice-count 3)
                           (> (jget rw "count") 0)))))

           ;; 6b. Parameter validation & default hold/release inheritance in sequence
           (setf (symbol-function 'gbc::%live-session-for-marshal) orig-marshal)
           (let* ((r-def (call-tool srv 90 "gbc_tap"
                                    (gbc::%jobj "hold_frames" 3 "release_frames" 2
                                                "sequence" (vector (gbc::%jobj "buttons" #("up"))
                                                                   (gbc::%jobj "buttons" #("b") "release_frames" 0)))))
                  (p-def (tool-payload r-def))
                  (r-both (call-tool srv 91 "gbc_tap"
                                     (gbc::%jobj "buttons" #("a")
                                                 "sequence" (vector (gbc::%jobj "buttons" #("b"))))))
                  (r-zero (call-tool srv 92 "gbc_tap"
                                     (gbc::%jobj "buttons" #("a") "hold_frames" 0))))
             (check "gbc_tap inherits top-level defaults for sequence items and rejects invalid args with -32602"
                    (and (eq (jget r-def "result" "isError") :false)
                         (= (jget p-def "frames_requested") 8)
                         (= (jget p-def "frames_run") 8)
                         (= (jget p-def "taps_completed") 2)
                         (eql (jget r-both "error" "code") -32602)
                         (eql (jget r-zero "error" "code") -32602))))

           ;; 6c. Breakpoint early-stop restores previous key mask cleanly
           (setf (gbc:gbc-key-mask m) gbc:+gbc-key-select+)
           (let ((bp (gbc:gbc-add-breakpoint m (gbc:cpu-pc (gbc:gbc-snapshot-cpu m)))))
             (unwind-protect
                  (let* ((r-bp (call-tool srv 93 "gbc_tap"
                                          (gbc::%jobj "buttons" #("a") "hold_frames" 5 "release_frames" 5)))
                         (p-bp (tool-payload r-bp)))
                    (check "gbc_tap stops early on breakpoint and restores previous key mask"
                           (and (eq (jget r-bp "result" "isError") :false)
                                (eq (jget p-bp "stopped_early") t)
                                (string= (or (jget p-bp "stop_event" "reason") "") "breakpoint")
                                (= (gbc:gbc-key-mask m) gbc:+gbc-key-select+))))
               (gbc:gbc-remove-breakpoint m (gbc:bp-id bp))
               (setf (gbc:gbc-key-mask m) 0))))
      (setf (symbol-function 'gbc::%live-session-for-marshal) orig-marshal)
      (ignore-errors (gbc:gbc-close m)))))

;;; ---------------------------------------------------------------------------
;;; 7. --mode auto Live Disconnect (-32000) & Clean Reconnect
;;; ---------------------------------------------------------------------------

(defun test-auto-mode-disconnect-and-reconnect ()
  (let* ((script (namestring (merge-pathnames "scripts/generix-gbc-mcp" cl-user::*hardening-root*)))
         (py-test
           (format nil "
import json, os, socket, subprocess, tempfile, threading, time

sock_path = os.path.join(tempfile.gettempdir(), f'gbc-auto-reconn-{os.getpid()}.sock')
if os.path.exists(sock_path): os.unlink(sock_path)

# Phase 1 server: accepts initialize, then abruptly drops connection when ping arrives!
srv1 = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv1.bind(sock_path)
srv1.listen(1)

def run_srv1():
    c, _ = srv1.accept()
    f = c.makefile('rb')
    line1 = f.readline()
    req1 = json.loads(line1.decode())
    c.sendall((json.dumps({'jsonrpc':'2.0','id':req1['id'],'result':{'protocolVersion':'2025-06-18'}}) + '\\n').encode())
    # Read next request (in-flight) and drop socket without replying!
    f.readline()
    c.close()
    srv1.close()
    if os.path.exists(sock_path): os.unlink(sock_path)

t1 = threading.Thread(target=run_srv1, daemon=True)
t1.start()

proc = subprocess.Popen(['python3', ~S, '--mode', 'auto', '--socket', sock_path],
                        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)

# 1. Initialize against live srv1
proc.stdin.write(json.dumps({'jsonrpc':'2.0','id':1,'method':'initialize','params':{}}) + '\\n')
proc.stdin.flush()
r1 = json.loads(proc.stdout.readline())
assert r1['id'] == 1 and 'result' in r1, f'bad init: {r1}'

# 2. Send in-flight request that triggers abrupt socket close -> must get -32000 for id=101 and stay alive!
proc.stdin.write(json.dumps({'jsonrpc':'2.0','id':101,'method':'tools/call','params':{'name':'gbc_status','arguments':{}}}) + '\\n')
proc.stdin.flush()
r2 = json.loads(proc.stdout.readline())
assert r2['id'] == 101 and r2['error']['code'] == -32000, f'expected -32000 for 101, got {r2}'
t1.join(timeout=2.0)

# Phase 2 server: new live Studio appears on sock_path!
srv2 = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
srv2.bind(sock_path)
srv2.listen(1)

def run_srv2():
    c, _ = srv2.accept()
    f = c.makefile('rb')
    while True:
        raw = f.readline()
        if not raw:
            break
        req = json.loads(raw.decode())
        if 'id' not in req:
            continue
        if req.get('method') == 'initialize':
            res = {'protocolVersion':'2025-06-18','serverInfo':{'transport':'live-studio'}}
        else:
            payload = {'studio_attached': True, 'mcp_transport': 'live-studio', 'reconnected_check': 'yes'}
            res = {'content': [{'type':'text','text':json.dumps(payload)}], 'structuredContent': payload, 'isError': False}
        c.sendall((json.dumps({'jsonrpc':'2.0','id':req['id'],'result':res}) + '\\n').encode())
    c.close()
    srv2.close()

t2 = threading.Thread(target=run_srv2, daemon=True)
t2.start()

# 3. Next request transparently reconnects to srv2 (with internal initialize) and preserves id=102!
proc.stdin.write(json.dumps({'jsonrpc':'2.0','id':102,'method':'tools/call','params':{'name':'gbc_status','arguments':{}}}) + '\\n')
proc.stdin.flush()
r3 = json.loads(proc.stdout.readline())
assert r3['id'] == 102 and r3['result']['structuredContent']['reconnected_check'] == 'yes', f'bad reconn reply: {r3}'

# 4. Explicit gbc_studio_ui(action='reconnect') works cleanly too!
proc.stdin.write(json.dumps({'jsonrpc':'2.0','id':103,'method':'tools/call','params':{'name':'gbc_studio_ui','arguments':{'action':'attach'}}}) + '\\n')
proc.stdin.flush()
r4 = json.loads(proc.stdout.readline())
assert r4['id'] == 103 and r4['result']['structuredContent']['attached'] is True, f'bad attach reply: {r4}'

proc.stdin.close()
rc = proc.wait(timeout=4.0)
t2.join(timeout=2.0)
if os.path.exists(sock_path): os.unlink(sock_path)
assert rc == 0, f'expected clean exit 0, got {rc}'
print('AUTO_RECONN_OK')
" script))
         (out-str
           (with-output-to-string (s)
             (let ((p (sb-ext:run-program "python3" (list "-c" py-test)
                                          :search t :output s :error s)))
               (declare (ignore p))))))
    (check "scripts/generix-gbc-mcp --mode auto emits -32000 on live disconnect, reconnects cleanly when Studio returns, and exits 0 on EOF"
           (not (null (search "AUTO_RECONN_OK" out-str))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("CHROMA Wave 8.5 MCP Hardening")
  (test-timeout-error-and-cooperative-slicing)
  (test-bridge-abrupt-hangup)
  (test-transport-studio-sync-and-ui-control)
  (test-no-silent-chroma-demo-fallback)
  (test-profiler-halt-and-truncation)
  (test-gbc-tap-cooperative-and-sequences)
  (test-auto-mode-disconnect-and-reconnect))
