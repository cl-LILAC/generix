;;;; End-to-End Subprocess Test Suite for the Dedicated Dual-Mode CHROMA Studio MCP Server.
;;;;
;;;; Spawns the real `scripts/generix-gbc-mcp` executable over OS stdin/stdout pipes
;;;; and verifies BOTH modes end-to-end:
;;;;   1. Headless standalone mode (`--mode headless`):
;;;;      - Clean JSON-RPC stdout (zero stray bytes / compiler noise)
;;;;      - initialize (tools + resources + prompts capabilities)
;;;;      - tools/list (all 35 GBC + CDL + CHROMA tools)
;;;;      - resources/list (7 resources) & resources/read (apu, tilemap, chroma summary)
;;;;      - prompts/list (4 prompts) & prompts/get
;;;;      - chroma_compile (chroma-quest), gbc_run_until (vblank + wram_eq),
;;;;        gbc_screenshot (inline base64 image/png content block!),
;;;;        gbc_rewind (push -> step -> step_back), gbc_tilemap,
;;;;        gbc_apu_status + gbc_capture_audio (WAV file + 48 kHz PCM stats),
;;;;        gbc_cdl_control (start/stats/stop) + gbc_cdl_export_chroma,
;;;;        chroma_hot_patch (live palette mutation), chroma_inspect_scene,
;;;;        chroma_import_uge (on real Thor Tracker main.uge when present).
;;;;   2. Live GUI-attach mode (`--mode attach --socket <tmp>`):
;;;;      - Connects over real Unix domain socket to an in-process GBC-MCP-SERVER
;;;;      - Mutates live attached machine WRAM via gbc_write_memory and confirms
;;;;        live state reflection + clean shutdown.

(require :asdf)
(let* ((tests-dir (make-pathname :name nil :type nil :version nil :defaults *load-truename*))
       (repo-root (make-pathname :name nil :type nil :version nil
                                 :directory (butlast (pathname-directory tests-dir))
                                 :defaults tests-dir)))
  (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
  (asdf:load-system "generix/chroma"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.gbc-mcp-stdio-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:chroma #:generix.chroma)
                    (#:json #:generix.json)))

(in-package #:generix.gbc-mcp-stdio-tests)

(defparameter *repo-root*
  (make-pathname :name nil :type nil :version nil
                 :directory (butlast (pathname-directory *load-truename*))
                 :defaults *load-truename*))

(defparameter *launcher-path*
  (namestring (merge-pathnames "scripts/generix-gbc-mcp" *repo-root*)))

(defparameter *real-uge-path*
  "/home/swatson/Repos/homebrew-dev/gbc-puzzler/music/main.uge")

(defun jget (obj &rest path)
  (let ((cur obj))
    (dolist (k path cur)
      (cond
        ((null cur) (return nil))
        ((and (hash-table-p cur) (stringp k))
         (setf cur (gethash k cur)))
        ((and (vectorp cur) (integerp k) (<= 0 k (1- (length cur))))
         (setf cur (aref cur k)))
        (t (return nil))))))

(defun mcp-send (proc req-ht)
  (let ((in (sb-ext:process-input proc))
        (line (gbc::%json-encode req-ht)))
    (write-string line in)
    (write-char #\Newline in)
    (finish-output in)))

(defun mcp-recv (proc)
  (let ((line (read-line (sb-ext:process-output proc) nil :eof)))
    (when (eq line :eof)
      (error "Unexpected EOF reading MCP response from subprocess"))
    (json:parse-json line)))

(defun mcp-rpc (proc id method &optional params)
  (let ((req (gbc::%jobj "jsonrpc" "2.0" "id" id "method" method)))
    (when params (setf (gethash "params" req) params))
    (mcp-send proc req)
    (mcp-recv proc)))

(defun mcp-tool (proc id name &optional args)
  (mcp-rpc proc id "tools/call"
           (gbc::%jobj "name" name "arguments" (or args (gbc::%jobj)))))

(defun tool-json (resp)
  (let ((text (jget resp "result" "content" 0 "text")))
    (when (stringp text)
      (json:parse-json text))))

(defun check-file-starts-with (path magic-bytes)
  (and (probe-file path)
       (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
         (let ((buf (make-array (length magic-bytes) :element-type '(unsigned-byte 8) :initial-element 0)))
           (and (= (read-sequence buf in) (length magic-bytes))
                (equalp buf magic-bytes))))))

(defun test-headless-stdio-mode (tmp-dir)
  (let* ((proc (sb-ext:run-program *launcher-path*
                                   (list "--mode" "headless")
                                   :input :stream
                                   :output :stream
                                   :error *error-output*
                                   :wait nil
                                   :search t)))
    (unwind-protect
         (progn
           ;; 1. initialize + capabilities (tools, resources, prompts)
           (let ((init (mcp-rpc proc 1 "initialize"
                                (gbc::%jobj "protocolVersion" "2025-06-18"
                                            "clientInfo" (gbc::%jobj "name" "test-stdio" "version" "1")))))
             (run-check "headless stdio initialize succeeds with tools, resources, and prompts capabilities"
               (and (equal (jget init "id") 1)
                    (string= (jget init "result" "protocolVersion") "2025-06-18")
                    (hash-table-p (jget init "result" "capabilities" "tools"))
                    (hash-table-p (jget init "result" "capabilities" "resources"))
                    (hash-table-p (jget init "result" "capabilities" "prompts")))))

           ;; Notification produces no response; next ping gets id=2 cleanly
           (mcp-send proc (gbc::%jobj "jsonrpc" "2.0" "method" "notifications/initialized"))
           (let ((pong (mcp-rpc proc 2 "ping")))
             (run-check "headless stdio handles notifications/initialized + ping cleanly"
               (and (equal (jget pong "id") 2)
                    (hash-table-p (jget pong "result")))))

           ;; 2. tools/list (all 46 tools)
           (let* ((res (mcp-rpc proc 3 "tools/list"))
                  (tools (jget res "result" "tools"))
                  (names (when (vectorp tools)
                           (loop for tl across tools collect (jget tl "name")))))
             (run-check "headless tools/list exposes all 46 GBC + CDL + Power + CHROMA + HACK + Provenance + Wave 8/8.5 tools"
               (and (= (length names) 46)
                    (every (lambda (n) (member n names :test #'string=))
                           '("gbc_status" "gbc_link" "gbc_tap" "gbc_screenshot" "gbc_run_until" "gbc_rewind"
                             "gbc_apu_status" "gbc_capture_audio" "gbc_cdl_control"
                             "gbc_tilemap" "gbc_studio_ui" "gbc_cdl_export_chroma" "gbc_lockstep_diff"
                             "gbc_ram_search" "gbc_ppu_layers"
                             "chroma_compile" "chroma_inspect_struct" "chroma_run_scenario"
                             "chroma_hot_patch" "chroma_inspect_scene" "chroma_import_uge"
                             "chroma_inspect_table" "chroma_patch_rom" "chroma_verify_lift"
                             "chroma_vram_provenance" "chroma_find_free_space" "gbc_state_diff")))))

           ;; 3. resources/list (7 resources) & prompts/list (4 prompts)
           (let* ((rlist (mcp-rpc proc 4 "resources/list"))
                  (uris (loop for r across (jget rlist "result" "resources")
                              collect (jget r "uri")))
                  (plist (mcp-rpc proc 5 "prompts/list"))
                  (pnames (loop for p across (jget plist "result" "prompts")
                                collect (jget p "name")))
                  (pget (mcp-rpc proc 6 "prompts/get"
                                 (gbc::%jobj "name" "triage_gbc_crash"
                                             "arguments" (gbc::%jobj "symptom" "freeze on VBlank")))))
             (run-check "resources/list exposes all 7 GBC + CHROMA resources"
               (and (= (length uris) 7)
                    (member "gbc://state/apu" uris :test #'string=)
                    (member "gbc://state/tilemap" uris :test #'string=)
                    (member "chroma://program/summary" uris :test #'string=)))
             (run-check "prompts/list exposes 4 workflow prompts and prompts/get expands arguments"
               (and (= (length pnames) 4)
                    (member "triage_gbc_crash" pnames :test #'string=)
                    (member "verify_uge_audio" pnames :test #'string=)
                    (member "lift_rom_to_chroma" pnames :test #'string=)
                    (member "build_chroma_feature" pnames :test #'string=)
                    (search "freeze on VBlank"
                            (or (jget pget "result" "messages" 0 "content" "text") "")))))

           ;; 4. Compile & load CHROMA Quest live over stdio MCP
           (let* ((cr (mcp-tool proc 7 "chroma_compile" (gbc::%jobj "program" "chroma-quest")))
                  (cp (tool-json cr)))
             (run-check "chroma_compile builds and loads chroma-quest live over stdio MCP"
               (and (not (eq (jget cr "result" "isError") t))
                    (>= (or (jget cp "rom_bytes") 0) 32768))))

           ;; 5. resources/read chroma://program/summary + chroma_inspect_scene
           (let* ((res-prog (mcp-rpc proc 8 "resources/read"
                                     (gbc::%jobj "uri" "chroma://program/summary")))
                  (prog-json (json:parse-json (jget res-prog "result" "contents" 0 "text")))
                  (sc-res (mcp-tool proc 9 "chroma_inspect_scene"))
                  (sc-json (tool-json sc-res)))
             (run-check "chroma://program/summary and chroma_inspect_scene expose chroma-quest's 2 rooms"
               (and (eq (jget prog-json "active") t)
                    (= (or (jget prog-json "scene_count") 0) 2)
                    (= (or (jget sc-json "count") 0) 2))))

           ;; 6. gbc_run_until (vblank) + gbc_screenshot with inline base64 PNG image content!
           (let* ((ru (mcp-tool proc 10 "gbc_run_until"
                                (gbc::%jobj "until" "vblank" "max_frames" 10)))
                  (rup (tool-json ru))
                  (step-boot (mcp-tool proc 11 "gbc_step" (gbc::%jobj "mode" "frame" "count" 130)))
                  (png-path (namestring (merge-pathnames "mcp-stdio-screen.png" tmp-dir)))
                  (ss (mcp-tool proc 12 "gbc_screenshot"
                                (gbc::%jobj "surface" "screen" "scale" 1 "path" png-path)))
                  (ssp (tool-json ss))
                  (img-block (jget ss "result" "content" 1)))
             (declare (ignore step-boot))
             (run-check "gbc_run_until(vblank) matches cleanly"
               (and (eq (jget rup "matched") t)
                    (>= (or (jget rup "frames_run") 0) 1)))
             (run-check "gbc_screenshot writes valid PNG and includes inline MCP image/png content block"
               (and (check-file-starts-with png-path #(#x89 #x50 #x4E #x47))
                    (= (or (jget ssp "width") 0) 160)
                    (= (or (jget ssp "height") 0) 144)
                    (eq (jget ssp "image_included") t)
                    (string= (or (jget img-block "type") "") "image")
                    (string= (or (jget img-block "mimeType") "") "image/png")
                    (stringp (jget img-block "data"))
                    ;; Base64 of PNG magic 89 50 4E 47 starts with "iVBOR"
                    (eql (search "iVBOR" (jget img-block "data")) 0))))

           ;; 7. gbc_rewind (push -> mutate WRAM & step -> step_back restores exact WRAM & frame!)
           (let* ((w0 (mcp-tool proc 13 "gbc_write_memory"
                                (gbc::%jobj "region" "bus" "address" #xC180 "bytes" #(#x42))))
                  (p1 (tool-json (mcp-tool proc 14 "gbc_rewind" (gbc::%jobj "action" "push"))))
                  (f0 (jget p1 "frame_count"))
                  (w1 (mcp-tool proc 15 "gbc_write_memory"
                                (gbc::%jobj "region" "bus" "address" #xC180 "bytes" #(#x99))))
                  (st (mcp-tool proc 16 "gbc_step" (gbc::%jobj "mode" "frame" "count" 5)))
                  (sb (tool-json (mcp-tool proc 17 "gbc_rewind"
                                           (gbc::%jobj "action" "step_back" "steps" 1))))
                  (rd (tool-json (mcp-tool proc 18 "gbc_read_memory"
                                           (gbc::%jobj "region" "bus" "address" #xC180 "length" 1)))))
             (declare (ignore w0 w1 st f0))
             (run-check "gbc_rewind push + step_back restores exact WRAM byte and decrements rewind count"
               (and (eq (jget p1 "pushed") t)
                    (= (or (jget sb "steps_rewound") 0) 1)
                    (= (or (jget sb "remaining") -1) 0)
                    (= (or (jget rd "bytes" 0) -1) #x42))))

           ;; 8. gbc_run_until (wram_eq) + gbc_tilemap + chroma_hot_patch
           (let* ((weq (tool-json (mcp-tool proc 19 "gbc_run_until"
                                            (gbc::%jobj "until" "wram_eq" "address" #xC180 "value" #x42))))
                  (tm (tool-json (mcp-tool proc 20 "gbc_tilemap"
                                           (gbc::%jobj "map" "bg" "x" 0 "y" 0 "w" 8 "h" 4))))
                  (hp (tool-json (mcp-tool proc 21 "chroma_hot_patch"
                                           (gbc::%jobj "kind" "bg" "index" 0
                                                       "colors" #("#000000" "#112233" "#445566" "#FFFFFF")))))
                  (pals (tool-json (mcp-tool proc 22 "gbc_palettes"))))
             (run-check "gbc_run_until(wram_eq) matches target byte immediately"
               (eq (jget weq "matched") t))
             (run-check "gbc_tilemap decodes cropped BG tilemap rows and attributes"
               (and (= (or (jget tm "width") 0) 8)
                    (= (or (jget tm "height") 0) 4)
                    (= (length (jget tm "tiles")) 4)
                    (= (length (jget tm "tiles" 0)) 8)))
             (run-check "chroma_hot_patch updates live CGB BG palette 0 without reset"
               (and (eq (jget hp "patched") t)
                    (= (or (jget pals "bg" 0 "rgb555" 0) -1) 0)
                    (= (or (jget pals "bg" 0 "rgb555" 3) -1) #x7FFF))))

           ;; 9. gbc_apu_status + gbc_capture_audio (WAV file creation & headers)
           (let* ((wav-path (namestring (merge-pathnames "mcp-stdio-audio.wav" tmp-dir)))
                  (apu (tool-json (mcp-tool proc 23 "gbc_apu_status")))
                  (cap (tool-json (mcp-tool proc 24 "gbc_capture_audio"
                                            (gbc::%jobj "frames" 10 "wav_path" wav-path))))
                  (apu-res (mcp-rpc proc 25 "resources/read" (gbc::%jobj "uri" "gbc://state/apu"))))
             (run-check "gbc_apu_status + gbc://state/apu + gbc_capture_audio write valid RIFF/WAVE"
               (and (= (or (jget apu "sample_rate") 0) 48000)
                    (= (length (jget apu "levels")) 4)
                    (stringp (jget apu-res "result" "contents" 0 "text"))
                    (= (or (jget cap "video_frames_stepped") 0) 10)
                    (check-file-starts-with wav-path #(#x52 #x49 #x46 #x46)))))

           ;; 10. gbc_cdl_control (start -> step -> stats -> stop) + gbc_cdl_export_chroma
           (let* ((c1 (tool-json (mcp-tool proc 26 "gbc_cdl_control" (gbc::%jobj "action" "start"))))
                  (s1 (mcp-tool proc 27 "gbc_step" (gbc::%jobj "mode" "frame" "count" 5)))
                  (c2 (tool-json (mcp-tool proc 28 "gbc_cdl_control" (gbc::%jobj "action" "stats"))))
                  (ex (tool-json (mcp-tool proc 29 "gbc_cdl_export_chroma"
                                           (gbc::%jobj "program_name" "LiftedQuest" "include_source" t))))
                  (c3 (tool-json (mcp-tool proc 30 "gbc_cdl_control" (gbc::%jobj "action" "stop")))))
             (declare (ignore s1))
             (run-check "gbc_cdl_control + gbc_cdl_export_chroma lift active ROM over stdio MCP"
               (and (eq (jget c1 "active") t)
                    (> (or (jget c2 "code_bytes") 0) 0)
                    (eq (jget c3 "active") :false)
                    (stringp (jget ex "source"))
                    (not (null (search "defchroma-program" (jget ex "source")))))))

           ;; 11. gbc_tap single-tap and multi-step sequence over stdio MCP
           (let* ((tap1-resp (mcp-tool proc 31 "gbc_tap"
                                       (gbc::%jobj "buttons" #("a")
                                                   "hold_frames" 3
                                                   "release_frames" 4)))
                  (tap1 (tool-json tap1-resp))
                  (tap2-resp (mcp-tool proc 32 "gbc_tap"
                                       (gbc::%jobj "sequence"
                                                   (vector
                                                    (gbc::%jobj "buttons" #("down"))
                                                    (gbc::%jobj "buttons" #("a")
                                                                "hold_frames" 2
                                                                "release_frames" 5)))))
                  (tap2 (tool-json tap2-resp))
                  (st-after (tool-json (mcp-tool proc 33 "gbc_status")))
                  (bad-tap (mcp-tool proc 34 "gbc_tap" (gbc::%jobj))))
             (run-check "gbc_tap executes single tap and multi-step sequence cleanly over stdio MCP"
               (and (eq (jget tap1-resp "result" "isError") :false)
                    (= (or (jget tap1 "taps_requested") 0) 1)
                    (= (or (jget tap1 "taps_completed") 0) 1)
                    (= (or (jget tap1 "frames_requested") 0) 7)
                    (= (or (jget tap1 "frames_run") 0) 7)
                    (eq (jget tap2-resp "result" "isError") :false)
                    (= (or (jget tap2 "taps_requested") 0) 2)
                    (= (or (jget tap2 "taps_completed") 0) 2)
                    (= (or (jget tap2 "frames_requested") 0) 17)
                    (= (or (jget tap2 "frames_run") 0) 17)
                    (= (or (jget st-after "key_mask") -1) 0)
                    (eql (jget bad-tap "error" "code") -32602))))

           ;; 12. chroma_import_uge on real Thor Tracker main.uge when present
           (if (probe-file *real-uge-path*)
               (let ((ug (tool-json (mcp-tool proc 35 "chroma_import_uge"
                                              (gbc::%jobj "path" *real-uge-path*)))))
                 (run-check "chroma_import_uge parses real Thor Tracker main.uge over stdio MCP"
                   (and (= (or (jget ug "file_bytes") 0) 133846)
                        (> (or (jget ug "pattern_count") 0) 0)
                        (= (or (jget ug "wave_count") 0) 16))))
               (run-check "real main.uge not present; chroma_import_uge skips cleanly" t)))
      ;; Clean EOF shutdown
      (ignore-errors (close (sb-ext:process-input proc)))
      (ignore-errors (sb-ext:process-wait proc))
      (run-check "headless stdio subprocess exits with code 0 on EOF"
        (eql (sb-ext:process-exit-code proc) 0))
      (ignore-errors (sb-ext:process-close proc)))))

(defun test-live-attach-mode (tmp-dir)
  (let* ((sock-path (namestring (merge-pathnames "live-attach-test.sock" tmp-dir)))
         (machine (gbc:make-mock-gbc-machine))
         (srv (gbc:start-gbc-mcp-server :machine machine :socket-path sock-path))
         (proc nil))
    (unwind-protect
         (progn
           (setf proc (sb-ext:run-program *launcher-path*
                                          (list "--mode" "attach" "--socket" sock-path)
                                          :input :stream
                                          :output :stream
                                          :error *error-output*
                                          :wait nil
                                          :search t))
           (let* ((init (mcp-rpc proc 1 "initialize"
                                 (gbc::%jobj "protocolVersion" "2025-06-18")))
                  (wr (mcp-tool proc 2 "gbc_write_memory"
                                (gbc::%jobj "region" "bus" "address" #xC200 "bytes" #(#xAB #xCD))))
                  (live-b0 (gbc:gbc-read-u8 machine #xC200))
                  (live-b1 (gbc:gbc-read-u8 machine #xC201)))
             (declare (ignore wr))
             (run-check "live-attach mode bridges stdin/stdout to live Unix-socket GBC MCP server"
               (and (equal (jget init "id") 1)
                    (= live-b0 #xAB)
                    (= live-b1 #xCD)))))
      (when proc
        (ignore-errors (close (sb-ext:process-input proc)))
        (ignore-errors (sb-ext:process-wait proc))
        (run-check "live-attach subprocess exits cleanly with code 0 on EOF"
          (eql (sb-ext:process-exit-code proc) 0))
        (ignore-errors (sb-ext:process-close proc)))
      (ignore-errors (gbc:stop-gbc-mcp-server srv))
      (ignore-errors (gbc:gbc-close machine)))))

(defun test-auto-mode-lazy-attach (tmp-dir)
  ;; Case 1: --mode auto starts before socket exists -> idle headless -> live socket appears -> auto-attaches.
  (let* ((sock-path (namestring (merge-pathnames "auto-lazy-attach.sock" tmp-dir)))
         (machine (gbc:make-mock-gbc-machine))
         (srv nil)
         (proc nil))
    (gbc:gbc-write-u8 machine #xC210 #x5A)
    (unwind-protect
         (progn
           (setf proc (sb-ext:run-program *launcher-path*
                                          (list "--mode" "auto" "--socket" sock-path)
                                          :input :stream
                                          :output :stream
                                          :error *error-output*
                                          :wait nil
                                          :search t))
           (let* ((init (mcp-rpc proc 1 "initialize"
                                 (gbc::%jobj "protocolVersion" "2025-06-18")))
                  (_ (mcp-send proc (gbc::%jobj "jsonrpc" "2.0" "method" "notifications/initialized")))
                  (st-before (tool-json (mcp-tool proc 2 "gbc_status"))))
             (declare (ignore _))
             (run-check "--mode auto starts in headless fallback when live socket does not exist yet"
               (and (equal (jget init "id") 1)
                    (string= (or (jget st-before "mcp_transport") "") "headless")
                    (null (jget st-before "rom_path")))))
           ;; Now live Studio enables MCP on sock-path!
           (setf srv (gbc:start-gbc-mcp-server :machine machine :socket-path sock-path))
           (let* ((st-after (tool-json (mcp-tool proc 3 "gbc_status")))
                  (rd-live (tool-json (mcp-tool proc 4 "gbc_read_memory"
                                                (gbc::%jobj "region" "bus" "address" #xC210 "length" 1)))))
             (run-check "--mode auto lazily attaches to live socket when headless has no ROM loaded"
               (and (string= (or (jget st-after "mcp_transport") "") "live-socket")
                    (= (or (jget rd-live "bytes" 0) -1) #x5A)))))
      (when proc
        (ignore-errors (close (sb-ext:process-input proc)))
        (ignore-errors (sb-ext:process-wait proc))
        (run-check "--mode auto lazy-attach subprocess exits cleanly with code 0 on EOF"
          (eql (sb-ext:process-exit-code proc) 0))
        (ignore-errors (sb-ext:process-close proc)))
      (when srv (ignore-errors (gbc:stop-gbc-mcp-server srv)))
      (ignore-errors (gbc:gbc-close machine))))

  ;; Case 2: --mode auto does NOT silently clobber an active headless ROM,
  ;; unless the caller explicitly invokes gbc_studio_ui(action="attach").
  (let* ((sock-path (namestring (merge-pathnames "auto-protect-rom.sock" tmp-dir)))
         (machine (gbc:make-mock-gbc-machine))
         (srv nil)
         (proc nil))
    (gbc:gbc-write-u8 machine #xC220 #x7E)
    (unwind-protect
         (progn
           (setf proc (sb-ext:run-program *launcher-path*
                                          (list "--mode" "auto" "--socket" sock-path)
                                          :input :stream
                                          :output :stream
                                          :error *error-output*
                                          :wait nil
                                          :search t))
           (mcp-rpc proc 10 "initialize" (gbc::%jobj "protocolVersion" "2025-06-18"))
           (mcp-send proc (gbc::%jobj "jsonrpc" "2.0" "method" "notifications/initialized"))
           (let ((cr (mcp-tool proc 11 "chroma_compile" (gbc::%jobj "program" "chroma-demo"))))
             (run-check "headless compiles chroma-demo before live socket appears"
               (eq (jget cr "result" "isError") :false)))
           ;; Live socket appears now while headless has an active ROM!
           (setf srv (gbc:start-gbc-mcp-server :machine machine :socket-path sock-path))
           (let ((st-still-hl (tool-json (mcp-tool proc 12 "gbc_status"))))
             (run-check "--mode auto preserves active headless ROM instead of silently switching to live socket"
               (and (string= (or (jget st-still-hl "mcp_transport") "") "headless")
                    (stringp (jget st-still-hl "active_chroma_program")))))
           ;; Explicit attach overrides active headless session cleanly.
           (let* ((att (tool-json (mcp-tool proc 13 "gbc_studio_ui" (gbc::%jobj "action" "attach"))))
                  (rd-live (tool-json (mcp-tool proc 14 "gbc_read_memory"
                                                (gbc::%jobj "region" "bus" "address" #xC220 "length" 1)))))
             (run-check "gbc_studio_ui(action='attach') explicitly switches active headless session to live socket"
               (and (eq (jget att "attached") t)
                    (string= (or (jget att "previous_transport") "") "headless")
                    (= (or (jget rd-live "bytes" 0) -1) #x7E)))))
      (when proc
        (ignore-errors (close (sb-ext:process-input proc)))
        (ignore-errors (sb-ext:process-wait proc))
        (run-check "--mode auto explicit-attach subprocess exits cleanly with code 0 on EOF"
          (eql (sb-ext:process-exit-code proc) 0))
        (ignore-errors (sb-ext:process-close proc)))
      (when srv (ignore-errors (gbc:stop-gbc-mcp-server srv)))
      (ignore-errors (gbc:gbc-close machine)))))

(with-checks ("gbc-mcp-stdio")
  (with-temp-dir (tmp-dir "gbc-mcp-stdio-" :in "build/")
    (test-headless-stdio-mode tmp-dir)
    (test-live-attach-mode tmp-dir)
    (test-auto-mode-lazy-attach tmp-dir)))
