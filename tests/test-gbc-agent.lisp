;;;; Standalone test suite for CHROMA Studio Agentic Serialization & MCP Server.
;;;;
;;;;   HOME=/tmp/generix-test-gbc-agent sbcl --noinform --non-interactive --load tests/test-gbc-agent.lisp
;;;;
;;;; Covers:
;;;;   1. JSON encoder/decoder round-trip edge cases
;;;;   2. MCP initialize, notifications/initialized, ping, tools/list (all 16 tools),
;;;;      resources/list & resources/read
;;;;   3. All 16 MCP tools against mock-gbc-machine + error handling
;;;;   4. Live Unix domain socket round-trip in a temporary directory
;;;;   5. generix.agentic:serialize-for-agent & present-gbc-state-to-agent checks

(require :sb-posix)
(require :sb-bsd-sockets)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-gbc-agent")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*gbc-agent-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*gbc-agent-test-root*)
(setf *default-pathname-defaults* cl-user::*gbc-agent-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*gbc-agent-test-root*))
(asdf:load-system :generix/core)
(ignore-errors (asdf:load-system :generix/agentic))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(dolist (rel '("apps/gbc-studio/package.lisp"
               "apps/gbc-studio/protocol.lisp"
               "apps/gbc-studio/agentic.lisp"
               "apps/gbc-studio/mcp-server.lisp"))
  (load (merge-pathnames rel cl-user::*gbc-agent-test-root*)))

(defpackage #:generix.gbc-agent-tests
  (:use #:cl #:generix.gbc-studio #:generix.test-helpers)
  (:local-nicknames (#:json #:generix.json)
                    (#:gbc #:generix.gbc-studio)))
(in-package #:generix.gbc-agent-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun jget (obj &rest keys)
  (let ((cur obj))
    (dolist (k keys cur)
      (setf cur (cond
                  ((hash-table-p cur) (gethash k cur))
                  ((and (vectorp cur) (integerp k) (< k (length cur))) (aref cur k))
                  (t nil))))))

(defun rpc-call (server id method &optional params)
  (let* ((req (gbc::%jobj "jsonrpc" "2.0" "id" id "method" method))
         (_ (when params (setf (gethash "params" req) params)))
         (line (gbc::%json-encode req))
         (reply (handle-mcp-json-line server line)))
    (declare (ignore _))
    (and reply (json:parse-json reply))))

(defun tool-call (server id name &optional args)
  (let ((params (gbc::%jobj "name" name)))
    (when args (setf (gethash "arguments" params) args))
    (rpc-call server id "tools/call" params)))

(defun tool-payload (resp)
  (let ((structured (jget resp "result" "structuredContent")))
    (or structured
        (let ((text (jget resp "result" "content" 0 "text")))
          (and (stringp text) (ignore-errors (json:parse-json text)))))))

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun read-be-u32 (octets offset)
  (logior (ash (aref octets (+ offset 0)) 24)
          (ash (aref octets (+ offset 1)) 16)
          (ash (aref octets (+ offset 2)) 8)
          (aref octets (+ offset 3))))

(defun valid-png-p (path expected-w expected-h)
  (and (probe-file path)
       (let ((bytes (read-file-octets path)))
         (and (>= (length bytes) 33)
              (equalp (subseq bytes 0 8) #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A))
              (equalp (subseq bytes 12 16) #(#x49 #x48 #x44 #x52)) ; "IHDR"
              (= (read-be-u32 bytes 16) expected-w)
              (= (read-be-u32 bytes 20) expected-h)
              (= (aref bytes 24) 8)                                ; 8-bit depth
              (= (aref bytes 25) 6)))))                            ; RGBA color type

;;; ---------------------------------------------------------------------------
;;; 1. JSON Encoder / Decoder Round-Trip Tests
;;; ---------------------------------------------------------------------------

(defun test-json-roundtrip ()
  (check "JSON encodes and parses primitives (null, true, false, ints, floats)"
         (and (string= (gbc::%json-encode nil) "null")
              (string= (gbc::%json-encode t) "true")
              (string= (gbc::%json-encode :false) "false")
              (= (json:parse-json (gbc::%json-encode 0)) 0)
              (= (json:parse-json (gbc::%json-encode -42)) -42)
              (= (json:parse-json (gbc::%json-encode 1234567890123)) 1234567890123)
              (< (abs (- (json:parse-json (gbc::%json-encode -3.25d0)) -3.25d0)) 1.0d-9)
              (< (abs (- (json:parse-json (gbc::%json-encode 1.5d-6)) 1.5d-6)) 1.0d-12)))

  (check "JSON string escaping round-trips quotes, backslashes, newlines, tabs, and control chars"
         (let* ((weird (format nil "hello \"world\" \\ line1~%line2~Ctab~Cctrl~Cend"
                               #\Tab #\Return (code-char 7)))
                (encoded (gbc::%json-encode weird))
                (decoded (json:parse-json encoded)))
           (and (not (find #\Newline encoded))
                (string= decoded weird))))

  (check "JSON round-trips empty objects, empty arrays, nested hash-tables, byte vectors, alists, and plists"
         (let* ((ht (gbc::%jobj "empty_obj" (gbc::%jobj)
                                "empty_arr" #()
                                "bytes" (coerce #(0 127 255) '(simple-array (unsigned-byte 8) (*)))
                                "alist" '(("k1" . "v1") ("k2" . 99))
                                "plist" '(:alpha t :beta :false :gamma nil)))
                (parsed (json:parse-json (gbc::%json-encode ht))))
           (and (hash-table-p (jget parsed "empty_obj"))
                (zerop (hash-table-count (jget parsed "empty_obj")))
                (equalp (jget parsed "empty_arr") #())
                (equalp (jget parsed "bytes") #(0 127 255))
                (string= (jget parsed "alist" "k1") "v1")
                (= (jget parsed "alist" "k2") 99)
                (eq (jget parsed "plist" "alpha") t)
                (eq (jget parsed "plist" "beta") :false)
                (null (jget parsed "plist" "gamma"))))))

;;; ---------------------------------------------------------------------------
;;; 2. MCP Lifecycle, Discovery & Resources Tests
;;; ---------------------------------------------------------------------------

(defun test-mcp-lifecycle-and-resources ()
  (let* ((m (make-mock-gbc-machine :title "AGENT-TEST-ROM"))
         (srv (make-instance 'gbc-mcp-server :machine m)))
    (let ((init (rpc-call srv 1 "initialize" (gbc::%jobj "protocolVersion" "2025-06-18"))))
      (check "MCP initialize returns protocolVersion 2025-06-18 and generix-gbc-studio serverInfo"
             (and (string= (jget init "jsonrpc") "2.0")
                  (= (jget init "id") 1)
                  (string= (jget init "result" "protocolVersion") "2025-06-18")
                  (string= (jget init "result" "serverInfo" "name") "generix-gbc-studio")
                  (string= (jget init "result" "serverInfo" "title") "CHROMA Studio")
                  (plusp (length (or (jget init "result" "serverInfo" "version") "")))
                  (hash-table-p (jget init "result" "capabilities" "tools"))
                  (hash-table-p (jget init "result" "capabilities" "resources")))))

    (check "MCP notifications/initialized without id produces NIL (no response)"
           (null (handle-mcp-json-line
                  srv
                  "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))

    (let ((pong (rpc-call srv 2 "ping")))
      (check "MCP ping returns an empty result object"
             (and (= (jget pong "id") 2)
                  (hash-table-p (jget pong "result"))
                  (zerop (hash-table-count (jget pong "result"))))))

    (let* ((listed (rpc-call srv 3 "tools/list"))
           (tools (jget listed "result" "tools"))
           (names (when (vectorp tools)
                    (loop for tool across tools collect (jget tool "name"))))
           (expected '("gbc_status" "gbc_load_rom" "gbc_reload_rom" "gbc_step"
                       "gbc_set_input" "gbc_read_memory" "gbc_write_memory"
                       "gbc_disassemble" "gbc_oam" "gbc_palettes" "gbc_symbols"
                       "gbc_breakpoints" "gbc_save_state" "gbc_load_state"
                       "gbc_screenshot" "gbc_eval_debugger")))
      (check "MCP tools/list exposes all 16 core GBC tools (+ CDL tools) with inputSchema"
             (and (>= (length names) 16)
                  (every (lambda (n) (member n names :test #'string=)) expected)
                  (every (lambda (tool)
                           (and (stringp (jget tool "description"))
                                (hash-table-p (jget tool "inputSchema"))
                                (string= (jget tool "inputSchema" "type") "object")))
                         (coerce tools 'list)))))

    (let* ((res-list (rpc-call srv 4 "resources/list"))
           (resources (jget res-list "result" "resources"))
           (uris (when (vectorp resources)
                   (loop for r across resources collect (jget r "uri")))))
      (check "MCP resources/list exposes all 4 core gbc://state/* resources (+ APU/tilemap)"
             (and (>= (length uris) 4)
                  (every (lambda (u) (member u uris :test #'string=))
                         '("gbc://state/summary" "gbc://state/cpu"
                           "gbc://state/oam" "gbc://state/palettes")))))

    (dolist (uri '("gbc://state/summary" "gbc://state/cpu"
                   "gbc://state/oam" "gbc://state/palettes"))
      (let* ((resp (rpc-call srv 5 "resources/read" (gbc::%jobj "uri" uri)))
             (text (jget resp "result" "contents" 0 "text"))
             (mime (jget resp "result" "contents" 0 "mimeType")))
        (check (format nil "MCP resources/read returns valid content for ~A" uri)
               (and (stringp text)
                    (plusp (length text))
                    (if (string= mime "application/json")
                        (hash-table-p (json:parse-json text))
                        (search "AGENT-TEST-ROM" text))))))))

;;; ---------------------------------------------------------------------------
;;; 3. All 16 MCP Tools + Error Handling Tests
;;; ---------------------------------------------------------------------------

(defun test-mcp-tools (dir)
  (let* ((m (make-mock-gbc-machine :title "TOOL-TEST-ROM"))
         (srv (make-instance 'gbc-mcp-server :machine m)))

    ;; 1. gbc_status
    (let* ((r (tool-call srv 10 "gbc_status"))
           (p (tool-payload r)))
      (check "gbc_status returns ROM, backend, model, CPU registers, flags, banks, and PPU state without SameBoy loaded"
             (and (eq (jget r "result" "isError") :false)
                  (string= (jget p "rom_title") "TOOL-TEST-ROM")
                  (string= (jget p "backend") "mock")
                  (string= (jget p "model") "cgb-e")
                  (eq (jget p "cgb_mode") t)
                  (= (jget p "cpu" "pc") #x0100)
                  (= (jget p "cpu" "lcdc") #x93)
                  (numberp (jget p "frame_cpu_usage")))))

    ;; 2. gbc_load_rom & 3. gbc_reload_rom
    (let ((rom-file (namestring (merge-pathnames "sample.gbc" dir))))
      (with-open-file (out rom-file :direction :output :if-exists :supersede
                                    :element-type '(unsigned-byte 8))
        (let ((rom (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
          ;; Seed looping bytes at $0100 and title bytes at $0134
          (replace rom #(#x00 #x3C #xEA #x00 #xC0 #x18 #xF9) :start1 #x0100)
          (write-sequence rom out)))
      (let* ((r (tool-call srv 11 "gbc_load_rom"
                           (gbc::%jobj "path" rom-file "model" "cgb-c")))
             (p (tool-payload r)))
        (check "gbc_load_rom loads ROM file and switches hardware model"
               (and (eq (jget r "result" "isError") :false)
                    (string= (jget p "model") "cgb-c")
                    (string= (jget p "rom_title") "sample")
                    (string= (jget p "rom_path") rom-file))))
      (let* ((r (tool-call srv 12 "gbc_reload_rom"))
             (p (tool-payload r)))
        (check "gbc_reload_rom reloads active ROM cleanly"
               (and (eq (jget r "result" "isError") :false)
                    (string= (jget p "rom_path") rom-file)
                    (= (jget p "pc") #x0100)))))

    ;; 4. gbc_step (frame, instruction, scanline, buttons held during step)
    (let* ((r-frame (tool-call srv 13 "gbc_step"
                               (gbc::%jobj "mode" "frame" "count" 3 "buttons" #("a" "start"))))
           (p-frame (tool-payload r-frame)))
      (check "gbc_step frame advances frame_count by 3 and restores key mask after held buttons"
             (and (= (jget p-frame "frame_count") 3)
                  (zerop (gbc-key-mask m))
                  (string= (jget p-frame "stop_event" "reason") "frame"))))

    (let* ((r-insn (tool-call srv 14 "gbc_step" (gbc::%jobj "mode" "instruction" "count" 2)))
           (p-insn (tool-payload r-insn)))
      (check "gbc_step instruction advances PC"
             (= (jget p-insn "pc") #x0102)))

    (let* ((ly-before (cpu-ly (gbc-snapshot-cpu m)))
           (r-scan (tool-call srv 15 "gbc_step" (gbc::%jobj "mode" "scanline" "count" 4)))
           (p-scan (tool-payload r-scan)))
      (check "gbc_step scanline advances LY"
             (= (jget p-scan "ly") (mod (+ ly-before 4) 154))))

    ;; 5. gbc_set_input
    (let* ((r1 (tool-call srv 16 "gbc_set_input" (gbc::%jobj "buttons" #("a" "b" "up"))))
           (p1 (tool-payload r1))
           (r2 (tool-call srv 17 "gbc_set_input" (gbc::%jobj "buttons" #x81)))
           (p2 (tool-payload r2)))
      (check "gbc_set_input handles both button arrays and integer bitmasks"
             (and (= (jget p1 "key_mask") (logior +gbc-key-a+ +gbc-key-b+ +gbc-key-up+))
                  (= (jget p2 "key_mask") #x81)
                  (= (length (jget p2 "buttons")) 2))))

    ;; 6. gbc_write_memory & 7. gbc_read_memory
    (let* ((rw (tool-call srv 18 "gbc_write_memory"
                          (gbc::%jobj "address" "$C010" "bytes" #(71 66 67 33 #xDE #xAD))))
           (pw (tool-payload rw))
           (rr (tool-call srv 19 "gbc_read_memory"
                          (gbc::%jobj "address" "0xC010" "length" 6)))
           (pr (tool-payload rr))
           (rwram (tool-call srv 20 "gbc_read_memory"
                             (gbc::%jobj "address" #x10 "length" 4 "region" "wram")))
           (pwram (tool-payload rwram)))
      (check "gbc_write_memory & gbc_read_memory round-trip bus & WRAM with hex and ASCII"
             (and (= (jget pw "written") 6)
                  (equalp (jget pr "bytes") #(71 66 67 33 #xDE #xAD))
                  (string= (jget pr "hex") "47 42 43 21 DE AD")
                  (string= (jget pr "ascii") "GBC!..")
                  (equalp (jget pwram "bytes") #(71 66 67 33)))))

    ;; 8. gbc_disassemble
    (let* ((r (tool-call srv 21 "gbc_disassemble" (gbc::%jobj "address" "PC" "count" 4)))
           (p (tool-payload r)))
      (check "gbc_disassemble returns instruction entries and formatted text"
             (and (eq (jget r "result" "isError") :false)
                  (= (jget p "count") 4)
                  (= (length (jget p "instructions")) 4)
                  (stringp (jget p "text"))
                  (plusp (length (jget p "text"))))))

    ;; 9. gbc_oam
    (let* ((r-all (tool-call srv 22 "gbc_oam" (gbc::%jobj "visible_only" :false)))
           (p-all (tool-payload r-all))
           (r-vis (tool-call srv 23 "gbc_oam" (gbc::%jobj "visible_only" t)))
           (p-vis (tool-payload r-vis))
           (sp0 (jget p-vis "sprites" 0)))
      (check "gbc_oam returns 40 total sprites and 4 visible sprites with decoded attributes"
             (and (= (jget p-all "returned_count") 40)
                  (= (jget p-vis "returned_count") 4)
                  (= (jget sp0 "screen_x") (- (jget sp0 "x") 8))
                  (= (jget sp0 "screen_y") (- (jget sp0 "y") 16))
                  (integerp (jget sp0 "tile"))
                  (integerp (jget sp0 "vram_bank"))
                  (integerp (jget sp0 "palette"))
                  (integerp (jget sp0 "oam_addr"))
                  (member (jget sp0 "x_flip") '(t :false)))))

    ;; 10. gbc_palettes
    (let* ((r (tool-call srv 24 "gbc_palettes"))
           (p (tool-payload r))
           (bg0 (jget p "bg" 0)))
      (check "gbc_palettes returns 8 BG and 8 OBJ palettes with rgb555 and #RRGGBB hex"
             (and (= (length (jget p "bg")) 8)
                  (= (length (jget p "obj")) 8)
                  (= (length (jget bg0 "rgb555")) 4)
                  (= (length (jget bg0 "hex")) 4)
                  (char= (char (jget bg0 "hex" 0) 0) #\#)
                  (= (length (jget bg0 "hex" 0)) 7))))

    ;; 11. gbc_symbols
    (let* ((r (tool-call srv 25 "gbc_symbols" (gbc::%jobj "query" "player")))
           (p (tool-payload r)))
      (check "gbc_symbols handles empty symbol table gracefully"
             (and (eq (jget r "result" "isError") :false)
                  (eq (jget p "loaded") :false)
                  (= (jget p "count") 0))))

    ;; 12. gbc_breakpoints (add_bp, list, hit via until_break, remove_bp, add_wp, clear_wp)
    (let* ((target-pc (logand (+ (cpu-pc (gbc-snapshot-cpu m)) 3) #xFFFF))
           (r-add (tool-call srv 26 "gbc_breakpoints"
                             (gbc::%jobj "action" "add_bp" "address" target-pc)))
           (bp-id (jget (tool-payload r-add) "breakpoint" "id"))
           (r-list (tool-call srv 27 "gbc_breakpoints" (gbc::%jobj "action" "list")))
           (r-hit (tool-call srv 28 "gbc_step" (gbc::%jobj "mode" "until_break" "max_cycles" 1000)))
           (r-rem (tool-call srv 29 "gbc_breakpoints"
                             (gbc::%jobj "action" "remove_bp" "id" bp-id)))
           (r-wp (tool-call srv 30 "gbc_breakpoints"
                            (gbc::%jobj "action" "add_wp" "address" "$C000"
                                        "length" 2 "flags" #("read" "write"))))
           (wp-id (jget (tool-payload r-wp) "watchpoint" "id"))
           (r-rwp (tool-call srv 31 "gbc_breakpoints"
                             (gbc::%jobj "action" "remove_wp" "id" wp-id))))
      (check "gbc_breakpoints adds, lists, hits via until_break, and removes breakpoints & watchpoints"
             (and (integerp bp-id)
                  (= (length (jget (tool-payload r-list) "breakpoints")) 1)
                  (string= (jget (tool-payload r-hit) "stop_event" "reason") "breakpoint")
                  (= (jget (tool-payload r-hit) "stop_event" "bp_id") bp-id)
                  (= (jget (tool-payload r-hit) "pc") target-pc)
                  (eq (jget (tool-payload r-rem) "removed") t)
                  (null (gbc-list-breakpoints m))
                  (integerp wp-id)
                  (eq (jget (tool-payload r-rwp) "removed") t)
                  (null (gbc-list-watchpoints m)))))

    ;; 13. gbc_save_state & 14. gbc_load_state
    (let* ((state-file (namestring (merge-pathnames "slot1.state" dir)))
           (r-save (tool-call srv 32 "gbc_save_state"
                              (gbc::%jobj "slot" "slot1" "file_path" state-file)))
           (saved-fc (jget (tool-payload r-save) "frame_count")))
      (tool-call srv 33 "gbc_step" (gbc::%jobj "mode" "frame" "count" 5))
      (let* ((mid-fc (cpu-frame-count (gbc-snapshot-cpu m)))
             (r-load (tool-call srv 34 "gbc_load_state" (gbc::%jobj "slot" "slot1")))
             (restored-fc (jget (tool-payload r-load) "frame_count"))
             (r-fload (tool-call srv 35 "gbc_load_state" (gbc::%jobj "file_path" state-file))))
        (check "gbc_save_state & gbc_load_state snapshot and restore slots and files"
               (and (probe-file state-file)
                    (= mid-fc (+ saved-fc 5))
                    (= restored-fc saved-fc)
                    (eq (jget (tool-payload r-fload) "loaded") t)))))

    ;; 15. gbc_screenshot (screen 1x & 2x, tileset, tilemap + pixel hash change)
    (let* ((png-screen (namestring (merge-pathnames "screen-1x.png" dir)))
           (png-2x     (namestring (merge-pathnames "screen-2x.png" dir)))
           (png-tiles  (namestring (merge-pathnames "tileset.png" dir)))
           (png-map    (namestring (merge-pathnames "tilemap.png" dir)))
           (r1 (tool-call srv 36 "gbc_screenshot" (gbc::%jobj "surface" "screen" "scale" 1 "path" png-screen)))
           (p1 (tool-payload r1))
           (r2 (tool-call srv 37 "gbc_screenshot" (gbc::%jobj "surface" "screen" "scale" 2 "path" png-2x)))
           (p2 (tool-payload r2))
           (r3 (tool-call srv 38 "gbc_screenshot" (gbc::%jobj "surface" "tileset" "scale" 1 "path" png-tiles)))
           (p3 (tool-payload r3))
           (r4 (tool-call srv 39 "gbc_screenshot" (gbc::%jobj "surface" "tilemap" "scale" 1 "path" png-map)))
           (p4 (tool-payload r4)))
      (tool-call srv 40 "gbc_step" (gbc::%jobj "mode" "frame" "count" 2))
      (let* ((r5 (tool-call srv 41 "gbc_screenshot" (gbc::%jobj "surface" "screen" "scale" 1 "path" png-screen)))
             (p5 (tool-payload r5)))
        (check "gbc_screenshot writes valid PNGs with exact dimensions and deterministic FNV-1a pixel_hash"
               (and (valid-png-p png-screen 160 144)
                    (valid-png-p png-2x 320 288)
                    (valid-png-p png-tiles 256 192)
                    (valid-png-p png-map 256 256)
                    (= (jget p1 "width") 160) (= (jget p1 "height") 144)
                    (= (jget p2 "width") 320) (= (jget p2 "height") 288)
                    (= (jget p3 "width") 256) (= (jget p3 "height") 192)
                    (= (jget p4 "width") 256) (= (jget p4 "height") 256)
                    (stringp (jget p1 "pixel_hash"))
                    (= (length (jget p1 "pixel_hash")) 8)
                    (string= (jget p1 "pixel_hash") (jget p2 "pixel_hash"))
                    (not (string= (jget p1 "pixel_hash") (jget p5 "pixel_hash")))))))

    ;; 16. gbc_eval_debugger
    (let* ((r (tool-call srv 42 "gbc_eval_debugger" (gbc::%jobj "command" "regs")))
           (p (tool-payload r)))
      (check "gbc_eval_debugger runs debugger command and returns output"
             (and (eq (jget r "result" "isError") :false)
                  (search "[mock-debugger] regs" (jget p "output")))))

    ;; Error handling
    (let* ((bad-json (json:parse-json (handle-mcp-json-line srv "{not valid json")))
           (bad-method (rpc-call srv 50 "nonexistent/method"))
           (bad-tool (tool-call srv 51 "gbc_no_such_tool"))
           (bad-len (tool-call srv 52 "gbc_read_memory"
                               (gbc::%jobj "address" "$C000" "length" 99999)))
           (bad-uri (rpc-call srv 53 "resources/read" (gbc::%jobj "uri" "gbc://state/nope")))
           (runtime-err (tool-call srv 54 "gbc_load_state" (gbc::%jobj "slot" "missing-slot"))))
      (check "MCP error handling returns proper JSON-RPC error codes and tool isError"
             (and (= (jget bad-json "error" "code") -32700)
                  (= (jget bad-method "error" "code") -32601)
                  (= (jget bad-tool "error" "code") -32602)
                  (= (jget bad-len "error" "code") -32602)
                  (= (jget bad-uri "error" "code") -32602)
                  (eq (jget runtime-err "result" "isError") t))))))

;;; ---------------------------------------------------------------------------
;;; 4. Live Unix Domain Socket Round-Trip Test
;;; ---------------------------------------------------------------------------

(defun test-unix-socket-roundtrip (dir)
  (let* ((sock-path (namestring (merge-pathnames "gbc-mcp-test.sock" dir)))
         (m (make-mock-gbc-machine :title "SOCKET-ROM"))
         (srv (start-gbc-mcp-server :machine m :socket-path sock-path)))
    (unwind-protect
         (progn
           (check "start-gbc-mcp-server binds socket and marks server running"
                  (and (mcp-server-running-p srv)
                       (string= (mcp-server-socket-path srv) sock-path)
                       (probe-file sock-path)))
           (let ((client (make-instance 'sb-bsd-sockets:local-socket :type :stream))
                 (stream nil))
             (unwind-protect
                  (progn
                    (sb-bsd-sockets:socket-connect client sock-path)
                    (setf stream (sb-bsd-sockets:socket-make-stream
                                  client :input t :output t
                                  :element-type 'character :external-format :utf-8
                                  :buffering :line))
                    (flet ((roundtrip (req-str)
                             (write-string req-str stream)
                             (write-char #\Newline stream)
                             (finish-output stream)
                             (json:parse-json (read-line stream))))
                      (let* ((init (roundtrip "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"))
                             (pong (roundtrip "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}"))
                             (stat (roundtrip "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"gbc_status\",\"arguments\":{}}}")))
                        (check "Unix domain socket round-trips initialize, ping, and gbc_status"
                               (and (string= (jget init "result" "protocolVersion") "2025-06-18")
                                    (hash-table-p (jget pong "result"))
                                    (string= (jget (tool-payload stat) "rom_title") "SOCKET-ROM"))))))
               (when stream (ignore-errors (close stream)))
               (ignore-errors (sb-bsd-sockets:socket-close client)))))
      (stop-gbc-mcp-server srv))
    (check "stop-gbc-mcp-server stops listener and removes socket file"
           (and (not (mcp-server-running-p srv))
                (not (probe-file sock-path))))))

;;; ---------------------------------------------------------------------------
;;; 5. generix.agentic Serialization & present-gbc-state-to-agent Tests
;;; ---------------------------------------------------------------------------

(defun test-agentic-serialization ()
  (let* ((m (make-mock-gbc-machine :title "AGENTIC-GBC"))
         (cpu (gbc-snapshot-cpu m))
         (sp (first (gbc-oam-entries m)))
         (tile (make-instance 'gbc-vram-tile :bank 1 :index #x12 :address #x8120
                                             :pixels (make-array 16 :element-type '(unsigned-byte 8)
                                                                    :initial-element #xAA)))
         (pal (first (multiple-value-list (gbc-palettes m))))
         (pal0 (first pal))
         (sym (make-instance 'gbc-symbol :name "update_player" :bank 2 :address #x4120
                                         :kind :label :source-file "src/player.asm" :source-line 42))
         (ev (gbc-step-frame m))
         (ag (find-package :generix.agentic)))
    (gbc-add-breakpoint m #x0104 :bank 1 :symbol-name "loop_top")
    (cond
      (ag
       (let ((sfa (find-symbol "SERIALIZE-FOR-AGENT" ag))
             (pmd (find-symbol "PACKET-MARKDOWN" ag))
             (pkd (find-symbol "PACKET-KIND" ag))
             (reg (find-symbol "REGISTER-AGENT-TARGET" ag))
             (unreg (find-symbol "UNREGISTER-AGENT-TARGET" ag))
             (dstat (find-symbol "DISPATCH-STATUS" ag))
             (dmsg (find-symbol "DISPATCH-MESSAGE" ag)))
         (let* ((pm (funcall sfa m :detail-level :standard))
                (pm-brief (funcall sfa m :detail-level :brief))
                (md (funcall pmd pm)))
           (check "serialize-for-agent on gbc-machine includes ROM, registers, banks, PPU, OAM, and disassembly"
                  (and (eq (funcall pkd pm) :gbc-machine)
                       (search "AGENTIC-GBC" md)
                       (search "AF=" md)
                       (search "LY=" md)
                       (search "Disassembly @ PC" md)
                       (search "Visible OAM Sprites" md)
                       (< (length (funcall pmd pm-brief)) (length md)))))

         (check "serialize-for-agent works on gbc-cpu-state, oam-sprite, vram-tile, palette, symbol, stop-event"
                (and (eq (funcall pkd (funcall sfa cpu)) :gbc-cpu)
                     (eq (funcall pkd (funcall sfa sp)) :gbc-oam-sprite)
                     (eq (funcall pkd (funcall sfa tile)) :gbc-vram-tile)
                     (search "@.@.@.@." (funcall pmd (funcall sfa tile)))
                     (eq (funcall pkd (funcall sfa pal0)) :gbc-palette)
                     (search "#" (funcall pmd (funcall sfa pal0)))
                     (eq (funcall pkd (funcall sfa sym)) :gbc-symbol)
                     (search "update_player" (funcall pmd (funcall sfa sym)))
                     (eq (funcall pkd (funcall sfa ev)) :gbc-stop-event)))

         (let ((captured nil))
           (funcall reg "gbc-test-agent"
                    :name "GBC Test Agent"
                    :harness :local
                    :transport-fn (lambda (target record)
                                    (declare (ignore target))
                                    (setf captured (funcall dmsg record))
                                    (values t "captured")))
           (unwind-protect
                (multiple-value-bind (record packet)
                    (present-gbc-state-to-agent m :prompt "Inspect frame hitch"
                                                  :detail-level :standard
                                                  :target "gbc-test-agent")
                  (check "present-gbc-state-to-agent builds packet and dispatches to registered target"
                         (and (eq (funcall dstat record) :delivered)
                              (eq (funcall pkd packet) :gbc-machine)
                              (stringp captured)
                              (search "Inspect frame hitch" captured)
                              (search "AGENTIC-GBC" captured)
                              (search "BP #1" captured))))
             (ignore-errors (funcall unreg "gbc-test-agent"))))))
      (t
       (let ((pkt (present-gbc-state-to-agent m :prompt "No agentic package")))
         (check "present-gbc-state-to-agent returns fallback packet cleanly without generix.agentic"
                (and (listp pkt)
                     (eq (getf pkt :kind) :gbc-machine)
                     (search "AGENTIC-GBC" (getf pkt :markdown)))))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("gbc-agent")
  (test-json-roundtrip)
  (test-mcp-lifecycle-and-resources)
  (with-temp-dir (dir "generix-gbc-agent-")
    (test-mcp-tools dir)
    (test-unix-socket-roundtrip dir))
  (test-agentic-serialization))
