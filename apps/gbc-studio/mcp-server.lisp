;;;; Pure-SBCL JSON-RPC 2.0 Model Context Protocol (MCP) Server for Generix GBC Studio.
;;;;
;;;; Protocol version: 2025-06-18
;;;; Transport: newline-delimited JSON-RPC over a local Unix domain socket
;;;; ($XDG_RUNTIME_DIR/generix/gbc-mcp.sock, fallback /tmp/generix-gbc-mcp.sock)
;;;; plus synchronous in-process entrypoints HANDLE-MCP-JSON-LINE and
;;;; DISPATCH-MCP-REQUEST for deterministic unit testing.

(in-package #:generix.gbc-studio)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

;;; ---------------------------------------------------------------------------
;;; 1. Clean JSON Serializer (Matches GENERIX.JSON:PARSE-JSON Conventions)
;;; ---------------------------------------------------------------------------

(defun %jobj (&rest pairs)
  "Construct a JSON object as an EQUAL hash-table from alternating key/value PAIRS."
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash (if (stringp k) k (string-downcase (symbol-name k))) ht) v))
    ht))

(defun %jarr (&rest elements)
  "Construct a JSON array as a simple-vector."
  (coerce elements 'vector))

(defun %jbool (val)
  "Convert a Lisp generalized boolean to JSON true (T) or false (:FALSE)."
  (if val t :false))

(defun %json-truthy-p (val)
  "True unless VAL is NIL (JSON null) or :FALSE (JSON false)."
  (and val (not (eq val :false))))

(defun %write-json-string (string stream)
  (write-char #\" stream)
  (loop for ch across string
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" stream))
             ((char= ch #\\) (write-string "\\\\" stream))
             ((char= ch #\Backspace) (write-string "\\b" stream))
             ((char= ch #\Page) (write-string "\\f" stream))
             ((char= ch #\Newline) (write-string "\\n" stream))
             ((char= ch #\Return) (write-string "\\r" stream))
             ((char= ch #\Tab) (write-string "\\t" stream))
             ((< code 32) (format stream "\\u~4,'0X" code))
             (t (write-char ch stream))))
  (write-char #\" stream))

(defun %write-json-float (num stream)
  (let ((d (float num 1.0d0)))
    (cond
      ((or (sb-ext:float-nan-p d) (sb-ext:float-infinity-p d))
       (write-string "null" stream))
      ((zerop d)
       (write-string "0.0" stream))
      (t
       (let* ((*read-default-float-format* 'double-float)
              (*print-base* 10)
              (*print-radix* nil)
              (raw (prin1-to-string d))
              (clean (map 'string
                          (lambda (c)
                            (if (find c "dDfFsSlLE") #\e c))
                          raw)))
         (write-string clean stream))))))

(defun %json-plist-p (list)
  (let ((len (ignore-errors (list-length list))))
    (and len (plusp len) (evenp len)
         (loop for k in list by #'cddr always (keywordp k)))))

(defun %json-alist-p (list)
  (let ((len (ignore-errors (list-length list))))
    (and len (plusp len)
         (every (lambda (entry)
                  (and (consp entry)
                       (or (stringp (car entry))
                           (and (symbolp (car entry)) (not (null (car entry)))))))
                list))))

(defun %json-key-string (key)
  (cond
    ((stringp key) key)
    ((symbolp key) (string-downcase (symbol-name key)))
    (t (princ-to-string key))))

(defun %write-json-object-pairs (pairs stream)
  (write-char #\{ stream)
  (loop for (k . v) in pairs
        for i from 0
        do (when (plusp i) (write-char #\, stream))
           (%write-json-string (%json-key-string k) stream)
           (write-char #\: stream)
           (%write-json v stream))
  (write-char #\} stream))

(defun %write-json (obj stream)
  (cond
    ((null obj) (write-string "null" stream))
    ((eq obj t) (write-string "true" stream))
    ((eq obj :false) (write-string "false" stream))
    ((eq obj :null) (write-string "null" stream))
    ((stringp obj) (%write-json-string obj stream))
    ((integerp obj)
     (let ((*print-base* 10) (*print-radix* nil))
       (format stream "~D" obj)))
    ((floatp obj) (%write-json-float obj stream))
    ((rationalp obj) (%write-json-float obj stream))
    ((hash-table-p obj)
     (let ((pairs nil))
       (maphash (lambda (k v) (push (cons (%json-key-string k) v) pairs)) obj)
       (setf pairs (sort pairs #'string< :key #'car))
       (%write-json-object-pairs pairs stream)))
    ((vectorp obj)
     (write-char #\[ stream)
     (loop for i from 0 below (length obj)
           do (when (plusp i) (write-char #\, stream))
              (%write-json (aref obj i) stream))
     (write-char #\] stream))
    ((consp obj)
     (cond
       ((%json-plist-p obj)
        (%write-json-object-pairs
         (loop for (k v) on obj by #'cddr collect (cons (%json-key-string k) v))
         stream))
       ((%json-alist-p obj)
        (%write-json-object-pairs obj stream))
       (t
        (write-char #\[ stream)
        (loop for elem in obj
              for i from 0
              do (when (plusp i) (write-char #\, stream))
                 (%write-json elem stream))
        (write-char #\] stream))))
    ((symbolp obj)
     (%write-json-string (string-downcase (symbol-name obj)) stream))
    (t
     (%write-json-string (princ-to-string obj) stream))))

(defun %json-encode (obj)
  "Serialize OBJ to a RFC 8259 JSON string."
  (with-output-to-string (out)
    (%write-json obj out)))

;;; ---------------------------------------------------------------------------
;;; 2. MCP Server State, Socket Path & Session Marshaling
;;; ---------------------------------------------------------------------------

(defparameter *%mcp-protocol-version* "2025-06-18")
(defparameter *%mcp-server-name* "generix-gbc-studio")
(defparameter *%mcp-server-version* "0.1.0")
(defparameter *gbc-mcp-max-line-bytes* (* 2 1024 1024)
  "Maximum allowed UTF-8 byte length of a single JSON-RPC request line on the MCP socket.")
(defparameter *gbc-mcp-line-timeout* 5.0d0
  "Maximum seconds to wait for the remainder of a partial JSON-RPC request line.")
(defparameter *gbc-mcp-max-frame-steps* 600
  "Maximum frames executed in a single gbc_step frame call to prevent compositor stalls.")
(defparameter *gbc-mcp-max-scanline-steps* 4096
  "Maximum scanlines executed in a single gbc_step scanline call.")
(defparameter *gbc-mcp-max-insn-steps* 100000
  "Maximum instructions executed in a single gbc_step instruction call.")
(defparameter *gbc-mcp-max-cycles* 25165824
  "Maximum SM83 cycles executed in a single gbc_step until_break call (~6s emulated).")

(defvar *gbc-mcp-socket-path* nil
  "Optional override Unix socket path for Generix GBC Studio MCP server.")

(defvar *gbc-mcp-server* nil
  "The active GBC-MCP-SERVER instance, if running.")

(defvar *%screenshot-seq* (list 0))

(defun default-gbc-mcp-socket-path ()
  "Return the default Unix domain socket path for the GBC Studio MCP server."
  (cond
    ((and (stringp *gbc-mcp-socket-path*) (plusp (length *gbc-mcp-socket-path*)))
     *gbc-mcp-socket-path*)
    ((pathnamep *gbc-mcp-socket-path*)
     (namestring *gbc-mcp-socket-path*))
    (t
     (let ((xdg (sb-ext:posix-getenv "XDG_RUNTIME_DIR")))
       (if (and (stringp xdg) (plusp (length xdg)))
           (format nil "~A/generix/gbc-mcp.sock" (string-right-trim "/" xdg))
           "/tmp/generix-gbc-mcp.sock")))))

(defclass gbc-mcp-server ()
  ((machine        :initarg :machine     :initform nil :accessor mcp-server-machine)
   (socket-path    :initarg :socket-path :initform nil :accessor mcp-server-socket-path)
   (running-p      :initform nil         :accessor mcp-server-running-p)
   (socket         :initform nil         :accessor %mcp-server-socket)
   (thread         :initform nil         :accessor %mcp-server-thread)
   (lock           :initform (sb-thread:make-mutex :name "generix-gbc-mcp") :reader %mcp-server-lock)
   (client-threads :initform nil         :accessor %mcp-server-client-threads)
   (initialized-p  :initform nil         :accessor %mcp-server-initialized-p)))

(define-condition %mcp-invalid-params (error)
  ((message :initarg :message :reader %mcp-error-message))
  (:report (lambda (c s) (write-string (%mcp-error-message c) s))))

(defun %invalid-params (fmt &rest args)
  (error '%mcp-invalid-params :message (apply #'format nil fmt args)))

(defun %resolve-server-machine (server)
  (or (mcp-server-machine server)
      (and (boundp '*active-gbc-studio*)
           *active-gbc-studio*
           (fboundp 'studio-machine)
           (funcall 'studio-machine *active-gbc-studio*))
      (error "No GBC machine is attached to the MCP server.")))

(defun %live-session-for-marshal ()
  (let* ((pkg (find-package :generix.session))
         (active-sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg)))
         (running-fn (and pkg (find-symbol "SESSION-RUNNING-P" pkg)))
         (enqueue-fn (and pkg (find-symbol "%SESSION-ENQUEUE-EVAL" pkg)))
         (sess (and active-sym (boundp active-sym) (symbol-value active-sym))))
    (when (and sess running-fn (fboundp running-fn)
               enqueue-fn (fboundp enqueue-fn)
               (ignore-errors (funcall running-fn sess)))
      (values sess enqueue-fn))))

(defun %call-in-server-context (server thunk &key from-worker-thread)
  "Execute THUNK serialized with SERVER's mutex; when invoked from a background
socket worker and a live GENERIX.SESSION:*ACTIVE-SESSION* is running, marshal
through the compositor main-loop eval mailbox."
  (sb-thread:with-recursive-lock ((%mcp-server-lock server))
    (multiple-value-bind (sess enqueue-fn)
        (and from-worker-thread (%live-session-for-marshal))
      (if sess
          (multiple-value-bind (vals err)
              (funcall enqueue-fn sess `(funcall ,thunk))
            (when err (error "~A" err))
            (first vals))
          (funcall thunk)))))

;;; ---------------------------------------------------------------------------
;;; 3. Parameter Parsers & Domain Object -> JSON Encoders
;;; ---------------------------------------------------------------------------

(defun %arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if (and found-p (not (null v))) v default))
      default))

(defun %arg-present-p (args key)
  (and (hash-table-p args)
       (multiple-value-bind (v found-p) (gethash key args)
         (declare (ignore v))
         found-p)))

(defun %parse-gbc-model (val)
  (unless (stringp val)
    (%invalid-params "model must be a string (cgb-e|cgb-c|dmg-b|mgb|agb-a)"))
  (let ((s (string-downcase (string-trim '(#\Space #\Tab) val))))
    (cond
      ((string= s "cgb-e") :cgb-e)
      ((string= s "cgb-c") :cgb-c)
      ((string= s "dmg-b") :dmg-b)
      ((string= s "mgb")   :mgb)
      ((string= s "agb-a") :agb-a)
      (t (%invalid-params "Unknown hardware model: ~S (expected cgb-e|cgb-c|dmg-b|mgb|agb-a)" val)))))

(defun %parse-gbc-region (val)
  (if (null val)
      :bus
      (progn
        (unless (stringp val)
          (%invalid-params "region must be a string"))
        (let ((s (string-downcase (string-trim '(#\Space #\Tab) val))))
          (cond
            ((string= s "bus")      :bus)
            ((string= s "rom")      :rom)
            ((string= s "wram")     :wram)
            ((string= s "vram")     :vram)
            ((string= s "oam")      :oam)
            ((string= s "hram")     :hram)
            ((string= s "io")       :io)
            ((or (string= s "cart-ram") (string= s "cart_ram")) :cart-ram)
            ((string= s "bgp")      :bgp)
            ((string= s "obp")      :obp)
            (t (%invalid-params "Unknown memory region: ~S" val)))))))

(defun %parse-gbc-buttons (val)
  "Parse button array ([\"a\",\"start\"]) or integer bitmask (0..255)."
  (cond
    ((integerp val)
     (unless (<= 0 val 255)
       (%invalid-params "buttons mask must be in 0..255, got ~D" val))
     val)
    ((and (vectorp val) (not (stringp val)))
     (let ((mask 0))
       (loop for item across val do
         (unless (stringp item)
           (%invalid-params "Each button name must be a string, got ~S" item))
         (let* ((kw (find-symbol (string-upcase (string-trim '(#\Space #\Tab) item)) :keyword))
                (pair (and kw (assoc kw *gbc-key-names*))))
           (unless pair
             (%invalid-params "Unknown button name: ~S" item))
           (setf mask (logior mask (cdr pair)))))
       mask))
    (t (%invalid-params "buttons must be an array of button names or an integer mask (0..255)"))))

(defun %mask->button-names (mask)
  (coerce
   (loop for (kw . bit) in *gbc-key-names*
         when (logtest mask bit)
           collect (string-downcase (symbol-name kw)))
   'vector))

(defun %parse-gbc-address (machine val &key allow-pc (mask-16-p t))
  "Parse an address (integer, \"$C000\"/\"0xC000\", \"PC\" when ALLOW-PC, or symbol name).
Returns (VALUES ADDRESS RESOLVED-SYMBOL-NAME-OR-NIL)."
  (flet ((norm (n) (if mask-16-p (logand n #xFFFF) n)))
    (cond
      ((integerp val)
       (when (< val 0)
         (%invalid-params "Address must be non-negative, got ~D" val))
       (values (norm val) nil))
      ((stringp val)
       (let ((s (string-trim '(#\Space #\Tab) val)))
         (when (zerop (length s))
           (%invalid-params "Address string cannot be empty"))
         (cond
           ((and allow-pc (string-equal s "PC"))
            (values (cpu-pc (gbc-snapshot-cpu machine)) "PC"))
           ((char= (char s 0) #\$)
            (let ((n (ignore-errors (parse-integer s :start 1 :radix 16))))
              (unless (and n (>= n 0))
                (%invalid-params "Invalid hex address: ~S" val))
              (values (norm n) nil)))
           ((and (>= (length s) 3)
                 (char= (char s 0) #\0)
                 (member (char s 1) '(#\x #\X)))
            (let ((n (ignore-errors (parse-integer s :start 2 :radix 16))))
              (unless (and n (>= n 0))
                (%invalid-params "Invalid hex address: ~S" val))
              (values (norm n) nil)))
           ((every #'digit-char-p s)
            (let ((n (ignore-errors (parse-integer s :radix 10))))
              (unless (and n (>= n 0))
                (%invalid-params "Invalid integer address: ~S" val))
              (values (norm n) nil)))
           (t
            (let* ((symtab (gbc-symbol-table machine))
                   (sym (and symtab (fboundp 'resolve-symbol-by-name)
                             (funcall 'resolve-symbol-by-name symtab s))))
              (unless sym
                (%invalid-params "Could not resolve address or symbol: ~S" val))
              (values (norm (sym-address sym)) (sym-name sym)))))))
      (t (%invalid-params "Address must be an integer, hex string, or symbol name")))))

(defun %stop-event->json (ev)
  (if (null ev)
      nil
      (%jobj "reason" (string-downcase (symbol-name (stop-reason ev)))
             "bp_id" (stop-bp-id ev)
             "pc" (stop-pc ev)
             "pc_hex" (format nil "$~4,'0X" (stop-pc ev))
             "addr" (stop-addr ev)
             "addr_hex" (format nil "$~4,'0X" (stop-addr ev))
             "bank" (stop-bank ev)
             "value" (stop-value ev)
             "cycles_run" (stop-cycles-run ev))))

(defun %cpu->json (cpu)
  (%jobj "af" (cpu-af cpu) "af_hex" (format nil "$~4,'0X" (cpu-af cpu))
         "bc" (cpu-bc cpu) "bc_hex" (format nil "$~4,'0X" (cpu-bc cpu))
         "de" (cpu-de cpu) "de_hex" (format nil "$~4,'0X" (cpu-de cpu))
         "hl" (cpu-hl cpu) "hl_hex" (format nil "$~4,'0X" (cpu-hl cpu))
         "sp" (cpu-sp cpu) "sp_hex" (format nil "$~4,'0X" (cpu-sp cpu))
         "pc" (cpu-pc cpu) "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))
         "a" (cpu-a cpu) "f" (cpu-f cpu)
         "b" (cpu-b cpu) "c" (cpu-c cpu)
         "d" (cpu-d cpu) "e" (cpu-e cpu)
         "h" (cpu-h cpu) "l" (cpu-l cpu)
         "flags" (%jobj "z" (%jbool (cpu-flag-z-p cpu))
                        "n" (%jbool (cpu-flag-n-p cpu))
                        "h" (%jbool (cpu-flag-h-p cpu))
                        "c" (%jbool (cpu-flag-c-p cpu)))
         "ime" (%jbool (cpu-ime-p cpu))
         "halted" (%jbool (cpu-halted-p cpu))
         "cgb_mode" (%jbool (cpu-cgb-mode-p cpu))
         "double_speed" (%jbool (cpu-double-speed-p cpu))
         "rom_bank" (cpu-rom-bank cpu)
         "rom0_bank" (cpu-rom0-bank cpu)
         "vram_bank" (cpu-vram-bank cpu)
         "wram_bank" (cpu-wram-bank cpu)
         "sram_bank" (cpu-sram-bank cpu)
         "ly" (cpu-ly cpu)
         "lcdc" (cpu-lcdc cpu)
         "stat" (cpu-stat cpu)
         "scx" (cpu-scx cpu)
         "scy" (cpu-scy cpu)
         "wx" (cpu-wx cpu)
         "wy" (cpu-wy cpu)
         "if" (cpu-if cpu)
         "ie" (cpu-ie cpu)
         "total_cycles" (cpu-total-cycles cpu)
         "frame_count" (cpu-frame-count cpu)
         "frame_cpu_usage" (cpu-frame-usage cpu)
         "second_cpu_usage" (cpu-second-usage cpu)))

(defun %sprite->json (sp)
  (%jobj "index" (sprite-index sp)
         "x" (sprite-x sp)
         "y" (sprite-y sp)
         "screen_x" (- (sprite-x sp) 8)
         "screen_y" (- (sprite-y sp) 16)
         "tile" (sprite-tile sp)
         "vram_bank" (sprite-vram-bank sp)
         "palette" (sprite-palette-index sp)
         "x_flip" (%jbool (sprite-x-flip-p sp))
         "y_flip" (%jbool (sprite-y-flip-p sp))
         "bg_priority" (%jbool (sprite-bg-priority-p sp))
         "height" (sprite-height sp)
         "obscured" (%jbool (sprite-obscured-p sp))
         "oam_addr" (sprite-oam-addr sp)
         "oam_addr_hex" (format nil "$~4,'0X" (sprite-oam-addr sp))
         "visible" (%jbool (sprite-visible-p sp))))

(defun %palette->json (pal)
  (let* ((rgb555 (palette-colors-rgb555 pal))
         (rgb-vec (coerce (loop for i from 0 below (length rgb555) collect (aref rgb555 i)) 'vector))
         (hex-vec (coerce (loop for i from 0 below (length rgb555)
                                collect (%rgb555->hex (aref rgb555 i)))
                          'vector)))
    (%jobj "kind" (string-downcase (symbol-name (palette-kind pal)))
           "index" (palette-index pal)
           "rgb555" rgb-vec
           "hex" hex-vec)))

(defun %symbol->json (sym)
  (%jobj "name" (sym-name sym)
         "bank" (sym-bank sym)
         "address" (sym-address sym)
         "address_hex" (format nil "$~4,'0X" (sym-address sym))
         "kind" (string-downcase (symbol-name (sym-kind sym)))
         "source_file" (sym-source-file sym)
         "source_line" (sym-source-line sym)))

(defun %breakpoint->json (bp)
  (%jobj "id" (bp-id bp)
         "kind" (string-downcase (symbol-name (bp-kind bp)))
         "address" (bp-address bp)
         "address_hex" (format nil "$~4,'0X" (bp-address bp))
         "bank" (bp-bank bp)
         "length" (bp-length bp)
         "flags" (coerce (mapcar (lambda (f) (string-downcase (symbol-name f)))
                                 (bp-flags bp))
                         'vector)
         "symbol_name" (bp-symbol-name bp)
         "enabled" (%jbool (bp-enabled-p bp))))

(defun %machine-status-json (m)
  (let ((cpu (gbc-snapshot-cpu m))
        (mask (gbc-key-mask m)))
    (%jobj "rom_title" (or (gbc-rom-title m) "")
           "rom_path" (gbc-rom-path m)
           "rom_crc32" (gbc-rom-crc32 m)
           "rom_crc32_hex" (format nil "$~8,'0X" (gbc-rom-crc32 m))
           "model" (string-downcase (symbol-name (gbc-model m)))
           "cgb_mode" (%jbool (cpu-cgb-mode-p cpu))
           "double_speed" (%jbool (cpu-double-speed-p cpu))
           "open" (%jbool (gbc-open-p m))
           "running" (%jbool (gbc-running-p m))
           "frame_count" (cpu-frame-count cpu)
           "total_cycles" (cpu-total-cycles cpu)
           "frame_cpu_usage" (cpu-frame-usage cpu)
           "key_mask" mask
           "buttons" (%mask->button-names mask)
           "stop_event" (%stop-event->json (gbc-last-stop m))
           "cpu" (%cpu->json cpu)
           "breakpoints_count" (length (gbc-list-breakpoints m))
           "watchpoints_count" (length (gbc-list-watchpoints m)))))

(defun %machine-oam-json (m &key visible-only)
  (let* ((all (gbc-oam-entries m))
         (filtered (if visible-only (remove-if-not #'sprite-visible-p all) all)))
    (%jobj "total_count" (length all)
           "returned_count" (length filtered)
           "visible_only" (%jbool visible-only)
           "sprites" (coerce (mapcar #'%sprite->json filtered) 'vector))))

(defun %machine-palettes-json (m)
  (multiple-value-bind (bg obj) (gbc-palettes m)
    (%jobj "bg" (coerce (mapcar #'%palette->json bg) 'vector)
           "obj" (coerce (mapcar #'%palette->json obj) 'vector))))

;;; ---------------------------------------------------------------------------
;;; 4. MCP Tool Definitions (All 16 Tools) & Handlers
;;; ---------------------------------------------------------------------------

(defun %schema-obj (properties &key required)
  (let ((ht (%jobj "type" "object"
                   "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defvar *%extra-mcp-tools* nil
  "Extension tools registered via REGISTER-GBC-MCP-TOOL: list of (name descriptor . handler-fn).")

(defun register-gbc-mcp-tool (name description input-schema handler-fn)
  "Register or replace an extension MCP tool (e.g. from generix/chroma).
HANDLER-FN takes (MACHINE ARGS-HASH) and returns a JSON-encodable hash-table/value."
  (check-type name string)
  (check-type description string)
  (let ((desc (%jobj "name" name
                     "description" description
                     "inputSchema" (or input-schema (%schema-obj (%jobj))))))
    (setf *%extra-mcp-tools* (remove name *%extra-mcp-tools* :key #'car :test #'string=))
    (setf *%extra-mcp-tools* (append *%extra-mcp-tools* (list (list* name desc handler-fn))))
    name))

(defun unregister-gbc-mcp-tool (name)
  "Remove a previously registered extension MCP tool by NAME."
  (setf *%extra-mcp-tools* (remove name *%extra-mcp-tools* :key #'car :test #'string=))
  t)

(defun gbc-mcp-tool-definitions ()
  "Return the vector of all built-in (16) plus registered extension MCP tool descriptors."
  (let ((base
          (list
           (%jobj "name" "gbc_status"
          "description" "Get GBC machine status: ROM metadata, hardware model, CPU registers/flags, banks, PPU/interrupt registers, stop event, and CPU usage."
          "inputSchema" (%schema-obj (%jobj)))
   (%jobj "name" "gbc_load_rom"
          "description" "Load a .gb/.gbc ROM file, optionally selecting hardware model, boot ROM, and symbol file."
          "inputSchema" (%schema-obj
                         (%jobj "path" (%jobj "type" "string" "description" "Filesystem path to the .gb/.gbc ROM.")
                                "sym_path" (%jobj "type" "string" "description" "Optional path to .sym/.noi/.map symbol file.")
                                "model" (%jobj "type" "string"
                                               "enum" (%jarr "cgb-e" "cgb-c" "dmg-b" "mgb" "agb-a")
                                               "description" "Optional Game Boy hardware model.")
                                "boot_rom" (%jobj "type" "string" "description" "Optional explicit boot ROM path."))
                         :required '("path")))
   (%jobj "name" "gbc_reload_rom"
          "description" "Reload the currently loaded ROM (and its symbol file), optionally restoring a named save slot."
          "inputSchema" (%schema-obj
                         (%jobj "restore_slot" (%jobj "type" "string" "description" "Optional save slot name to restore after reload."))))
   (%jobj "name" "gbc_step"
          "description" "Advance emulation by frames, instructions, scanlines, or until breakpoint/watchpoint, optionally holding joypad buttons."
          "inputSchema" (%schema-obj
                         (%jobj "mode" (%jobj "type" "string"
                                              "enum" (%jarr "frame" "instruction" "scanline" "until_break")
                                              "default" "frame"
                                              "description" "Stepping mode.")
                                "count" (%jobj "type" "integer" "minimum" 1 "default" 1
                                               "description" "Step count for frame/instruction/scanline modes.")
                                "max_cycles" (%jobj "type" "integer" "minimum" 1 "default" 702240
                                                    "description" "Cycle budget for until_break mode.")
                                "buttons" (%jobj "description" "Optional array of button names or 0..255 bitmask held during the step."))))
   (%jobj "name" "gbc_set_input"
          "description" "Set the 8-bit Game Boy joypad state using an array of button names (a,b,start,select,up,down,left,right) or an integer mask."
          "inputSchema" (%schema-obj
                         (%jobj "buttons" (%jobj "description" "Array of button name strings or integer mask (0..255)."))
                         :required '("buttons")))
   (%jobj "name" "gbc_read_memory"
          "description" "Read 1..4096 bytes from the CPU bus or a named memory region (returns hex, bytes array, and ASCII preview)."
          "inputSchema" (%schema-obj
                         (%jobj "address" (%jobj "description" "Integer address, hex string ($C000 / 0xC000), or symbol name.")
                                "length" (%jobj "type" "integer" "minimum" 1 "maximum" 4096 "default" 16
                                                "description" "Number of bytes to read (1..4096).")
                                "region" (%jobj "type" "string"
                                                "enum" (%jarr "bus" "rom" "wram" "vram" "oam" "hram" "io" "cart-ram" "bgp" "obp")
                                                "default" "bus"
                                                "description" "Memory region to read from."))
                         :required '("address")))
   (%jobj "name" "gbc_write_memory"
          "description" "Write an array of bytes (0..255) to the CPU bus or a named memory region."
          "inputSchema" (%schema-obj
                         (%jobj "address" (%jobj "description" "Integer address, hex string ($C000 / 0xC000), or symbol name.")
                                "bytes" (%jobj "type" "array"
                                               "items" (%jobj "type" "integer" "minimum" 0 "maximum" 255)
                                               "description" "Byte values to write (0..255).")
                                "region" (%jobj "type" "string"
                                                "enum" (%jarr "bus" "rom" "wram" "vram" "oam" "hram" "io" "cart-ram" "bgp" "obp")
                                                "default" "bus"
                                                "description" "Memory region to write to."))
                         :required '("address" "bytes")))
   (%jobj "name" "gbc_disassemble"
          "description" "Disassemble SM83 instructions starting at an address, \"PC\", or symbol name."
          "inputSchema" (%schema-obj
                         (%jobj "address" (%jobj "description" "Start address (integer, hex string, \"PC\", or symbol name). Defaults to \"PC\".")
                                "count" (%jobj "type" "integer" "minimum" 1 "maximum" 256 "default" 16
                                               "description" "Number of instructions to disassemble."))))
   (%jobj "name" "gbc_oam"
          "description" "List decoded OAM sprites (index, coordinates, tile, VRAM bank, palette, flips, priority, height, obscured, OAM address)."
          "inputSchema" (%schema-obj
                         (%jobj "visible_only" (%jobj "type" "boolean" "default" :false
                                                      "description" "When true, return only sprites intersecting the 160x144 screen."))))
   (%jobj "name" "gbc_palettes"
          "description" "Inspect all 8 BG and 8 OBJ CGB palettes as RGB555 integers and #RRGGBB hex strings."
          "inputSchema" (%schema-obj (%jobj)))
   (%jobj "name" "gbc_symbols"
          "description" "Query loaded ROM symbols by substring, resolve an address to a symbol, or list loaded symbols."
          "inputSchema" (%schema-obj
                         (%jobj "query" (%jobj "type" "string" "description" "Optional case-insensitive substring query.")
                                "address" (%jobj "description" "Optional integer or hex address to resolve.")
                                "bank" (%jobj "type" "integer" "description" "Optional ROM/RAM bank for address resolution.")
                                "limit" (%jobj "type" "integer" "minimum" 1 "maximum" 500 "default" 50
                                               "description" "Maximum number of symbols to return."))))
   (%jobj "name" "gbc_breakpoints"
          "description" "Manage execution breakpoints and memory watchpoints."
          "inputSchema" (%schema-obj
                         (%jobj "action" (%jobj "type" "string"
                                                "enum" (%jarr "list" "add_bp" "remove_bp" "clear_bp" "add_wp" "remove_wp" "clear_wp")
                                                "description" "Breakpoint/watchpoint action.")
                                "address" (%jobj "description" "Address or symbol name (for add_bp / add_wp).")
                                "bank" (%jobj "type" "integer" "default" -1 "description" "Optional bank filter (-1 = any bank).")
                                "length" (%jobj "type" "integer" "minimum" 1 "default" 1 "description" "Watchpoint byte length.")
                                "flags" (%jobj "type" "array"
                                               "items" (%jobj "type" "string" "enum" (%jarr "read" "write"))
                                               "description" "Watchpoint access flags (read, write).")
                                "id" (%jobj "type" "integer" "description" "Breakpoint or watchpoint ID (for remove_bp / remove_wp)."))
                         :required '("action")))
   (%jobj "name" "gbc_save_state"
          "description" "Snapshot emulator state into a named in-memory slot, and optionally write to a file."
          "inputSchema" (%schema-obj
                         (%jobj "slot" (%jobj "type" "string" "description" "Save slot name.")
                                "file_path" (%jobj "type" "string" "description" "Optional file path to also persist state to."))
                         :required '("slot")))
   (%jobj "name" "gbc_load_state"
          "description" "Restore emulator state from a named in-memory slot or a save-state file."
          "inputSchema" (%schema-obj
                         (%jobj "slot" (%jobj "type" "string" "description" "Save slot name to restore.")
                                "file_path" (%jobj "type" "string" "description" "Optional file path to restore state from."))))
   (%jobj "name" "gbc_screenshot"
          "description" "Capture the GBC screen (160x144), tileset (256x192), or tilemap (256x256) as a PNG and return its path, dimensions, and FNV-1a pixel hash."
          "inputSchema" (%schema-obj
                         (%jobj "surface" (%jobj "type" "string"
                                                 "enum" (%jarr "screen" "tileset" "tilemap")
                                                 "default" "screen"
                                                 "description" "Surface to capture.")
                                "scale" (%jobj "type" "integer" "minimum" 1 "maximum" 4 "default" 1
                                               "description" "Integer nearest-neighbor scale factor (1..4).")
                                "path" (%jobj "type" "string" "description" "Optional output PNG path (defaults to a temporary file)."))))
   (%jobj "name" "gbc_eval_debugger"
          "description" "Run a backend debugger command string and return its captured output."
          "inputSchema" (%schema-obj
                         (%jobj "command" (%jobj "type" "string" "description" "Debugger command to execute."))
                         :required '("command"))))))
    (coerce (append base (mapcar #'cadr *%extra-mcp-tools*)) 'vector)))

(defun %tool-gbc-status (m args)
  (declare (ignore args))
  (%machine-status-json m))

(defun %tool-gbc-load-rom (m args)
  (let ((path (%arg args "path"))
        (sym-path (%arg args "sym_path"))
        (model (%arg args "model"))
        (boot-rom (%arg args "boot_rom")))
    (unless (and (stringp path) (plusp (length path)))
      (%invalid-params "gbc_load_rom requires a non-empty string 'path'"))
    (when model
      (gbc-switch-model m (%parse-gbc-model model)))
    (when boot-rom
      (unless (stringp boot-rom)
        (%invalid-params "boot_rom must be a string"))
      (gbc-load-boot-rom m boot-rom))
    (gbc-load-rom m path)
    (let ((resolved-sym
            (cond
              (sym-path
               (unless (stringp sym-path) (%invalid-params "sym_path must be a string"))
               sym-path)
              ((fboundp 'auto-discover-symbol-file)
               (ignore-errors (funcall 'auto-discover-symbol-file path)))
              (t nil)))
          (sym-count 0))
      (when resolved-sym
        (setf (gbc-sym-path m) (if (pathnamep resolved-sym) (namestring resolved-sym) resolved-sym))
        (when (fboundp 'load-symbol-file)
          (let ((tab (funcall 'load-symbol-file resolved-sym)))
            (setf (gbc-symbol-table m) tab)
            (when (and tab (fboundp 'symbol-table-count))
              (setf sym-count (funcall 'symbol-table-count tab))))))
      (%jobj "rom_title" (or (gbc-rom-title m) "")
             "rom_path" (gbc-rom-path m)
             "rom_crc32" (gbc-rom-crc32 m)
             "rom_crc32_hex" (format nil "$~8,'0X" (gbc-rom-crc32 m))
             "model" (string-downcase (symbol-name (gbc-model m)))
             "sym_path" (gbc-sym-path m)
             "symbols_loaded" sym-count))))

(defun %tool-gbc-reload-rom (m args)
  (let ((restore-slot (%arg args "restore_slot")))
    (when (and restore-slot (not (stringp restore-slot)))
      (%invalid-params "restore_slot must be a string"))
    (gbc-reload-rom m :restore-slot restore-slot)
    (let ((cpu (gbc-snapshot-cpu m)))
      (%jobj "rom_title" (or (gbc-rom-title m) "")
             "rom_path" (gbc-rom-path m)
             "restored_slot" restore-slot
             "frame_count" (cpu-frame-count cpu)
             "pc" (cpu-pc cpu)
             "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))))))

(defun %tool-gbc-step (m args)
  (let* ((mode-raw (or (%arg args "mode") "frame"))
         (count (or (%arg args "count") 1))
         (max-cycles (or (%arg args "max_cycles") 702240))
         (has-buttons (and (%arg-present-p args "buttons")
                           (not (null (gethash "buttons" args)))))
         (btn-mask (when has-buttons (%parse-gbc-buttons (gethash "buttons" args)))))
    (unless (stringp mode-raw)
      (%invalid-params "mode must be a string"))
    (unless (and (integerp count) (<= 1 count 100000))
      (%invalid-params "count must be an integer in 1..100000"))
    (unless (and (integerp max-cycles) (>= max-cycles 1))
      (%invalid-params "max_cycles must be a positive integer"))
    (let* ((mode (string-downcase mode-raw))
           (effective-count
             (cond
               ((string= mode "frame") (min count *gbc-mcp-max-frame-steps*))
               ((string= mode "scanline") (min count *gbc-mcp-max-scanline-steps*))
               ((string= mode "instruction") (min count *gbc-mcp-max-insn-steps*))
               (t count)))
           (effective-max-cycles (min max-cycles *gbc-mcp-max-cycles*))
           (clamped-p (or (/= effective-count count)
                          (and (string= mode "until_break")
                               (/= effective-max-cycles max-cycles))))
           (prev-mask (gbc-key-mask m))
           (ev nil))
      (unless (member mode '("frame" "instruction" "scanline" "until_break") :test #'string=)
        (%invalid-params "Unknown step mode: ~S (expected frame|instruction|scanline|until_break)" mode-raw))
      (unwind-protect
           (progn
             (when has-buttons
               (setf (gbc-key-mask m) btn-mask))
             (setf ev
                   (cond
                     ((string= mode "frame")
                      (if (= effective-count 1)
                          (gbc-step-frame m)
                          (gbc-step-frames m effective-count)))
                     ((string= mode "instruction")
                      (let ((last (make-gbc-stop-event :reason :step)))
                        (dotimes (i effective-count last)
                          (setf last (gbc-step-instruction m))
                          (when (member (stop-reason last)
                                        '(:breakpoint :watchpoint-read :watchpoint-write :error))
                            (return last)))))
                     ((string= mode "scanline")
                      (let ((last (make-gbc-stop-event :reason :scanline)))
                        (dotimes (i effective-count last)
                          (setf last (gbc-step-scanline m))
                          (when (member (stop-reason last)
                                        '(:breakpoint :watchpoint-read :watchpoint-write :error))
                            (return last)))))
                     ((string= mode "until_break")
                      (gbc-run-until-break m :max-cycles effective-max-cycles)))))
        (when has-buttons
          (setf (gbc-key-mask m) prev-mask)))
      (let ((cpu (gbc-snapshot-cpu m)))
        (%jobj "mode" mode
               "count" effective-count
               "clamped" (%jbool clamped-p)
               "stop_event" (%stop-event->json ev)
               "frame_count" (cpu-frame-count cpu)
               "total_cycles" (cpu-total-cycles cpu)
               "pc" (cpu-pc cpu)
               "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))
               "ly" (cpu-ly cpu))))))

(defun %tool-gbc-set-input (m args)
  (unless (%arg-present-p args "buttons")
    (%invalid-params "gbc_set_input requires 'buttons'"))
  (let ((mask (%parse-gbc-buttons (gethash "buttons" args))))
    (setf (gbc-key-mask m) mask)
    (%jobj "key_mask" mask
           "buttons" (%mask->button-names mask))))

(defun %tool-gbc-read-memory (m args)
  (unless (%arg-present-p args "address")
    (%invalid-params "gbc_read_memory requires 'address'"))
  (let* ((region (%parse-gbc-region (%arg args "region")))
         (length (or (%arg args "length") 16)))
    (unless (and (integerp length) (<= 1 length 4096))
      (%invalid-params "length must be an integer in 1..4096"))
    (multiple-value-bind (addr sym-name)
        (%parse-gbc-address m (gethash "address" args) :mask-16-p (eq region :bus))
      (let* ((octets
               (if (eq region :bus)
                   (let ((buf (make-array length :element-type '(unsigned-byte 8))))
                     (dotimes (i length buf)
                       (setf (aref buf i) (gbc-read-u8 m (logand (+ addr i) #xFFFF)))))
                   (gbc-read-region m region addr length)))
             (n (length octets))
             (hex (with-output-to-string (out)
                    (dotimes (i n)
                      (when (plusp i) (write-char #\Space out))
                      (format out "~2,'0X" (aref octets i)))))
             (ascii (with-output-to-string (out)
                      (dotimes (i n)
                        (let ((b (aref octets i)))
                          (write-char (if (<= 32 b 126) (code-char b) #\.) out)))))
             (bytes-vec (coerce (loop for i from 0 below n collect (aref octets i)) 'vector)))
        (%jobj "address" addr
               "address_hex" (format nil "$~4,'0X" addr)
               "symbol" sym-name
               "region" (string-downcase (symbol-name region))
               "length" n
               "bytes" bytes-vec
               "hex" hex
               "ascii" ascii)))))

(defun %tool-gbc-write-memory (m args)
  (unless (%arg-present-p args "address")
    (%invalid-params "gbc_write_memory requires 'address'"))
  (unless (%arg-present-p args "bytes")
    (%invalid-params "gbc_write_memory requires 'bytes'"))
  (let* ((region (%parse-gbc-region (%arg args "region")))
         (raw-bytes (gethash "bytes" args)))
    (unless (and (vectorp raw-bytes) (not (stringp raw-bytes)) (<= 1 (length raw-bytes) 4096))
      (%invalid-params "bytes must be a non-empty array of 1..4096 integers (0..255)"))
    (let ((octets (make-array (length raw-bytes) :element-type '(unsigned-byte 8))))
      (loop for i from 0 below (length raw-bytes)
            for b = (aref raw-bytes i)
            do (unless (and (integerp b) (<= 0 b 255))
                 (%invalid-params "Byte at index ~D must be an integer in 0..255, got ~S" i b))
               (setf (aref octets i) b))
      (multiple-value-bind (addr sym-name)
          (%parse-gbc-address m (gethash "address" args) :mask-16-p (eq region :bus))
        (let ((written
                (if (eq region :bus)
                    (progn
                      (dotimes (i (length octets))
                        (gbc-write-u8 m (logand (+ addr i) #xFFFF) (aref octets i)))
                      (length octets))
                    (gbc-write-region m region addr octets))))
          (%jobj "address" addr
                 "address_hex" (format nil "$~4,'0X" addr)
                 "symbol" sym-name
                 "region" (string-downcase (symbol-name region))
                 "written" written))))))

(defun %tool-gbc-disassemble (m args)
  (let ((count (or (%arg args "count") 16))
        (addr-raw (if (%arg-present-p args "address")
                      (gethash "address" args)
                      "PC")))
    (unless (and (integerp count) (<= 1 count 256))
      (%invalid-params "count must be an integer in 1..256"))
    (multiple-value-bind (addr sym-name)
        (%parse-gbc-address m (or addr-raw "PC") :allow-pc t)
      (let* ((has-disasm (fboundp 'disassemble-range))
             (items
               (if has-disasm
                   (let ((insns (funcall 'disassemble-range m addr count
                                         :symbol-table (gbc-symbol-table m))))
                     (loop for insn in insns
                           for formatted = (if (fboundp 'format-instruction)
                                               (funcall 'format-instruction insn)
                                               (format nil "$~4,'0X: ~A"
                                                       (insn-address insn) (insn-mnemonic insn)))
                           collect (%jobj "address" (insn-address insn)
                                          "address_hex" (format nil "$~4,'0X" (insn-address insn))
                                          "bank" (insn-bank insn)
                                          "bytes" (coerce (insn-bytes insn) 'vector)
                                          "length" (insn-length insn)
                                          "mnemonic" (insn-mnemonic insn)
                                          "cycles" (insn-cycles insn)
                                          "target_address" (insn-target-address insn)
                                          "symbol_note" (insn-symbol-note insn)
                                          "formatted" formatted)))
                   (loop for i from 0 below count
                         for a = (logand (+ addr i) #xFFFF)
                         for b = (gbc-read-u8 m a)
                         for mnem = (format nil "DB $~2,'0X" b)
                         for formatted = (format nil "$~4,'0X: ~2,'0X        ~A" a b mnem)
                         collect (%jobj "address" a
                                        "address_hex" (format nil "$~4,'0X" a)
                                        "bank" (cpu-rom-bank (gbc-snapshot-cpu m))
                                        "bytes" (%jarr b)
                                        "length" 1
                                        "mnemonic" mnem
                                        "cycles" 0
                                        "target_address" nil
                                        "symbol_note" nil
                                        "formatted" formatted)))))
        (%jobj "address" addr
               "address_hex" (format nil "$~4,'0X" addr)
               "symbol" sym-name
               "count" (length items)
               "disassembler_loaded" (%jbool has-disasm)
               "instructions" (coerce items 'vector)
               "text" (format nil "~{~A~^~%~}"
                              (mapcar (lambda (it) (gethash "formatted" it)) items)))))))

(defun %tool-gbc-oam (m args)
  (%machine-oam-json m :visible-only (%json-truthy-p (%arg args "visible_only" :false))))

(defun %tool-gbc-palettes (m args)
  (declare (ignore args))
  (%machine-palettes-json m))

(defun %tool-gbc-symbols (m args)
  (let* ((query (%arg args "query"))
         (has-addr (and (%arg-present-p args "address") (not (null (gethash "address" args)))))
         (bank (%arg args "bank"))
         (limit (or (%arg args "limit") 50))
         (symtab (gbc-symbol-table m)))
    (unless (and (integerp limit) (<= 1 limit 500))
      (%invalid-params "limit must be an integer in 1..500"))
    (when (and query (not (stringp query)))
      (%invalid-params "query must be a string"))
    (when (and bank (not (integerp bank)))
      (%invalid-params "bank must be an integer"))
    (cond
      ((null symtab)
       (%jobj "loaded" :false
              "sym_path" (gbc-sym-path m)
              "count" 0
              "symbols" (%jarr)))
      (has-addr
       (multiple-value-bind (addr _) (%parse-gbc-address m (gethash "address" args))
         (declare (ignore _))
         (multiple-value-bind (sym off)
             (if (fboundp 'resolve-address)
                 (funcall 'resolve-address symtab addr :bank bank)
                 (values nil 0))
           (%jobj "loaded" t
                  "address" addr
                  "address_hex" (format nil "$~4,'0X" addr)
                  "symbol" (and sym (%symbol->json sym))
                  "offset" (or off 0)
                  "formatted" (if (fboundp 'format-address-with-symbol)
                                  (funcall 'format-address-with-symbol symtab addr :bank bank)
                                  (format nil "$~4,'0X" addr))))))
      (query
       (let ((hits (if (fboundp 'search-symbols)
                       (funcall 'search-symbols symtab query :limit limit)
                       nil)))
         (%jobj "loaded" t
                "query" query
                "count" (length hits)
                "symbols" (coerce (mapcar #'%symbol->json hits) 'vector))))
      (t
       (let* ((all (if (fboundp 'symbol-table-entries)
                       (funcall 'symbol-table-entries symtab)
                       nil))
              (slice (subseq all 0 (min limit (length all)))))
         (%jobj "loaded" t
                "total_count" (length all)
                "count" (length slice)
                "symbols" (coerce (mapcar #'%symbol->json slice) 'vector)))))))

(defun %parse-wp-flags (raw)
  (if (null raw)
      '(:write)
      (progn
        (unless (and (vectorp raw) (not (stringp raw)) (plusp (length raw)))
          (%invalid-params "flags must be a non-empty array of \"read\" and/or \"write\""))
        (loop for item across raw
              collect (cond
                        ((and (stringp item) (string-equal item "read")) :read)
                        ((and (stringp item) (string-equal item "write")) :write)
                        (t (%invalid-params "Invalid watchpoint flag: ~S (expected \"read\" or \"write\")" item)))))))

(defun %tool-gbc-breakpoints (m args)
  (let ((action-raw (%arg args "action")))
    (unless (stringp action-raw)
      (%invalid-params "gbc_breakpoints requires string 'action'"))
    (let ((action (string-downcase action-raw)))
      (cond
        ((string= action "list")
         (%jobj "action" "list"
                "breakpoints" (coerce (mapcar #'%breakpoint->json (gbc-list-breakpoints m)) 'vector)
                "watchpoints" (coerce (mapcar #'%breakpoint->json (gbc-list-watchpoints m)) 'vector)))
        ((string= action "add_bp")
         (unless (%arg-present-p args "address")
           (%invalid-params "add_bp requires 'address'"))
         (let ((bank (or (%arg args "bank") -1)))
           (unless (integerp bank) (%invalid-params "bank must be an integer"))
           (multiple-value-bind (addr sym-name)
               (%parse-gbc-address m (gethash "address" args))
             (let ((bp (gbc-add-breakpoint m addr :bank bank :symbol-name sym-name)))
               (%jobj "action" "add_bp"
                      "breakpoint" (%breakpoint->json bp))))))
        ((string= action "remove_bp")
         (let ((id (%arg args "id")))
           (unless (integerp id) (%invalid-params "remove_bp requires integer 'id'"))
           (gbc-remove-breakpoint m id)
           (%jobj "action" "remove_bp" "id" id "removed" t)))
        ((string= action "clear_bp")
         (gbc-clear-breakpoints m)
         (%jobj "action" "clear_bp" "cleared" t))
        ((string= action "add_wp")
         (unless (%arg-present-p args "address")
           (%invalid-params "add_wp requires 'address'"))
         (let ((len (or (%arg args "length") 1))
               (flags (%parse-wp-flags (%arg args "flags"))))
           (unless (and (integerp len) (>= len 1))
             (%invalid-params "length must be a positive integer"))
           (multiple-value-bind (addr sym-name)
               (%parse-gbc-address m (gethash "address" args))
             (let ((wp (gbc-add-watchpoint m addr :length len :flags flags :symbol-name sym-name)))
               (%jobj "action" "add_wp"
                      "watchpoint" (%breakpoint->json wp))))))
        ((string= action "remove_wp")
         (let ((id (%arg args "id")))
           (unless (integerp id) (%invalid-params "remove_wp requires integer 'id'"))
           (gbc-remove-watchpoint m id)
           (%jobj "action" "remove_wp" "id" id "removed" t)))
        ((string= action "clear_wp")
         (gbc-clear-watchpoints m)
         (%jobj "action" "clear_wp" "cleared" t))
        (t
         (%invalid-params "Unknown breakpoints action: ~S" action-raw))))))

(defun %tool-gbc-save-state (m args)
  (let ((slot (%arg args "slot"))
        (file-path (%arg args "file_path")))
    (unless (and (stringp slot) (plusp (length slot)))
      (%invalid-params "gbc_save_state requires a non-empty string 'slot'"))
    (when (and file-path (not (stringp file-path)))
      (%invalid-params "file_path must be a string"))
    (let ((saved (gbc-save-state m slot)))
      (when file-path
        (gbc-save-state-file m file-path))
      (%jobj "slot" (slot-name saved)
             "frame_count" (slot-frame-count saved)
             "file_path" file-path
             "saved" t))))

(defun %tool-gbc-load-state (m args)
  (let ((slot (%arg args "slot"))
        (file-path (%arg args "file_path")))
    (when (and slot (not (stringp slot)))
      (%invalid-params "slot must be a string"))
    (when (and file-path (not (stringp file-path)))
      (%invalid-params "file_path must be a string"))
    (cond
      ((and file-path (plusp (length file-path)))
       (gbc-load-state-file m file-path))
      ((and slot (plusp (length slot)))
       (gbc-load-state m slot))
      (t (%invalid-params "gbc_load_state requires 'slot' or 'file_path'")))
    (let ((cpu (gbc-snapshot-cpu m)))
      (%jobj "slot" slot
             "file_path" file-path
             "frame_count" (cpu-frame-count cpu)
             "pc" (cpu-pc cpu)
             "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))
             "loaded" t))))

(defun %tool-gbc-screenshot (m args)
  (let* ((surf-raw (or (%arg args "surface") "screen"))
         (scale (or (%arg args "scale") 1))
         (path (%arg args "path")))
    (unless (stringp surf-raw)
      (%invalid-params "surface must be a string (screen|tileset|tilemap)"))
    (unless (and (integerp scale) (<= 1 scale 4))
      (%invalid-params "scale must be an integer in 1..4"))
    (when (and path (not (stringp path)))
      (%invalid-params "path must be a string"))
    (let* ((surf-lc (string-downcase surf-raw))
           (surf-kw (cond
                      ((string= surf-lc "screen")  :screen)
                      ((string= surf-lc "tileset") :tileset)
                      ((string= surf-lc "tilemap") :tilemap)
                      (t (%invalid-params "Unknown surface: ~S (expected screen|tileset|tilemap)" surf-raw))))
           (out-path (or (and path (plusp (length path)) path)
                         (namestring
                          (merge-pathnames
                           (format nil "generix-gbc-~A-~D-~D.png"
                                   surf-lc (get-universal-time)
                                   (sb-ext:atomic-incf (car *%screenshot-seq*)))
                           (uiop:temporary-directory))))))
      (multiple-value-bind (written-path w h hash-u32)
          (gbc-capture-screen-png m out-path :surface surf-kw :scale scale)
        (%jobj "path" (if (pathnamep written-path) (namestring written-path) written-path)
               "surface" surf-lc
               "scale" scale
               "width" w
               "height" h
               "pixel_hash" (format nil "~8,'0x" hash-u32)
               "pixel_hash_u32" hash-u32)))))

(defun %tool-gbc-eval-debugger (m args)
  (let ((cmd (%arg args "command")))
    (unless (and (stringp cmd) (plusp (length cmd)))
      (%invalid-params "gbc_eval_debugger requires a non-empty string 'command'"))
    (let ((output (gbc-exec-debugger-cmd m cmd)))
      (%jobj "command" cmd
             "output" (or output "")))))

(defparameter *%mcp-tool-dispatch*
  '(("gbc_status"        . %tool-gbc-status)
    ("gbc_load_rom"      . %tool-gbc-load-rom)
    ("gbc_reload_rom"    . %tool-gbc-reload-rom)
    ("gbc_step"          . %tool-gbc-step)
    ("gbc_set_input"     . %tool-gbc-set-input)
    ("gbc_read_memory"   . %tool-gbc-read-memory)
    ("gbc_write_memory"  . %tool-gbc-write-memory)
    ("gbc_disassemble"   . %tool-gbc-disassemble)
    ("gbc_oam"           . %tool-gbc-oam)
    ("gbc_palettes"      . %tool-gbc-palettes)
    ("gbc_symbols"       . %tool-gbc-symbols)
    ("gbc_breakpoints"   . %tool-gbc-breakpoints)
    ("gbc_save_state"    . %tool-gbc-save-state)
    ("gbc_load_state"    . %tool-gbc-load-state)
    ("gbc_screenshot"    . %tool-gbc-screenshot)
    ("gbc_eval_debugger" . %tool-gbc-eval-debugger)))

;;; ---------------------------------------------------------------------------
;;; 5. MCP Resource Definitions & Reader
;;; ---------------------------------------------------------------------------

(defun gbc-mcp-resource-definitions ()
  "Return the vector of MCP resource descriptors exposed by Generix GBC Studio."
  (%jarr
   (%jobj "uri" "gbc://state/summary"
          "name" "GBC State Summary"
          "description" "Rich Markdown summary of ROM, CPU, banks, PPU, breakpoints, visible OAM, and disassembly around PC."
          "mimeType" "text/markdown")
   (%jobj "uri" "gbc://state/cpu"
          "name" "GBC CPU State"
          "description" "JSON snapshot of SM83 CPU registers, flags, banks, PPU/interrupt registers, and timing."
          "mimeType" "application/json")
   (%jobj "uri" "gbc://state/oam"
          "name" "GBC OAM Sprites"
          "description" "JSON snapshot of all 40 decoded OAM sprite entries."
          "mimeType" "application/json")
   (%jobj "uri" "gbc://state/palettes"
          "name" "GBC Palettes"
          "description" "JSON snapshot of all 8 BG and 8 OBJ CGB palettes."
          "mimeType" "application/json")))

(defun %read-mcp-resource (m uri)
  (cond
    ((string= uri "gbc://state/summary")
     (let ((spec (%build-gbc-machine-packet-spec m :standard)))
       (%jobj "contents"
              (%jarr (%jobj "uri" uri
                            "mimeType" "text/markdown"
                            "text" (%packet-spec->markdown spec))))))
    ((string= uri "gbc://state/cpu")
     (%jobj "contents"
            (%jarr (%jobj "uri" uri
                          "mimeType" "application/json"
                          "text" (%json-encode (%cpu->json (gbc-snapshot-cpu m)))))))
    ((string= uri "gbc://state/oam")
     (%jobj "contents"
            (%jarr (%jobj "uri" uri
                          "mimeType" "application/json"
                          "text" (%json-encode (%machine-oam-json m :visible-only nil))))))
    ((string= uri "gbc://state/palettes")
     (%jobj "contents"
            (%jarr (%jobj "uri" uri
                          "mimeType" "application/json"
                          "text" (%json-encode (%machine-palettes-json m))))))
    (t (%invalid-params "Unknown resource URI: ~S" uri))))

;;; ---------------------------------------------------------------------------
;;; 6. JSON-RPC 2.0 Request Dispatcher
;;; ---------------------------------------------------------------------------

(defun %jsonrpc-result (id result)
  (%jobj "jsonrpc" "2.0"
         "id" id
         "result" result))

(defun %jsonrpc-error (id code message &optional data)
  (let ((err (%jobj "code" code "message" message)))
    (when data (setf (gethash "data" err) data))
    (%jobj "jsonrpc" "2.0"
           "id" id
           "error" err)))

(defun %dispatch-mcp-request-inner (server request-hash)
  (unless (hash-table-p request-hash)
    (return-from %dispatch-mcp-request-inner
      (%jsonrpc-error nil -32600 "Invalid Request: expected JSON object")))
  (multiple-value-bind (id has-id-p) (gethash "id" request-hash)
    (let ((method (gethash "method" request-hash))
          (params (gethash "params" request-hash)))
      (unless (stringp method)
        (return-from %dispatch-mcp-request-inner
          (when has-id-p
            (%jsonrpc-error id -32600 "Invalid Request: missing string 'method'"))))
      ;; Notifications without an "id" field produce no JSON-RPC response.
      (when (and (not has-id-p)
                 (or (string= method "notifications/initialized")
                     (string= method "initialized")
                     (string= method "notifications/cancelled")))
        (when (or (string= method "notifications/initialized")
                  (string= method "initialized"))
          (setf (%mcp-server-initialized-p server) t))
        (return-from %dispatch-mcp-request-inner nil))
      (handler-case
          (let ((result
                  (cond
                    ((string= method "initialize")
                     (setf (%mcp-server-initialized-p server) t)
                     (%jobj "protocolVersion" *%mcp-protocol-version*
                            "capabilities" (%jobj "tools" (%jobj "listChanged" :false)
                                                  "resources" (%jobj "subscribe" :false
                                                                     "listChanged" :false))
                            "serverInfo" (%jobj "name" *%mcp-server-name*
                                                "version" *%mcp-server-version*)))
                    ((or (string= method "notifications/initialized")
                         (string= method "initialized"))
                     (setf (%mcp-server-initialized-p server) t)
                     (%jobj))
                    ((string= method "ping")
                     (%jobj))
                    ((string= method "tools/list")
                     (%jobj "tools" (gbc-mcp-tool-definitions)))
                    ((string= method "tools/call")
                     (unless (hash-table-p params)
                       (%invalid-params "tools/call requires object 'params'"))
                     (let* ((name (gethash "name" params))
                            (args (or (gethash "arguments" params) (%jobj))))
                       (unless (stringp name)
                         (%invalid-params "tools/call requires string 'name'"))
                       (unless (hash-table-p args)
                         (%invalid-params "tools/call 'arguments' must be an object"))
                       (let* ((entry (assoc name *%mcp-tool-dispatch* :test #'string=))
                              (handler (if entry
                                           (cdr entry)
                                           (cddr (assoc name *%extra-mcp-tools* :test #'string=)))))
                         (unless handler
                           (%invalid-params "Unknown tool: ~A" name))
                         (let ((m (%resolve-server-machine server)))
                           (handler-case
                               (let* ((payload (funcall handler m args))
                                      (json-text (%json-encode payload)))
                                 (%jobj "content" (%jarr (%jobj "type" "text" "text" json-text))
                                        "structuredContent" payload
                                        "isError" :false))
                             (%mcp-invalid-params (e) (error e))
                             (error (e)
                               (let ((msg (princ-to-string e)))
                                 (%jobj "content" (%jarr (%jobj "type" "text" "text" msg))
                                        "isError" t))))))))
                    ((string= method "resources/list")
                     (%jobj "resources" (gbc-mcp-resource-definitions)))
                    ((string= method "resources/read")
                     (unless (hash-table-p params)
                       (%invalid-params "resources/read requires object 'params'"))
                     (let ((uri (gethash "uri" params)))
                       (unless (stringp uri)
                         (%invalid-params "resources/read requires string 'uri'"))
                       (%read-mcp-resource (%resolve-server-machine server) uri)))
                    (t
                     (return-from %dispatch-mcp-request-inner
                       (when has-id-p
                         (%jsonrpc-error id -32601 (format nil "Method not found: ~A" method))))))))
            (when has-id-p
              (%jsonrpc-result id result)))
        (%mcp-invalid-params (e)
          (when has-id-p
            (%jsonrpc-error id -32602 (%mcp-error-message e))))
        (error (e)
          (when has-id-p
            (%jsonrpc-error id -32603 (princ-to-string e))))))))

(defun dispatch-mcp-request (server request-hash)
  "Synchronously dispatch a parsed JSON-RPC REQUEST-HASH against SERVER.
Returns the response hash-table, or NIL for notifications."
  (%call-in-server-context
   server
   (lambda () (%dispatch-mcp-request-inner server request-hash))
   :from-worker-thread nil))

(defun %handle-mcp-json-line-internal (server line &key from-worker-thread)
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
    (when (zerop (length trimmed))
      (return-from %handle-mcp-json-line-internal nil))
    (let ((parsed (handler-case (json:parse-json trimmed)
                    (error (e)
                      (return-from %handle-mcp-json-line-internal
                        (%json-encode (%jsonrpc-error nil -32700
                                                      (format nil "Parse error: ~A" e))))))))
      (let ((resp (%call-in-server-context
                   server
                   (lambda () (%dispatch-mcp-request-inner server parsed))
                   :from-worker-thread from-worker-thread)))
        (when resp
          (%json-encode resp))))))

(defun handle-mcp-json-line (server line)
  "Parse and dispatch one JSON-RPC LINE against SERVER synchronously.
Returns the encoded JSON response line, or NIL for notifications/blank lines."
  (%handle-mcp-json-line-internal server line :from-worker-thread nil))

;;; ---------------------------------------------------------------------------
;;; 7. Unix Domain Socket Listener Lifecycle
;;; ---------------------------------------------------------------------------

(defun %mcp-monotonic-seconds ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun %mcp-send-octets (sock octets)
  (let ((total (length octets))
        (sent 0)
        (fd (sb-bsd-sockets:socket-file-descriptor sock))
        (deadline (+ (%mcp-monotonic-seconds) *gbc-mcp-line-timeout*)))
    (loop while (< sent total) do
      (let ((rem (- deadline (%mcp-monotonic-seconds))))
        (when (<= rem 0.0d0) (error "Timed out writing MCP response"))
        (sb-sys:wait-until-fd-usable fd :output (min 0.25d0 rem)))
      (let* ((slice (if (zerop sent) octets (subseq octets sent)))
             (n (handler-case (sb-bsd-sockets:socket-send sock slice (length slice) :nosignal t)
                  (sb-bsd-sockets:interrupted-error () nil)
                  (sb-bsd-sockets:try-again-error () nil))))
        (cond ((null n))
              ((> n 0) (incf sent n))
              (t (error "Short write to MCP client")))))))

(defun %serve-mcp-client (server client-sock)
  (let ((fd (sb-bsd-sockets:socket-file-descriptor client-sock))
        (line-buf (make-array 512 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
        (chunk-pos 0)
        (chunk-end 0)
        (max-bytes (max 1024 *gbc-mcp-max-line-bytes*)))
    (labels ((send-line (text)
               (let ((octets (sb-ext:string-to-octets
                              (concatenate 'string text (string #\Newline))
                              :external-format :utf-8)))
                 (%mcp-send-octets client-sock octets)))
             (read-bounded-line ()
               (setf (fill-pointer line-buf) 0)
               (let ((partial-deadline nil))
                 (loop
                   ;; Drain any buffered bytes from previous recv() first.
                   (loop while (< chunk-pos chunk-end) do
                     (let ((b (aref chunk chunk-pos)))
                       (incf chunk-pos)
                       (when (= b 10)
                         (return-from read-bounded-line
                           (sb-ext:octets-to-string line-buf :external-format :utf-8)))
                       (when (>= (fill-pointer line-buf) max-bytes)
                         (return-from read-bounded-line :oversized))
                       (vector-push-extend b line-buf)
                       (unless partial-deadline
                         (setf partial-deadline (+ (%mcp-monotonic-seconds) *gbc-mcp-line-timeout*)))))
                   (unless (mcp-server-running-p server)
                     (return-from read-bounded-line :eof))
                   (when (and partial-deadline (>= (%mcp-monotonic-seconds) partial-deadline))
                     (return-from read-bounded-line :timeout))
                   (let ((wait-sec (if partial-deadline
                                       (min 0.1d0 (max 0.005d0 (- partial-deadline (%mcp-monotonic-seconds))))
                                       0.1d0)))
                     (when (sb-sys:wait-until-fd-usable fd :input wait-sec)
                       (multiple-value-bind (_data n)
                           (handler-case (sb-bsd-sockets:socket-receive client-sock chunk (length chunk))
                             (sb-bsd-sockets:interrupted-error () (values nil :retry))
                             (sb-bsd-sockets:try-again-error () (values nil :retry))
                             (sb-bsd-sockets:socket-error () (values nil 0)))
                         (declare (ignore _data))
                         (cond
                           ((or (null n) (eq n :retry)))
                           ((zerop n)
                            (return-from read-bounded-line
                              (if (plusp (fill-pointer line-buf))
                                  (sb-ext:octets-to-string line-buf :external-format :utf-8)
                                  :eof)))
                           (t
                            (setf chunk-pos 0 chunk-end n))))))))))
      (unwind-protect
           (handler-case
               (progn
                 (setf (sb-bsd-sockets:non-blocking-mode client-sock) t)
                 (loop while (mcp-server-running-p server)
                       for line = (read-bounded-line)
                       until (member line '(:eof :timeout))
                       do (cond
                            ((eq line :oversized)
                             (send-line (%json-encode
                                         (%jsonrpc-error nil -32600
                                                         "Invalid Request: line exceeds maximum byte limit")))
                             (return))
                            (t
                             (let ((resp (%handle-mcp-json-line-internal
                                          server line :from-worker-thread t)))
                               (when resp (send-line resp)))))))
             (error () nil))
        (ignore-errors (sb-bsd-sockets:socket-close client-sock))))))

(defun %mcp-accept-loop (server)
  (let ((sock (%mcp-server-socket server)))
    (loop while (mcp-server-running-p server) do
      (handler-case
          (let ((fd (sb-bsd-sockets:socket-file-descriptor sock)))
            (when (and fd (>= fd 0)
                       (sb-sys:wait-until-fd-usable fd :input 0.05))
              (when (mcp-server-running-p server)
                (let ((client (handler-case (sb-bsd-sockets:socket-accept sock)
                                (sb-bsd-sockets:interrupted-error () nil)
                                (sb-bsd-sockets:socket-error () nil))))
                  (when client
                    (let ((th (sb-thread:make-thread
                               (lambda ()
                                 (unwind-protect (%serve-mcp-client server client)
                                   (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                                     (setf (%mcp-server-client-threads server)
                                           (delete sb-thread:*current-thread*
                                                   (%mcp-server-client-threads server))))))
                               :name "generix-gbc-mcp-client")))
                      (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                        (push th (%mcp-server-client-threads server)))))))))
        (error ()
          (unless (mcp-server-running-p server) (return))
          (sleep 0.02))))))

(defun start-gbc-mcp-server (&key machine socket-path)
  "Start the Generix GBC Studio JSON-RPC 2.0 MCP server on a Unix domain socket.
Stops any existing running *GBC-MCP-SERVER* first to prevent leaked listener threads/sockets.
Returns the GBC-MCP-SERVER instance and stores it in *GBC-MCP-SERVER*."
  (when *gbc-mcp-server*
    (stop-gbc-mcp-server *gbc-mcp-server*))
  (let* ((path (let ((p (or socket-path (default-gbc-mcp-socket-path))))
                 (if (pathnamep p) (namestring p) p)))
         (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (server (make-instance 'gbc-mcp-server
                                :machine machine
                                :socket-path path))
         (started nil))
    (unwind-protect
         (progn
           (ensure-directories-exist (pathname path))
           (ignore-errors (sb-posix:unlink path))
           (sb-bsd-sockets:socket-bind sock path)
           (sb-bsd-sockets:socket-listen sock 16)
           (setf (sb-bsd-sockets:non-blocking-mode sock) t
                 (%mcp-server-socket server) sock
                 (mcp-server-running-p server) t
                 (%mcp-server-thread server)
                 (sb-thread:make-thread (lambda () (%mcp-accept-loop server))
                                        :name "generix-gbc-mcp-listener")
                 *gbc-mcp-server* server
                 started t)
           server)
      (unless started
        (setf (mcp-server-running-p server) nil)
        (ignore-errors (sb-bsd-sockets:socket-close sock))
        (ignore-errors (sb-posix:unlink path))))))

(defun stop-gbc-mcp-server (&optional (server *gbc-mcp-server*))
  "Stop SERVER cleanly, close its Unix domain socket, and remove the socket file."
  (when server
    (setf (mcp-server-running-p server) nil)
    (let ((th (%mcp-server-thread server)))
      (when (and th (sb-thread:thread-alive-p th)
                 (not (eq th sb-thread:*current-thread*)))
        (ignore-errors (sb-thread:join-thread th :timeout 1.0))
        (when (sb-thread:thread-alive-p th)
          (ignore-errors (sb-thread:terminate-thread th))))
      (setf (%mcp-server-thread server) nil))
    (let ((clients (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                     (prog1 (%mcp-server-client-threads server)
                       (setf (%mcp-server-client-threads server) nil)))))
      (dolist (ct clients)
        (when (and ct (sb-thread:thread-alive-p ct)
                   (not (eq ct sb-thread:*current-thread*)))
          (ignore-errors (sb-thread:join-thread ct :timeout 0.5))
          (when (sb-thread:thread-alive-p ct)
            (ignore-errors (sb-thread:terminate-thread ct))))))
    (when (%mcp-server-socket server)
      (ignore-errors (sb-bsd-sockets:socket-close (%mcp-server-socket server)))
      (setf (%mcp-server-socket server) nil))
    (when (mcp-server-socket-path server)
      (ignore-errors (sb-posix:unlink (mcp-server-socket-path server))))
    (when (eq *gbc-mcp-server* server)
      (setf *gbc-mcp-server* nil))
    t))
