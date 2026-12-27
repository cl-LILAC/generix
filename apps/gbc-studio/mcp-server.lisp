;;;; Pure-SBCL JSON-RPC 2.0 Model Context Protocol (MCP) Server for CHROMA Studio.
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
(defparameter *%mcp-server-version* "0.3.0")
(defvar *gbc-mcp-build-commit* nil
  "Cached short git commit hash (or \"unknown\") reported in serverInfo and gbc_status.")
(defvar *current-mcp-server* nil
  "Dynamically bound to the active GBC-MCP-SERVER while dispatching a tool call.")
(defvar *mcp-slice-runner* nil
  "When bound inside a cooperative live-socket MCP call, a 1-arg function
(LAMBDA (THUNK) ...) that runs THUNK as one bounded main-loop turn.")
(defparameter *gbc-mcp-max-line-bytes* (* 2 1024 1024)
  "Maximum allowed UTF-8 byte length of a single JSON-RPC request line on the MCP socket.")
(defparameter *gbc-mcp-line-timeout* 5.0d0
  "Maximum seconds to wait for the remainder of a partial JSON-RPC request line.")
(defparameter *gbc-mcp-max-frame-steps* 3600
  "Maximum frames executed in a single gbc_step frame call (~60s emulated).")
(defparameter *gbc-mcp-live-frame-slice* 200
  "Maximum frames executed per compositor main-loop turn during cooperative live stepping.")
(defparameter *gbc-mcp-live-scanline-slice* 2000
  "Maximum scanlines executed per compositor main-loop turn during cooperative live stepping.")
(defparameter *gbc-mcp-live-insn-slice* 25000
  "Maximum SM83 instructions executed per compositor main-loop turn during cooperative live stepping.")
(defparameter *gbc-mcp-max-scanline-steps* 4096
  "Maximum scanlines executed in a single gbc_step scanline call.")
(defparameter *gbc-mcp-max-insn-steps* 100000
  "Maximum instructions executed in a single gbc_step instruction call.")
(defparameter *gbc-mcp-max-cycles* 25165824
  "Maximum SM83 cycles executed in a single gbc_step until_break call (~6s emulated).")

(defun %mcp-resolve-build-commit ()
  "Return cached short git HEAD commit for Generix, or \"unknown\"."
  (or *gbc-mcp-build-commit*
      (setf *gbc-mcp-build-commit*
            (let ((env (sb-ext:posix-getenv "GENERIX_BUILD_COMMIT")))
              (if (and (stringp env) (plusp (length env)))
                  (string-trim '(#\Space #\Tab #\Newline #\Return) env)
                  (or (ignore-errors
                        (let* ((root (or (sb-ext:posix-getenv "GENERIX_ROOT") "."))
                               (out (with-output-to-string (s)
                                      (let ((p (sb-ext:run-program
                                                "git" (list "-C" root "rev-parse" "--short" "HEAD")
                                                :search t :output s :error nil)))
                                        (unless (zerop (sb-ext:process-exit-code p))
                                          (return-from %mcp-resolve-build-commit "unknown")))))
                               (trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) out)))
                          (when (plusp (length trimmed)) trimmed)))
                      "unknown"))))))

(defvar *gbc-mcp-socket-path* nil
  "Optional override Unix socket path for CHROMA Studio MCP server.")

(defvar *gbc-mcp-server* nil
  "The active GBC-MCP-SERVER instance, if running.")

(defvar *%screenshot-seq* (list 0))

(defun default-gbc-mcp-socket-path ()
  "Return the default Unix domain socket path for the CHROMA Studio MCP server."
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
  ((machine        :initarg :machine     :initform nil   :accessor mcp-server-machine)
   (socket-path    :initarg :socket-path :initform nil   :accessor mcp-server-socket-path)
   (transport      :initarg :transport   :initform :live :accessor mcp-server-transport)
   (running-p      :initform nil         :accessor mcp-server-running-p)
   (socket         :initform nil         :accessor %mcp-server-socket)
   (socket-identity :initform nil        :accessor %mcp-server-socket-identity)
   (thread         :initform nil         :accessor %mcp-server-thread)
   (lock           :initform (sb-thread:make-mutex :name "generix-gbc-mcp") :reader %mcp-server-lock)
   (client-threads :initform nil         :accessor %mcp-server-client-threads)
   (rewind-buffer  :initarg :rewind-buffer :initform nil :accessor mcp-server-rewind-buffer)
   (initialized-p  :initform nil         :accessor %mcp-server-initialized-p)))

(defun mcp-server-client-count (server)
  "Return the number of currently connected Unix-socket MCP clients."
  (if server
      (sb-thread:with-recursive-lock ((%mcp-server-lock server))
        (length (%mcp-server-client-threads server)))
      0))

(defun %resolve-server-rewind-buffer (&optional (server *current-mcp-server*))
  "Return an attached studio's rewind buffer or SERVER's own rewind buffer (lazily created)."
  (or (and (boundp '*active-gbc-studio*)
           *active-gbc-studio*
           (fboundp 'studio-rewind-buffer)
           (or (null server)
               (null (mcp-server-machine server))
               (eq (mcp-server-machine server) (studio-machine *active-gbc-studio*)))
           (studio-rewind-buffer *active-gbc-studio*))
      (when server
        (or (mcp-server-rewind-buffer server)
            (when (fboundp 'make-gbc-rewind-buffer)
              (setf (mcp-server-rewind-buffer server)
                    (funcall 'make-gbc-rewind-buffer :capacity 180 :interval-frames 4)))))))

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

(defun %mcp-call-in-slice (thunk)
  "Run THUNK inside the active cooperative main-loop slice runner if bound, else directly."
  (if *mcp-slice-runner*
      (funcall *mcp-slice-runner* thunk)
      (funcall thunk)))

(defun %mcp-resolve-attached-studio (&optional (server *current-mcp-server*) machine)
  "Return *ACTIVE-GBC-STUDIO* when bound and attached to MACHINE (or SERVER's machine).
Always returns NIL for :HEADLESS servers."
  (when (and (not (and server (eq (mcp-server-transport server) :headless)))
             (boundp '*active-gbc-studio*) *active-gbc-studio* (fboundp 'studio-machine))
    (let* ((st *active-gbc-studio*)
           (sm (funcall 'studio-machine st))
           (m (or machine (and server (mcp-server-machine server)))))
      (when (or (null m) (eq sm m))
        st))))

(defun %mcp-transport-label (server)
  "Return human-readable transport string: \"headless\", \"live-studio\", or \"live-socket\"."
  (cond
    ((and server (eq (mcp-server-transport server) :headless)) "headless")
    ((%mcp-resolve-attached-studio server) "live-studio")
    (t "live-socket")))

(defun %mcp-active-chroma-program-name ()
  "Return active CHROMA program name string if generix.chroma:*active-chroma-program* is set, else NIL."
  (let* ((pkg (find-package :generix.chroma))
         (sym (and pkg (find-symbol "*ACTIVE-CHROMA-PROGRAM*" pkg)))
         (fn (and pkg (find-symbol "PROGRAM-NAME" pkg)))
         (prog (and sym (boundp sym) (symbol-value sym))))
    (when (and prog fn (fboundp fn))
      (ignore-errors (funcall fn prog)))))

(defparameter *%mcp-readonly-tools*
  '("gbc_status" "gbc_read_memory" "gbc_disassemble" "gbc_oam" "gbc_palettes"
    "gbc_symbols" "gbc_screenshot" "gbc_apu_status" "gbc_tilemap"
    "chroma_inspect_program" "chroma_disassemble_proc" "chroma_inspect_scene"
    "chroma_import_uge" "chroma_vram_provenance" "chroma_find_free_space"
    "gbc_lockstep_diff")
  "MCP tools that never mutate emulator state and need no Studio UI refresh.")

(defparameter *%mcp-cooperative-tools*
  '("gbc_step" "gbc_tap" "gbc_run_until" "chroma_run_scenario" "chroma_profile_procs")
  "Long-running MCP tools that execute cooperatively across bounded main-loop slices when live.")

(defun %mcp-sync-attached-studio (server machine &optional tool-name)
  "Refresh an attached live CHROMA Studio window after an MCP state change."
  (let ((st (%mcp-resolve-attached-studio server machine)))
    (when st
      (ignore-errors
        (when (and tool-name (member tool-name '("gbc_load_rom" "gbc_reload_rom") :test #'string=))
          (when (fboundp '(setf studio-rom-path))
            (funcall (fdefinition '(setf studio-rom-path)) (gbc-rom-path machine) st))
          (when (fboundp '(setf studio-status-message))
            (funcall (fdefinition '(setf studio-status-message))
                     (format nil "MCP loaded ~A" (or (gbc-rom-title machine) ""))
                     st)))
        (when (fboundp '%studio-bump-revision)
          (funcall '%studio-bump-revision st))
        (when (fboundp '%studio-sync)
          (funcall '%studio-sync st :force t))))))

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
           "backend" (string-downcase (symbol-name (gbc-backend m)))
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
  "Return the vector of all built-in (24) plus registered extension MCP tool descriptors."
  (let ((base
          (list
           (%jobj "name" "gbc_status"
          "description" "Get GBC machine status: server PID, transport, actual backend, ROM metadata, hardware model, CPU registers/flags, banks, PPU/interrupt registers, stop event, and CPU usage."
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
   (%jobj "name" "gbc_link"
          "description" "Test a serial cable between two isolated CGBs. Start boots the loaded cartridge twice unless paths override it (B defaults to A). Step holds independent buttons for 1..180 frame intervals then releases. Disconnect simulates unplugging without resetting. Read and screenshot require side a or b. Close frees both cores."
          "inputSchema" (%schema-obj
                         (%jobj "action" (%jobj "type" "string" "enum"
                                                (%jarr "start" "step" "status" "disconnect" "connect" "read" "screenshot" "close"))
                                "rom_a_path" (%jobj "type" "string")
                                "rom_b_path" (%jobj "type" "string")
                                "frames" (%jobj "type" "integer" "minimum" 1 "maximum" 180)
                                "buttons_a" (%jobj "description" "Player A button array or byte mask.")
                                "buttons_b" (%jobj "description" "Player B button array or byte mask.")
                                "side" (%jobj "type" "string" "enum" (%jarr "a" "b"))
                                "address" (%jobj "description" "Bus address or region offset.")
                                "length" (%jobj "type" "integer" "minimum" 1 "maximum" 4096)
                                "region" (%jobj "type" "string")
                                "scale" (%jobj "type" "integer" "minimum" 1 "maximum" 4)
                                "path" (%jobj "type" "string")
                                "include_image" (%jobj "type" "boolean"))
                         :required '("action")))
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
                                "buttons" (%jobj "description" "Optional array of button names or 0..255 bitmask held during the step.")
                                "record_rewind" (%jobj "type" "boolean" "default" :false
                                                       "description" "When true (frame mode), snapshot state into the rewind ring before stepping."))))
   (%jobj "name" "gbc_tap"
          "description" "Tap Game Boy joypad buttons (hold N frames then release M frames), either as a single tap or a multi-step input sequence in one call. Executes cooperatively in live Studio."
          "inputSchema" (%schema-obj
                         (%jobj "buttons" (%jobj "description" "Single tap button names array (e.g. [\"a\"]) or 0..255 bitmask. Mutually exclusive with 'sequence'.")
                                "hold_frames" (%jobj "type" "integer" "minimum" 1 "default" 4
                                                     "description" "Frames to hold buttons (default 4). Also acts as default for sequence entries that omit hold_frames.")
                                "release_frames" (%jobj "type" "integer" "minimum" 0 "default" 6
                                                        "description" "Frames to release buttons after holding (default 6). Also acts as default for sequence entries that omit release_frames.")
                                "sequence" (%jobj "type" "array"
                                                  "description" "Multi-step tap sequence: array of {buttons, hold_frames?, release_frames?} objects."
                                                  "items" (%schema-obj
                                                           (%jobj "buttons" (%jobj "description" "Button names array or 0..255 bitmask for this step.")
                                                                  "hold_frames" (%jobj "type" "integer" "minimum" 1
                                                                                       "description" "Optional frames to hold for this step.")
                                                                  "release_frames" (%jobj "type" "integer" "minimum" 0
                                                                                          "description" "Optional frames to release after this step."))
                                                           :required '("buttons")))
                                "record_rewind" (%jobj "type" "boolean" "default" :false
                                                       "description" "When true, snapshot state into the rewind ring before executing the tap sequence."))))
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
          "description" "Capture the GBC screen (160x144), tileset (256x192), or tilemap (256x256) as a PNG, returning metadata plus an inline MCP image/png content block by default."
          "inputSchema" (%schema-obj
                         (%jobj "surface" (%jobj "type" "string"
                                                 "enum" (%jarr "screen" "tileset" "tilemap")
                                                 "default" "screen"
                                                 "description" "Surface to capture.")
                                "scale" (%jobj "type" "integer" "minimum" 1 "maximum" 4 "default" 1
                                               "description" "Integer nearest-neighbor scale factor (1..4).")
                                "path" (%jobj "type" "string" "description" "Optional output PNG path (defaults to a temporary file).")
                                "include_image" (%jobj "type" "boolean" "default" t
                                                       "description" "When true (default), include an inline base64 image/png MCP content block alongside the JSON metadata."))))
   (%jobj "name" "gbc_eval_debugger"
          "description" "Run a backend debugger command string and return its captured output."
          "inputSchema" (%schema-obj
                         (%jobj "command" (%jobj "type" "string" "description" "Debugger command to execute."))
                         :required '("command")))
   (%jobj "name" "gbc_run_until"
          "description" "Run emulation until a target condition is met (PC/symbol hit, VBlank, LY scanline, WRAM byte equality, or breakpoint) up to max_frames."
          "inputSchema" (%schema-obj
                         (%jobj "until" (%jobj "type" "string"
                                               "enum" (%jarr "pc" "vblank" "wram_eq" "ly" "break")
                                               "description" "Stop condition kind.")
                                "pc" (%jobj "description" "Target PC address (integer/hex string) or symbol name (for until='pc').")
                                "address" (%jobj "description" "Target bus address or symbol name (for until='wram_eq').")
                                "value" (%jobj "type" "integer" "minimum" 0 "maximum" 255 "description" "Expected masked byte value (for until='wram_eq').")
                                "mask" (%jobj "type" "integer" "minimum" 0 "maximum" 255 "default" 255 "description" "Bitmask applied before comparing value (for until='wram_eq').")
                                "ly" (%jobj "type" "integer" "minimum" 0 "maximum" 153 "default" 144 "description" "Target LY scanline (for until='ly').")
                                "max_frames" (%jobj "type" "integer" "minimum" 1 "maximum" 3600 "default" 300 "description" "Maximum frames to run before timing out.")
                                "buttons" (%jobj "description" "Optional button names array or 0..255 mask held while running."))
                         :required '("until")))
   (%jobj "name" "gbc_rewind"
          "description" "Control the in-memory GBC rewind ring buffer: inspect status, push a snapshot, step back N snapshots, or clear."
          "inputSchema" (%schema-obj
                         (%jobj "action" (%jobj "type" "string"
                                                "enum" (%jarr "status" "push" "step_back" "clear")
                                                "description" "Rewind buffer action.")
                                "steps" (%jobj "type" "integer" "minimum" 1 "maximum" 180 "default" 1 "description" "Number of snapshots to step back (for step_back).")
                                "force" (%jobj "type" "boolean" "default" t "description" "Force immediate push regardless of interval (for push)."))
                         :required '("action")))
   (%jobj "name" "gbc_apu_status"
          "description" "Inspect live GBC APU state: NR52/NR51/NR50 master control, CH1-CH4 live amplitude levels, NR10-NR44 registers, sample rate, and queued stereo audio frames."
          "inputSchema" (%schema-obj (%jobj)))
   (%jobj "name" "gbc_capture_audio"
          "description" "Clear audio queue, step N frames while capturing 48 kHz stereo SameBoy PCM, return per-channel RMS/peak amplitude stats, and optionally write a 16-bit stereo WAV file."
          "inputSchema" (%schema-obj
                         (%jobj "frames" (%jobj "type" "integer" "minimum" 1 "maximum" 300 "default" 30
                                                "description" "Number of GBC frames to capture (~60 fps).")
                                "wav_path" (%jobj "type" "string" "description" "Optional output .wav file path.")
                                "buttons" (%jobj "description" "Optional buttons held during audio capture."))))
   (%jobj "name" "gbc_cdl_control"
          "description" "Control the Code/Data Logger (CDL) on the active GBC machine: start, stop, reset, or inspect coverage statistics."
          "inputSchema" (%schema-obj
                         (%jobj "action" (%jobj "type" "string"
                                                "enum" (%jarr "start" "stop" "reset" "stats")
                                                "description" "CDL lifecycle action."))
                         :required '("action")))
   (%jobj "name" "gbc_tilemap"
          "description" "Decode the active BG or Window 32x32 tilemap (tile indices and CGB bank/palette/flip/priority attributes) plus LCDC/scroll registers."
          "inputSchema" (%schema-obj
                         (%jobj "map" (%jobj "type" "string"
                                             "enum" (%jarr "bg" "window" "9800" "9c00")
                                             "default" "bg"
                                             "description" "Which tilemap to read.")
                                "x" (%jobj "type" "integer" "minimum" 0 "maximum" 31 "default" 0 "description" "Start tile column.")
                                "y" (%jobj "type" "integer" "minimum" 0 "maximum" 31 "default" 0 "description" "Start tile row.")
                                "w" (%jobj "type" "integer" "minimum" 1 "maximum" 32 "default" 20 "description" "Width in tiles.")
                                "h" (%jobj "type" "integer" "minimum" 1 "maximum" 32 "default" 18 "description" "Height in tiles."))))
    (%jobj "name" "gbc_studio_ui"
           "description" "Inspect or control the live attached CHROMA Studio window UI: switch deck (lab|make|hack), tab, view mode (debug|play|blinkenlights), running state (pause/resume), or attach/reconnect to a live Studio socket in --mode auto."
           "inputSchema" (%schema-obj
                          (%jobj "action" (%jobj "type" "string"
                                                 "enum" (%jarr "status" "select_deck" "select_tab" "view_mode" "set_running" "attach" "reconnect")
                                                 "default" "status"
                                                 "description" "Studio UI action to perform (use attach or reconnect in --mode auto to switch from headless to a live Studio socket even when a headless ROM is loaded).")
                                 "deck" (%jobj "type" "string"
                                               "enum" (%jarr "lab" "make" "hack")
                                               "description" "Target deck for select_deck (or optional deck qualifier for select_tab).")
                                 "tab" (%jobj "type" "string"
                                              "description" "Target tab name (LAB: cpu|vram|oam|memory|breaks|ram|cdl|diff|link; MAKE: cart|spr|pal|map|sfx|uge|data; HACK: code|lift|patch|diff).")
                                 "mode" (%jobj "type" "string"
                                               "enum" (%jarr "debug" "play" "blinkenlights")
                                               "description" "Target view mode for view_mode.")
                                 "running" (%jobj "type" "boolean"
                                                  "description" "True to run, false to pause (for set_running).")))))))
    (coerce (append base (mapcar #'cadr *%extra-mcp-tools*)) 'vector)))

(defun %tool-gbc-status (m args)
  (declare (ignore args))
  (let ((st (%machine-status-json m))
        (srv *current-mcp-server*))
    (setf (gethash "link_active" st) (%jbool (%cable m))
          (gethash "mcp_transport" st) (%mcp-transport-label srv)
          (gethash "studio_attached" st) (%jbool (not (null (%mcp-resolve-attached-studio srv m))))
          (gethash "server_pid" st) (sb-posix:getpid)
          (gethash "socket_path" st) (and srv (mcp-server-socket-path srv))
          (gethash "tool_count" st) (length (gbc-mcp-tool-definitions))
          (gethash "build_commit" st) (%mcp-resolve-build-commit)
          (gethash "active_chroma_program" st) (%mcp-active-chroma-program-name))
    st))

(defun %mcp-clear-stale-chroma-program (m)
  "Clear generix.chroma:*active-chroma-program* if it no longer matches the ROM loaded in M."
  (let* ((pkg (find-package :generix.chroma))
         (active-sym (and pkg (find-symbol "*ACTIVE-CHROMA-PROGRAM*" pkg)))
         (match-fn (and pkg (find-symbol "%PROGRAM-MATCHES-MACHINE-P" pkg))))
    (when (and active-sym (boundp active-sym) (symbol-value active-sym))
      (let ((prog (symbol-value active-sym)))
        (unless (and match-fn (fboundp match-fn)
                     (ignore-errors (funcall match-fn prog m)))
          (setf (symbol-value active-sym) nil))))))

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
    (%mcp-clear-stale-chroma-program m)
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
         (btn-mask (when has-buttons (%parse-gbc-buttons (gethash "buttons" args))))
         (record-rewind (%json-truthy-p (%arg args "record_rewind"))))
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
           (prev-mask (%mcp-call-in-slice (lambda () (gbc-key-mask m))))
           (rb (%resolve-server-rewind-buffer))
           (ev nil))
      (unless (member mode '("frame" "instruction" "scanline" "until_break") :test #'string=)
        (%invalid-params "Unknown step mode: ~S (expected frame|instruction|scanline|until_break)" mode-raw))
      (unwind-protect
           (progn
             (when has-buttons
               (%mcp-call-in-slice (lambda () (setf (gbc-key-mask m) btn-mask))))
             (setf ev
                   (cond
                     ((string= mode "frame")
                      (let ((rem effective-count)
                            (slice-lim (if *mcp-slice-runner* *gbc-mcp-live-frame-slice* effective-count))
                            (last (make-gbc-stop-event :reason :frame)))
                        (loop while (plusp rem) do
                          (let ((chunk (min rem slice-lim)))
                            (setf last
                                  (%mcp-call-in-slice
                                   (lambda ()
                                     (when (and record-rewind rb (fboundp 'gbc-rewind-push))
                                       (ignore-errors
                                         (funcall 'gbc-rewind-push rb m
                                                  :force (>= chunk (max 1 (rewind-interval-frames rb))))))
                                     (if (= chunk 1)
                                         (gbc-step-frame m)
                                         (gbc-step-frames m chunk)))))
                            (decf rem chunk)
                            (when (member (stop-reason last)
                                          '(:breakpoint :watchpoint-read :watchpoint-write :error))
                              (return))))
                        last))
                     ((string= mode "instruction")
                      (let ((rem effective-count)
                            (slice-lim (if *mcp-slice-runner* *gbc-mcp-live-insn-slice* effective-count))
                            (last (make-gbc-stop-event :reason :step)))
                        (loop while (plusp rem) do
                          (let ((chunk (min rem slice-lim)))
                            (setf last
                                  (%mcp-call-in-slice
                                   (lambda ()
                                     (let ((inner last))
                                       (dotimes (i chunk inner)
                                         (setf inner (gbc-step-instruction m))
                                         (when (member (stop-reason inner)
                                                       '(:breakpoint :watchpoint-read :watchpoint-write :error))
                                           (return inner)))))))
                            (decf rem chunk)
                            (when (member (stop-reason last)
                                          '(:breakpoint :watchpoint-read :watchpoint-write :error))
                              (return))))
                        last))
                     ((string= mode "scanline")
                      (let ((rem effective-count)
                            (slice-lim (if *mcp-slice-runner* *gbc-mcp-live-scanline-slice* effective-count))
                            (last (make-gbc-stop-event :reason :scanline)))
                        (loop while (plusp rem) do
                          (let ((chunk (min rem slice-lim)))
                            (setf last
                                  (%mcp-call-in-slice
                                   (lambda ()
                                     (let ((inner last))
                                       (dotimes (i chunk inner)
                                         (setf inner (gbc-step-scanline m))
                                         (when (member (stop-reason inner)
                                                       '(:breakpoint :watchpoint-read :watchpoint-write :error))
                                           (return inner)))))))
                            (decf rem chunk)
                            (when (member (stop-reason last)
                                          '(:breakpoint :watchpoint-read :watchpoint-write :error))
                              (return))))
                        last))
                     ((string= mode "until_break")
                      (%mcp-call-in-slice
                       (lambda () (gbc-run-until-break m :max-cycles effective-max-cycles)))))))
        (when has-buttons
          (ignore-errors (%mcp-call-in-slice (lambda () (setf (gbc-key-mask m) prev-mask))))))
      (let ((cpu (%mcp-call-in-slice (lambda () (gbc-snapshot-cpu m)))))
        (%jobj "mode" mode
               "count" effective-count
               "clamped" (%jbool clamped-p)
               "stop_event" (%stop-event->json ev)
               "frame_count" (cpu-frame-count cpu)
               "total_cycles" (cpu-total-cycles cpu)
               "pc" (cpu-pc cpu)
               "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))
               "ly" (cpu-ly cpu))))))

(defun %tool-gbc-tap (m args)
  "Execute one button tap or a multi-step tap sequence (hold + release frames per step)
cooperatively across bounded main-loop slices."
  (let* ((default-hold (if (and (%arg-present-p args "hold_frames")
                                (not (null (gethash "hold_frames" args))))
                           (gethash "hold_frames" args)
                           4))
         (default-release (if (and (%arg-present-p args "release_frames")
                                   (not (null (gethash "release_frames" args))))
                              (gethash "release_frames" args)
                              6))
         (has-buttons (and (%arg-present-p args "buttons")
                           (not (null (gethash "buttons" args)))))
         (has-sequence (and (%arg-present-p args "sequence")
                            (not (null (gethash "sequence" args)))))
         (record-rewind (%json-truthy-p (%arg args "record_rewind"))))
    (unless (and (integerp default-hold) (<= 1 default-hold *gbc-mcp-max-frame-steps*))
      (%invalid-params "hold_frames must be an integer in 1..~D" *gbc-mcp-max-frame-steps*))
    (unless (and (integerp default-release) (<= 0 default-release *gbc-mcp-max-frame-steps*))
      (%invalid-params "release_frames must be an integer in 0..~D" *gbc-mcp-max-frame-steps*))
    (when (and has-buttons has-sequence)
      (%invalid-params "gbc_tap accepts either 'buttons' or 'sequence', not both"))
    (unless (or has-buttons has-sequence)
      (%invalid-params "gbc_tap requires either 'buttons' or a non-empty 'sequence' array"))
    (let ((steps nil)
          (total-frames 0))
      (if has-buttons
          (let ((mask (%parse-gbc-buttons (gethash "buttons" args))))
            (setf steps (list (list mask default-hold default-release))
                  total-frames (+ default-hold default-release)))
          (let ((seq (gethash "sequence" args)))
            (unless (and (vectorp seq) (not (stringp seq)) (plusp (length seq)))
              (%invalid-params "sequence must be a non-empty array of tap objects"))
            (loop for idx from 0 below (length seq)
                  for item = (aref seq idx)
                  do (unless (hash-table-p item)
                       (%invalid-params "sequence[~D] must be an object with 'buttons'" idx))
                     (unless (and (%arg-present-p item "buttons")
                                  (not (null (gethash "buttons" item))))
                       (%invalid-params "sequence[~D] requires 'buttons'" idx))
                     (let* ((mask (%parse-gbc-buttons (gethash "buttons" item)))
                            (h (if (and (%arg-present-p item "hold_frames")
                                        (not (null (gethash "hold_frames" item))))
                                   (gethash "hold_frames" item)
                                   default-hold))
                            (r (if (and (%arg-present-p item "release_frames")
                                        (not (null (gethash "release_frames" item))))
                                   (gethash "release_frames" item)
                                   default-release)))
                       (unless (and (integerp h) (<= 1 h *gbc-mcp-max-frame-steps*))
                         (%invalid-params "sequence[~D].hold_frames must be an integer in 1..~D"
                                          idx *gbc-mcp-max-frame-steps*))
                       (unless (and (integerp r) (<= 0 r *gbc-mcp-max-frame-steps*))
                         (%invalid-params "sequence[~D].release_frames must be an integer in 0..~D"
                                          idx *gbc-mcp-max-frame-steps*))
                       (incf total-frames (+ h r))
                       (push (list mask h r) steps)))
            (setf steps (nreverse steps))))
      (when (> total-frames *gbc-mcp-max-frame-steps*)
        (%invalid-params "Total tap sequence frames (~D) exceeds maximum (~D)"
                         total-frames *gbc-mcp-max-frame-steps*))
      ;; Build flat list of mutable phase entries: (mask remaining-frames finishes-tap-p)
      (let ((phases nil))
        (dolist (st steps)
          (destructuring-bind (mask h r) st
            (push (list mask h (zerop r)) phases)
            (when (plusp r)
              (push (list 0 r t) phases))))
        (setf phases (nreverse phases))
        (let* ((start-info (%mcp-call-in-slice
                            (lambda ()
                              (cons (gbc-key-mask m)
                                    (cpu-frame-count (gbc-snapshot-cpu m))))))
               (prev-mask (car start-info))
               (start-fc (cdr start-info))
               (rb (%resolve-server-rewind-buffer))
               (slice-lim (if *mcp-slice-runner* *gbc-mcp-live-frame-slice* *gbc-mcp-max-frame-steps*))
               (last-ev (make-gbc-stop-event :reason :frame))
               (taps-completed 0)
               (stopped-early nil)
               (rewind-pushed-p nil))
          (unwind-protect
               (loop while (and phases (not stopped-early)) do
                 ;; Collect up to slice-lim frames of work for one bounded main-loop turn.
                 (let ((budget slice-lim)
                       (batch nil))
                   (loop while (and phases (plusp budget)) do
                     (let* ((ph (first phases))
                            (mask (first ph))
                            (rem (second ph))
                            (finishes-p (third ph))
                            (take (min rem budget))
                            (done-phase-p (= take rem)))
                       (push (list mask take (and done-phase-p finishes-p)) batch)
                       (decf budget take)
                       (if done-phase-p
                           (pop phases)
                           (setf (second ph) (- rem take)))))
                   (setf batch (nreverse batch))
                   (%mcp-call-in-slice
                    (lambda ()
                      (when (and record-rewind rb (fboundp 'gbc-rewind-push))
                        (ignore-errors
                          (funcall 'gbc-rewind-push rb m :force (not rewind-pushed-p)))
                        (setf rewind-pushed-p t))
                      (dolist (op batch)
                        (destructuring-bind (mask chunk completes-tap-p) op
                          (setf (gbc-key-mask m) mask)
                          (setf last-ev (if (= chunk 1)
                                            (gbc-step-frame m)
                                            (gbc-step-frames m chunk)))
                          (when (member (stop-reason last-ev)
                                        '(:breakpoint :watchpoint-read :watchpoint-write :error))
                            (setf stopped-early t)
                            (return))
                          (when completes-tap-p
                            (incf taps-completed))))))))
            (ignore-errors (%mcp-call-in-slice (lambda () (setf (gbc-key-mask m) prev-mask)))))
          (let* ((cpu (%mcp-call-in-slice (lambda () (gbc-snapshot-cpu m))))
                 (frames-run (max 0 (- (cpu-frame-count cpu) start-fc))))
            (%jobj "taps_requested" (length steps)
                   "taps_completed" taps-completed
                   "frames_requested" total-frames
                   "frames_run" frames-run
                   "stopped_early" (%jbool stopped-early)
                   "stop_event" (%stop-event->json last-ev)
                   "frame_count" (cpu-frame-count cpu)
                   "total_cycles" (cpu-total-cycles cpu)
                   "pc" (cpu-pc cpu)
                   "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))
                   "ly" (cpu-ly cpu))))))))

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

(defparameter *%base64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun %base64-encode-octets (octets)
  "Encode an octet vector to standard RFC 4648 base64 string."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let* ((len (length octets))
         (out-len (* 4 (ceiling len 3)))
         (out (make-string out-len))
         (alpha *%base64-alphabet*)
         (i 0)
         (j 0))
    (loop while (< i len) do
      (let* ((b0 (aref octets i))
             (has1 (< (1+ i) len))
             (has2 (< (+ i 2) len))
             (b1 (if has1 (aref octets (1+ i)) 0))
             (b2 (if has2 (aref octets (+ i 2)) 0))
             (triple (logior (ash b0 16) (ash b1 8) b2)))
        (setf (char out (+ j 0)) (char alpha (ldb (byte 6 18) triple))
              (char out (+ j 1)) (char alpha (ldb (byte 6 12) triple))
              (char out (+ j 2)) (if has1 (char alpha (ldb (byte 6 6) triple)) #\=)
              (char out (+ j 3)) (if has2 (char alpha (ldb (byte 6 0) triple)) #\=))
        (incf i 3)
        (incf j 4)))
    out))

(defun %read-file-octets-simple (path)
  (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
    (let* ((len (file-length in))
           (buf (make-array len :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun gbc-write-wav-file (path pcm-s16 frame-count &key (sample-rate 48000))
  "Write FRAME-COUNT interleaved 16-bit signed stereo PCM frames to a RIFF/WAVE file at PATH."
  (declare (type (simple-array (signed-byte 16) (*)) pcm-s16))
  (let* ((nframes (max 0 (min frame-count (floor (length pcm-s16) 2))))
         (data-bytes (* nframes 4))
         (riff-size (+ 36 data-bytes))
         (rate (max 1 sample-rate))
         (byte-rate (* rate 4))
         (p (pathname path)))
    (ensure-directories-exist p)
    (with-open-file (out p :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
      (flet ((w-str (s) (loop for ch across s do (write-byte (char-code ch) out)))
             (w-u16 (v)
               (write-byte (ldb (byte 8 0) v) out)
               (write-byte (ldb (byte 8 8) v) out))
             (w-u32 (v)
               (write-byte (ldb (byte 8 0) v) out)
               (write-byte (ldb (byte 8 8) v) out)
               (write-byte (ldb (byte 8 16) v) out)
               (write-byte (ldb (byte 8 24) v) out)))
        (w-str "RIFF")
        (w-u32 riff-size)
        (w-str "WAVE")
        (w-str "fmt ")
        (w-u32 16)          ; PCM fmt chunk size
        (w-u16 1)           ; AudioFormat = PCM
        (w-u16 2)           ; NumChannels = Stereo
        (w-u32 rate)        ; SampleRate
        (w-u32 byte-rate)   ; ByteRate = SampleRate * 2 * 2
        (w-u16 4)           ; BlockAlign = 4
        (w-u16 16)          ; BitsPerSample = 16
        (w-str "data")
        (w-u32 data-bytes)
        (dotimes (i (* nframes 2))
          (let ((s (logand (aref pcm-s16 i) #xFFFF)))
            (write-byte (ldb (byte 8 0) s) out)
            (write-byte (ldb (byte 8 8) s) out)))))
    (values (namestring p) nframes data-bytes)))

(defun %tool-gbc-screenshot (m args)
  (let* ((surf-raw (or (%arg args "surface") "screen"))
         (scale (or (%arg args "scale") 1))
         (path (%arg args "path"))
         (include-image (if (%arg-present-p args "include_image")
                            (%json-truthy-p (gethash "include_image" args))
                            t)))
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
        (let* ((path-str (if (pathnamep written-path) (namestring written-path) written-path))
               (payload (%jobj "path" path-str
                               "surface" surf-lc
                               "scale" scale
                               "width" w
                               "height" h
                               "pixel_hash" (format nil "~8,'0x" hash-u32)
                               "pixel_hash_u32" hash-u32
                               "image_included" (%jbool include-image))))
          (when include-image
            (let ((b64 (%base64-encode-octets (%read-file-octets-simple path-str))))
              (setf (gethash "_mcp_extra_content" payload)
                    (list (%jobj "type" "image"
                                 "data" b64
                                 "mimeType" "image/png")))))
          payload)))))

(defun %link-endpoint-json (m)
  (%jobj "title" (gbc-rom-title m) "clock_bits" (%cable-bits m)
         "sb" (gbc-read-u8 m #xff01) "sc" (gbc-read-u8 m #xff02)
         "cpu" (%cpu->json (gbc-snapshot-cpu m))))

(defun %link-rom-argument (args key)
  (let ((path (%arg args key)))
    (when path
      (unless (and (stringp path) (plusp (length path)))
        (%invalid-params "~A must be a ROM path" key))
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let ((size (file-length in)))
          (unless (<= #x150 size #x800000) (%invalid-params "Invalid ROM size"))
          (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
            (unless (= (read-sequence bytes in) size) (error "Short ROM read"))
            bytes))))))

(defun %tool-gbc-link (m args)
  (let ((action (%arg args "action")))
    (unless (stringp action) (%invalid-params "Expected a link action"))
    (cond
      ((string= action "start")
       (%start-cable m (%link-rom-argument args "rom_a_path")
                      (%link-rom-argument args "rom_b_path")))
      ((string= action "close") (%close-cable m))
      ((string= action "step")
       (let ((frames (or (%arg args "frames") 1)))
         (unless (typep frames '(integer 1 180))
           (%invalid-params "frames must be in 1..180"))
         (%step-cable (%require-cable m) frames
                      (%parse-gbc-buttons (or (%arg args "buttons_a") 0))
                      (%parse-gbc-buttons (or (%arg args "buttons_b") 0)))))
      ((member action '("connect" "disconnect") :test #'string=)
       (setf (cable-connected (%require-cable m)) (string= action "connect")))
      ((member action '("screenshot" "read") :test #'string=)
       (let* ((pair (%require-cable m))
              (side (%arg args "side"))
              (target (cond ((equal side "a") (cable-a pair))
                            ((equal side "b") (cable-b pair))
                            (t (%invalid-params "side must be a or b")))))
         (return-from %tool-gbc-link
           (if (string= action "read")
               (%tool-gbc-read-memory target args)
               (%tool-gbc-screenshot target args)))))
      ((not (string= action "status")) (%invalid-params "Unknown link action")))
    (let ((pair (%cable m)))
      (if pair
          (%jobj "active" :true "connected" (%jbool (cable-connected pair))
                 "frames" (cable-elapsed pair)
                 "a" (%link-endpoint-json (cable-a pair))
                 "b" (%link-endpoint-json (cable-b pair)))
          (%jobj "active" :false)))))

(defun %tool-gbc-eval-debugger (m args)
  (let ((cmd (%arg args "command")))
    (unless (and (stringp cmd) (plusp (length cmd)))
      (%invalid-params "gbc_eval_debugger requires a non-empty string 'command'"))
    (let ((output (gbc-exec-debugger-cmd m cmd)))
      (%jobj "command" cmd
             "output" (or output "")))))

(defun %tool-gbc-run-until (m args)
  (let* ((until-raw (%arg args "until"))
         (max-frames (or (%arg args "max_frames") 300))
         (has-buttons (and (%arg-present-p args "buttons")
                           (not (null (gethash "buttons" args)))))
         (btn-mask (when has-buttons (%parse-gbc-buttons (gethash "buttons" args)))))
    (unless (stringp until-raw)
      (%invalid-params "gbc_run_until requires string 'until' (pc|vblank|wram_eq|ly|break)"))
    (unless (and (integerp max-frames) (<= 1 max-frames 3600))
      (%invalid-params "max_frames must be an integer in 1..3600"))
    (let* ((kind (string-downcase until-raw))
           (prev-mask (%mcp-call-in-slice (lambda () (gbc-key-mask m))))
           (slice-lim (if *mcp-slice-runner* *gbc-mcp-live-frame-slice* max-frames))
           (matched nil)
           (frames-run 0)
           (last-ev nil))
      (unwind-protect
           (progn
             (when has-buttons
               (%mcp-call-in-slice (lambda () (setf (gbc-key-mask m) btn-mask))))
             (cond
               ((string= kind "pc")
                (let* ((pc-arg (%arg args "pc"))
                       (target (and pc-arg (%mcp-call-in-slice (lambda () (%parse-gbc-address m pc-arg)))))
                       (tmp-bp nil))
                  (unless target
                    (%invalid-params "until='pc' requires 'pc' address or symbol"))
                  (unwind-protect
                       (progn
                         (setf tmp-bp (%mcp-call-in-slice (lambda () (gbc-add-breakpoint m target))))
                         (loop while (< frames-run max-frames) do
                           (let ((chunk (min (- max-frames frames-run) slice-lim))
                                 (stop-early nil))
                             (%mcp-call-in-slice
                              (lambda ()
                                (loop repeat chunk do
                                  (setf last-ev (gbc-step-frame m))
                                  (incf frames-run)
                                  (when (and (eq (stop-reason last-ev) :breakpoint)
                                             (= (stop-pc last-ev) target))
                                    (setf matched t stop-early t)
                                    (return))
                                  (when (member (stop-reason last-ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
                                    (setf stop-early t)
                                    (return)))))
                             (when stop-early (return)))))
                    (when tmp-bp
                      (ignore-errors (%mcp-call-in-slice (lambda () (gbc-remove-breakpoint m (bp-id tmp-bp)))))))))
               ((string= kind "vblank")
                (%mcp-call-in-slice
                 (lambda ()
                   (setf last-ev (gbc-step-frame m)
                         frames-run 1
                         matched t))))
               ((string= kind "ly")
                (let ((target-ly (or (%arg args "ly") 144)))
                  (unless (and (integerp target-ly) (<= 0 target-ly 153))
                    (%invalid-params "ly must be an integer in 0..153"))
                  (let ((rem-lines (* max-frames 154))
                        (line-lim (if *mcp-slice-runner* *gbc-mcp-live-scanline-slice* (* max-frames 154))))
                    (loop while (plusp rem-lines) do
                      (let ((chunk (min rem-lines line-lim))
                            (stop-early nil))
                        (%mcp-call-in-slice
                         (lambda ()
                           (loop repeat chunk do
                             (setf last-ev (gbc-step-scanline m))
                             (decf rem-lines)
                             (let ((cpu (gbc-snapshot-cpu m)))
                               (when (= (cpu-ly cpu) target-ly)
                                 (setf matched t stop-early t)
                                 (return)))
                             (when (member (stop-reason last-ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
                               (setf stop-early t)
                               (return)))))
                        (when stop-early (return))))
                    (setf frames-run (max 1 (floor (cpu-frame-count (%mcp-call-in-slice (lambda () (gbc-snapshot-cpu m))))))))))
               ((string= kind "wram_eq")
                (let* ((addr-arg (%arg args "address"))
                       (addr (and addr-arg (%mcp-call-in-slice (lambda () (%parse-gbc-address m addr-arg)))))
                       (val (%arg args "value"))
                       (mask (or (%arg args "mask") #xFF)))
                  (unless (and addr (integerp val) (<= 0 val 255))
                    (%invalid-params "until='wram_eq' requires 'address' and byte 'value' (0..255)"))
                  (unless (and (integerp mask) (<= 0 mask 255))
                    (%invalid-params "mask must be an integer in 0..255"))
                  (let ((expected (logand val mask)))
                    (if (= (logand (%mcp-call-in-slice (lambda () (gbc-read-u8 m addr))) mask) expected)
                        (setf matched t)
                        (loop while (< frames-run max-frames) do
                          (let ((chunk (min (- max-frames frames-run) slice-lim))
                                (stop-early nil))
                            (%mcp-call-in-slice
                             (lambda ()
                               (loop repeat chunk do
                                 (setf last-ev (gbc-step-frame m))
                                 (incf frames-run)
                                 (when (= (logand (gbc-read-u8 m addr) mask) expected)
                                   (setf matched t stop-early t)
                                   (return))
                                 (when (member (stop-reason last-ev) '(:breakpoint :watchpoint-read :watchpoint-write :error))
                                   (setf stop-early t)
                                   (return)))))
                            (when stop-early (return))))))))
               ((string= kind "break")
                (loop while (< frames-run max-frames) do
                  (let ((chunk (min (- max-frames frames-run) slice-lim))
                        (stop-early nil))
                    (%mcp-call-in-slice
                     (lambda ()
                       (loop repeat chunk do
                         (setf last-ev (gbc-step-frame m))
                         (incf frames-run)
                         (when (member (stop-reason last-ev) '(:breakpoint :watchpoint-read :watchpoint-write))
                           (setf matched t stop-early t)
                           (return))
                         (when (eq (stop-reason last-ev) :error)
                           (setf stop-early t)
                           (return)))))
                    (when stop-early (return)))))
               (t
                (%invalid-params "Unknown until condition: ~S (expected pc|vblank|wram_eq|ly|break)" until-raw))))
        (when has-buttons
          (ignore-errors (%mcp-call-in-slice (lambda () (setf (gbc-key-mask m) prev-mask))))))
      (let ((cpu (%mcp-call-in-slice (lambda () (gbc-snapshot-cpu m))))
            (ev (or last-ev (%mcp-call-in-slice (lambda () (gbc-last-stop m))))))
        (%jobj "until" kind
               "matched" (%jbool matched)
               "frames_run" frames-run
               "stop_event" (%stop-event->json ev)
               "cpu" (%cpu->json cpu))))))

(defun %tool-gbc-rewind (m args)
  (let* ((action-raw (%arg args "action"))
         (rb (%resolve-server-rewind-buffer)))
    (unless (stringp action-raw)
      (%invalid-params "gbc_rewind requires string 'action' (status|push|step_back|clear)"))
    (unless rb
      (error "Rewind ring buffer is not available"))
    (let ((action (string-downcase action-raw)))
      (cond
        ((string= action "status")
         (%jobj "action" "status"
                "capacity" (rewind-capacity rb)
                "count" (rewind-count rb)
                "interval_frames" (rewind-interval-frames rb)
                "can_step_back" (%jbool (gbc-rewind-can-step-back-p rb))
                "frame_count" (cpu-frame-count (gbc-snapshot-cpu m))))
        ((string= action "push")
         (let* ((force (if (%arg-present-p args "force")
                           (%json-truthy-p (gethash "force" args))
                           t))
                (pushed (gbc-rewind-push rb m :force force)))
           (%jobj "action" "push"
                  "pushed" (%jbool pushed)
                  "count" (rewind-count rb)
                  "capacity" (rewind-capacity rb)
                  "frame_count" (cpu-frame-count (gbc-snapshot-cpu m)))))
        ((string= action "step_back")
         (let ((steps (or (%arg args "steps") 1))
               (rewound 0))
           (unless (and (integerp steps) (<= 1 steps 180))
             (%invalid-params "steps must be an integer in 1..180"))
           (dotimes (i steps)
             (if (gbc-rewind-step-back rb m)
                 (incf rewound)
                 (return)))
           (let ((cpu (gbc-snapshot-cpu m)))
             (%jobj "action" "step_back"
                    "steps_requested" steps
                    "steps_rewound" rewound
                    "remaining" (rewind-count rb)
                    "frame_count" (cpu-frame-count cpu)
                    "pc" (cpu-pc cpu)
                    "pc_hex" (format nil "$~4,'0X" (cpu-pc cpu))))))
        ((string= action "clear")
         (gbc-rewind-clear rb)
         (%jobj "action" "clear"
                "count" 0
                "capacity" (rewind-capacity rb)))
        (t
         (%invalid-params "Unknown gbc_rewind action: ~S" action-raw))))))

(defun %apu-status-json (m)
  (let ((levels (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
    (gbc-apu-levels-into m levels)
    (let ((nr50 (gbc-read-u8 m #xFF24))
          (nr51 (gbc-read-u8 m #xFF25))
          (nr52 (gbc-read-u8 m #xFF26))
          (regs (%jobj)))
      (loop for addr from #xFF10 to #xFF26 do
        (setf (gethash (format nil "$~4,'0X" addr) regs) (gbc-read-u8 m addr)))
      (%jobj "nr52" nr52
             "nr52_enabled" (%jbool (logbitp 7 nr52))
             "nr50" nr50
             "nr51" nr51
             "channel_active" (%jobj "ch1" (%jbool (logbitp 0 nr52))
                                     "ch2" (%jbool (logbitp 1 nr52))
                                     "ch3" (%jbool (logbitp 2 nr52))
                                     "ch4" (%jbool (logbitp 3 nr52)))
             "levels" (%jarr (aref levels 0) (aref levels 1) (aref levels 2) (aref levels 3))
             "sample_rate" (gbc-audio-sample-rate m)
             "available_frames" (gbc-audio-available-frames m)
             "muted" (%jbool (gbc-audio-muted-p m))
             "registers" regs))))

(defun %tool-gbc-apu-status (m args)
  (declare (ignore args))
  (%apu-status-json m))

(defun %tool-gbc-capture-audio (m args)
  (let* ((frames (or (%arg args "frames") 30))
         (wav-path (%arg args "wav_path"))
         (has-buttons (and (%arg-present-p args "buttons")
                           (not (null (gethash "buttons" args)))))
         (btn-mask (when has-buttons (%parse-gbc-buttons (gethash "buttons" args)))))
    (unless (and (integerp frames) (<= 1 frames 300))
      (%invalid-params "frames must be an integer in 1..300"))
    (when (and wav-path (not (stringp wav-path)))
      (%invalid-params "wav_path must be a string"))
    (let* ((rate (gbc-audio-sample-rate m))
           (max-pcm-frames (* (1+ frames) (ceiling rate 55)))
           (pcm (make-array (* max-pcm-frames 2) :element-type '(signed-byte 16) :initial-element 0))
           (chunk (make-array (* 2048 2) :element-type '(signed-byte 16) :initial-element 0))
           (total-pcm 0)
           (levels (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
           (peak-levels (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
           (prev-mask (gbc-key-mask m)))
      (gbc-clear-audio m)
      (unwind-protect
           (progn
             (when has-buttons (setf (gbc-key-mask m) btn-mask))
             (dotimes (f frames)
               (gbc-step-frame m)
               (gbc-apu-levels-into m levels)
               (dotimes (ch 4)
                 (when (> (aref levels ch) (aref peak-levels ch))
                   (setf (aref peak-levels ch) (aref levels ch))))
               ;; Drain incrementally so the 8192-frame SPSC ring never overflows on long captures
               (loop
                 (let* ((room (- max-pcm-frames total-pcm))
                        (want (min 2048 room)))
                   (when (<= want 0) (return))
                   (let ((got (gbc-drain-audio-into m chunk want)))
                     (when (zerop got) (return))
                     (replace pcm chunk :start1 (* total-pcm 2) :end2 (* got 2))
                     (incf total-pcm got))))))
        (when has-buttons (setf (gbc-key-mask m) prev-mask)))
      (let ((peak-l 0)
            (peak-r 0)
            (sum-sq-l 0.0d0)
            (sum-sq-r 0.0d0))
        (dotimes (i total-pcm)
          (let* ((l (aref pcm (* i 2)))
                 (r (aref pcm (1+ (* i 2))))
                 (al (abs l))
                 (ar (abs r)))
            (when (> al peak-l) (setf peak-l al))
            (when (> ar peak-r) (setf peak-r ar))
            (incf sum-sq-l (* (float l 1.0d0) (float l 1.0d0)))
            (incf sum-sq-r (* (float r 1.0d0) (float r 1.0d0)))))
        (let* ((rms-l (if (plusp total-pcm) (/ (sqrt (/ sum-sq-l total-pcm)) 32768.0d0) 0.0d0))
               (rms-r (if (plusp total-pcm) (/ (sqrt (/ sum-sq-r total-pcm)) 32768.0d0) 0.0d0))
               (written-wav nil))
          (when (and wav-path (plusp (length wav-path)))
            (setf written-wav (gbc-write-wav-file wav-path pcm total-pcm :sample-rate rate)))
          (%jobj "video_frames_stepped" frames
                 "sample_rate" rate
                 "pcm_frames_captured" total-pcm
                 "duration_ms" (if (plusp rate) (round (* total-pcm 1000.0d0) rate) 0)
                 "peak_l" peak-l
                 "peak_r" peak-r
                 "rms_l" rms-l
                 "rms_r" rms-r
                 "silent" (%jbool (and (zerop peak-l) (zerop peak-r)))
                 "apu_peak_levels" (%jarr (aref peak-levels 0) (aref peak-levels 1)
                                          (aref peak-levels 2) (aref peak-levels 3))
                 "wav_path" written-wav))))))

(defun %tool-gbc-cdl-control (m args)
  (let ((action-raw (%arg args "action")))
    (unless (stringp action-raw)
      (%invalid-params "gbc_cdl_control requires string 'action' (start|stop|reset|stats)"))
    (let ((action (string-downcase action-raw)))
      (cond
        ((string= action "start")
         (funcall 'gbc-cdl-start m))
        ((string= action "stop")
         (funcall 'gbc-cdl-stop m))
        ((string= action "reset")
         (funcall 'gbc-cdl-reset m))
        ((string= action "stats") nil)
        (t (%invalid-params "Unknown gbc_cdl_control action: ~S" action-raw)))
      (let ((stats (funcall 'gbc-cdl-stats m)))
        (%jobj "action" action
               "active" (%jbool (funcall 'gbc-cdl-active-p m))
               "size" (or (getf stats :rom-bytes) 0)
               "code_bytes" (or (getf stats :code-bytes) 0)
               "data_bytes" (or (getf stats :data-bytes) 0)
               "target_bytes" (or (getf stats :target-bytes) 0)
               "entry_bytes" (or (getf stats :entry-bytes) 0)
               "bank_switch_bytes" (or (getf stats :bank-switch-bytes) 0)
               "unknown_bytes" (or (getf stats :unknown-bytes) 0)
               "coverage_pct" (float (or (getf stats :coverage-pct) 0.0d0) 1.0d0))))))

(defun %tilemap-json (m &key (map-sel "bg") (x0 0) (y0 0) (w 20) (h 18))
  (let* ((cpu (gbc-snapshot-cpu m))
         (lcdc (cpu-lcdc cpu))
         (sel (string-downcase map-sel))
         (base (cond
                 ((string= sel "9800") #x9800)
                 ((string= sel "9c00") #x9C00)
                 ((string= sel "window") (if (logbitp 6 lcdc) #x9C00 #x9800))
                 ((string= sel "bg")     (if (logbitp 3 lcdc) #x9C00 #x9800))
                 (t (%invalid-params "Unknown map selector: ~S (expected bg|window|9800|9c00)" map-sel))))
         (vram-off (- base #x8000))
         (vram (gbc-read-region m :vram 0 (gbc-region-size m :vram)))
         (has-bank1 (>= (length vram) #x4000))
         (x-end (min 32 (+ x0 w)))
         (y-end (min 32 (+ y0 h)))
         (tiles-rows nil)
         (attrs-rows nil))
    (loop for row from y0 below y-end do
      (let ((trow nil) (arow nil))
        (loop for col from x0 below x-end
              for idx = (+ vram-off (* row 32) col)
              for tid = (if (< idx (length vram)) (aref vram idx) 0)
              for attr = (if has-bank1 (aref vram (+ #x2000 idx)) 0)
              do (push tid trow)
                 (push attr arow))
        (push (coerce (nreverse trow) 'vector) tiles-rows)
        (push (coerce (nreverse arow) 'vector) attrs-rows)))
    (%jobj "map" sel
           "base_address" base
           "base_address_hex" (format nil "$~4,'0X" base)
           "lcdc" lcdc
           "scx" (cpu-scx cpu) "scy" (cpu-scy cpu)
           "wx" (cpu-wx cpu) "wy" (cpu-wy cpu)
           "x" x0 "y" y0 "width" (- x-end x0) "height" (- y-end y0)
           "cgb_attributes_available" (%jbool has-bank1)
           "tiles" (coerce (nreverse tiles-rows) 'vector)
           "attributes" (coerce (nreverse attrs-rows) 'vector))))

(defun %tool-gbc-tilemap (m args)
  (let ((map-sel (or (%arg args "map") "bg"))
        (x0 (or (%arg args "x") 0))
        (y0 (or (%arg args "y") 0))
        (w  (or (%arg args "w") 20))
        (h  (or (%arg args "h") 18)))
    (unless (and (integerp x0) (<= 0 x0 31) (integerp y0) (<= 0 y0 31)
                 (integerp w) (<= 1 w 32) (integerp h) (<= 1 h 32))
      (%invalid-params "tilemap crop x,y must be 0..31 and w,h must be 1..32"))
    (%tilemap-json m :map-sel map-sel :x0 x0 :y0 y0 :w w :h h)))

(defun %tool-gbc-studio-ui (m args)
  (let* ((action (string-downcase (or (%arg args "action") "status")))
         (st (%mcp-resolve-attached-studio *current-mcp-server* m)))
    (unless (member action '("status" "select_deck" "select_tab" "view_mode" "set_running" "attach" "reconnect")
                    :test #'string=)
      (%invalid-params "Unknown gbc_studio_ui action: ~S" action))
    (unless st
      (return-from %tool-gbc-studio-ui
        (%jobj "studio_attached" :false
               "attached" :false
               "action" action
               "message" (if (member action '("attach" "reconnect") :test #'string=)
                             "No live CHROMA Studio window is attached (running directly in headless mode; launch with --mode auto to attach when Studio enables MCP)."
                             "No live CHROMA Studio window is attached (running in headless mode)."))))
    (cond
      ((string= action "select_deck")
       (let ((deck-str (%arg args "deck")))
         (unless (stringp deck-str)
           (%invalid-params "select_deck requires string 'deck' (lab|make|hack)"))
         (let ((dk (cond ((string-equal deck-str "lab") :lab)
                         ((string-equal deck-str "make") :make)
                         ((string-equal deck-str "hack") :hack)
                         (t (%invalid-params "Unknown deck: ~S (expected lab|make|hack)" deck-str)))))
           (when (fboundp 'gbc-studio-select-deck)
             (funcall 'gbc-studio-select-deck st dk)))))
      ((string= action "select_tab")
       (let ((tab-str (%arg args "tab"))
             (deck-str (%arg args "deck")))
         (unless (and (stringp tab-str) (plusp (length tab-str)))
           (%invalid-params "select_tab requires string 'tab'"))
         (let* ((tl (string-downcase tab-str))
                (dl (and (stringp deck-str) (string-downcase deck-str)))
                (dk (cond
                      ((string= dl "lab") :lab)
                      ((string= dl "make") :make)
                      ((string= dl "hack") :hack)
                      ((member tl '("cart" "spr" "pal" "map" "map/ui" "sfx" "uge" ".uge" "data") :test #'string=) :make)
                      ((member tl '("code" "lift" "patch") :test #'string=) :hack)
                      ((and (string= tl "diff") (fboundp 'studio-deck)) (if (eq (funcall 'studio-deck st) :hack) :hack :lab))
                      (t :lab)))
                (tkw (cond
                       ((string= tl "ram") :search)
                       ((string= tl "map/ui") :map)
                       ((string= tl ".uge") :uge)
                       (t (intern (string-upcase tl) :keyword)))))
           (when (fboundp 'gbc-studio-select-deck)
             (funcall 'gbc-studio-select-deck st dk))
           (case dk
             (:lab  (when (fboundp 'gbc-studio-select-tab) (funcall 'gbc-studio-select-tab st tkw)))
             (:make (when (fboundp 'gbc-studio-select-make-tab) (funcall 'gbc-studio-select-make-tab st tkw)))
             (:hack (when (fboundp 'gbc-studio-select-hack-tab) (funcall 'gbc-studio-select-hack-tab st tkw)))))))
      ((string= action "view_mode")
       (let ((mode-str (%arg args "mode")))
         (unless (stringp mode-str)
           (%invalid-params "view_mode requires string 'mode' (debug|play|blinkenlights)"))
         (let ((mkw (cond ((string-equal mode-str "debug") :debug)
                          ((string-equal mode-str "play") :play)
                          ((or (string-equal mode-str "blinkenlights") (string-equal mode-str "blink")) :blinkenlights)
                          (t (%invalid-params "Unknown view_mode: ~S (expected debug|play|blinkenlights)" mode-str)))))
           (when (fboundp 'gbc-studio-set-view-mode)
             (funcall 'gbc-studio-set-view-mode st mkw)))))
      ((string= action "set_running")
       (unless (%arg-present-p args "running")
         (%invalid-params "set_running requires boolean 'running'"))
       (let ((run-p (%json-truthy-p (gethash "running" args))))
         (setf (gbc-running-p m) run-p))))
    (%mcp-sync-attached-studio *current-mcp-server* m "gbc_studio_ui")
    (let* ((dk (and (fboundp 'studio-deck) (funcall 'studio-deck st)))
           (tab (case dk
                  (:make (and (fboundp '%studio-active-make-tab) (funcall '%studio-active-make-tab st)))
                  (:hack (and (fboundp '%studio-active-hack-tab) (funcall '%studio-active-hack-tab st)))
                  (otherwise (and (fboundp 'studio-active-tab) (funcall 'studio-active-tab st))))))
      (%jobj "studio_attached" t
             "attached" t
             "action" action
             "view_mode" (and (fboundp 'studio-view-mode)
                              (string-downcase (symbol-name (funcall 'studio-view-mode st))))
             "deck" (and dk (string-downcase (symbol-name dk)))
             "active_tab" (and tab (string-downcase (symbol-name tab)))
             "running" (%jbool (gbc-running-p m))
             "rom_title" (or (gbc-rom-title m) "")
             "status_message" (and (fboundp 'studio-status-message) (funcall 'studio-status-message st))))))

(defparameter *%mcp-tool-dispatch*
  '(("gbc_status"        . %tool-gbc-status)
    ("gbc_load_rom"      . %tool-gbc-load-rom)
    ("gbc_reload_rom"    . %tool-gbc-reload-rom)
    ("gbc_link"          . %tool-gbc-link)
    ("gbc_step"          . %tool-gbc-step)
    ("gbc_tap"           . %tool-gbc-tap)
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
    ("gbc_eval_debugger" . %tool-gbc-eval-debugger)
    ("gbc_run_until"     . %tool-gbc-run-until)
    ("gbc_rewind"        . %tool-gbc-rewind)
    ("gbc_apu_status"    . %tool-gbc-apu-status)
    ("gbc_capture_audio" . %tool-gbc-capture-audio)
    ("gbc_cdl_control"   . %tool-gbc-cdl-control)
    ("gbc_tilemap"       . %tool-gbc-tilemap)
    ("gbc_studio_ui"     . %tool-gbc-studio-ui)))

;;; ---------------------------------------------------------------------------
;;; 5. MCP Resource & Prompt Definitions / Registries
;;; ---------------------------------------------------------------------------

(defvar *%extra-mcp-resources* nil
  "Extension resources registered via REGISTER-GBC-MCP-RESOURCE: (uri descriptor . reader-fn).")

(defun register-gbc-mcp-resource (uri name description mime-type reader-fn)
  "Register or replace an extension MCP resource. READER-FN takes (MACHINE) and returns text string."
  (check-type uri string)
  (check-type name string)
  (let ((desc (%jobj "uri" uri
                     "name" name
                     "description" (or description "")
                     "mimeType" (or mime-type "application/json"))))
    (setf *%extra-mcp-resources* (remove uri *%extra-mcp-resources* :key #'car :test #'string=))
    (setf *%extra-mcp-resources* (append *%extra-mcp-resources* (list (list* uri desc mime-type reader-fn))))
    uri))

(defun unregister-gbc-mcp-resource (uri)
  (setf *%extra-mcp-resources* (remove uri *%extra-mcp-resources* :key #'car :test #'string=))
  t)

(defun gbc-mcp-resource-definitions ()
  "Return the vector of MCP resource descriptors exposed by CHROMA Studio."
  (let ((base
          (list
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
                  "mimeType" "application/json")
           (%jobj "uri" "gbc://state/apu"
                  "name" "GBC APU Audio State"
                  "description" "JSON snapshot of NR10-NR52 APU registers, CH1-CH4 live levels, and 48 kHz audio buffer status."
                  "mimeType" "application/json")
           (%jobj "uri" "gbc://state/tilemap"
                  "name" "GBC BG Tilemap"
                  "description" "JSON snapshot of the visible 20x18 BG tilemap, CGB attributes, and scroll registers."
                  "mimeType" "application/json"))))
    (coerce (append base (mapcar #'cadr *%extra-mcp-resources*)) 'vector)))

(defun %read-mcp-resource (m uri)
  (let ((extra (assoc uri *%extra-mcp-resources* :test #'string=)))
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
      ((string= uri "gbc://state/apu")
       (%jobj "contents"
              (%jarr (%jobj "uri" uri
                            "mimeType" "application/json"
                            "text" (%json-encode (%apu-status-json m))))))
      ((string= uri "gbc://state/tilemap")
       (%jobj "contents"
              (%jarr (%jobj "uri" uri
                            "mimeType" "application/json"
                            "text" (%json-encode (%tilemap-json m))))))
      (extra
       (let* ((mime (caddr extra))
              (fn (cdddr extra))
              (text (funcall fn m)))
         (%jobj "contents"
                (%jarr (%jobj "uri" uri
                              "mimeType" (or mime "application/json")
                              "text" (if (stringp text) text (%json-encode text)))))))
      (t (%invalid-params "Unknown resource URI: ~S" uri)))))

(defvar *%extra-mcp-prompts* nil
  "Extension prompts registered via REGISTER-GBC-MCP-PROMPT: (name descriptor . builder-fn).")

(defun register-gbc-mcp-prompt (name description arguments builder-fn)
  "Register or replace an MCP prompt. BUILDER-FN takes (ARGS-HASH) and returns a prompt result hash."
  (check-type name string)
  (let ((desc (%jobj "name" name
                     "description" (or description "")
                     "arguments" (coerce (or arguments nil) 'vector))))
    (setf *%extra-mcp-prompts* (remove name *%extra-mcp-prompts* :key #'car :test #'string=))
    (setf *%extra-mcp-prompts* (append *%extra-mcp-prompts* (list (list* name desc builder-fn))))
    name))

(defun unregister-gbc-mcp-prompt (name)
  (setf *%extra-mcp-prompts* (remove name *%extra-mcp-prompts* :key #'car :test #'string=))
  t)

(defun %builtin-mcp-prompts ()
  (list
   (list* "triage_gbc_crash"
          (%jobj "name" "triage_gbc_crash"
                 "description" "Investigate a GBC ROM freeze, crash, or glitch using live SameBoy registers, stack, disassembly, rewind, and screenshots."
                 "arguments" (%jarr (%jobj "name" "rom_path" "description" "Optional path to .gb/.gbc ROM." "required" :false)
                                    (%jobj "name" "symptom" "description" "Observed bug or freeze symptom." "required" :false)))
          (lambda (args)
            (let ((rom (%arg args "rom_path"))
                  (sym (%arg args "symptom")))
              (%jobj "description" "Triage a Game Boy Color crash or freeze systematically."
                     "messages"
                     (%jarr (%jobj "role" "user"
                                   "content" (%jobj "type" "text"
                                                    "text"
                                                    (format nil "Triage the GBC issue~@[ in ~A~]~@[: ~A~].~%1. Call gbc_status and gbc_screenshot (include_image=true) to capture the current frame and PC/SP/banks.~%2. Disassemble around PC with gbc_disassemble and read the stack top via gbc_read_memory around SP.~%3. If the rewind buffer has history (gbc_rewind action='status'), step back with gbc_rewind to isolate the frame where execution diverged.~%4. Use gbc_breakpoints / gbc_run_until to reproduce deterministically and report root cause + fix."
                                                            rom sym))))))))
   (list* "verify_uge_audio"
          (%jobj "name" "verify_uge_audio"
                 "description" "Verify a Thor Tracker / hUGE .uge song or CHROMA audio driver on live 48 kHz SameBoy APU."
                 "arguments" (%jarr (%jobj "name" "uge_path" "description" "Path to .uge song file." "required" :false)))
          (lambda (args)
            (let ((uge (%arg args "uge_path")))
              (%jobj "description" "Inspect .uge metadata and verify live 4-channel SameBoy audio output."
                     "messages"
                     (%jarr (%jobj "role" "user"
                                   "content" (%jobj "type" "text"
                                                    "text"
                                                    (format nil "Verify GBC audio~@[ for ~A~].~%1. If a .uge path is provided, inspect it with chroma_import_uge.~%2. Advance past the boot ROM (~~60 frames) and call gbc_apu_status to verify NR52 bit 7 and active channels.~%3. Run gbc_capture_audio (frames=60) and confirm non-silent PCM (peak_l/peak_r > 0) and expected CH1..CH4 apu_peak_levels."
                                                            uge))))))))
   (list* "lift_rom_to_chroma"
          (%jobj "name" "lift_rom_to_chroma"
                 "description" "Record live CDL execution coverage on a ROM, lift it to bit-exact CHROMA Layer 1, and verify via lockstep diff."
                 "arguments" (%jarr (%jobj "name" "rom_path" "description" "Path to .gb/.gbc ROM." "required" :true)
                                    (%jobj "name" "output_path" "description" "Optional destination .lisp file." "required" :false)))
          (lambda (args)
            (let ((rom (%arg args "rom_path"))
                  (out (%arg args "output_path")))
              (%jobj "description" "Deterministic Stage-1 CDL ROM lifting and lockstep verification workflow."
                     "messages"
                     (%jarr (%jobj "role" "user"
                                   "content" (%jobj "type" "text"
                                                    "text"
                                                    (format nil "Lift ROM ~A to bit-exact CHROMA Layer 1~@[ at ~A~].~%1. Load the ROM with gbc_load_rom and enable CDL via gbc_cdl_control (action='start').~%2. Exercise gameplay frames and inputs with gbc_step / gbc_set_input, then inspect coverage with gbc_cdl_control (action='stats').~%3. Export via gbc_cdl_export_chroma, re-assemble the lifted source, and verify 0 diffs with gbc_lockstep_diff."
                                                            (or rom "<rom_path>") out))))))))
   (list* "build_chroma_feature"
          (%jobj "name" "build_chroma_feature"
                 "description" "Iterate on a Game Boy Color game written in CHROMA with live hot-patching, semantic struct/entity inspection, and visual verification."
                 "arguments" (%jarr (%jobj "name" "program" "description" "CHROMA program name (e.g. chroma-slime-arena, chroma-quest)." "required" :false)))
          (lambda (args)
            (let ((prog (%arg args "program")))
              (%jobj "description" "Iterative CHROMA compile, hot-patch, and scenario verification loop."
                     "messages"
                     (%jarr (%jobj "role" "user"
                                   "content" (%jobj "type" "text"
                                                    "text"
                                                    (format nil "Iterate on CHROMA program ~A.~%1. Compile and load into live SameBoy via chroma_compile.~%2. Inspect WRAM structs (chroma_inspect_struct), entity pools (chroma_inspect_entities), and scenes (chroma_inspect_scene).~%3. Hot-patch palettes or sections live via chroma_hot_patch without resetting state.~%4. Verify behavior and visuals using chroma_run_scenario and gbc_screenshot."
                                                            (or prog "active program")))))))))))

(defun gbc-mcp-prompt-definitions ()
  "Return the vector of MCP prompt descriptors exposed by CHROMA Studio."
  (coerce (append (mapcar #'cadr (%builtin-mcp-prompts))
                  (mapcar #'cadr *%extra-mcp-prompts*))
          'vector))

(defun %get-mcp-prompt (name args)
  (let ((entry (or (assoc name *%extra-mcp-prompts* :test #'string=)
                   (assoc name (%builtin-mcp-prompts) :test #'string=))))
    (unless entry
      (%invalid-params "Unknown prompt: ~A" name))
    (funcall (cddr entry) (or args (%jobj)))))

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
                                                                     "listChanged" :false)
                                                  "prompts" (%jobj "listChanged" :false))
                            "serverInfo" (%jobj "name" *%mcp-server-name*
                                                "title" "CHROMA Studio"
                                                "version" *%mcp-server-version*
                                                "transport" (%mcp-transport-label server)
                                                "socket_path" (mcp-server-socket-path server)
                                                "studio_attached" (%jbool (not (null (%mcp-resolve-attached-studio server))))
                                                "tool_count" (length (gbc-mcp-tool-definitions))
                                                "build_commit" (%mcp-resolve-build-commit))))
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
                         (let ((m (%mcp-call-in-slice (lambda () (%resolve-server-machine server))))
                               (*current-mcp-server* server))
                           (handler-case
                               (let* ((payload (funcall handler m args))
                                      (extra-content (and (hash-table-p payload)
                                                          (prog1 (gethash "_mcp_extra_content" payload)
                                                            (remhash "_mcp_extra_content" payload))))
                                      (json-text (%json-encode payload))
                                      (content-list (cons (%jobj "type" "text" "text" json-text)
                                                          (or extra-content nil))))
                                 (unless (member name *%mcp-readonly-tools* :test #'string=)
                                   (%mcp-call-in-slice
                                    (lambda () (%mcp-sync-attached-studio server m name))))
                                 (%jobj "content" (coerce content-list 'vector)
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
                    ((string= method "prompts/list")
                     (%jobj "prompts" (gbc-mcp-prompt-definitions)))
                    ((string= method "prompts/get")
                     (unless (hash-table-p params)
                       (%invalid-params "prompts/get requires object 'params'"))
                     (let ((name (gethash "name" params))
                           (pargs (gethash "arguments" params)))
                       (unless (stringp name)
                         (%invalid-params "prompts/get requires string 'name'"))
                       (when (and pargs (not (hash-table-p pargs)))
                         (%invalid-params "prompts/get 'arguments' must be an object"))
                       (%get-mcp-prompt name pargs)))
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

(defun %mcp-cooperative-request-p (parsed)
  "Return T when PARSED is a tools/call for a cooperatively-sliced long-running tool."
  (when (and (hash-table-p parsed)
             (equal (gethash "method" parsed) "tools/call"))
    (let ((params (gethash "params" parsed)))
      (and (hash-table-p params)
           (member (gethash "name" params) *%mcp-cooperative-tools* :test #'string=)))))

(defun %handle-mcp-json-line-internal (server line &key from-worker-thread)
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
    (when (zerop (length trimmed))
      (return-from %handle-mcp-json-line-internal nil))
    (let ((parsed (handler-case (json:parse-json trimmed)
                    (error (e)
                      (return-from %handle-mcp-json-line-internal
                        (%json-encode (%jsonrpc-error nil -32700
                                                      (format nil "Parse error: ~A" e))))))))
      (multiple-value-bind (req-id has-id-p)
          (if (hash-table-p parsed)
              (gethash "id" parsed)
              (values nil nil))
        (let ((resp
                (handler-case
                    (multiple-value-bind (sess enqueue-fn)
                        (and from-worker-thread (%live-session-for-marshal))
                      (if (and sess (%mcp-cooperative-request-p parsed))
                          ;; Run cooperative long-running tool on worker thread, marshalling each
                          ;; bounded slice onto the compositor main loop so it never trips the 1s limit.
                          (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                            (let ((*mcp-slice-runner*
                                    (lambda (thunk)
                                      (multiple-value-bind (vals err)
                                          (funcall enqueue-fn sess `(funcall ,thunk))
                                        (when err (error "~A" err))
                                        (first vals)))))
                              (%dispatch-mcp-request-inner server parsed)))
                          (%call-in-server-context
                           server
                           (lambda () (%dispatch-mcp-request-inner server parsed))
                           :from-worker-thread from-worker-thread)))
                  (error (e)
                    (when has-id-p
                      (%jsonrpc-error req-id -32000 (princ-to-string e)))))))
          (when resp
            (%json-encode resp)))))))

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

(defparameter *gbc-mcp-max-clients* 32
  "Maximum concurrent Unix-socket clients accepted by CHROMA Studio MCP.")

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
                    (let ((over-cap
                            (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                              (>= (length (%mcp-server-client-threads server))
                                  *gbc-mcp-max-clients*))))
                      (if over-cap
                          (ignore-errors (sb-bsd-sockets:socket-close client))
                          (let ((th (sb-thread:make-thread
                                     (lambda ()
                                       (unwind-protect (%serve-mcp-client server client)
                                         (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                                           (setf (%mcp-server-client-threads server)
                                                 (delete sb-thread:*current-thread*
                                                         (%mcp-server-client-threads server))))))
                                     :name "generix-gbc-mcp-client")))
                            (sb-thread:with-recursive-lock ((%mcp-server-lock server))
                              (push th (%mcp-server-client-threads server)))))))))))
        (error ()
          (unless (mcp-server-running-p server) (return))
          (sleep 0.02))))))

(defun start-gbc-mcp-server (&key machine socket-path)
  "Start the CHROMA Studio JSON-RPC 2.0 MCP server on a Unix domain socket.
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
           (setf (%mcp-server-socket-identity server)
                 (generix.local-listener:bind-listener sock path 16))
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
        (generix.local-listener:close-listener sock path (%mcp-server-socket-identity server))))))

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
    (generix.local-listener:close-listener
     (%mcp-server-socket server) (mcp-server-socket-path server) (%mcp-server-socket-identity server))
    (setf (%mcp-server-socket server) nil (%mcp-server-socket-identity server) nil)
    (when (eq *gbc-mcp-server* server)
      (setf *gbc-mcp-server* nil))
    t))
