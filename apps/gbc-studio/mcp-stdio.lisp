;;;; Standalone Stdio Transport & Executable Core Builder for Generix GBC Studio MCP.
;;;;
;;;; Runs the full Generix GBC Studio + CHROMA JSON-RPC 2.0 MCP server directly
;;;; over newline-delimited stdin/stdout with zero Wayland/GUI dependencies,
;;;; while keeping stdout strictly reserved for valid JSON-RPC frames.

(in-package #:generix.gbc-studio)

(defun %mcp-parse-cli-args (argv)
  "Parse CLI options for standalone headless MCP stdio mode."
  (let ((rom-path nil)
        (sym-path nil)
        (model :cgb-e)
        (backend :auto)
        (i 0)
        (n (length argv)))
    (flet ((next-val (flag)
             (incf i)
             (if (< i n)
                 (nth i argv)
                 (error "Missing value for ~A" flag))))
      (loop while (< i n) do
        (let ((arg (nth i argv)))
          (cond
            ((or (string= arg "--rom") (string= arg "-r"))
             (setf rom-path (next-val arg)))
            ((string= arg "--sym")
             (setf sym-path (next-val arg)))
            ((or (string= arg "--model") (string= arg "-m"))
             (setf model (%parse-gbc-model (next-val arg))))
            ((or (string= arg "--backend") (string= arg "-b"))
             (let ((b (string-downcase (next-val arg))))
               (setf backend (cond
                               ((string= b "auto") :auto)
                               ((string= b "sameboy") :sameboy)
                               ((string= b "mock") :mock)
                               (t (error "Unknown backend: ~A (expected auto|sameboy|mock)" b))))))
            ((string= arg "--no-chroma") nil)
            ((string= arg "--") nil)
            (t nil)))
        (incf i)))
    (list :rom-path rom-path :sym-path sym-path :model model :backend backend)))

(defun run-gbc-mcp-stdio (&key rom-path sym-path (model :cgb-e) (backend :auto)
                               in-stream out-stream)
  "Run a dedicated headless GBC Studio + CHROMA MCP JSON-RPC 2.0 server over stdio.
All non-protocol output (*STANDARD-OUTPUT*, *TRACE-OUTPUT*, *DEBUG-IO*) is redirected
to *ERROR-OUTPUT* so OUT-STREAM carries only clean newline-delimited JSON-RPC frames."
  (let* ((in (or in-stream *standard-input*))
         (out (or out-stream *standard-output*))
         (*standard-output* *error-output*)
         (*trace-output* *error-output*)
         (*debug-io* (make-two-way-stream (make-string-input-stream "") *error-output*))
         (machine (make-gbc-machine :model model :backend backend))
         (rewind-buf (when (fboundp 'make-gbc-rewind-buffer)
                       (funcall 'make-gbc-rewind-buffer :capacity 180 :interval-frames 4)))
         (server (make-instance 'gbc-mcp-server
                                :machine machine
                                :transport :headless
                                :rewind-buffer rewind-buf)))
    (unwind-protect
         (progn
           (when (and rom-path (plusp (length rom-path)))
             (gbc-load-rom machine rom-path)
             (let ((resolved-sym (or sym-path
                                     (and (fboundp 'auto-discover-symbol-file)
                                          (ignore-errors (funcall 'auto-discover-symbol-file rom-path))))))
               (when (and resolved-sym (probe-file resolved-sym) (fboundp 'load-symbol-file))
                 (setf (gbc-sym-path machine) (namestring (pathname resolved-sym))
                       (gbc-symbol-table machine) (funcall 'load-symbol-file resolved-sym)))))
           (loop
             (let ((line (handler-case (read-line in nil :eof)
                           (end-of-file () :eof)
                           (sb-sys:interactive-interrupt () :eof)
                           (error () :eof))))
               (when (eq line :eof)
                 (return))
               (let ((resp (handler-case (handle-mcp-json-line server line)
                             (error (e)
                               (%json-encode (%jsonrpc-error nil -32603 (princ-to-string e)))))))
                 (when resp
                   (write-string resp out)
                   (write-char #\Newline out)
                   (finish-output out))))))
      (when (and rewind-buf (fboundp 'gbc-rewind-clear))
        (ignore-errors (funcall 'gbc-rewind-clear rewind-buf)))
      (when (and machine (gbc-open-p machine))
        (ignore-errors (gbc-close machine))))
    0))

(defun %gbc-mcp-core-toplevel ()
  "Executable core entrypoint for build/generix-gbc-mcp.core."
  (let* ((real-out *standard-output*)
         (root (sb-ext:posix-getenv "GENERIX_ROOT")))
    ;; Reset lazy native library load flags so the dumped image reloads .so files cleanly
    (when (boundp '*sameboy-library-loaded*)
      (setf (symbol-value '*sameboy-library-loaded*) nil))
    (when (boundp '*sameboy-library-unavailable*)
      (setf (symbol-value '*sameboy-library-unavailable*) nil))
    (when (boundp '*gbc-gamepad-library-loaded*)
      (setf (symbol-value '*gbc-gamepad-library-loaded*) nil))
    (when (boundp '*gbc-gamepad-library-unavailable*)
      (setf (symbol-value '*gbc-gamepad-library-unavailable*) nil))
    (when (and root (plusp (length root)))
      (let ((so (format nil "~A/build/libgenerix_gbc.so" (string-right-trim "/" root)))
            (boot (format nil "~A/build/bootroms" (string-right-trim "/" root))))
        (when (probe-file so)
          (setf *gbc-shim-library-path* so))
        (when (probe-file boot)
          (setf *default-boot-rom-dir* boot))))
    (let* ((argv (rest sb-ext:*posix-argv*))
           (opts (handler-case (%mcp-parse-cli-args argv)
                   (error (e)
                     (format *error-output* "generix-gbc-mcp-core: ~A~%" e)
                     (sb-ext:exit :code 2)))))
      (sb-ext:exit
       :code (run-gbc-mcp-stdio :rom-path (getf opts :rom-path)
                                :sym-path (getf opts :sym-path)
                                :model (getf opts :model)
                                :backend (getf opts :backend)
                                :out-stream real-out)))))

(defun build-gbc-mcp-core (output-path)
  "Save a standalone executable SBCL core image for fast (<150 ms) headless MCP startup."
  (let ((out (pathname output-path)))
    (ensure-directories-exist out)
    ;; Bake current git commit hash into the saved core so gbc_status/serverInfo report it at 0 ms cost.
    (setf *gbc-mcp-build-commit* nil)
    (%mcp-resolve-build-commit)
    (sb-ext:save-lisp-and-die out
                              :executable t
                              :toplevel #'%gbc-mcp-core-toplevel
                              :save-runtime-options t)))
