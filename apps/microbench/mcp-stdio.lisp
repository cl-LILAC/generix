;;;; MicroBench stdio transport. One server, lease owner and monitor set per pipe.
(in-package #:generix.microbench)

(defun handle-mcp-json-line (server line)
  "Return a single JSON-RPC response string, or NIL for notifications."
  (let* ((request (handler-case (generix.json:parse-json line)
                    (error () (return-from handle-mcp-json-line
                                (%json-encode (%rpc-error nil -32700 "Parse error"))))))
         (response (dispatch-mcp-request server request)))
    (when response (%json-encode response))))

(defun %await-input (server in)
  ;; Drain connected monitors between requests without a background thread.
  ;; LISTEN also sees data already buffered by SBCL. On EOF the fd is ready
  ;; and the following READ-LINE terminates the connection.
  (let ((stream (if (typep in 'synonym-stream) (symbol-value (synonym-stream-symbol in)) in)))
    (when (typep stream 'sb-sys:fd-stream)
      (loop while (plusp (hash-table-count (microbench-mcp-server-monitors server)))
            until (or (listen stream)
                      (sb-sys:wait-until-fd-usable (sb-sys:fd-stream-fd stream) :input 0.1))
            do (%poll-monitors server)))))

(defun run-microbench-mcp-stdio (&key (in-stream *standard-input*) (out-stream *standard-output*))
  "Run the standalone MicroBench MCP server until EOF. Only frames go to OUT-STREAM."
  (let ((*standard-output* *error-output*)
        (*trace-output* *error-output*)
        (*debug-io* (make-two-way-stream (make-string-input-stream "") *error-output*))
        (server (make-microbench-mcp-server)))
    (unwind-protect
         (loop
           (%await-input server in-stream)
           (let ((line (read-line in-stream nil nil)))
             (unless line (return 0))
             (let ((reply (handler-case (handle-mcp-json-line server line)
                            (error (e) (%json-encode (%rpc-error nil -32603 (princ-to-string e)))))))
               (when reply
                 (write-line reply out-stream)
                 (finish-output out-stream)))))
      (close-microbench-mcp-server server))))

(export '(make-microbench-mcp-server close-microbench-mcp-server
          dispatch-mcp-request handle-mcp-json-line run-microbench-mcp-stdio))
