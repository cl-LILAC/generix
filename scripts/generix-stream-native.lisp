#!/usr/bin/env -S sbcl --script
;;;; scripts/generix-stream-native.lisp — Native Generix / GLisp app stream helper
;;;;
;;;; Invoked by `generix-stream --serve --generix` on the remote host:
;;;;   sbcl --script scripts/generix-stream-native.lisp <gxbr-sock> <launch|attach> <target>
;;;;
;;;; 1. First tries attaching to the host's live running Generix desktop via
;;;;    $XDG_RUNTIME_DIR/generix/generix-mcp.sock (Shadow-Realm offscreen FBO export).
;;;; 2. If no live Generix desktop is running, automatically falls back to an
;;;;    isolated headless libhal_kms.so Generix session hosting TARGET and
;;;;    streaming directly to <gxbr-sock>.

(require :sb-bsd-sockets)
(require :sb-posix)
(require :asdf)

(defun getenv (name)
  (let ((v (sb-ext:posix-getenv name)))
    (and v (string/= v "") v)))

(defun json-escape (s)
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for c across s do
      (case c
        ((#\" #\\) (write-char #\\ out) (write-char c out))
        (#\Newline (write-string "\\n" out))
        (t (write-char c out))))
    (write-char #\" out)))

(defun try-live-generix (sock-path attach-p target)
  (let* ((mcp-sock (or (getenv "GENERIX_MCP_SOCKET")
                       (format nil "~A/generix/generix-mcp.sock"
                               (or (getenv "XDG_RUNTIME_DIR")
                                   (format nil "/run/user/~D" (sb-posix:getuid))))))
         (code (format nil "(generix.stream:start-native-window-stream ~S ~S :attach-p ~S)"
                       target sock-path attach-p)))
    (handler-case
        (let ((sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
          (unwind-protect
               (progn
                 (sb-bsd-sockets:socket-connect sock mcp-sock)
                 (let ((stream (sb-bsd-sockets:socket-make-stream sock :input t :output t
                                                                       :external-format :utf-8
                                                                       :timeout 15)))
                   (format stream
                           "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"wb_eval_lisp\",\"arguments\":{\"target\":\"live\",\"timeout_ms\":15000,\"package\":\"CL-USER\",\"code\":~A}}}~%"
                           (json-escape code))
                   (finish-output stream)
                   (let ((reply (read-line stream nil "")))
                     (and (plusp (length reply))
                          (not (search "\"isError\":true" reply))))))
            (ignore-errors (sb-bsd-sockets:socket-close sock))))
      (error () nil))))

(defun run-headless-fallback (sock-path target)
  (let* ((script-dir (directory-namestring (truename *load-truename*)))
         (repo-root (truename (merge-pathnames "../" script-dir))))
    (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
    (asdf:load-system "generix/core")
    (let* ((session (funcall (find-symbol "MAKE-WORKSPACE-SESSION" "GENERIX.SESSION")
                             :backend :kms :nested-p nil :headless-p t
                             :width 1280 :height 800
                             :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect
           (progn
             (funcall (find-symbol "START-NATIVE-WINDOW-STREAM" "GENERIX.STREAM")
                      target sock-path :attach-p nil :session session)
             (loop while (funcall (find-symbol "ACTIVE-NATIVE-STREAMS" "GENERIX.STREAM"))
                   do (funcall (find-symbol "SESSION-STEP" "GENERIX.SESSION") session :timeout-ms 16)))
        (ignore-errors (funcall (find-symbol "STOP-NATIVE-WINDOW-STREAM" "GENERIX.STREAM") :all))
        (ignore-errors (funcall (find-symbol "DESTROY-DESKTOP-SESSION" "GENERIX.SESSION") session))))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (when (< (length args) 3)
    (format *error-output* "Usage: generix-stream-native.lisp <gxbr-sock> <launch|attach> <target>~%")
    (sb-ext:exit :code 2))
  (let* ((sock-path (first args))
         (attach-p (string-equal (second args) "attach"))
         (target (third args)))
    (if (try-live-generix sock-path attach-p target)
        ;; Live Generix desktop now owns the GXBR connection directly; keep helper alive briefly
        ;; until the socket closes or parent terminates us.
        (loop (sleep 1))
        (if attach-p
            (progn
              (format *error-output* "[generix-stream] --attach requires a live Generix desktop.~%")
              (sb-ext:exit :code 1))
            (run-headless-fallback sock-path target)))))
