;;;; Test Suite for Consolidated Lean Super-Workbench MCP Surface (6 wb_* Tools).
(require :asdf)
(require :sb-bsd-sockets)
(require :sb-posix)

(let* ((tests-dir (make-pathname :name nil :type nil :version nil :defaults *load-truename*))
       (repo-root (make-pathname :name nil :type nil :version nil
                                 :directory (butlast (pathname-directory tests-dir))
                                 :defaults tests-dir)))
  (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
  (asdf:load-system "generix/core")
  (asdf:load-system "generix/handbook"))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-mcp-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:json #:generix.json)))

(in-package #:generix.workbench-mcp-tests)

(defun jget (obj &rest path)
  (let ((cur obj))
    (dolist (k path cur)
      (cond
        ((null cur) (return nil))
        ((and (hash-table-p cur) (stringp k)) (setf cur (gethash k cur)))
        ((and (vectorp cur) (integerp k) (<= 0 k (1- (length cur)))) (setf cur (aref cur k)))
        (t (return nil))))))

(defun jobj (&rest pairs) (apply #'json:json-object pairs))

(defun rpc-call (id method &key params app)
  (let ((req (jobj "jsonrpc" "2.0" "id" id "method" method)))
    (when params (setf (gethash "params" req) params))
    (let ((line (wb:handle-workbench-mcp-json-line (json:encode-json req) :app app)))
      (when line (json:parse-json line)))))

(defun tool-call (id name &key args app)
  (rpc-call id "tools/call"
            :params (jobj "name" name "arguments" (or args (jobj)))
            :app app))

(defun tool-payload (resp)
  (or (jget resp "result" "structuredContent")
      (let ((txt (jget resp "result" "content" 0 "text")))
        (when (stringp txt) (json:parse-json txt)))))

(defparameter *expected-6-tools*
  '("wb_status" "wb_ui" "wb_eval_lisp" "wb_buffers" "wb_query_logs" "wb_handbook"))

(with-checks ("Workbench MCP (Consolidated 6-Tool Surface)")
  (with-temp-dir (home "wb-mcp-" :in "build/")
    (let* ((wb:*workbench-pins-path* (merge-pathnames "pins.sexp" home))
           (wb:*workbench-state-path* (merge-pathnames "state.sexp" home))
           (wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*logd-socket-path* (namestring (merge-pathnames "missing-logd.sock" home)))
           (app (make-instance 'wb:workbench-app)))
      (setf (gethash app wb::*live-workbenches*) t)
      (unwind-protect
           (progn
             ;; 1. Handshake & lean 6-tool catalog
             (let ((init (rpc-call 1 "initialize"))
                   (list-resp (rpc-call 2 "tools/list")))
               (run-check "initialize returns 2025-06-18 and serverInfo"
                 (and (equal "2025-06-18" (jget init "result" "protocolVersion"))
                      (equal "generix-workbench" (jget init "result" "serverInfo" "name"))))
               (let* ((tools (jget list-resp "result" "tools"))
                      (names (map 'list (lambda (d) (jget d "name")) tools)))
                 (run-check "tools/list exposes exactly the 6 lean wb_* tools"
                   (and (= 6 (length names))
                        (every (lambda (n) (member n names :test #'equal)) *expected-6-tools*)))))
             (run-check "Strict schema rejects unknown arguments (-32602)"
               (= -32602 (jget (tool-call 3 "wb_status" :args (jobj "bogus" 1) :app app) "error" "code")))

             ;; 2. wb_status & wb_ui (mode, layout, fonts, pins in one tool)
             (let ((st (tool-payload (tool-call 4 "wb_status" :app app))))
               (run-check "wb_status reports active mode, fonts, and available modes"
                 (and (stringp (jget st "mode"))
                      (hash-table-p (jget st "fonts"))
                      (plusp (length (jget st "available_modes"))))))
             (let ((ui-res (tool-payload
                            (tool-call 5 "wb_ui"
                                       :args (jobj "mode" "repl"
                                                   "rail_mode" "slim"
                                                   "drawer_open" :false
                                                   "fonts" (jobj "code" 15 "ui" 13)
                                                   "pin_action" "pin"
                                                   "pin_kind" "command"
                                                   "pin_target" "open-inspector"
                                                   "pin_label" "Inspect")
                                       :app app))))
               (run-check "wb_ui updates mode, rail, drawer, fonts, and pins atomically"
                 (and (eq t (jget ui-res "ok"))
                      (equal "repl" (jget ui-res "mode"))
                      (equal "slim" (jget ui-res "rail_mode"))
                      (eq :false (jget ui-res "drawer_open"))
                      (= 15 (jget ui-res "fonts" "code"))
                      (= 13 (jget ui-res "fonts" "ui"))
                      (= 1 (jget ui-res "pins_count")))))
             (let ((unpin (tool-payload
                           (tool-call 6 "wb_ui"
                                      :args (jobj "pin_action" "unpin"
                                                  "pin_kind" "command"
                                                  "pin_target" "open-inspector")
                                      :app app))))
               (run-check "wb_ui unpins item cleanly"
                 (and (eq t (jget unpin "pins" "removed"))
                      (= 0 (jget unpin "pins_count")))))
             (run-check "wb_ui rejects out-of-range font size (-32602)"
               (= -32602 (jget (tool-call 7 "wb_ui" :args (jobj "fonts" (jobj "ui" 99)) :app app) "error" "code")))

             ;; 3. wb_eval_lisp (sandbox + live + explicit package)
             (let ((sb (tool-payload (tool-call 8 "wb_eval_lisp" :args (jobj "code" "(+ 19 23)") :app app)))
                   (lv (tool-payload (tool-call 9 "wb_eval_lisp" :args (jobj "code" "(* 6 7)" "target" "live") :app app)))
                   (lv-pkg (tool-payload (tool-call 91 "wb_eval_lisp"
                                                    :args (jobj "code" "(package-name *package*)"
                                                                "target" "live"
                                                                "package" "GENERIX.WORKBENCH")
                                                    :app app)))
                   (bad-pkg (tool-payload (tool-call 92 "wb_eval_lisp"
                                                     :args (jobj "code" "1"
                                                                 "target" "live"
                                                                 "package" "NO.SUCH.PKG")
                                                     :app app))))
               (run-check "wb_eval_lisp evaluates in sandbox (default), live, and explicit package targets"
                 (and (eq t (jget sb "ok")) (equal "sandbox" (jget sb "target")) (equal "42" (jget sb "value"))
                      (eq t (jget lv "ok")) (equal "live" (jget lv "target")) (equal "42" (jget lv "value"))
                      (eq t (jget lv-pkg "ok")) (equal "\"GENERIX.WORKBENCH\"" (jget lv-pkg "value"))
                      (eq :false (jget bad-pkg "ok")) (search "Package not found" (jget bad-pkg "error")))))

             ;; 4. wb_buffers (open, list, read, edit, save + remote-note read-only guard)
             (let* ((sample (merge-pathnames "sample.lisp" home))
                    (sample-str (sb-ext:native-namestring sample)))
               (with-open-file (out sample :direction :output :if-exists :supersede)
                 (format out "line1~%line2~%line3~%"))
               (let* ((opened (tool-payload (tool-call 10 "wb_buffers"
                                                       :args (jobj "action" "open" "path" sample-str "line" 2)
                                                       :app app)))
                      (listed (tool-payload (tool-call 11 "wb_buffers" :args (jobj "action" "list") :app app)))
                      (rd (tool-payload (tool-call 12 "wb_buffers"
                                                   :args (jobj "action" "read" "start_line" 2 "end_line" 3)
                                                   :app app)))
                      (ed-res (tool-payload (tool-call 13 "wb_buffers"
                                                       :args (jobj "action" "edit" "start_line" 2 "end_line" 2
                                                                   "replacement" "LINE_TWO" "save" t)
                                                       :app app))))
                 (run-check "wb_buffers open/list/read/edit/save round-trip on live buffer and disk"
                   (and (eq t (jget opened "ok")) (= 2 (jget opened "line"))
                        (plusp (jget listed "count"))
                        (equal (format nil "line2~%line3") (jget rd "text"))
                        (eq t (jget ed-res "ok")) (eq t (jget ed-res "saved"))
                        (search "LINE_TWO" (uiop:read-file-string sample))))))

             ;; Remote note read-only guard
             (let* ((notes (make-instance 'wb::notes-state))
                    (page (wb:make-page :kind :switchyard :id "remote-1" :title "Remote"))
                    (rbuf (ed:make-editor-buffer :name "Remote" :text "Original")))
               (setf (wb::notes-model app) notes
                     (gethash rbuf (wb::note-buffers notes)) page)
               (push rbuf (wb::documents app))
               (run-check "wb_buffers refuses editing remote notes"
                 (= -32602 (jget (tool-call 14 "wb_buffers"
                                            :args (jobj "action" "edit" "name" "Remote" "text" "Mutated")
                                            :app app)
                                 "error" "code"))))

             ;; 5. wb_query_logs offline fallback
             (let ((logs (tool-payload (tool-call 15 "wb_query_logs" :args (jobj "limit" 5) :app app))))
               (run-check "wb_query_logs returns clean offline fallback when lilac-logd is absent"
                 (and (eq :false (jget logs "online")) (= 0 (jget logs "count")))))

             ;; 6. wb_handbook (info / search / read / reference if edition exists, else clean error)
             (let ((hb-resp (tool-call 16 "wb_handbook" :args (jobj "action" "info" "limit" 5) :app app)))
               (if (generix.handbook:handbook-path)
                   (let* ((info (tool-payload hb-resp))
                          (first-ch (jget info "chapters" 0 "id"))
                          (rd (tool-payload (tool-call 17 "wb_handbook"
                                                       :args (jobj "action" "read" "chapter_id" first-ch "depth" "user")
                                                       :app app)))
                          (srch (tool-payload (tool-call 18 "wb_handbook"
                                                         :args (jobj "action" "search" "query" "workbench" "limit" 5)
                                                         :app app))))
                     (run-check "wb_handbook info/read/search work against local Handbook edition"
                       (and (plusp (jget info "chapter_count"))
                            (stringp (jget rd "content"))
                            (plusp (length (jget rd "content")))
                            (integerp (jget srch "chapter_count")))))
                   (run-check "wb_handbook returns clean tool error when no local Handbook edition is present"
                     (eq t (jget hb-resp "result" "isError")))))

             ;; 7. Extension tool hook
             (wb:register-workbench-mcp-tool "wb_ping_ext" "Extension ping" nil
                                             (lambda (a args) (declare (ignore a args)) (jobj "pong" t)))
             (unwind-protect
                  (run-check "register-workbench-mcp-tool adds callable extension"
                    (eq t (jget (tool-payload (tool-call 19 "wb_ping_ext" :app app)) "pong")))
               (setf wb::*%wb-extra-mcp-tools*
                     (remove "wb_ping_ext" wb::*%wb-extra-mcp-tools* :key #'car :test #'string=)))

             ;; 8. Standalone socket round-trip
             (let ((sock-path (namestring (merge-pathnames "wb.sock" home))))
               (unwind-protect
                    (progn
                      (wb:start-workbench-mcp-server :socket-path sock-path :app app)
                      (let ((client (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
                        (unwind-protect
                             (progn
                               (sb-bsd-sockets:socket-connect client sock-path)
                               (with-open-stream (io (sb-bsd-sockets:socket-make-stream
                                                      client :input t :output t :timeout 4
                                                             :element-type 'character :external-format :utf-8))
                                 (write-line "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"wb_status\",\"arguments\":{}}}" io)
                                 (finish-output io)
                                 (let ((reply (json:parse-json (read-line io))))
                                   (run-check "Standalone socket serves wb_status cleanly"
                                     (and (= 1 (jget reply "id"))
                                          (eq :false (jget reply "result" "isError")))))))
                          (ignore-errors (sb-bsd-sockets:socket-close client)))))
                 (wb:stop-workbench-mcp-server))))
        (remhash app wb::*live-workbenches*)
        (wb::%wb-close-sandbox-evaluator)))))
