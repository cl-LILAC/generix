;;;; Standalone headless Merge Master CLI & optional MCP test suite.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system "generix/merge-train")
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.merge-train-tests
  (:use #:cl #:generix.merge-train #:generix.test-helpers)
  (:local-nicknames (#:j #:generix.json)))
(in-package #:generix.merge-train-tests)

(defun field (obj &rest path)
  (reduce (lambda (v k) (gethash k v)) path :initial-value obj))

(defun rpc (method &optional params)
  (let* ((req (j:json-object "jsonrpc" "2.0" "id" 1 "method" method "params" (or params (j:json-object))))
         (reply (j:parse-json (handle-merge-mcp-json-line (j:encode-json req)))))
    reply))

(defun tool (name &rest pairs)
  (let* ((reply (rpc "tools/call" (j:json-object "name" name "arguments" (apply #'j:json-object pairs))))
         (res (field reply "result")))
    (when (gethash "error" reply) (error "~A" (field reply "error" "message")))
    (when (eq t (field res "isError")) (error "~A" (field (aref (field res "content") 0) "text")))
    (field res "structuredContent")))

(defun commit-file (tree file text)
  (with-open-file (out (format nil "~A/~A" tree file) :direction :output :if-exists :supersede)
    (write-line text out))
  (generix.merge-train::%git! tree "add" "--" file)
  (generix.merge-train::%git! tree "commit" "-qm" text))

(with-checks ("Standalone Headless Merge Train")
  (with-temp-dir (dir "mt-" :in "build/")
    (let* ((*merge-train-store-path* (namestring (merge-pathnames "merge-trains.sexp" dir)))
           (repo (namestring (merge-pathnames "main" dir)))
           (one (namestring (merge-pathnames "wt-one" dir)))
           (two (namestring (merge-pathnames "wt-two" dir))))
      (ensure-directories-exist (uiop:ensure-directory-pathname repo))
      (generix.merge-train::%git! repo "init" "-q" "-b" "main")
      (generix.merge-train::%git! repo "config" "user.email" "mt@example.test")
      (generix.merge-train::%git! repo "config" "user.name" "MT Test")
      (generix.merge-train::%git! repo "config" "commit.gpgSign" "false")
      (commit-file repo "shared.txt" "base")
      (generix.merge-train::%git! repo "worktree" "add" "-q" "-b" "feat/one" one "main")
      (generix.merge-train::%git! repo "worktree" "add" "-q" "-b" "feat/two" two "main")
      (commit-file one "shared.txt" "one")
      (commit-file two "shared.txt" "two")

      (run-check "Standalone MCP initialize and 7 merge_* tools"
        (let* ((init (rpc "initialize"))
               (tools (field (rpc "tools/list") "result" "tools"))
               (names (map 'list (lambda (d) (field d "name")) tools)))
          (and (equal "generix-merge-train" (field init "result" "serverInfo" "name"))
               (= 7 (length names))
               (every (lambda (n) (uiop:string-prefix-p "merge_" n)) names))))

      (run-check "Scan worktrees and detect shared.txt overlap via MCP"
        (let ((wts (field (tool "merge_scan_worktrees" "repo" repo) "worktrees"))
              (ovs (field (tool "merge_overlaps" "repo" repo) "overlaps")))
          (and (= 3 (length wts))
               (= 1 (length ovs))
               (equal "shared.txt" (field (aref ovs 0) "file")))))

      (let* ((e1 (tool "merge_queue_enqueue" "repo" repo "worktree" one "branch" "feat/one" "agent_id" "a1"))
             (e2 (tool "merge_queue_enqueue" "repo" repo "worktree" two "branch" "feat/two" "agent_id" "a2"))
             (id1 (field e1 "id"))
             (id2 (field e2 "id")))
        (run-check "Enqueue, reorder, claim exclusivity, and release work via MCP"
          (and (eq t (field (tool "merge_queue_reorder" "entry_id" id2 "action" "promote") "changed"))
               (equal id2 (field (tool "merge_queue_claim" "repo" repo "agent_id" "int") "entry" "id"))
               (null (field (tool "merge_queue_claim" "repo" repo) "entry"))
               (equal "merged" (field (tool "merge_queue_release" "entry_id" id2 "status" "merged" "note" "done") "entry" "status"))
               (equal id1 (field (tool "merge_queue_claim" "repo" repo) "entry" "id")))))

      (run-check "CLI scan/status --json output parses cleanly"
        (let ((out (with-output-to-string (s)
                     (run-merge-train-cli (list "status" repo "--json") :out s))))
          (= 2 (length (field (j:parse-json out) "queue"))))))))
