;;;; Package definitions for standalone headless Merge Master.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix)
  (unless (find-package :generix.json)
    (defpackage #:generix.json
      (:use #:cl)
      (:export #:parse-json #:json-field #:json-records
               #:encode-json #:json-object #:json-array #:json-bool #:json-truthy-p))))

(defpackage #:generix.merge-train
  (:use #:cl)
  (:local-nicknames (#:j #:generix.json))
  (:export
   #:*merge-train-store-path*
   #:scan-repo-worktrees
   #:compute-worktree-overlaps
   #:merge-queue-list
   #:merge-queue-enqueue
   #:merge-queue-claim-next
   #:merge-queue-release
   #:merge-queue-promote
   #:merge-queue-demote
   #:merge-queue-toggle-hold
   #:merge-queue-remove
   #:dispatch-merge-mcp-request
   #:handle-merge-mcp-json-line
   #:run-merge-train-mcp-stdio
   #:run-merge-train-cli))
