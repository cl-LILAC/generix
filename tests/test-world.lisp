;;;; Pure SBCL fixture for the immutable stage → installed generation → writable fork
;;;; path. No compositor, real generation store, host daemon or personal configuration.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(load "tests/test-helpers.lisp")
(load "lisp/package.lisp")
(load "lisp/protocol.lisp")
(load "lisp/world.lisp")
(load "lisp/worker.lisp")
(load "apps/workbench/workbench-eval.lisp")
(load "lisp/lisp-intel.lisp")

(defpackage #:generix.world-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:world #:generix.world) (#:ev #:generix.workbench-eval)
                    (#:protocol #:generix.protocol) (#:intel #:generix.lisp-intel)))
(in-package #:generix.world-tests)

(defun put (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defmacro rejects (&body body)
  `(handler-case (progn ,@body nil) (error () t)))

(defun evaluated (owner package text &optional (expected :ok))
  (let ((job (ev:submit-evaluation owner text :target :live :package package :timeout nil)))
    (when (eq :timeout (sb-thread:join-thread (ev::job-thread job) :timeout 3 :default :timeout))
      (ev:cancel-job job)
      (error "Evaluation timed out."))
    (unless (eq expected (getf (ev:job-snapshot job) :state)) (error "Unexpected evaluation state."))
    (gethash job ev::*live-definitions*)))

(defun journal-tests (work)
  (let ((owner (ev:make-evaluator))
        (journal (merge-pathnames ".lilac/changes.lisp" work)))
    (unwind-protect
         (let* ((first "(defun journal-answer () 42)")
                (second "(defun journal-answer () 71)")
                (entry (evaluated owner "GENERIX.SESSION" first))
                (review (world::review-definition entry)))
           (run-check "Successful LIVE and review do not touch disk" (and entry (not (probe-file journal))))
           (run-check "A compiler failure cannot qualify as a LIVE definition"
             (not (evaluated owner "CL-USER" "(defun invalid-result () (if))" :err)))
           (run-check "No arbitrary forms, multiple forms, reader eval, secrets or stale result references"
             (every (lambda (s) (not (world::definition-candidate s "GENERIX.SESSION"
                                                                  'generix.session::journal-answer)))
                    '("(progn (defun journal-answer () 1))"
                      "(defun journal-answer () 7) (print 12)"
                      "(defun journal-answer () #.(error \"read\"))"
                      "(defun journal-answer () \"secret\")"
                      "(defun journal-answer () (generix.workbench:result-object 1))")))
           (world::record-definition review)
           (run-check "A saved journal location resolves to its fork"
             (equal journal (world:resolve-source (merge-pathnames ".lilac/changes.lisp" world::*build-root*))))
           (run-check "Only approved source, with an explicit readable package and private permissions"
             (and (equal (world::journal-text work)
                         (format nil "(cl:in-package \"GENERIX.SESSION\")~%~A~%" first))
                  (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat journal))))))
           (run-check "A stale writer cannot duplicate an entry"
             (and (rejects (world::record-definition review))
                  (rejects (world::review-definition entry))))
           (let* ((other (evaluated owner "CL-USER" second))
                  (other-review (world::review-definition other)))
             (run-check "Same symbol spelling in another package is independent"
               (not (world::review-replacement-p other-review)))
             (world::record-definition other-review))
           (let* ((next (evaluated owner "GENERIX.SESSION" second))
                  (edit (world::review-definition next)))
             (run-check "Intentional changes are marked as replacements" (world::review-replacement-p edit))
             (evaluated owner "GENERIX.SESSION" "(defun journal-answer () 99)")
             (run-check "A replaced binding cannot be recorded from an obsolete review"
               (rejects (world::record-definition edit))))
           (let* ((next (evaluated owner "GENERIX.SESSION" second))
                  (edit (world::review-definition next))
                  (external (concatenate 'string (world::journal-text work) ";; external edit")))
             (put journal external)
             (run-check "External edits invalidate review without losing those edits"
               (and (rejects (world::record-definition edit))
                    (equal external (world::journal-text work))))
             (world::record-definition (world::review-definition next)))
           (let* ((source "(defmacro task-id () #(1 2 3))")
                  (macro (evaluated owner "CL-USER" source)))
             (world::record-definition (world::review-definition macro))
             (run-check "Re-reading an array literal does not defeat macro duplicate detection"
               (rejects (world::review-definition (evaluated owner "CL-USER" source)))))
           (fmakunbound 'generix.session::journal-answer)
           (fmakunbound 'cl-user::journal-answer)
           (load journal :external-format :utf-8)
           (run-check "Fresh LOAD replays recorded definitions in package and edit order"
             (and (= 71 (funcall 'cl-user::journal-answer))
                  (= 71 (funcall 'generix.session::journal-answer))
                  (< (search "42" (world::journal-text work)) (search "71" (world::journal-text work))))))
      (ev:close-evaluator owner))))

(defun run-fixture (dir)
  (let* ((base (merge-pathnames "installed/" dir))
         (work (merge-pathnames "user clone/" dir))
         (source "lisp/protocol.lisp")
         (helper "apps/test-fixture.lisp")
         (original (uiop:read-file-string source :external-format :utf-8))
         (here (search "(#xFF0D " original))
         ;; The real F1 keysym already has a name. Add a private test binding.
         (updated (concatenate 'string (subseq original 0 here) "(#xF123 \"Test1\") " (subseq original here)))
         (stage (truename source))
         (file (merge-pathnames source work))
         (later (merge-pathnames helper work))
         (marker (merge-pathnames ".lilac/base.sexp" work))
         (setting (protocol:find-setting :window-gap)))
    (dolist (root (list work base))
      (put (merge-pathnames source root) original)
      (put (merge-pathnames helper root) "(in-package :cl-user)")
      (put (merge-pathnames "generix.asd" root) ";; frozen graph"))
    (put (merge-pathnames "generation.sexp" base)
         "(:id \"gen-001\" :metadata (:bundle-sha256 \"digest\"))")
    (sb-posix:setenv "LILAC_DESKTOP_GENERATION" "gen-001" 1)
    (sb-posix:setenv "LILAC_GENERATION_DIR" (namestring base) 1)
    (sb-posix:setenv "XDG_DATA_HOME" (namestring dir) 1)
    (run-check "Inherited LILAC environment leaves developer checkouts alone"
      (and (not (world:packaged-p)) (equal stage (world:resolve-source stage))))
    (world:prepare-image)
    (run-check "ASDF source order captured with both desktop and Workbench"
      (< (position source world::*source-order* :test #'equal)
         (position "apps/workbench/workbench.lisp" world::*source-order* :test #'equal)))
    (setf world::*source-order* (list source helper))
    (run-check "A generation with no fork navigates to its installed files"
      (and (null (world:working-root))
           (equal (merge-pathnames source base) (protocol:setting-source-location setting))
           (search "No source fork" (world:reload-sources))))
    (let ((alias (world::world-directory)))
      (ensure-directories-exist (uiop:pathname-parent-directory-pathname alias))
      (sb-posix:symlink (namestring work) (string-right-trim "/" (namestring alias))))
    (put marker "(:format 1 :base \"wrong\" :digest \"digest\")")
    (run-check "Reject another generation's fork" (rejects (world:working-root)))
    (put marker "(:format 1 :base \"gen-001\" :digest \"wrong\")")
    (run-check "Reject a mismatched bundle digest" (rejects (world:working-root)))
    (put marker "(:format 1 :base \"gen-001\" :digest \"digest\") :eof")
    (run-check "A marker must contain exactly one form" (rejects (world:working-root)))
    (put marker "(:format 1 :base \"gen-001\" :digest \"digest\")")
    (run-check "Descriptors, M-. and xrefs translate the exact stage prefix into the fork"
      (and (equal work (world:working-root))
           (equal file (protocol:setting-source-location setting))
           (equal file (getf (first (intel:find-symbol-definitions 'protocol:format-key-chord)) :pathname))
           (some (lambda (row) (and (equal file (getf row :pathname)) (integerp (getf row :line))))
                 (intel:xref-callers 'protocol:find-keymap))
           (equal #p"/third-party/lisp/protocol.lisp"
                  (world:resolve-source #p"/third-party/lisp/protocol.lisp"))))
    (delete-file file)
    (run-check "Missing fork source never falls back to the still-present stage"
      (and (null (world:resolve-source stage)) (rejects (world:reload-sources))))
    (sb-posix:symlink (namestring (merge-pathnames source base)) (namestring file))
    (run-check "Redirects into the original generation cannot be reloaded"
      (rejects (world:reload-sources)))
    (sb-posix:unlink file)
    (put file updated)
    (put later "(assert (string= \"Test1\" (generix.protocol:format-key-chord 0 #xf123)))")
    (run-check "Explicit reload applies dependent files in order, preserving the original"
      (and (equal "0xF123" (protocol:format-key-chord 0 #xf123))
           (search "Loaded 2" (world:reload-sources))
           (equal "Test1" (protocol:format-key-chord 0 #xf123))
           (equal original (uiop:read-file-string (merge-pathnames source base)))
           (search "No changes" (world:reload-sources))))
    (put file (substitute #\2 #\1 updated :start (search "Test1" updated) :count 1))
    (put later "(error \"partial\")")
    (run-check "Same-size edits apply and partial failures are never marked successful"
      (and (rejects (world:reload-sources))
           (equal "Test2" (protocol:format-key-chord 0 #xf123))
           (rejects (world:reload-sources))))
    (put file original)
    (put later "(in-package :cl-user)")
    (run-check "Reverting both successful and failed files restores the on-disk basis"
      (and (search "Loaded 2" (world:reload-sources))
           (equal "0xF123" (protocol:format-key-chord 0 #xf123))))
    (put later "(defun invalid-source () (if))")
    (run-check "A compiler error stops reload before installing a broken function"
      (let ((*error-output* (make-broadcast-stream)))
        (and (rejects (world:reload-sources)) (not (fboundp 'invalid-source)))))
    (let ((world::*system-files* (list "sources/lib/lib.asd")))
      (put (merge-pathnames "sources/lib/lib.asd" base) ";; library definition")
      (put (merge-pathnames "sources/lib/lib.asd" work) ";; library changed")
      (run-check "Changes to nested ASDF systems require a rebuild"
        (rejects (world::plan-reload))))
    (put (merge-pathnames "generix.asd" work) ";; new graph")
    (run-check "A changed ASDF graph needs a clean rebuild" (rejects (world:reload-sources)))
    (journal-tests work)))

(with-checks ("Generation source and journal")
  (with-temp-dir (dir "generix-world-") (run-fixture dir)))
