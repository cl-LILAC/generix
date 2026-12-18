;;;; Hermetic protocol test of an actual installed generix-desktop. Run with
;;;; sbcl --no-sysinit --no-userinit --script tests/test-dumped-worker.lisp EXE [CHORD]
;;;; No compositor, user config or display required.
(require :asdf)
(require :sb-posix)
(defpackage #:generix.worker (:use #:cl))
(load (merge-pathnames "../lisp/worker.lisp" *load-truename*))
(in-package #:generix.worker)

(defun evaluate-in-image (exe source)
  (let ((proc (sb-ext:run-program exe '("--worker") :wait nil :input :stream
                                  :output :stream :error t :external-format :utf-8)))
    (unwind-protect
         (sb-ext:with-timeout 30
           (let ((input (sb-ext:process-output proc)) (output (sb-ext:process-input proc)))
             (assert (equal '(:ready) (%read-frame input)))
             (%write-frame (list :eval 17 source "CL-USER" nil) output)
             (let ((msg (%read-frame input)))
               (assert (and (eq (first msg) :ok) (eql (second msg) 17)) () "~S" msg)
               (close output)
               (sb-ext:process-wait proc)
               (assert (eql 0 (sb-ext:process-exit-code proc)))
               (third msg))))
      (when (sb-ext:process-alive-p proc)
        (sb-ext:process-kill proc 9)
        (sb-ext:process-wait proc))
      (sb-ext:process-close proc))))

(defun test-dumped-worker (exe chord)
  (let ((root (uiop:pathname-directory-pathname exe)))
    ;; Poison both ASDF environment inputs and the conventional checkout roots.
    (dolist (key '("CL_SOURCE_REGISTRY" "ASDF_OUTPUT_TRANSLATIONS" "GENERIX_DIR"
                   "CL_SIDE2_DIR" "LILAC_OS_DIR" "LILAC_GENERATION_DIR" "SBCL_HOME"))
      (sb-posix:setenv key "/missing/poisoned-build-root" 1))
    (flet ((check (expected source)
             (let ((answer (evaluate-in-image exe source)))
               (assert (equal expected answer) () "~A returned ~S instead of ~S" source answer expected))))
      (check (prin1-to-string chord) "(generix.protocol:format-key-chord 0 #xffbe)")
      (check "T"
             (format nil
                     "(let ((root ~S))
                        (and (null generix.session::*active-session*)
                             (null generix.hal::*loaded-hal-library*)
                             (null generix.side2::*grid-library-loaded*)
                             (equal root (asdf:system-source-directory :generix))
                             (equal root (truename (sb-ext:posix-getenv \"LILAC_GENERATION_DIR\")))
                             (equal (merge-pathnames \"sources/cl-side2/\" root)
                                    (asdf:system-source-directory :cl-side2))
                             (equal (merge-pathnames \"sources/lilac-os/\" root)
                                    (asdf:system-source-directory :cl-lblm))
                             (equal (merge-pathnames \"Documents/SilverBulletAiMemory/\" (user-homedir-pathname))
                                    generix.workbench::*notes-dir*)))" root))
      (check "T"
             "(let ((w (generix.worker:spawn-worker \"sandbox\" :mode :generix)))
                (unwind-protect
                    (let ((result (generix.worker:worker-eval-sync w
                                   \"(and (find-package :generix.protocol) (null generix.session::*active-session*)
                                          (equal (truename sb-ext:*runtime-pathname*)
                                                 (truename (asdf:system-relative-pathname :generix
                                                            \\\"generix-desktop\\\"))))\"
                                   :timeout-sec 8)))
                      (and (generix.worker:worker-eval-result-ok-p result)
                           (equal \"T\" (generix.worker:worker-eval-result-value-str result))))
                  (generix.worker:destroy-worker w)))")
      (check "T"
             "(let ((w (generix.worker:spawn-worker \"bare\" :mode :bare)))
                (unwind-protect
                    (let ((result (generix.worker:worker-eval-sync w
                                   \"(null (find-package :generix.protocol))\" :timeout-sec 8)))
                      (and (generix.worker:worker-eval-result-ok-p result)
                           (equal \"T\" (generix.worker:worker-eval-result-value-str result))))
                  (generix.worker:destroy-worker w)))")
      (check "T"
             "(handler-case (progn (generix.worker:spawn-worker \"broken\"
                                    :asd-path #p\"/missing/generix-intentionally-broken.asd\"
                                    :preload-system \"generix\") nil)
                (error (c)
                  (let ((diagnostic (princ-to-string c)))
                    (and (search \"worker exit 1\" diagnostic)
                         (search \"generix-intentionally-broken\" diagnostic) t))))")
      (format t "PASS dumped worker, relocation, nested Generix and bare workers, diagnostics (~A)~%" chord))))

(when (second sb-ext:*posix-argv*)
  (test-dumped-worker (truename (second sb-ext:*posix-argv*))
                      (or (third sb-ext:*posix-argv*) "0xFFBE")))
