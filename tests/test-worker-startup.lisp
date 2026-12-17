;;;; Focused transport test, no compositor or ASDF build required.
;;;; sbcl --no-userinit --script tests/test-worker-startup.lisp
(require :asdf)
(defpackage #:generix.worker (:use #:cl))
(load (merge-pathnames "../lisp/worker.lisp" *load-truename*))
(in-package #:generix.worker)

(let ((tail (%stderr-tail (make-string-input-stream
                           (concatenate 'string (make-string 65536 :initial-element #\x)
                                        "last line")))))
  (assert (= 2048 (length tail)))
  (assert (uiop:string-suffix-p tail "last line")))

;; A real executable rejecting the launch options like an old generation.
(setf *generation-executable* #p"/usr/bin/env")
(let ((message (handler-case (spawn-worker "failure" :mode :generix)
                 (error (c) (princ-to-string c)))))
  (assert (search "exit 125" message) () "~A" message)
  (assert (search "--dynamic-space-size" message) () "~A" message)
  (assert (null (list-workers))))
(format t "Worker startup diagnostics passed.~%")
