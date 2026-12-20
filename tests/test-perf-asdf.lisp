;;;; Regression tests for Wave 6A: Fine-Grained ASDF Dependency Graph (generix.asd).
;;;;
;;;; Run standalone from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-perf-asdf.lisp

(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-asdf-tests
  (:use #:cl #:generix.test-helpers))
(in-package #:generix.perf-asdf-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; ASDF Graph Helpers
;;; ---------------------------------------------------------------------------

(defun dep-designator-name (spec)
  "Normalize an ASDF dependency specifier to a lowercase component/system name."
  (cond
    ((stringp spec) (string-downcase spec))
    ((symbolp spec) (string-downcase (symbol-name spec)))
    ((and (consp spec) (member (first spec) '(:version :require) :test #'eq))
     (dep-designator-name (second spec)))
    ((and (consp spec) (eq (first spec) :feature))
     (dep-designator-name (third spec)))
    (t nil)))

(defun module-dep-table (module)
  "Return a hash-table mapping child component name -> list of direct sibling dependency names."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (child (asdf:component-children module) table)
      (let* ((name (string-downcase (asdf:component-name child)))
             (deps (remove nil (mapcar #'dep-designator-name
                                       (asdf:component-sideway-dependencies child)))))
        (setf (gethash name table) deps)))))

(defun module-acyclic-p (table)
  "Return T iff the directed dependency graph in TABLE has zero cycles and all edges resolve."
  (let ((state (make-hash-table :test #'equal))) ; :visiting or :done
    (labels ((visit (node)
               (case (gethash node state)
                 (:done t)
                 (:visiting nil)
                 (otherwise
                  (setf (gethash node state) :visiting)
                  (dolist (dep (gethash node table))
                    (unless (nth-value 1 (gethash dep table))
                      (return-from visit nil))
                    (unless (visit dep)
                      (return-from visit nil)))
                  (setf (gethash node state) :done)
                  t))))
      (maphash (lambda (node deps)
                 (declare (ignore deps))
                 (unless (visit node)
                   (return-from module-acyclic-p nil)))
               table)
      t)))

(defun transitive-dependents (table target)
  "Return a list of all component names in TABLE that transitively depend on TARGET."
  (let ((rev (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (stack nil)
        (result nil))
    (maphash (lambda (node deps)
               (dolist (d deps)
                 (push node (gethash d rev))))
             table)
    (dolist (n (gethash target rev))
      (push n stack))
    (loop while stack
          for cur = (pop stack)
          unless (gethash cur seen)
            do (setf (gethash cur seen) t)
               (push cur result)
               (dolist (nxt (gethash cur rev))
                 (unless (gethash nxt seen)
                   (push nxt stack))))
    result))

(defun transitive-system-deps (system-name)
  "Return a list of all transitive ASDF system names depended on by SYSTEM-NAME."
  (let ((seen (make-hash-table :test #'equal))
        (stack (list (string-downcase (string system-name))))
        (result nil))
    (loop while stack
          for cur = (pop stack)
          for sys = (asdf:find-system cur nil)
          when sys
            do (dolist (raw (asdf:system-depends-on sys))
                 (let ((dep (dep-designator-name raw)))
                   (when (and dep (not (gethash dep seen)))
                     (setf (gethash dep seen) t)
                     (push dep result)
                     (push dep stack)))))
    result))

(defun module-is-serial-chain-p (module)
  "Return T if every child after the first directly depends on its immediate predecessor."
  (let ((children (asdf:component-children module)))
    (and (> (length children) 1)
         (loop for prev in children
               for cur in (rest children)
               always (member (string-downcase (asdf:component-name prev))
                              (mapcar #'dep-designator-name
                                      (asdf:component-sideway-dependencies cur))
                              :test #'string=)))))

;;; ---------------------------------------------------------------------------
;;; Test Suite
;;; ---------------------------------------------------------------------------

(defparameter *all-public-systems*
  '("generix"
    "generix/core"
    "generix/base"
    "generix/workbench"
    "generix/workbench-ide"
    "generix/file-browser"
    "generix/process-inspector"
    "generix/ai-quota"
    "generix/switchyard"
    "generix/nyxt-bridge"
    "generix/displays"
    "generix/agentic"
    "generix/hardware-rack"
    "generix/gbc-studio"
    "generix/image-studio"
    "generix/lispcalc"
    "generix/chroma"
    "generix/calendar"))

(defparameter *workbench-independent-apps*
  '("generix/file-browser"
    "generix/process-inspector"
    "generix/ai-quota"
    "generix/switchyard"
    "generix/nyxt-bridge"
    "generix/displays"
    "generix/agentic"
    "generix/hardware-rack"
    "generix/gbc-studio"
    "generix/image-studio"
    "generix/chroma"
    "generix/calendar"))

(defun run-asdf-graph-tests ()
  ;; 1) Public system discovery, backward compatibility, and file resolution
  (check "All public Generix ASDF systems are registered and discoverable"
    (every (lambda (name) (not (null (asdf:find-system name nil))))
           *all-public-systems*))

  (check "generix/core facade pulls in base, workbench, and workbench-ide"
    (let ((deps (mapcar #'dep-designator-name
                        (asdf:system-depends-on (asdf:find-system "generix/core")))))
      (and (member "generix/base" deps :test #'string=)
           (member "generix/workbench" deps :test #'string=)
           (member "generix/workbench-ide" deps :test #'string=))))

  (check "Core packages across base, workbench, and workbench-ide are live"
    (every #'find-package
           '(:generix.protocol :generix.hal :generix.tier1 :generix.ui
             :glisp :glisp.egl :generix.shader :generix.shader-hal
             :generix.editor :generix.shell :generix.terminal :generix.palette
             :generix.front-panel :generix.bar-widgets :generix.notifications
             :generix.side2 :generix.side2-ui :generix.workbench
             :generix.lisp-intel :generix.lsp :generix.plugins :generix.session)))

  (let* ((base-sys (asdf:find-system "generix/base"))
         (wb-sys (asdf:find-system "generix/workbench"))
         (ide-sys (asdf:find-system "generix/workbench-ide"))
         (lisp-core (asdf:find-component base-sys "lisp-core"))
         (wb-mod (asdf:find-component wb-sys "workbench"))
         (ide-mod (asdf:find-component ide-sys "workbench-ide")))

    (check "Core modules lisp-core, workbench, and workbench-ide exist"
      (and lisp-core wb-mod ide-mod))

    (let ((all-files (append (asdf:component-children lisp-core)
                             (asdf:component-children wb-mod)
                             (asdf:component-children ide-mod))))
      (check (format nil "All ~D core source files resolve to existing .lisp files" (length all-files))
        (and (= (length all-files) 83)
             (every (lambda (c) (probe-file (asdf:component-pathname c))) all-files))))

    ;; 2) Non-serial DAG structure and acyclicity
    (let ((lc-table (module-dep-table lisp-core))
          (wb-table (module-dep-table wb-mod))
          (ide-table (module-dep-table ide-mod)))

      (check "lisp-core is NOT a monolithic :serial t chain"
        (and (not (module-is-serial-chain-p lisp-core))
             (null (gethash "lisp-structural" lc-table))
             (null (gethash "syntax-engine" lc-table))
             (equal '("package") (gethash "json" lc-table))
             (equal '("package") (gethash "async-jobs" lc-table))
             (equal '("package") (gethash "protocol" lc-table))
             (equal '("package") (gethash "canvas" lc-table))))

      (check "workbench and workbench-ide modules are NOT :serial t chains"
        (and (not (module-is-serial-chain-p wb-mod))
             (null (gethash "workbench-notes" wb-table))
             (null (gethash "workbench-terminal" wb-table))
             (null (gethash "workbench-logs" wb-table))
             (not (module-is-serial-chain-p ide-mod))
             (null (gethash "lisp-intel" ide-table))
             (null (gethash "lsp-client" ide-table))))

      (check "lisp-core, workbench, and workbench-ide graphs are 100% acyclic with valid edges"
        (and (module-acyclic-p lc-table)
             (module-acyclic-p wb-table)
             (module-acyclic-p ide-table)))

      ;; 3) Strict transitive fan-out bounds vs old monolithic serial chain
      ;; Old serial fan-outs inside the 56-file generix/core chain were:
      ;;   json: 54, async-jobs: 53, brightness: 48, sound: 46, motion: 45,
      ;;   backend-fb: 42, icons: 38, image-codec: 37, overview: 35,
      ;;   desktop-menu: 34, screenshot-overlay: 32, editor: 27, editor-view: 26,
      ;;   shell: 25, terminal: 24, palette: 23.
      (dolist (spec '(("json"               54 15)
                      ("async-jobs"         53 33)
                      ("brightness"         48  6)
                      ("sound"              46 13)
                      ("motion"             45 12)
                      ("backend-fb"         42  0)
                      ("icons"              38 32)
                      ("image-codec"        37 31)
                      ("overview"           35  6)
                      ("desktop-menu"       34 20)
                      ("screenshot-overlay" 32  6)
                      ("editor"             27 17)
                      ("editor-view"        26  0)
                      ("shell"              25 11)
                      ("terminal"           24  0)
                      ("palette"            23  6)
                      ("ui-shader-view"      1  0)))
        (destructuring-bind (comp old-fanout max-fanout) spec
          (let* ((deps (transitive-dependents lc-table comp))
                 (n (length deps)))
            (check (format nil "lisp-core leaf/mid ~A fan-out ~D <= ~D (old serial: ~D)"
                           comp n max-fanout old-fanout)
              (and (<= n max-fanout) (< n old-fanout))))))

      (dolist (spec '(("workbench-notes"    6)
                      ("workbench-terminal" 6)
                      ("workbench-logs"     5)
                      ("workbench-shaders"  0)
                      ("workbench-pins"     4)
                      ("workbench-jump"     2)
                      ("workbench-settings" 3)
                      ("workbench-mcp"      0)))
        (destructuring-bind (comp max-fanout) spec
          (let ((n (length (transitive-dependents wb-table comp))))
            (check (format nil "workbench ~A fan-out ~D <= ~D" comp n max-fanout)
              (<= n max-fanout)))))

      (check "workbench-ide leaves lisp-intel/lsp-client only fan out to workbench-ide"
        (and (equal '("workbench-ide") (transitive-dependents ide-table "lisp-intel"))
             (equal '("workbench-ide") (transitive-dependents ide-table "lsp-client"))
             (null (transitive-dependents ide-table "workbench-ide"))))))

  ;; 4) System-level isolation: Workbench & IDE edits never cascade into independent apps
  (dolist (app-sys *workbench-independent-apps*)
    (let ((sys-deps (transitive-system-deps app-sys)))
      (check (format nil "~A does not transitively depend on generix/workbench or generix/workbench-ide"
                     app-sys)
        (and (member "generix/base" sys-deps :test #'string=)
             (not (member "generix/workbench" sys-deps :test #'string=))
             (not (member "generix/workbench-ide" sys-deps :test #'string=))
             (not (member "generix/core" sys-deps :test #'string=))))))

  ;; 5) ASDF sequential-plan construction succeeds cleanly for core and app systems
  ;;    (up-to-date systems schedule zero cl-source-file compile-op actions).
  (dolist (sys-name '("generix/base" "generix/workbench" "generix/workbench-ide"
                      "generix/core" "generix/gbc-studio" "generix/calendar" "generix"))
    (let* ((sys (asdf:find-system sys-name))
           (plan (asdf:make-plan 'asdf:sequential-plan
                                 (asdf:make-operation 'asdf:compile-op)
                                 sys))
           (file-compiles
             (count-if (lambda (act)
                         (and (consp act)
                              (typep (car act) 'asdf:compile-op)
                              (typep (cdr act) 'asdf:cl-source-file)))
                       (asdf/plan:plan-actions plan))))
      (check (format nil "asdf:make-plan compile-op succeeds for ~A (pending file compiles: ~D)"
                     sys-name file-compiles)
        (and (typep plan 'asdf:sequential-plan)
             (zerop file-compiles))))))

(with-checks ("Wave 6A Fine-Grained ASDF Dependency Graph")
  (run-asdf-graph-tests))
