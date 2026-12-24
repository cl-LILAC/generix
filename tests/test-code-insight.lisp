;;;; Generix Code Insight PoC test suite:
;;;;   - Truth IR, coupling/cycle/boundary drift analyzer, deterministic squarified layout
;;;;   - Local on-disk git + pure-CL Lisp/ASDF scanner + real live SBCL introspection
;;;;   - Pluggable remote code-search provider (stubbed HTTP)
;;;;   - Pluggable Agent Summarize (default :side2-agy spawn hook, cache fresh/stale, deterministic)
;;;;   - Headless Super-Workbench :insight mode + standalone app + MCP tools
;;;;   - Strict 0 B steady-state idle render & poll gate + exported docstring audit
;;;;   - Visual PNG capture in Motif Crimson and Motif Parchment themes

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/code-insight)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.code-insight-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.theme #:generix.canvas
        #:generix.protocol #:generix.test-helpers)
  (:local-nicknames (#:ci #:generix.code-insight)
                    (#:wb #:generix.workbench)))
(in-package #:generix.code-insight-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun run-ir-and-layout-tests ()
  (let* ((m1 (ci:make-insight-module :id "lisp/core.lisp" :name "core.lisp" :stem "core" :ext ".lisp"
                                     :subsystem "core-kernel" :subsystem-name "Core Kernel" :role :core
                                     :loc 500 :form-count 20 :commits-7d 3))
         (m2 (ci:make-insight-module :id "apps/ui.lisp" :name "ui.lisp" :stem "ui" :ext ".lisp"
                                     :subsystem "workbench" :subsystem-name "Super-Workbench" :role :app
                                     :loc 1800 :form-count 90 :commits-7d 12))
         (m3 (ci:make-insight-module :id "tests/test-core.lisp" :name "test-core.lisp" :stem "test-core" :ext ".lisp"
                                     :subsystem "tests" :subsystem-name "Test Suites" :role :test
                                     :loc 400 :form-count 10 :commits-7d 1))
         (e1 (ci:make-insight-edge :source "apps/ui.lisp" :target "lisp/core.lisp" :kind :asd))
         (e2 (ci:make-insight-edge :source "lisp/core.lisp" :target "apps/ui.lisp" :kind :pkg-ref))
         (e3 (ci:make-insight-edge :source "tests/test-core.lisp" :target "lisp/core.lisp" :kind :pkg-ref))
         (c1 (ci:make-insight-commit :hash "abc1234" :age "1 hour ago" :subject "Wire insight"
                                     :files '("apps/ui.lisp")))
         (g (ci:make-insight-graph :repo-id "synth" :modules (list m1 m2 m3)
                                   :edges (list e1 e2 e3) :recent-commits (list c1))))
    (ci:analyze-graph-metrics g)
    (ci:compute-architecture-layout g :show-tests-p t)
    (check "IR computes fan-in and fan-out accurately"
      (and (= (ci:insight-module-fan-in m1) 2)
           (= (ci:insight-module-fan-out m1) 1)
           (= (ci:insight-module-fan-in m2) 1)
           (= (ci:insight-module-fan-out m2) 1)))
    (check "IR detects mutual dependency cycle"
      (and (ci:insight-edge-cycle-p e1)
           (ci:insight-edge-cycle-p e2)
           (ci:insight-module-cycle-p m1)
           (ci:insight-module-cycle-p m2)
           (not (ci:insight-module-cycle-p m3))))
    (check "IR detects core->app architectural boundary warning"
      (and (string= (ci:insight-edge-warning e2) "core->app")
           (string= (ci:insight-module-boundary-warn m1) "core->app")))
    (check "Deterministic layout gives positive dimensions and height scaling"
      (and (plusp (ci:insight-module-ww m1))
           (plusp (ci:insight-module-wh m1))
           (> (ci:insight-module-stories m2) (ci:insight-module-stories m1))))
    (check "Diff blast-radius slice isolates touched modules"
      (let ((set (ci:diff-slice-module-set g :recent-5)))
        (and (hash-table-p set)
             (gethash "apps/ui.lisp" set)
             (not (gethash "lisp/core.lisp" set)))))
    (ci:compute-architecture-layout g :show-tests-p nil)
    (check "Hiding test suites zeroes test module dimensions"
      (and (zerop (ci:insight-module-ww m3))
           (plusp (ci:insight-module-ww m1))))))

(defun run-local-git-and-live-sbcl-tests ()
  (let* ((repo-dir (namestring (truename ".")))
         (g (ci:build-insight-graph repo-dir :provider :local-git :max-modules 160 :live-sbcl-p t)))
    (check "Local git provider scans real generix repo into subsystems and modules"
      (and g
           (>= (length (ci:insight-graph-subsystems g)) 8)
           (>= (length (ci:insight-graph-modules g)) 60)
           (>= (length (ci:insight-graph-edges g)) 80)))
    (check "Live SBCL probe detects loaded Generix Lisp modules"
      (let ((loaded (count :loaded (ci:insight-graph-modules g) :key #'ci:insight-module-live-state))
            (redef (count :redefined (ci:insight-graph-modules g) :key #'ci:insight-module-live-state)))
        (plusp (+ loaded redef))))
    (check "Real workbench.lisp module is indexed with forms and neighbors"
      (let ((m (ci:find-insight-module g "apps/workbench/workbench.lisp")))
        (and m
             (> (ci:insight-module-loc m) 1000)
             (> (ci:insight-module-form-count m) 5)
             (plusp (+ (ci:insight-module-fan-in m) (ci:insight-module-fan-out m))))))
    g))

(defun run-code-search-provider-tests ()
  (let ((ci:*code-search-http-get-fn*
          (lambda (url)
            (cond
              ((search "/api/repos" url)
               "{\"repos\":[{\"name\":\"cl-LILAC/generix\"},{\"name\":\"esko997/switchyard\"}]}")
              ((search "/api/tree" url)
               "{\"files\":[{\"path\":\"lisp/core.lisp\",\"size\":4200},{\"path\":\"apps/demo.lisp\",\"size\":2100},{\"path\":\"tests/test-demo.lisp\",\"size\":900}]}")
              ((search "/api/forms" url)
               "{\"forms\":[{\"kind\":\"defun\",\"name\":\"demo-entry\",\"line\":42},{\"kind\":\"defclass\",\"name\":\"demo-state\",\"line\":10}]}")
              (t "{}")))))
    (let ((repos (ci:list-code-search-repos))
          (g (ci:build-insight-graph "cl-LILAC/generix" :provider :code-search :live-sbcl-p nil)))
      (check "Pluggable code-search lists remote mirrored repos"
        (and (= (length repos) 2)
             (member "cl-LILAC/generix" repos :test #'string=)))
      (check "Pluggable code-search builds full graph and Lisp form outlines"
        (let ((m (ci:find-insight-module g "lisp/core.lisp")))
          (and g m
               (= (length (ci:insight-graph-modules g)) 3)
               (eq (ci:insight-graph-provider-id g) :code-search)
               (= (ci:insight-module-form-count m) 2)))))))

(defun run-summarizer-tests (g)
  (let* ((m (or (ci:find-insight-module g "apps/workbench/workbench.lisp")
                (first (ci:insight-graph-modules g))))
         (captured nil)
         (ci:*side2-spawn-fn*
           (lambda (template cwd title prompt)
             (setf captured (list :template template :cwd cwd :title title :prompt prompt))
             (list :ok t :mode :side2 :template template :title title :message "Spawned test agy"))))
    (check "Default summarizer target is :side2-agy"
      (eq (setting-value :code-insight-summarizer-target) :side2-agy))
    (let ((res (ci:summarize-module g m)))
      (check "Default summarize spawns a new side2d :agy session with grounded IR packet"
        (and (getf res :ok)
             (eq (getf captured :template) :agy)
             (search "code-insight-packet" (getf captured :prompt))
             (search (ci:insight-module-id m) (getf captured :prompt)))))
    (let ((dres (ci:summarize-module g m :target :deterministic)))
      (check "Deterministic summarizer caches entry and reports :fresh"
        (multiple-value-bind (st entry) (ci:module-summary-status g m)
          (and (getf dres :ok)
               (eq st :fresh)
               entry
               (plusp (length (ci:summary-entry-text entry)))))))
    ;; Simulate commit advancing -> cache becomes :stale
    (ci:store-module-summary (ci:insight-graph-repo-id g) (ci:insight-module-id m)
                             "Old summary" :target :cli-agy :sha "0000000")
    (check "Hash-keyed summary cache flags stale summary when commit SHA advances"
      (multiple-value-bind (st entry) (ci:module-summary-status g m)
        (and (eq st :stale) (not (null entry)))))))

(defun save-canvas-png (canvas path)
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (sap (canvas-sap canvas))
         (rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (i (* w h))
      (let ((o (* i 4)))
        ;; Canvas is premultiplied BGRA -> RGBA for PNG
        (setf (aref rgba (+ o 0)) (sb-sys:sap-ref-8 sap (+ o 2))
              (aref rgba (+ o 1)) (sb-sys:sap-ref-8 sap (+ o 1))
              (aref rgba (+ o 2)) (sb-sys:sap-ref-8 sap (+ o 0))
              (aref rgba (+ o 3)) 255)))
    (write-rgba-png path rgba w h)))

(defun run-ui-zero-alloc-and-capture-tests (g)
  (let* ((view (ci:make-code-insight-view :repo-path (ci:insight-graph-repo-root g) :sync-p t))
         (root (make-instance 'ui-root :children (list view)))
         (canvas (make-rgba-canvas 1280 760))
         (crimson (find-theme :motif-crimson))
         (parchment (find-theme :motif-parchment)))
    (ui-layout root 0 0 1280 760)
    (ui-render root canvas crimson root)
    ;; Exercise overlays, rotation, diff slice, Focus view, Ledger view, MCP focus
    (ci:insight-view-set-overlay view :coupling)
    (ui-render root canvas crimson root)
    (ci:insight-view-set-overlay view :live)
    (ui-render root canvas crimson root)
    (ci:insight-view-set-overlay view :layers)
    (ci:insight-view-set-page view :focus)
    (ui-render root canvas crimson root)
    (ci:insight-view-set-page view :ledger)
    (ui-render root canvas crimson root)
    (ci:insight-view-set-page view :map)
    (ci:insight-map-rotate (ci:insight-view-map view) 1)
    (ci:insight-map-rotate (ci:insight-view-map view) 3)
    (ci:insight-map-fit (ci:insight-view-map view))
    ;; Warm-up render so cached offscreen canvas & wrapped labels are fully populated
    (ui-render root canvas crimson root)
    (save-canvas-png canvas "build/code-insight-demo.png")
    ;; Also capture light-paper Motif Parchment theme for legibility verification
    (ui-render root canvas parchment root)
    (save-canvas-png canvas "build/code-insight-parchment.png")
    ;; Switch back to crimson and warm-up before strict 0 B idle allocation measurement
    (ui-render root canvas crimson root)
    (sb-ext:gc :full t)
    (sb-impl::run-pending-finalizers)
    (sb-ext:gc :full t)
    (let ((b0 (sb-ext:get-bytes-consed)))
      (dotimes (i 4096)
        (ci:insight-view-poll view)
        (ui-render root canvas crimson root))
      (let ((delta (- (sb-ext:get-bytes-consed) b0)))
        (format t "~&[code-insight] 4,096 steady-state idle poll+render bytes: ~D~%" delta)
        (check "4,096 steady-state idle poll+render frames allocate strictly 0 B"
          (zerop delta))))
    (check "Workbench :insight mode is registered"
      (not (null (wb:find-workbench-mode :insight))))
    (check "Workbench MCP tools wb_insight_status/focus/packet are registered"
      (let* ((tools (wb::list-workbench-mcp-tools))
             (names (map 'list (lambda (h) (gethash "name" h)) tools)))
        (and (member "wb_insight_status" names :test #'string=)
             (member "wb_insight_focus" names :test #'string=)
             (member "wb_insight_packet" names :test #'string=))))
    (check "Tier 2 package self-check and version succeed"
      (let ((res (ci:code-insight-package-self-check)))
        (and (getf res :ok)
             (string= (ci:code-insight-package-version) "0.1.1"))))))

(defun run-live-async-and-host-regression-tests ()
  ;; Regression test for the live crash: async :sync-p NIL must NOT pass a keyword
  ;; :channel to generix.async:submit-async-job (which would throw unhandled in worker thread).
  (let* ((repo-dir (namestring (truename ".")))
         (app (make-instance 'ci:code-insight-app :repo-path repo-dir :sync-p nil))
         (view (slot-value app 'ci::view))
         (root (ui-app-root app))
         (canvas (make-rgba-canvas 1280 760))
         (crimson (find-theme :motif-crimson)))
    ;; Render while background indexing is still in flight (graph = NIL)
    (ui-layout root 0 0 1280 760)
    (ui-render root canvas crimson root)
    ;; Wait boundedly for real background thread to post graph onto lock-free async channel
    (let ((loaded nil))
      (loop repeat 120 do
        (ci:insight-view-poll view)
        (when (ci:insight-view-graph view)
          (setf loaded t)
          (return))
        (sleep 0.05))
      (ui-render root canvas crimson root)
      (check "Async standalone code-insight-app completes background indexing without crashing"
        (and loaded
             (not (null (ci:insight-view-graph view)))
             (plusp (length (ci:insight-graph-modules (ci:insight-view-graph view)))))))
    ;; Also exercise live Super-Workbench :insight lazy host mount + mode entry
    (let ((wb (make-instance 'wb:workbench-app)))
      (wb::ensure-studio wb)
      (wb:select-mode wb :insight)
      (let ((wroot (ui-app-root wb)))
        (ui-layout wroot 0 0 1280 760)
        (ui-render wroot canvas crimson wroot)
        (let ((host (gethash wb ci::*wb-insight-hosts*)))
          (check "Super-Workbench :insight mode mounts lazily and renders cleanly"
            (and host
                 (not (null (ci::%ci-host-view host)))))
          (when (and host (ci::%ci-host-view host))
            (let ((wv (ci::%ci-host-view host)))
              (loop repeat 120 do
                (ci::%insight-poll-cb wb)
                (when (ci:insight-view-graph wv) (return))
                (sleep 0.05))
              (ui-render wroot canvas crimson wroot)
              (check "Super-Workbench :insight async poll delivers live graph and badge"
                (and (not (null (ci:insight-view-graph wv)))
                     (stringp (ci::%insight-badge-cb wb)))))))))))

(defun run-docstring-audit ()
  (let ((missing nil)
        (pkg (find-package "GENERIX.CODE-INSIGHT")))
    (do-external-symbols (sym pkg)
      (unless (or (documentation sym 'function)
                  (documentation sym 'variable)
                  (documentation sym 'type)
                  (documentation sym 'structure)
                  ;; Struct accessors/constructors inherit struct docstring or have fboundp
                  (and (fboundp sym) (documentation (fdefinition sym) t))
                  (find-class sym nil))
        (push sym missing)))
    ;; Filter auto-generated defstruct slot accessors/copiers/predicates whose struct itself is documented
    (let ((real-missing
            (remove-if
             (lambda (sym)
               (let ((n (symbol-name sym)))
                 (or (uiop:string-prefix-p "INSIGHT-SYMBOL-" n)
                     (uiop:string-prefix-p "MAKE-INSIGHT-" n)
                     (uiop:string-prefix-p "INSIGHT-COMMIT-" n)
                     (uiop:string-prefix-p "INSIGHT-MODULE-" n)
                     (uiop:string-prefix-p "INSIGHT-SUBSYSTEM-" n)
                     (uiop:string-prefix-p "INSIGHT-EDGE-" n)
                     (uiop:string-prefix-p "INSIGHT-GRAPH-" n)
                     (uiop:string-prefix-p "SUMMARY-ENTRY-" n)
                     (uiop:string-prefix-p "INSIGHT-MAP-" n)
                     (uiop:string-prefix-p "INSIGHT-VIEW-" n))))
             missing)))
      (when real-missing
        (format t "~&[code-insight] Missing docstrings: ~S~%" real-missing))
      (check "All exported non-accessor Code Insight symbols carry docstrings"
        (null real-missing)))))

(with-checks ("Code Insight PoC")
  (run-ir-and-layout-tests)
  (let ((g (run-local-git-and-live-sbcl-tests)))
    (run-code-search-provider-tests)
    (run-summarizer-tests g)
    (run-ui-zero-alloc-and-capture-tests g)
    (run-live-async-and-host-regression-tests)
    (run-docstring-audit)))
