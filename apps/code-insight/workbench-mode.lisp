;;;; Dual-hosted Generix Code Insight UI:
;;;;   1. Super-Workbench :INSIGHT mode (Ctrl+Alt+I, lazy host mount, 0-B badge & poll)
;;;;   2. Standalone `code-insight` window (DETACH / Meta-Run)
;;;;   3. Workbench MCP tools (wb_insight_status, wb_insight_focus, wb_insight_packet)
;;;;   4. Tier 2 live package version & self-check hooks

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Overlay & Diff-Slice Constants
;;; ---------------------------------------------------------------------------

(defparameter *%insight-overlays*
  '((:layers   . "Overlay: Layers")
    (:churn    . "Overlay: Git Churn")
    (:live     . "Overlay: Live Image")
    (:coupling . "Overlay: Coupling & Drift")
    (:docs     . "Overlay: Docs & Handbook")))

(defparameter *%insight-diff-slices*
  '((:all       . "Diff: Full Repo")
    (:recent-5  . "Diff: Last 5 Commits")
    (:recent-12 . "Diff: Last 12 Commits")))

;;; ---------------------------------------------------------------------------
;;; 2. Shared UI-CODE-INSIGHT-VIEW Composite Widget
;;; ---------------------------------------------------------------------------

(defclass ui-code-insight-view (ui-vstack)
  ((wb-app :initarg :wb-app :initform nil :accessor %iv-wb-app)
   (on-detach :initarg :on-detach :initform nil :accessor %iv-on-detach)
   (graph :initform nil :accessor insight-view-graph)
   (page :initform :map :accessor insight-view-page)       ; :map | :focus | :ledger
   (provider :initform :local-git :accessor %iv-provider)
   (repo-entries :initform nil :accessor %iv-repo-entries)
   (repo-index :initform 0 :accessor %iv-repo-index)
   (summarizer-id :initform :side2-agy :accessor %iv-summarizer-id)
   (ledger-filter :initform :all :accessor %iv-ledger-filter)
   (show-packet-p :initform nil :accessor %iv-show-packet-p)
   (rail-badge :initform nil :accessor insight-view-rail-badge)
   ;; Sub-widgets
   (map-widget :accessor insight-view-map)
   (deck :accessor %iv-deck)
   (repo-btn :accessor %iv-repo-btn)
   (provider-btn :accessor %iv-provider-btn)
   (overlay-btn :accessor %iv-overlay-btn)
   (diff-btn :accessor %iv-diff-btn)
   (tests-btn :accessor %iv-tests-btn)
   (flow-btn :accessor %iv-flow-btn)
   (view-bar :accessor %iv-view-bar)
   (status-lbl :accessor %iv-status-lbl)
   (legend-lbl :accessor %iv-legend-lbl)
   (banner-lbl :accessor %iv-banner-lbl)
   ;; Focus 3-column lists
   (focus-in-list :accessor %iv-focus-in)
   (focus-sym-list :accessor %iv-focus-syms)
   (focus-out-list :accessor %iv-focus-out)
   (focus-title-lbl :accessor %iv-focus-title)
   ;; Ledger table
   (ledger-table :accessor %iv-ledger-table)
   (ledger-ids :initform #() :accessor %iv-ledger-ids)
   ;; Right Module Inspector panel
   (insp-title :accessor %iv-insp-title)
   (insp-sub :accessor %iv-insp-sub)
   (insp-live-badge :accessor %iv-insp-live-badge)
   (insp-metrics :accessor %iv-insp-metrics)
   (insp-doc :accessor %iv-insp-doc)
   (insp-target-btn :accessor %iv-insp-target-btn)
   (insp-summary-status :accessor %iv-insp-summary-status)
   (insp-summary-lbl :accessor %iv-insp-summary-lbl)
   (insp-packet-lbl :accessor %iv-insp-packet-lbl)
   (insp-commits-lbl :accessor %iv-insp-commits-lbl)
   ;; Lock-free async completion channel (0 B idle drain via generix.async)
   (async-channel :initform (generix.async:make-async-channel) :reader %iv-async-channel))
  (:default-initargs :id :code-insight-view :weight 1 :gap 0 :padding 0)
  (:documentation "Shared spatial architecture & live-image explorer widget hosted in
Super-Workbench (:insight mode) and in standalone Code Insight windows."))

(defun %iv-push-result (view item)
  (generix.async:channel-post (%iv-async-channel view) item))

(defun %iv-update-rail-badge (view)
  (let ((g (insight-view-graph view)))
    (if (null g)
        (setf (insight-view-rail-badge view) nil)
        (let ((redef (count :redefined (insight-graph-modules g) :key #'insight-module-live-state)))
          (setf (insight-view-rail-badge view)
                (if (plusp redef)
                    (format nil "~D!" redef)
                    (format nil "~D" (length (insight-graph-subsystems g)))))))))

(defun %iv-overlay-legend (overlay)
  (case overlay
    (:layers   "Layers: Core | Application | Studio/DSL | C11 HAL | Tests  --  Selected Deps: In (cyan) / Out (amber) / Cycle (red)")
    (:churn    "Git Churn (7d): Red 12+ | Amber 5-11 | Yellow 1-4 | Muted Stable")
    (:live     "Live SBCL Image: Green Loaded | Amber Redefined/Drift | Cyan Tier-2 | Muted Disk Only")
    (:coupling "Coupling & Drift: Red Cycle/Boundary Warning | Amber Hub | Cyan Medium | Muted Leaf")
    (:docs     "Docs & Handbook: Green Handbook-Linked | Cyan File Docstring | Red Undocumented")
    (t         "")))

(defun %iv-jump-to-module (view module-id &optional (line 1))
  (let* ((g (insight-view-graph view))
         (m (and g (find-insight-module g module-id)))
         (wb (%iv-wb-app view)))
    (when (and m g)
      (let* ((root (insight-graph-repo-root g))
             (remote-p (uiop:string-prefix-p "code-search://" root)))
        (cond
          ((and wb (not remote-p) (plusp (length root)))
           (let ((full (namestring (merge-pathnames (insight-module-id m)
                                                    (uiop:ensure-directory-pathname root)))))
             (generix.workbench:open-file-at-line wb full (or line 1) 0)
             (generix.workbench:select-mode wb :code)))
          (remote-p
           (setf (ui-label-text (%iv-status-lbl view))
                 (format nil "Remote code-search file ~A:~D (use local repo for editor jump)."
                         (insight-module-id m) (or line 1))))
          (t
           (setf (ui-label-text (%iv-status-lbl view))
                 (format nil "Selected ~A:~D" (insight-module-id m) (or line 1)))))))))

(defun %iv-refresh-inspector (view)
  (let* ((g (insight-view-graph view))
         (map (insight-view-map view))
         (mid (and map (insight-map-selected-id map)))
         (m (and g mid (find-insight-module g mid))))
    (unless m
      (setf (ui-label-text (%iv-insp-title view)) "No module selected"
            (ui-label-text (%iv-insp-sub view)) "Click a module on the Architecture Map."
            (ui-label-text (%iv-insp-metrics view)) "LOC: --  Forms: --  7d: --  In/Out: --"
            (ui-label-text (%iv-insp-doc view)) ""
            (ui-label-text (%iv-insp-summary-lbl view)) ""
            (ui-label-text (%iv-insp-packet-lbl view)) ""
            (ui-label-text (%iv-insp-commits-lbl view)) "")
      (return-from %iv-refresh-inspector nil))
    (setf (ui-label-text (%iv-insp-title view)) (insight-module-name m)
          (ui-label-text (%iv-insp-sub view))
          (format nil "~A  |  ~A~@[  |  :~A~]"
                  (insight-module-id m)
                  (insight-module-subsystem-name m)
                  (when (plusp (length (insight-module-package-name m)))
                    (insight-module-package-name m)))
          (ui-label-text (%iv-insp-live-badge view))
          (case (insight-module-live-state m)
            (:redefined "LIVE DRIFT")
            (:loaded    "LIVE LOADED")
            (:tier2     "TIER-2 PKG")
            (t          "DISK ONLY"))
          (ui-label-text (%iv-insp-metrics view))
          (format nil "LOC ~D | Forms ~D | 7d ~D | In ~D / Out ~D~:[~; | CYCLE~]~@[ | WARN ~A~]"
                  (insight-module-loc m)
                  (insight-module-form-count m)
                  (insight-module-commits-7d m)
                  (insight-module-fan-in m)
                  (insight-module-fan-out m)
                  (insight-module-cycle-p m)
                  (when (plusp (length (insight-module-boundary-warn m)))
                    (insight-module-boundary-warn m)))
          (ui-label-text (%iv-insp-doc view))
          (format nil "~A~@[~%Live: ~A~]~@[~%Handbook: ~A~]"
                  (if (plusp (length (insight-module-doc m)))
                      (insight-module-doc m)
                      "No leading file docstring extracted.")
                  (when (plusp (length (insight-module-live-details m)))
                    (insight-module-live-details m))
                  (when (plusp (length (insight-module-handbook-topic m)))
                    (insight-module-handbook-topic m))))
    ;; Summary cache status
    (multiple-value-bind (st entry) (module-summary-status g m)
      (setf (ui-label-text (%iv-insp-summary-status view))
            (case st
              (:fresh (format nil "FRESH (~A @ ~A)" (summary-entry-target entry) (summary-entry-sha entry)))
              (:stale (format nil "STALE (~A @ ~A)" (summary-entry-target entry) (summary-entry-sha entry)))
              (t      "Not cached — click Summarize"))
            (ui-label-text (%iv-insp-summary-lbl view))
            (if entry
                (summary-entry-text entry)
                "Click Summarize to open a new side2d agy session (or run selected target) with the deterministic IR packet.")))
    (setf (ui-label-text (%iv-insp-packet-lbl view))
          (if (%iv-show-packet-p view)
              (format-insight-ir-packet g m)
              ""))
    ;; Recent commits
    (let ((cs (insight-module-recent-commits m)))
      (setf (ui-label-text (%iv-insp-commits-lbl view))
            (if cs
                (format nil "~{~A~^~%~}"
                        (loop for c in cs collect
                          (format nil "~A (~A) ~A"
                                  (insight-commit-hash c)
                                  (insight-commit-age c)
                                  (insight-commit-subject c))))
                "No recent commits in history window.")))
    (ui-invalidate view)))

(defun %iv-refresh-focus-view (view)
  (let* ((g (insight-view-graph view))
         (mid (and (insight-view-map view) (insight-map-selected-id (insight-view-map view))))
         (m (and g mid (find-insight-module g mid))))
    (unless m (return-from %iv-refresh-focus-view nil))
    (setf (ui-label-text (%iv-focus-title view))
          (format nil "FOCUS: ~A (~A, ~D LOC, ~D forms)"
                  (insight-module-id m) (insight-module-subsystem-name m)
                  (insight-module-loc m) (insight-module-form-count m)))
    (let ((in-rows (loop for e in (module-incoming-edges g mid)
                         for s = (find-insight-module g (insight-edge-source e))
                         when s collect (list (insight-module-id s)
                                              (string-downcase (symbol-name (insight-edge-kind e)))
                                              (format nil "~D" (insight-module-loc s)))))
          (out-rows (loop for e in (module-outgoing-edges g mid)
                          for tt = (find-insight-module g (insight-edge-target e))
                          when tt collect (list (insight-module-id tt)
                                                (if (insight-edge-cycle-p e)
                                                    "CYCLE"
                                                    (string-downcase (symbol-name (insight-edge-kind e))))
                                                (format nil "~D" (insight-module-loc tt)))))
          (sym-rows (loop for sym in (insight-module-symbols m)
                          collect (list (string-upcase (symbol-name (insight-symbol-kind sym)))
                                        (insight-symbol-name sym)
                                        (format nil ":~D" (insight-symbol-line sym))))))
      (setf (ui-rows (%iv-focus-in view)) (or in-rows '(("(none)" "" "")))
            (ui-rows (%iv-focus-out view)) (or out-rows '(("(none)" "" "")))
            (ui-rows (%iv-focus-syms view)) (or sym-rows '(("(none)" "" "")))))
    (ui-invalidate view)))

(defun %iv-refresh-ledger (view)
  (let ((g (insight-view-graph view)))
    (unless g (return-from %iv-refresh-ledger nil))
    (let* ((flt (%iv-ledger-filter view))
           (mods (remove-if-not
                  (lambda (m)
                    (case flt
                      (:hot    (>= (insight-module-commits-7d m) 4))
                      (:drift  (eq (insight-module-live-state m) :redefined))
                      (:cycles (or (insight-module-cycle-p m)
                                   (plusp (length (insight-module-boundary-warn m)))))
                      (:large  (>= (insight-module-loc m) 1500))
                      (t       t)))
                  (insight-graph-modules g)))
           (sorted (sort (copy-list mods) #'> :key #'insight-module-loc))
           (ids (make-array (length sorted)))
           (rows nil))
      (loop for m in sorted for i from 0 do
        (setf (aref ids i) (insight-module-id m))
        (push (list (insight-module-id m)
                    (insight-module-subsystem-name m)
                    (format nil "~D" (insight-module-loc m))
                    (format nil "~D" (insight-module-commits-7d m))
                    (format nil "~D/~D" (insight-module-fan-in m) (insight-module-fan-out m))
                    (string-upcase (symbol-name (insight-module-live-state m))))
              rows))
      (setf (%iv-ledger-ids view) ids
            (ui-rows (%iv-ledger-table view)) (nreverse rows)))))

(defun insight-view-select-module (view module-id)
  "Select MODULE-ID across VIEW's Architecture Map, Focus View, and Module Inspector."
  (insight-map-select (insight-view-map view) module-id :notify-p nil)
  (%iv-refresh-inspector view)
  (%iv-refresh-focus-view view)
  module-id)

(defun insight-view-set-page (view page)
  "Switch VIEW's active workspace page among :map, :focus, and :ledger."
  (setf (insight-view-page view) page)
  (let ((idx (case page (:focus 1) (:ledger 2) (t 0))))
    (setf (ui-selected-index (%iv-deck view)) idx)
    (setf (ui-value (%iv-view-bar view)) page))
  (when (eq page :focus) (%iv-refresh-focus-view view))
  (when (eq page :ledger) (%iv-refresh-ledger view))
  (ui-invalidate view)
  page)

(defun insight-view-set-overlay (view overlay)
  "Set VIEW's active architecture data overlay (:layers :churn :live :coupling :docs)."
  (setf (insight-map-overlay (insight-view-map view)) overlay)
  (insight-map-invalidate (insight-view-map view))
  (setf (ui-label-text (%iv-overlay-btn view))
        (or (cdr (assoc overlay *%insight-overlays*)) "Overlay: Layers")
        (ui-label-text (%iv-legend-lbl view))
        (%iv-overlay-legend overlay))
  overlay)

(defun insight-view-set-diff-slice (view slice)
  "Set VIEW's active git diff blast-radius slice (:all, :recent-5, :recent-12, or commit hash)."
  (setf (insight-map-diff-slice (insight-view-map view)) slice
        (insight-map-highlight-ids (insight-view-map view)) nil)
  (insight-map-invalidate (insight-view-map view))
  (setf (ui-label-text (%iv-diff-btn view))
        (or (cdr (assoc slice *%insight-diff-slices*))
            (format nil "Diff: ~A" slice)))
  slice)

(defun %iv-apply-graph (view graph)
  (setf (insight-view-graph view) graph)
  (insight-map-set-graph (insight-view-map view) graph)
  (let* ((default-mod (or (find-insight-module graph "apps/workbench/workbench.lisp")
                          (first (sort (copy-list (insight-graph-modules graph)) #'>
                                       :key #'insight-module-loc))))
         (default-id (and default-mod (insight-module-id default-mod))))
    (when default-id
      (insight-map-select (insight-view-map view) default-id :notify-p nil)))
  (let ((total-loc (reduce #'+ (insight-graph-modules graph) :key #'insight-module-loc :initial-value 0)))
    (setf (ui-label-text (%iv-status-lbl view))
          (format nil "~A (~A ~A) | ~D subsystems | ~D modules | ~D LOC | ~D deps"
                  (insight-graph-repo-id graph)
                  (string-downcase (symbol-name (insight-graph-provider-id graph)))
                  (insight-graph-branch graph)
                  (length (insight-graph-subsystems graph))
                  (length (insight-graph-modules graph))
                  total-loc
                  (length (insight-graph-edges graph)))))
  (%iv-update-rail-badge view)
  (%iv-refresh-inspector view)
  (%iv-refresh-focus-view view)
  (%iv-refresh-ledger view)
  graph)

(defun insight-view-load-repo (view target &key (provider :local-git) sync-p)
  "Load TARGET into VIEW using PROVIDER (:local-git or :code-search).
Runs asynchronously unless SYNC-P is true."
  (setf (%iv-provider view) provider
        (ui-label-text (%iv-provider-btn view))
        (if (eq provider :code-search) "Source: code-search" "Source: Local Git")
        (ui-label-text (%iv-status-lbl view))
        (format nil "Indexing ~A via ~A..." target provider))
  (if sync-p
      (let ((g (build-insight-graph target :provider provider :live-sbcl-p (eq provider :local-git))))
        (%iv-apply-graph view g))
      (progn
        (generix.async:submit-async-job
         (lambda ()
           (handler-case
               (let ((g (build-insight-graph target :provider provider :live-sbcl-p (eq provider :local-git))))
                 (%iv-push-result view (list :graph g))
                 g)
             (serious-condition (c)
               (%iv-push-result view (list :error (format nil "Index error: ~A" c)))
               nil)))
         :name "Code Insight index repo"
         :channel nil)
        nil)))

(defun insight-view-poll (view)
  "Drain completed background index/summarize jobs into VIEW. Strictly 0 B when idle."
  (let ((items (generix.async:channel-drain (%iv-async-channel view))))
    (when items
      (dolist (it items)
        (case (first it)
          (:graph
           (when (second it) (%iv-apply-graph view (second it))))
          (:summary
           (let ((res (second it)))
             (when (getf res :message)
               (setf (ui-label-text (%iv-status-lbl view)) (getf res :message)))
             (%iv-refresh-inspector view)))
          (:error
           (setf (ui-label-text (%iv-status-lbl view)) (or (second it) "Background job failed.")))))
      t)))

(defun insight-view-mcp-focus (view &key module-id highlight-ids overlay message)
  "Focus VIEW on MODULE-ID / HIGHLIGHT-IDS (blast radius) from an MCP agent call."
  (when overlay
    (insight-view-set-overlay view overlay))
  (when highlight-ids
    (let ((ht (make-hash-table :test #'equal)))
      (dolist (id highlight-ids) (setf (gethash id ht) t))
      (setf (insight-map-highlight-ids (insight-view-map view)) ht)))
  (when module-id
    (insight-view-select-module view module-id)
    (insight-map-center-on (insight-view-map view) module-id))
  (when message
    (setf (ui-label-text (%iv-banner-lbl view)) message))
  (insight-view-set-page view :map)
  (insight-map-invalidate (insight-view-map view))
  t)

(defun make-code-insight-view (&key wb-app repo-path (provider :local-git) on-detach sync-p)
  "Construct a complete UI-CODE-INSIGHT-VIEW hosting Architecture Map, Focus, Ledger,
and the Module Inspector + Pluggable Agent Summarize panel."
  (let* ((view (make-instance 'ui-code-insight-view :wb-app wb-app :on-detach on-detach))
         (default-target (or (ignore-errors (setting-value :code-insight-summarizer-target))
                             :side2-agy))
         (local-repos (discover-local-repos)))
    (setf (%iv-summarizer-id view) default-target
          (%iv-repo-entries view) local-repos)
    (let* ((map (make-insight-map
                 :on-select (lambda (mid) (insight-view-select-module view mid))
                 :on-activate (lambda (mid) (%iv-jump-to-module view mid 1))
                 :on-toggle-focus (lambda (mid)
                                    (declare (ignore mid))
                                    (insight-view-set-page view
                                      (if (eq (insight-view-page view) :focus) :map :focus)))))
           (view-bar (make-instance 'ui-segmented-bar
                                    :id :insight-view-bar
                                    :options '((:map . "Map")
                                               (:focus . "Focus")
                                               (:ledger . "Ledger"))
                                    :value :map
                                    :on-change (lambda (n val)
                                                 (declare (ignore n))
                                                 (insight-view-set-page view val))))
           (repo-btn (ui-btn (format nil "Repo: ~A" (or (caar local-repos) "generix"))
                             (lambda ()
                               (let ((entries (%iv-repo-entries view)))
                                 (when entries
                                   (setf (%iv-repo-index view) (mod (1+ (%iv-repo-index view)) (length entries)))
                                   (let ((pair (nth (%iv-repo-index view) entries)))
                                     (setf (ui-label-text (%iv-repo-btn view)) (format nil "Repo: ~A" (car pair)))
                                     (insight-view-load-repo view (cdr pair) :provider (%iv-provider view))))))
                             :id :insight-repo-btn
                             :hint "Cycle discovered repositories"))
           (provider-btn (ui-btn "Source: Local Git"
                                 (lambda ()
                                   (if (eq (%iv-provider view) :local-git)
                                       (let ((remote (or (list-code-search-repos) '("cl-LILAC/generix"))))
                                         (setf (%iv-repo-entries view)
                                               (mapcar (lambda (r) (cons r r)) remote)
                                               (%iv-repo-index view) 0
                                               (ui-label-text (%iv-repo-btn view))
                                               (format nil "Repo: ~A" (first remote)))
                                         (insight-view-load-repo view (first remote) :provider :code-search))
                                       (let ((locals (or (discover-local-repos)
                                                         (list (cons "generix" (namestring (uiop:getcwd)))))))
                                         (setf (%iv-repo-entries view) locals
                                               (%iv-repo-index view) 0
                                               (ui-label-text (%iv-repo-btn view))
                                               (format nil "Repo: ~A" (caar locals)))
                                         (insight-view-load-repo view (cdar locals) :provider :local-git))))
                                 :id :insight-provider-btn
                                 :hint "Toggle pluggable provider: Local Git + Live SBCL vs remote code-search"))
           (overlay-btn (ui-btn "Overlay: Layers"
                                (lambda ()
                                  (let* ((cur (insight-map-overlay map))
                                         (pos (or (position cur *%insight-overlays* :key #'car) 0))
                                         (nxt (car (nth (mod (1+ pos) (length *%insight-overlays*)) *%insight-overlays*))))
                                    (insight-view-set-overlay view nxt)))
                                :id :insight-overlay-btn
                                :hint "Cycle data overlay (Layers, Git Churn, Live Image, Coupling & Drift, Docs)"))
           (diff-btn (ui-btn "Diff: Full Repo"
                             (lambda ()
                               (let* ((cur (insight-map-diff-slice map))
                                      (pos (or (position cur *%insight-diff-slices* :key #'car) 0))
                                      (nxt (car (nth (mod (1+ pos) (length *%insight-diff-slices*)) *%insight-diff-slices*))))
                                 (insight-view-set-diff-slice view nxt)))
                             :id :insight-diff-btn
                             :hint "Highlight recent commit diff blast radius"))
           (tests-btn (ui-btn "Tests: ON"
                              (lambda ()
                                (setf (insight-map-show-tests-p map) (not (insight-map-show-tests-p map))
                                      (ui-label-text (%iv-tests-btn view))
                                      (if (insight-map-show-tests-p map) "Tests: ON" "Tests: OFF"))
                                (when (insight-view-graph view)
                                  (compute-architecture-layout (insight-view-graph view)
                                                               :show-tests-p (insight-map-show-tests-p map))
                                  (insight-map-invalidate map)))
                              :id :insight-tests-btn
                              :hint "Toggle Test Suites visibility"))
           (flow-btn (ui-btn "Flow: OFF"
                             (lambda ()
                               (setf (insight-map-show-flow-p map) (not (insight-map-show-flow-p map))
                                     (ui-label-text (%iv-flow-btn view))
                                     (if (insight-map-show-flow-p map) "Flow: ON" "Flow: OFF"))
                               (insight-map-invalidate map))
                             :id :insight-flow-btn
                             :hint "Toggle inter-subsystem dependency flow arcs"))
           (rot-btn (ui-btn "Rotate 90" (lambda () (insight-map-rotate map 1))
                            :id :insight-rot-btn :hint "Rotate isometric map 90 degrees (R)"))
           (fit-btn (ui-btn "Fit" (lambda () (insight-map-fit map))
                            :id :insight-fit-btn :hint "Fit full architecture map (F)"))
           (status-lbl (make-instance 'ui-label :id :insight-status :font :mono-small :color-role :muted
                                      :shrink-p t :weight 1 :text "Ready."))
           (legend-lbl (make-instance 'ui-label :id :insight-legend :font :mono-small :color-role :muted
                                      :shrink-p t :weight 1 :text (%iv-overlay-legend :layers)))
           (banner-lbl (make-instance 'ui-label :id :insight-banner :font :mono-small :color-role :accent
                                      :shrink-p t :text ""))
           ;; 3-Column Focus View tables
           (focus-title (make-instance 'ui-label :id :insight-focus-title :font :ui-bold :text "FOCUS"))
           (focus-in (make-instance 'ui-table :id :insight-focus-in :fit-viewport-p t :weight 1 :focusable-p t
                                    :headers '("Module" "Edge" "LOC") :column-weights '(4 1 1)
                                    :action (lambda (n)
                                              (let* ((idx (ui-value n))
                                                     (g (insight-view-graph view))
                                                     (edges (and g (module-incoming-edges g (insight-map-selected-id map))))
                                                     (e (and (integerp idx) (< idx (length edges)) (nth idx edges))))
                                                (when e (insight-view-select-module view (insight-edge-source e)))))))
           (focus-syms (make-instance 'ui-table :id :insight-focus-syms :fit-viewport-p t :weight 1 :focusable-p t
                                      :headers '("Kind" "Symbol" "Line") :column-weights '(1 4 1)
                                      :action (lambda (n)
                                                (let* ((idx (ui-value n))
                                                       (g (insight-view-graph view))
                                                       (m (and g (find-insight-module g (insight-map-selected-id map))))
                                                       (sym (and m (integerp idx) (< idx (length (insight-module-symbols m)))
                                                                 (nth idx (insight-module-symbols m)))))
                                                  (when (and m sym)
                                                    (%iv-jump-to-module view (insight-module-id m)
                                                                        (insight-symbol-line sym)))))))
           (focus-out (make-instance 'ui-table :id :insight-focus-out :fit-viewport-p t :weight 1 :focusable-p t
                                     :headers '("Module" "Edge" "LOC") :column-weights '(4 1 1)
                                     :action (lambda (n)
                                               (let* ((idx (ui-value n))
                                                      (g (insight-view-graph view))
                                                      (edges (and g (module-outgoing-edges g (insight-map-selected-id map))))
                                                      (e (and (integerp idx) (< idx (length edges)) (nth idx edges))))
                                                 (when e (insight-view-select-module view (insight-edge-target e)))))))
           ;; Drift Ledger Table
           (ledger-tbl (make-instance 'ui-table :id :insight-ledger-table :fit-viewport-p t :weight 1 :focusable-p t
                                      :headers '("Module" "Subsystem" "LOC" "7d" "In/Out" "Live")
                                      :column-weights '(3 2 1 1 1 1)
                                      :action (lambda (n)
                                                (let* ((idx (ui-value n))
                                                       (ids (%iv-ledger-ids view)))
                                                  (when (and (integerp idx) (>= idx 0) (< idx (length ids)))
                                                    (insight-view-select-module view (aref ids idx))
                                                    (insight-view-set-page view :map)
                                                    (insight-map-center-on map (aref ids idx)))))))
           ;; Right Module Inspector + Pluggable Agent Summarize
           (insp-title (make-instance 'ui-label :id :insight-insp-title :font :ui-bold :text "Module Inspector"))
           (insp-sub (make-instance 'ui-wrapped-label :id :insight-insp-sub :font :mono-small :color-role :muted :text ""))
           (insp-live-badge (make-instance 'ui-badge :id :insight-insp-live :text "DISK ONLY" :surface :pill :color-role :ok))
           (insp-metrics (make-instance 'ui-wrapped-label :id :insight-insp-metrics :font :mono-small :text ""))
           (insp-doc (make-instance 'ui-wrapped-label :id :insight-insp-doc :font :ui-small :text ""))
           (insp-target-btn (ui-btn (format nil "Target: ~A"
                                            (or (getf (find-summarizer-target default-target) :label) "SIDE2: new agy"))
                                    (lambda ()
                                      (let* ((all (list-summarizer-targets))
                                             (pos (or (position (%iv-summarizer-id view) all :key (lambda (x) (getf x :id))) 0))
                                             (nxt (nth (mod (1+ pos) (length all)) all)))
                                        (setf (%iv-summarizer-id view) (getf nxt :id)
                                              (ui-label-text (%iv-insp-target-btn view))
                                              (format nil "Target: ~A" (getf nxt :label)))))
                                    :id :insight-target-btn
                                    :hint "Cycle pluggable Agent Summarize target (default: new side2d agy session)"))
           (insp-sum-status (make-instance 'ui-label :id :insight-sum-status :font :mono-small :color-role :muted :text ""))
           (insp-sum-lbl (make-instance 'ui-wrapped-label :id :insight-sum-lbl :font :ui-small :text ""))
           (insp-pkt-lbl (make-instance 'ui-wrapped-label :id :insight-pkt-lbl :font :mono-small :color-role :accent :text ""))
           (insp-commits (make-instance 'ui-wrapped-label :id :insight-commits :font :mono-small :color-role :muted :text ""))
           (deck (make-instance 'ui-deck :id :insight-deck :weight 1
                                :children
                                (list
                                 ;; Page 0: Architecture Map
                                 (ui-col :padding 0 :gap 2
                                   banner-lbl
                                   map
                                   (ui-status-bar legend-lbl))
                                 ;; Page 1: 3-Column Focus View
                                 (ui-col :padding 6 :gap 6
                                   (ui-row :padding 0 :gap 8
                                     focus-title
                                     (ui-btn "Back to Map (Tab)" (lambda () (insight-view-set-page view :map))))
                                   (ui-row :padding 0 :gap 6 :weight 1
                                     (make-instance 'ui-section-card :title "Upstream (Incoming)" :weight 1 :well-body-p t
                                                    :children (list focus-in))
                                     (make-instance 'ui-section-card :title "Top-Level Forms (Click to Jump)" :weight 1 :well-body-p t
                                                    :children (list focus-syms))
                                     (make-instance 'ui-section-card :title "Downstream (Outgoing)" :weight 1 :well-body-p t
                                                    :children (list focus-out))))
                                 ;; Page 2: Drift & Hotspot Ledger
                                 (ui-col :padding 6 :gap 4
                                   (ui-toolbar :padding 0
                                     (ui-btn "All" (lambda () (setf (%iv-ledger-filter view) :all) (%iv-refresh-ledger view)))
                                     (ui-btn "Hot Churn" (lambda () (setf (%iv-ledger-filter view) :hot) (%iv-refresh-ledger view)))
                                     (ui-btn "Live Drift" (lambda () (setf (%iv-ledger-filter view) :drift) (%iv-refresh-ledger view)))
                                     (ui-btn "Cycles/Warns" (lambda () (setf (%iv-ledger-filter view) :cycles) (%iv-refresh-ledger view)))
                                     (ui-btn "Large (>1.5k)" (lambda () (setf (%iv-ledger-filter view) :large) (%iv-refresh-ledger view))))
                                   (ui-scroll ledger-tbl :weight 1 :shrink-p t :auto-hide-p t :focusable-p nil)))))
           (inspector-pane
             (ui-scroll
              (ui-col :padding 8 :gap 8
                (make-instance 'ui-section-card :title "Module Inspector" :well-body-p t
                  :header-actions (list insp-live-badge)
                  :children (list insp-title insp-sub insp-metrics
                                  (ui-row :padding 0 :gap 4
                                    (ui-btn "Focus (Tab)"
                                            (lambda ()
                                              (insight-view-set-page view
                                                (if (eq (insight-view-page view) :focus) :map :focus))))
                                    (ui-btn "Jump to Code"
                                            (lambda ()
                                              (when (insight-map-selected-id map)
                                                (%iv-jump-to-module view (insight-map-selected-id map) 1)))))))
                (make-instance 'ui-section-card :title "Deterministic Intent" :well-body-p t
                  :children (list insp-doc))
                (make-instance 'ui-section-card :title "Agent Summarize (Pluggable)" :well-body-p t
                  :children (list insp-target-btn
                                  insp-sum-status
                                  insp-sum-lbl
                                  (ui-row :padding 0 :gap 4
                                    (ui-btn "Summarize"
                                            (lambda ()
                                              (let* ((g (insight-view-graph view))
                                                     (m (and g (find-insight-module g (insight-map-selected-id map)))))
                                                (when m
                                                  (let ((res (summarize-module
                                                              g m :target (%iv-summarizer-id view)
                                                                  :on-complete (lambda (r) (%iv-push-result view (list :summary r))))))
                                                    (when (getf res :message)
                                                      (setf (ui-label-text (%iv-status-lbl view)) (getf res :message)))
                                                    (%iv-refresh-inspector view)))))
                                            :id :insight-run-summarize
                                            :hint "Launch new side2d agy session or run selected summarizer with IR packet")
                                    (ui-btn "IR Packet"
                                            (lambda ()
                                              (setf (%iv-show-packet-p view) (not (%iv-show-packet-p view)))
                                              (%iv-refresh-inspector view))
                                            :id :insight-toggle-packet
                                            :hint "Inspect deterministic S-expression IR packet"))
                                  insp-pkt-lbl))
                (make-instance 'ui-section-card :title "Recent Git Activity" :well-body-p t
                  :children (list insp-commits)))
              :shrink-p t :auto-hide-p t :focusable-p nil))
           (split (make-instance 'ui-split-pane
                                 :id :insight-split
                                 :orientation :horizontal
                                 :ratio 0.72
                                 :preserve-ratio-p t
                                 :weight 1
                                 :children (list deck inspector-pane)))
           (toolbar (ui-col :padding 2 :gap 2
                      (ui-toolbar :padding 2
                        view-bar repo-btn provider-btn
                        (ui-btn "Refresh"
                                (lambda ()
                                  (let ((g (insight-view-graph view)))
                                    (when g
                                      (insight-view-load-repo view
                                        (if (eq (%iv-provider view) :code-search)
                                            (insight-graph-repo-id g)
                                            (insight-graph-repo-root g))
                                        :provider (%iv-provider view)))))
                                :id :insight-refresh-btn))
                      (ui-toolbar :padding 2
                        overlay-btn diff-btn tests-btn flow-btn rot-btn fit-btn))))
      (setf (insight-view-map view) map
            (%iv-deck view) deck
            (%iv-repo-btn view) repo-btn
            (%iv-provider-btn view) provider-btn
            (%iv-overlay-btn view) overlay-btn
            (%iv-diff-btn view) diff-btn
            (%iv-tests-btn view) tests-btn
            (%iv-flow-btn view) flow-btn
            (%iv-view-bar view) view-bar
            (%iv-status-lbl view) status-lbl
            (%iv-legend-lbl view) legend-lbl
            (%iv-banner-lbl view) banner-lbl
            (%iv-focus-in view) focus-in
            (%iv-focus-syms view) focus-syms
            (%iv-focus-out view) focus-out
            (%iv-focus-title view) focus-title
            (%iv-ledger-table view) ledger-tbl
            (%iv-insp-title view) insp-title
            (%iv-insp-sub view) insp-sub
            (%iv-insp-live-badge view) insp-live-badge
            (%iv-insp-metrics view) insp-metrics
            (%iv-insp-doc view) insp-doc
            (%iv-insp-target-btn view) insp-target-btn
            (%iv-insp-summary-status view) insp-sum-status
            (%iv-insp-summary-lbl view) insp-sum-lbl
            (%iv-insp-packet-lbl view) insp-pkt-lbl
            (%iv-insp-commits-lbl view) insp-commits)
      (ui-attach view toolbar)
      (ui-attach view split)
      (ui-attach view (ui-status-bar status-lbl))
      ;; Initial load
      (let ((initial (or repo-path
                         (and local-repos (cdar local-repos))
                         (ignore-errors (namestring (asdf:system-source-directory :generix)))
                         (namestring (uiop:getcwd)))))
        (when initial
          (insight-view-load-repo view initial :provider provider :sync-p sync-p)))
      view)))

;;; ---------------------------------------------------------------------------
;;; 3. Standalone Application (`code-insight-app`)
;;; ---------------------------------------------------------------------------

(defvar *standalone-insight-window* nil)
(defvar *initial-insight-repo* nil)
(defvar *active-standalone-insight-apps* nil)

(defclass code-insight-app (ui-window-app)
  ((view :accessor insight-app-view
         :documentation "Shared UI-CODE-INSIGHT-VIEW hosted by this standalone window.")
   (closed-p :initform nil :accessor %insight-app-closed-p))
  (:default-initargs :title "Generix Code Insight")
  (:documentation "Standalone window hosting Generix's spatial Code Insight explorer."))

(defmethod initialize-instance :after ((app code-insight-app) &key repo-path (provider :local-git) sync-p)
  (let* ((target (or repo-path *initial-insight-repo*))
         (view (make-code-insight-view :repo-path target :provider provider :sync-p sync-p)))
    (setf (insight-app-view app) view)
    (ui-rebuild-children (ui-app-root app) (list view))
    (ui-focus (ui-app-root app) (insight-view-map view))
    (pushnew app *active-standalone-insight-apps*)
    (generix.session:register-session-poller :code-insight '%poll-standalone-insight-apps)))

(defmethod generix.windows:app-window-closing :after ((app code-insight-app) window)
  (setf (%insight-app-closed-p app) t
        *active-standalone-insight-apps* (remove app *active-standalone-insight-apps*))
  (when (eq window *standalone-insight-window*)
    (setf *standalone-insight-window* nil)))

(defun %poll-standalone-insight-apps (&optional session)
  "Session poller draining background Code Insight tasks for standalone windows (0 B when idle)."
  (declare (ignore session))
  (let ((changed nil))
    (dolist (app *active-standalone-insight-apps*)
      (unless (%insight-app-closed-p app)
        (when (insight-view-poll (insight-app-view app))
          (setf changed t))))
    changed))

(define-application code-insight
    (:title "Code Insight" :default-activity :dev)
  "Spatial architecture map, coupling/drift analyzer, live SBCL introspection, and pluggable Agent Summarize."
  (make-instance 'code-insight-app))

(defun open-code-insight (&key repo-path)
  "Open or focus the standalone Generix Code Insight window, optionally targeting REPO-PATH."
  (unless (and (boundp 'generix.session:*active-session*) generix.session:*active-session*)
    (return-from open-code-insight nil))
  (let* ((*initial-insight-repo* repo-path)
         (nw (generix.session:open-session-tool 'code-insight :existing *standalone-insight-window*)))
    (when (generix.windows:native-window-live-p nw)
      (setf *standalone-insight-window* nw)
      (let* ((app (generix.windows:native-window-app nw))
             (view (and (typep app 'code-insight-app) (insight-app-view app))))
        (when (and view repo-path)
          (insight-view-load-repo view repo-path :provider :local-git)))
      nw)))

;;; ---------------------------------------------------------------------------
;;; 4. Super-Workbench `:insight` Mode (Lazy Host + DETACH + 0-B Rail Badge)
;;; ---------------------------------------------------------------------------

(defvar *wb-insight-hosts* (make-hash-table :test #'eq :weakness :key)
  "Weak map WORKBENCH-APP -> CODE-INSIGHT-HOST.")

(defclass code-insight-host (ui-vstack)
  ((wb-app :initarg :wb-app :reader %ci-host-wb-app)
   (view :initform nil :accessor %ci-host-view))
  (:default-initargs :id :code-insight-host :weight 1 :gap 0 :padding 0)
  (:documentation "Lazy host container for Super-Workbench :INSIGHT mode."))

(defun %ci-host-detach (host)
  (let* ((v (%ci-host-view host))
         (g (and v (insight-view-graph v)))
         (root (and g (eq (insight-graph-provider-id g) :local-git) (insight-graph-repo-root g))))
    (open-code-insight :repo-path root)))

(defun %ensure-ci-host-mounted (host &key sync-p)
  (when host
    (or (%ci-host-view host)
        (let* ((app (%ci-host-wb-app host))
               (v (make-code-insight-view :wb-app app
                                          :on-detach (lambda () (%ci-host-detach host))
                                          :sync-p sync-p)))
          (setf (%ci-host-view host) v)
          (ui-attach host v)
          v))))

(defmethod ui-layout :before ((host code-insight-host) x y w h)
  (declare (ignore x y w h))
  (%ensure-ci-host-mounted host :sync-p nil))

(defun %build-insight-header (app)
  (ui-row :padding 4 :gap 8
    (ui-lbl "Code Insight — Spatial Architecture & Live Image Explorer" :font :ui-bold :weight 1)
    (ui-btn "DETACH"
            (lambda ()
              (let ((host (gethash app *wb-insight-hosts*)))
                (if host (%ci-host-detach host) (open-code-insight))))
            :id :insight-wb-detach
            :hint "Open Code Insight in its own standalone window")))

(defun %build-insight-body (app)
  (let ((host (make-instance 'code-insight-host :wb-app app)))
    (setf (gethash app *wb-insight-hosts*) host)
    host))

(defun %enter-insight-mode (app)
  (let* ((host (gethash app *wb-insight-hosts*))
         (view (and host (%ensure-ci-host-mounted host :sync-p nil))))
    (when view
      (let ((r (ui-root-of view)))
        (when r (ui-focus r (insight-view-map view))))))
  nil)

(defun %insight-badge-cb (app)
  "Return cached rail badge string or NIL with strictly 0 B allocation."
  (let* ((host (gethash app *wb-insight-hosts*))
         (view (and host (%ci-host-view host))))
    (and view (insight-view-rail-badge view))))

(defun %insight-poll-cb (app)
  "Drain background Code Insight jobs for APP with strictly 0 B allocation when idle."
  (let* ((host (gethash app *wb-insight-hosts*))
         (view (and host (%ci-host-view host))))
    (when view (insight-view-poll view)))
  nil)

(define-command open-workbench-insight ((target presentation-object)) ()
  "Open the Code Insight spatial architecture mode inside Super-Workbench."
  (generix.workbench::open-mode target :insight))

(generix.workbench:define-workbench-mode :insight
  :label "Insight"
  :order 18
  :key-chord "Ctrl+Alt+I"
  :icon :inspector
  :badge-fn #'%insight-badge-cb
  :description "Ctrl+Alt+I · Spatial architecture map, live SBCL introspection & Agent Summarize"
  :header-builder #'%build-insight-header
  :body-builder   #'%build-insight-body
  :on-enter       #'%enter-insight-mode
  :poll-fn        #'%insight-poll-cb)

;;; ---------------------------------------------------------------------------
;;; 5. Workbench MCP Extension Tools (wb_insight_status / focus / packet)
;;; ---------------------------------------------------------------------------

(defun %jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr do (setf (gethash k ht) v))
    ht))

(defun %ensure-wb-insight-view (app)
  (let ((host (gethash app *wb-insight-hosts*)))
    (when host (%ensure-ci-host-mounted host :sync-p t))))

(defun %register-insight-mcp-tools ()
  (let ((reg-fn (and (find-package "GENERIX.WORKBENCH")
                     (find-symbol "REGISTER-WORKBENCH-MCP-TOOL" "GENERIX.WORKBENCH"))))
    (when (and reg-fn (fboundp reg-fn))
      (funcall reg-fn
               "wb_insight_status"
               "Inspect active Code Insight state in Super-Workbench (repo, provider, overlay, selected module, subsystem/module/drift counts)."
               (generix.mcp-core:mcp-schema-obj (%jobj))
               (lambda (app args)
                 (declare (ignore args))
                 (let* ((v (%ensure-wb-insight-view app))
                        (g (and v (insight-view-graph v))))
                   (if g
                       (%jobj "repo" (insight-graph-repo-id g)
                              "provider" (string-downcase (symbol-name (insight-graph-provider-id g)))
                              "branch" (insight-graph-branch g)
                              "subsystems" (length (insight-graph-subsystems g))
                              "modules" (length (insight-graph-modules g))
                              "edges" (length (insight-graph-edges g))
                              "selected_module" (insight-map-selected-id (insight-view-map v))
                              "overlay" (string-downcase (symbol-name (insight-map-overlay (insight-view-map v))))
                              "live_redefined" (count :redefined (insight-graph-modules g) :key #'insight-module-live-state)
                              "cycles" (count-if #'insight-module-cycle-p (insight-graph-modules g)))
                       (%jobj "loaded" nil)))))
      (funcall reg-fn
               "wb_insight_focus"
               "Switch Super-Workbench to Code Insight and spotlight a module or set of changed modules (blast radius) with an optional overlay and banner note."
               (generix.mcp-core:mcp-schema-obj
                (%jobj "module" (%jobj "type" "string" "description" "Relative module path to focus.")
                       "highlight" (%jobj "type" "array" "description" "Optional list of module paths to spotlight.")
                       "overlay" (%jobj "type" "string" "description" "Optional overlay: layers, churn, live, coupling, docs.")
                       "message" (%jobj "type" "string" "description" "Optional explanatory banner line.")))
               (lambda (app args)
                 (let* ((v (%ensure-wb-insight-view app))
                        (mod (and (hash-table-p args) (gethash "module" args)))
                        (hl-raw (and (hash-table-p args) (gethash "highlight" args)))
                        (hl (when (or (vectorp hl-raw) (listp hl-raw)) (coerce hl-raw 'list)))
                        (ov-raw (and (hash-table-p args) (gethash "overlay" args)))
                        (ov (when (and (stringp ov-raw) (plusp (length ov-raw)))
                              (intern (string-upcase ov-raw) :keyword)))
                        (msg (and (hash-table-p args) (gethash "message" args))))
                   (when v
                     (generix.workbench:select-mode app :insight)
                     (insight-view-mcp-focus v :module-id mod :highlight-ids hl :overlay ov :message msg))
                   (%jobj "ok" (not (null v)) "focused" mod))))
      (funcall reg-fn
               "wb_insight_packet"
               "Return the deterministic ground-truth Code Insight IR S-expression packet for a module."
               (generix.mcp-core:mcp-schema-obj
                (%jobj "module" (%jobj "type" "string" "description" "Relative module path.")))
               (lambda (app args)
                 (let* ((v (%ensure-wb-insight-view app))
                        (g (and v (insight-view-graph v)))
                        (mod-id (or (and (hash-table-p args) (gethash "module" args))
                                    (and v (insight-map-selected-id (insight-view-map v)))))
                        (m (and g mod-id (find-insight-module g mod-id))))
                   (if m
                       (%jobj "ok" t "module" mod-id "packet" (format-insight-ir-packet g m))
                       (%jobj "ok" nil "error" "Module not found"))))))))

(%register-insight-mcp-tools)

;;; ---------------------------------------------------------------------------
;;; 6. Tier 2 Package Version & Self-Check Hooks
;;; ---------------------------------------------------------------------------

(defun code-insight-package-version ()
  "Return the active Code Insight package SemVer string."
  "0.1.2")

(defun code-insight-package-self-check ()
  "Verify Code Insight IR, layout, providers, summarizer registry, and widget
instantiation for Tier 2 worker precompile checks."
  (let* ((m1 (make-insight-module :id "lisp/core.lisp" :name "core.lisp" :stem "core" :ext ".lisp"
                                  :subsystem "core" :subsystem-name "Core" :role :core :loc 400 :form-count 18))
         (m2 (make-insight-module :id "apps/app.lisp" :name "app.lisp" :stem "app" :ext ".lisp"
                                  :subsystem "apps" :subsystem-name "Apps" :role :app :loc 650 :form-count 24))
         (e1 (make-insight-edge :source "apps/app.lisp" :target "lisp/core.lisp" :kind :asd))
         (g (make-insight-graph :repo-id "self-check" :modules (list m1 m2) :edges (list e1))))
    (analyze-graph-metrics g)
    (compute-architecture-layout g :show-tests-p t)
    (let ((map (make-insight-map :graph g)))
      (list :ok (and (= (insight-module-fan-in m1) 1)
                     (= (insight-module-fan-out m2) 1)
                     (plusp (insight-module-ww m1))
                     (not (null (find-insight-provider :local-git)))
                     (not (null (find-insight-provider :code-search)))
                     (not (null (find-summarizer-target :side2-agy)))
                     (typep map 'ui-insight-map))
            :app :code-insight
            :version (code-insight-package-version)))))
