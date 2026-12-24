;;;; Dual-hosted Generix Code Insight v0.2 UI:
;;;;   1. Super-Workbench :INSIGHT mode (Ctrl+Alt+I, lazy host mount, 0-B badge & poll)
;;;;   2. Standalone `code-insight` window (DETACH / Meta-Run)
;;;;   3. 4 Question Lenses + Contextual Sub-Bar + Real Color-Swatched Visual Key
;;;;   4. Calm 0-arc full-width Blueprint default + Slide-In Narrative Inspector
;;;;   5. Workbench MCP tools (wb_insight_status, wb_insight_focus, wb_insight_packet)
;;;;   6. Tier 2 live package version & self-check hooks

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Lens <-> Legacy Overlay Mapping & Swatched Legend Widget (0 B Idle!)
;;; ---------------------------------------------------------------------------

(defun %overlay-to-lens (overlay)
  (case overlay
    ((:structure :layers) :structure)
    ((:changed :churn)    :changed)
    ((:health :coupling :docs) :health)
    (:live                :live)
    (t                    :structure)))

(defun %lens-to-overlay (lens)
  (case lens
    (:changed :churn)
    (:health  :coupling)
    (:live    :live)
    (t        :layers)))

(defclass ui-color-legend (ui-node)
  ((lens :initarg :lens :initform :structure :accessor %legend-lens))
  (:default-initargs :id :insight-color-legend :min-w 120 :min-h 18 :weight 1)
  (:documentation "Zero-allocation color-swatched visual key for Code Insight's active Question Lens."))

(defmethod ui-measure ((node ui-color-legend) avail-w avail-h)
  (declare (ignore avail-w avail-h))
  (values 260 20))

(defun %draw-legend-swatch (c x y col label fg)
  (canvas-fill-rect c x (+ y 4) 9 9 col)
  (canvas-stroke-rect c x (+ y 4) 9 9 1 #x00000088)
  (canvas-draw-text c label (+ x 13) (+ y 2) fg :font :mono-small)
  (+ x 13 (canvas-measure-text c label :font :mono-small) 12))

(defmethod ui-render ((node ui-color-legend) c theme root)
  ;; Strictly 0 B allocation! Uses constant literal strings and theme tokens.
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (fg (theme-chrome-muted-fg theme))
         (ok (theme-semantic-fg theme :ok :surface :well))
         (warn (theme-semantic-fg theme :warn :surface :well))
         (err (theme-semantic-fg theme :err :surface :well))
         (defc (theme-semantic-fg theme :def :surface :well))
         (muted (theme-semantic-fg theme :muted :surface :well))
         (bg (theme-well-base theme))
         (cx (+ x 6))
         (cy (+ y (max 0 (floor (- h 16) 2)))))
    (when (and (plusp w) (plusp h))
      (with-widget-clip (c x y w h)
        (canvas-fill-rect c x y w h (theme-chrome-base theme))
        (case (%legend-lens node)
          (:structure
           (setf cx (%draw-legend-swatch c cx cy (%role-color :core theme) "Core" fg))
           (setf cx (%draw-legend-swatch c cx cy (%role-color :app theme) "App" fg))
           (setf cx (%draw-legend-swatch c cx cy (%role-color :studio theme) "Studio" fg))
           (setf cx (%draw-legend-swatch c cx cy (%role-color :hal theme) "C11 HAL" fg))
           (setf cx (%draw-legend-swatch c cx cy (%role-color :test theme) "Tests" fg)))
          (:changed
           (setf cx (%draw-legend-swatch c cx cy err "Heavy 12+" fg))
           (setf cx (%draw-legend-swatch c cx cy warn "Active 5-11" fg))
           (setf cx (%draw-legend-swatch c cx cy (mix-rgba warn ok 0.25f0) "Touched" fg))
           (setf cx (%draw-legend-swatch c cx cy (mix-rgba muted bg 0.55f0) "Unchanged" fg)))
          (:health
           (setf cx (%draw-legend-swatch c cx cy err "Cycle/Leak" fg))
           (setf cx (%draw-legend-swatch c cx cy warn "Monolith" fg))
           (setf cx (%draw-legend-swatch c cx cy (mix-rgba muted bg 0.55f0) "Healthy" fg)))
          (:live
           (setf cx (%draw-legend-swatch c cx cy ok "Loaded" fg))
           (setf cx (%draw-legend-swatch c cx cy warn "Drift" fg))
           (setf cx (%draw-legend-swatch c cx cy defc "Tier-2" fg))
           (setf cx (%draw-legend-swatch c cx cy (mix-rgba muted bg 0.55f0) "Disk" fg))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Shared UI-CODE-INSIGHT-VIEW Composite Widget (v0.2)
;;; ---------------------------------------------------------------------------

(defclass ui-code-insight-view (ui-vstack)
  ((wb-app :initarg :wb-app :initform nil :accessor %iv-wb-app)
   (on-detach :initarg :on-detach :initform nil :accessor %iv-on-detach)
   (graph :initform nil :accessor insight-view-graph)
   (workspace :initform nil :accessor insight-view-workspace)
   (page :initform :map :accessor insight-view-page)       ; :map | :focus | :ledger
   (lens :initform :structure :accessor insight-view-lens) ; :structure | :changed | :health | :live
   (provider :initform :local-git :accessor %iv-provider)
   (repo-entries :initform nil :accessor %iv-repo-entries)
   (repo-index :initform 0 :accessor %iv-repo-index)
   (commit-pick-index :initform -1 :accessor %iv-commit-pick-index)
   (summarizer-id :initform :side2-agy :accessor %iv-summarizer-id)
   (ledger-filter :initform :all :accessor %iv-ledger-filter)
   (show-packet-p :initform nil :accessor %iv-show-packet-p)
   (rail-badge :initform nil :accessor insight-view-rail-badge)
   ;; Sub-widgets
   (map-widget :accessor insight-view-map)
   (split-pane :accessor %iv-split)
   (deck :accessor %iv-deck)
   (lens-bar :accessor %iv-lens-bar)
   (sub-deck :accessor %iv-sub-deck)
   (legend-widget :accessor %iv-legend-widget)
   (view-bar :accessor %iv-view-bar)
   (mode25d-btn :accessor %iv-mode25d-btn)
   (rot-btn :accessor %iv-rot-btn)
   (repo-btn :accessor %iv-repo-btn)
   (provider-btn :accessor %iv-provider-btn)
   (tests-btn :accessor %iv-tests-btn)
   (flow-btn :accessor %iv-flow-btn)
   ;; Changed / Health / Live contextual sub-bar buttons
   (chg-7d-btn :accessor %iv-chg-7d-btn)
   (chg-5-btn :accessor %iv-chg-5-btn)
   (chg-12-btn :accessor %iv-chg-12-btn)
   (chg-pick-btn :accessor %iv-chg-pick-btn)
   (hlt-all-btn :accessor %iv-hlt-all-btn)
   (hlt-mono-btn :accessor %iv-hlt-mono-btn)
   (hlt-cyc-btn :accessor %iv-hlt-cyc-btn)
   (hlt-leak-btn :accessor %iv-hlt-leak-btn)
   (hlt-undoc-btn :accessor %iv-hlt-undoc-btn)
   (liv-all-btn :accessor %iv-liv-all-btn)
   (liv-drift-btn :accessor %iv-liv-drift-btn)
   ;; Breadcrumb & Semantic Zoom strip
   (crumb-lbl :accessor %iv-crumb-lbl)
   (zoom-stage-badge :accessor %iv-zoom-stage-badge)
   (zoom-pct-lbl :accessor %iv-zoom-pct-lbl)
   (status-lbl :accessor %iv-status-lbl)
   (banner-lbl :accessor %iv-banner-lbl)
   ;; Focus 3-column lists
   (focus-in-list :accessor %iv-focus-in)
   (focus-sym-list :accessor %iv-focus-syms)
   (focus-out-list :accessor %iv-focus-out)
   (focus-title-lbl :accessor %iv-focus-title)
   ;; Ledger table
   (ledger-table :accessor %iv-ledger-table)
   (ledger-ids :initform #() :accessor %iv-ledger-ids)
   ;; Slide-In Narrative Inspector panel
   (insp-title :accessor %iv-insp-title)
   (insp-sub :accessor %iv-insp-sub)
   (insp-live-badge :accessor %iv-insp-live-badge)
   (insp-narrative :accessor %iv-insp-narrative)
   (insp-callers-btn :accessor %iv-insp-callers-btn)
   (insp-deps-btn :accessor %iv-insp-deps-btn)
   (insp-nav-btn :accessor %iv-insp-nav-btn)
   (insp-code-btn :accessor %iv-insp-code-btn)
   (insp-metrics :accessor %iv-insp-metrics)
   (insp-doc :accessor %iv-insp-doc)
   (insp-agy-btn :accessor %iv-insp-agy-btn)
   (insp-target-btn :accessor %iv-insp-target-btn)
   (insp-summary-status :accessor %iv-insp-summary-status)
   (insp-summary-lbl :accessor %iv-insp-summary-lbl)
   (insp-packet-lbl :accessor %iv-insp-packet-lbl)
   (insp-commits-lbl :accessor %iv-insp-commits-lbl)
   (insp-submods-table :accessor %iv-insp-submods-table)
   (insp-submods-ids :initform #() :accessor %iv-insp-submods-ids)
   ;; Lock-free async completion channel (0 B idle drain via generix.async)
   (async-channel :initform (generix.async:make-async-channel) :reader %iv-async-channel))
  (:default-initargs :id :code-insight-view :weight 1 :gap 0 :padding 0)
  (:documentation "Shared v0.2 2D Blueprint + 4-level Semantic Zoom + Narrative Inspector widget
hosted in Super-Workbench (:insight mode) and in standalone Code Insight windows."))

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

(defun %iv-find-repo-card (view id)
  (let ((ws (insight-view-workspace view)))
    (and ws id (find id (insight-workspace-repos ws)
                     :key #'insight-repo-card-id :test #'string=))))

(defun %iv-update-zoom-strip (view)
  (let* ((map (insight-view-map view))
         (lvl (insight-map-zoom-level map))
         (pct (round (* 100.0f0 (insight-map-zoom map)))))
    (setf (ui-label-text (%iv-zoom-stage-badge view))
          (case lvl
            (:workspace  "~/REPOS WORKSPACE")
            (:subsystems "SUBSYSTEM CARDS")
            (:files      "FILE TILES")
            (:symbols    "FILE SYMBOLS")
            (t           "BLUEPRINT"))
          (ui-label-text (%iv-zoom-pct-lbl view))
          (format nil "~D%" pct))))

(defun %iv-update-breadcrumbs (view)
  (let* ((g (insight-view-graph view))
         (map (insight-view-map view))
         (lvl (insight-map-zoom-level map))
         (sk (insight-map-selected-kind map))
         (sid (insight-map-selected-id map)))
    (setf (ui-label-text (%iv-crumb-lbl view))
          (cond
            ((eq lvl :workspace)
             (if (and (eq sk :repo) sid)
                 (format nil "> ~A (double-click or zoom in to enter)" sid)
                 (format nil "(~D repos - double-click or zoom in)"
                         (if (insight-view-workspace view)
                             (length (insight-workspace-repos (insight-view-workspace view)))
                             0))))
            ((null g) "> Loading...")
            ((and (eq sk :subsystem) sid)
             (let ((s (find-insight-subsystem g sid)))
               (format nil "> ~A > ~A" (insight-graph-repo-id g)
                       (if s (insight-subsystem-name s) sid))))
            ((and (eq sk :module) sid)
             (let ((m (find-insight-module g sid)))
               (if m
                   (format nil "> ~A > ~A > ~A"
                           (insight-graph-repo-id g)
                           (insight-module-subsystem-name m)
                           (insight-module-name m))
                   (format nil "> ~A > ~A" (insight-graph-repo-id g) sid))))
            (t
             (format nil "> ~A (~D subsystems)"
                     (insight-graph-repo-id g)
                     (length (insight-graph-subsystems g))))))))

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
                 (format nil "Remote code-search file ~A:~D (switch to Local Git for editor jump)."
                         (insight-module-id m) (or line 1))))
          (t
           (setf (ui-label-text (%iv-status-lbl view))
                 (format nil "Selected ~A:~D" (insight-module-id m) (or line 1)))))))))

(defun %iv-build-narrative (view kind obj)
  (let ((g (insight-view-graph view)))
    (case kind
      (:repo
       (format nil "~A (~A) contains ~D tracked files (primary: ~A). ~A"
               (insight-repo-card-name obj)
               (insight-repo-card-branch obj)
               (insight-repo-card-file-count obj)
               (insight-repo-card-primary-lang obj)
               (if (plusp (insight-repo-card-commits-7d obj))
                   (format nil "~D commits landed in the last 7 days." (insight-repo-card-commits-7d obj))
                   "Quiet over the last 7 days.")))
      (:subsystem
       (let* ((sid (insight-subsystem-id obj))
              (se (and g (compute-subsystem-edges g)))
              (ins (count sid se :key #'insight-subsystem-edge-target :test #'string=))
              (outs (count sid se :key #'insight-subsystem-edge-source :test #'string=))
              (mods (and g (remove-if-not (lambda (m) (string= (insight-module-subsystem m) sid))
                                          (insight-graph-modules g))))
              (cycs (count-if #'insight-module-cycle-p mods)))
         (format nil "~A has ~D modules (~,1Fk LOC). Depended on by ~D subsystem~:P and uses ~D. ~A~A"
                 (insight-subsystem-name obj)
                 (insight-subsystem-file-count obj)
                 (/ (float (insight-subsystem-loc obj) 1.0f0) 1000.0f0)
                 ins outs
                 (if (plusp (insight-subsystem-commits-7d obj))
                     (format nil "~D commits landed here in 7d." (insight-subsystem-commits-7d obj))
                     "Quiet over the last 7 days.")
                 (if (plusp cycs)
                     (format nil " Watch out: ~D module~:P in dependency cycles." cycs)
                     ""))))
      (:module
       (let ((role-w (cond ((>= (insight-module-fan-in obj) 12) "Load-bearing hub")
                           ((>= (insight-module-loc obj) 2000) "Large monolith module")
                           (t "Module"))))
         (format nil "~A in ~A. ~D module~:P depend on it, and it depends on ~D. ~A~A~A"
                 role-w
                 (insight-module-subsystem-name obj)
                 (insight-module-fan-in obj)
                 (insight-module-fan-out obj)
                 (if (plusp (insight-module-commits-7d obj))
                     (format nil "Active recently (~D commits in 7d)." (insight-module-commits-7d obj))
                     "Stable this week.")
                 (if (insight-module-cycle-p obj) " Participates in a mutual cycle." "")
                 (if (eq (insight-module-live-state obj) :redefined)
                     " Live SBCL image differs from disk." ""))))
      (t "Click any repository, subsystem, or file to inspect."))))

(defun %iv-refresh-inspector (view)
  "Update the Slide-In Narrative Inspector and collapse/expand its split drawer cleanly."
  (let* ((g (insight-view-graph view))
         (map (insight-view-map view))
         (kind (insight-map-selected-kind map))
         (id (insight-map-selected-id map))
         (split (%iv-split view)))
    (%iv-update-breadcrumbs view)
    (%iv-update-zoom-strip view)
    ;; Calm default: collapse inspector drawer when nothing is selected!
    (unless (and kind id)
      (unless (split-collapsed-p split)
        (setf (split-collapsed-p split) t))
      (return-from %iv-refresh-inspector nil))
    (let ((obj (case kind
                 (:repo      (%iv-find-repo-card view id))
                 (:subsystem (and g (find-insight-subsystem g id)))
                 (:module    (and g (find-insight-module g id))))))
      (unless obj
        (setf (split-collapsed-p split) t)
        (return-from %iv-refresh-inspector nil))
      ;; Slide open Narrative Inspector on selection!
      (when (split-collapsed-p split)
        (setf (split-collapsed-p split) nil))
      (let* ((act (context-agent-action (insight-view-lens view) kind obj))
             (in-cnt (case kind
                       (:subsystem (count id (%map-sub-edges map) :key #'insight-subsystem-edge-target :test #'string=))
                       (:module (if g (length (module-incoming-edges g id)) 0))
                       (t 0)))
             (out-cnt (case kind
                        (:subsystem (count id (%map-sub-edges map) :key #'insight-subsystem-edge-source :test #'string=))
                        (:module (if g (length (module-outgoing-edges g id)) 0))
                        (t 0))))
        (setf (ui-label-text (%iv-insp-narrative view)) (%iv-build-narrative view kind obj)
              (ui-label-text (%iv-insp-agy-btn view)) (getf act :label)
              (ui-label-text (%iv-insp-callers-btn view)) (format nil "< Callers (~D)" in-cnt)
              (ui-label-text (%iv-insp-deps-btn view)) (format nil "Deps (~D) >" out-cnt)
              (ui-button-latched-p (%iv-insp-callers-btn view)) (insight-map-trace-callers-p map)
              (ui-button-latched-p (%iv-insp-deps-btn view)) (insight-map-trace-deps-p map))
        (case kind
          (:repo
           (setf (ui-label-text (%iv-insp-title view)) (insight-repo-card-name obj)
                 (ui-label-text (%iv-insp-sub view)) (insight-repo-card-path obj)
                 (ui-label-text (%iv-insp-live-badge view)) (string-upcase (insight-repo-card-primary-lang obj))
                 (ui-label-text (%iv-insp-nav-btn view)) "Open Repo >"
                 (ui-label-text (%iv-insp-code-btn view)) "Zoom ~/Repos"
                 (ui-label-text (%iv-insp-metrics view))
                 (format nil "Branch ~A | Files ~D | 7d ~D"
                         (insight-repo-card-branch obj)
                         (insight-repo-card-file-count obj)
                         (insight-repo-card-commits-7d obj))
                 (ui-label-text (%iv-insp-doc view))
                 "Double-click this repo card or scroll-zoom in to open its Subsystem Blueprint."
                 (ui-label-text (%iv-insp-summary-status view)) "Workspace repo"
                 (ui-label-text (%iv-insp-summary-lbl view))
                 "Click the primary action above to explore this repository in a fresh SIDE2 agy session."
                 (ui-label-text (%iv-insp-packet-lbl view))
                 (if (%iv-show-packet-p view) (format-repo-ir-packet obj) "")
                 (ui-label-text (%iv-insp-commits-lbl view)) ""
                 (%iv-insp-submods-ids view) #()
                 (ui-rows (%iv-insp-submods-table view)) '((:none "(open repo to inspect modules)" ""))))
          (:subsystem
           (let* ((mods (sort (remove-if-not (lambda (m) (string= (insight-module-subsystem m) id))
                                             (insight-graph-modules g))
                              #'> :key #'insight-module-loc))
                  (ids (make-array (length mods)))
                  (rows nil))
             (loop for m in mods for i from 0 do
               (setf (aref ids i) (insight-module-id m))
               (push (list (insight-module-id m)
                           (%disambiguated-file-name m mods)
                           (format nil "~DL | ~Dc~:[~; | CYC~]"
                                   (insight-module-loc m)
                                   (insight-module-commits-7d m)
                                   (insight-module-cycle-p m)))
                     rows))
             (setf (ui-label-text (%iv-insp-title view)) (insight-subsystem-name obj)
                   (ui-label-text (%iv-insp-sub view))
                   (format nil "Subsystem | ~D files | ~,1Fk LOC"
                           (insight-subsystem-file-count obj)
                           (/ (float (insight-subsystem-loc obj) 1.0f0) 1000.0f0))
                   (ui-label-text (%iv-insp-live-badge view))
                   (if (plusp (insight-subsystem-redefined-count obj))
                       (format nil "~D DRIFT" (insight-subsystem-redefined-count obj))
                       (format nil "~D FILES" (insight-subsystem-file-count obj)))
                   (ui-label-text (%iv-insp-nav-btn view)) "Zoom Into Files >"
                   (ui-label-text (%iv-insp-code-btn view)) "Focus (Tab)"
                   (ui-label-text (%iv-insp-metrics view))
                   (format nil "LOC ~D | 7d ~D | Loaded ~D | Drift ~D"
                           (insight-subsystem-loc obj)
                           (insight-subsystem-commits-7d obj)
                           (insight-subsystem-loaded-count obj)
                           (insight-subsystem-redefined-count obj))
                   (ui-label-text (%iv-insp-doc view)) (subsystem-blurb obj)
                   (ui-label-text (%iv-insp-summary-status view)) "Subsystem IR ready"
                   (ui-label-text (%iv-insp-summary-lbl view))
                   "Click the primary action above to launch a fresh side2d agy session primed with this subsystem's IR."
                   (ui-label-text (%iv-insp-packet-lbl view))
                   (if (%iv-show-packet-p view) (format-subsystem-ir-packet g obj) "")
                   (ui-label-text (%iv-insp-commits-lbl view))
                   (format nil "Click any module below to zoom straight into it.")
                   (%iv-insp-submods-ids view) ids
                   (ui-rows (%iv-insp-submods-table view)) (or (nreverse rows) '((:none "(empty)" ""))))))
          (:module
           (let* ((syms (insight-module-symbols obj))
                  (ids (make-array (length syms)))
                  (rows nil))
             (loop for sym in syms for i from 0 do
               (setf (aref ids i) (insight-symbol-line sym))
               (push (list sym
                           (format nil "~A ~A"
                                   (string-upcase (symbol-name (insight-symbol-kind sym)))
                                   (insight-symbol-name sym))
                           (format nil ":~D" (insight-symbol-line sym)))
                     rows))
             (setf (ui-label-text (%iv-insp-title view)) (insight-module-name obj)
                   (ui-label-text (%iv-insp-sub view))
                   (format nil "~A | ~A~@[ | :~A~]"
                           (insight-module-id obj)
                           (insight-module-subsystem-name obj)
                           (when (plusp (length (insight-module-package-name obj)))
                             (insight-module-package-name obj)))
                   (ui-label-text (%iv-insp-live-badge view))
                   (case (insight-module-live-state obj)
                     (:redefined "LIVE DRIFT")
                     (:loaded    "LIVE SBCL")
                     (:tier2     "TIER-2 PKG")
                     (t          "DISK ONLY"))
                   (ui-label-text (%iv-insp-nav-btn view)) "Zoom Symbols >"
                   (ui-label-text (%iv-insp-code-btn view)) "Jump to Code"
                   (ui-label-text (%iv-insp-metrics view))
                   (format nil "LOC ~D | Forms ~D | 7d ~D | In ~D / Out ~D~:[~; | CYCLE~]~@[ | ~A~]"
                           (insight-module-loc obj)
                           (insight-module-form-count obj)
                           (insight-module-commits-7d obj)
                           (insight-module-fan-in obj)
                           (insight-module-fan-out obj)
                           (insight-module-cycle-p obj)
                           (when (plusp (length (insight-module-boundary-warn obj)))
                             (insight-module-boundary-warn obj)))
                   (ui-label-text (%iv-insp-doc view))
                   (format nil "~A~@[~%Live: ~A~]~@[~%Handbook: ~A~]"
                           (if (plusp (length (insight-module-doc obj)))
                               (insight-module-doc obj)
                               "No header docstring found in file.")
                           (when (plusp (length (insight-module-live-details obj)))
                             (insight-module-live-details obj))
                           (when (plusp (length (insight-module-handbook-topic obj)))
                             (insight-module-handbook-topic obj)))
                   (%iv-insp-submods-ids view) ids
                   (ui-rows (%iv-insp-submods-table view)) (or (nreverse rows) '((:none "(no parsed forms)" ""))))
             (multiple-value-bind (st entry) (module-summary-status g obj)
               (setf (ui-label-text (%iv-insp-summary-status view))
                     (case st
                       (:fresh (format nil "FRESH (~A @ ~A)" (summary-entry-target entry) (summary-entry-sha entry)))
                       (:stale (format nil "STALE (~A @ ~A)" (summary-entry-target entry) (summary-entry-sha entry)))
                       (t      "Ready - launches fresh SIDE2 agy tab"))
                     (ui-label-text (%iv-insp-summary-lbl view))
                     (if entry
                         (summary-entry-text entry)
                         "Launches a fresh side2d agy session primed with deterministic symbols, callers, deps, and commits."))))
             (setf (ui-label-text (%iv-insp-packet-lbl view))
                   (if (%iv-show-packet-p view) (format-insight-ir-packet g obj) ""))
             (let ((cs (insight-module-recent-commits obj)))
               (setf (ui-label-text (%iv-insp-commits-lbl view))
                     (if cs
                         (format nil "~{~A~^~%~}"
                                 (loop for c in cs collect
                                   (format nil "~A (~A) ~A"
                                           (insight-commit-hash c)
                                           (insight-commit-age c)
                                           (insight-commit-subject c))))
                         "No recent commits in history window."))))))
      (ui-invalidate view))))

(defun %iv-refresh-focus-view (view)
  (let* ((g (insight-view-graph view))
         (map (insight-view-map view))
         (mid (and map (eq (insight-map-selected-kind map) :module) (insight-map-selected-id map)))
         (m (or (and g mid (find-insight-module g mid))
                (and g (eq (insight-map-selected-kind map) :subsystem)
                     (find (insight-map-selected-id map) (insight-graph-modules g)
                           :key #'insight-module-subsystem :test #'string=))
                (and g (first (insight-graph-modules g))))))
    (unless m (return-from %iv-refresh-focus-view nil))
    (let ((id (insight-module-id m)))
      (setf (ui-label-text (%iv-focus-title view))
            (format nil "FOCUS: ~A (~A, ~D LOC, ~D forms)"
                    id (insight-module-subsystem-name m)
                    (insight-module-loc m) (insight-module-form-count m)))
      (let ((in-rows (loop for e in (module-incoming-edges g id)
                           for s = (find-insight-module g (insight-edge-source e))
                           when s collect (list (insight-module-id s)
                                                (insight-module-id s)
                                                (string-downcase (symbol-name (insight-edge-kind e)))
                                                (format nil "~D" (insight-module-loc s)))))
            (out-rows (loop for e in (module-outgoing-edges g id)
                            for tt = (find-insight-module g (insight-edge-target e))
                            when tt collect (list (insight-module-id tt)
                                                  (insight-module-id tt)
                                                  (if (insight-edge-cycle-p e)
                                                      "CYCLE"
                                                      (string-downcase (symbol-name (insight-edge-kind e))))
                                                  (format nil "~D" (insight-module-loc tt)))))
            (sym-rows (loop for sym in (insight-module-symbols m)
                            collect (list sym
                                          (string-upcase (symbol-name (insight-symbol-kind sym)))
                                          (insight-symbol-name sym)
                                          (format nil ":~D" (insight-symbol-line sym))))))
        (setf (ui-rows (%iv-focus-in view)) (or in-rows '((:none "(none)" "" "")))
              (ui-rows (%iv-focus-out view)) (or out-rows '((:none "(none)" "" "")))
              (ui-rows (%iv-focus-syms view)) (or sym-rows '((:none "(none)" "" ""))))))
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
                    (insight-module-id m)
                    (insight-module-subsystem-name m)
                    (format nil "~D" (insight-module-loc m))
                    (format nil "~D" (insight-module-commits-7d m))
                    (format nil "~D/~D" (insight-module-fan-in m) (insight-module-fan-out m))
                    (string-upcase (symbol-name (insight-module-live-state m))))
              rows))
      (setf (%iv-ledger-ids view) ids
            (ui-rows (%iv-ledger-table view)) (nreverse rows)))))

(defun %iv-sync-subbar-latches (view)
  (let ((map (insight-view-map view)))
    (setf (ui-button-latched-p (%iv-tests-btn view)) (insight-map-show-tests-p map)
          (ui-button-latched-p (%iv-flow-btn view)) (insight-map-show-flow-p map)
          (ui-button-latched-p (%iv-chg-7d-btn view)) (eq (insight-map-diff-slice map) :all)
          (ui-button-latched-p (%iv-chg-5-btn view)) (eq (insight-map-diff-slice map) :recent-5)
          (ui-button-latched-p (%iv-chg-12-btn view)) (eq (insight-map-diff-slice map) :recent-12)
          (ui-button-latched-p (%iv-chg-pick-btn view)) (stringp (insight-map-diff-slice map))
          (ui-button-latched-p (%iv-hlt-all-btn view)) (eq (insight-map-health-filter map) :all)
          (ui-button-latched-p (%iv-hlt-mono-btn view)) (eq (insight-map-health-filter map) :monoliths)
          (ui-button-latched-p (%iv-hlt-cyc-btn view)) (eq (insight-map-health-filter map) :cycles)
          (ui-button-latched-p (%iv-hlt-leak-btn view)) (eq (insight-map-health-filter map) :leaks)
          (ui-button-latched-p (%iv-hlt-undoc-btn view)) (eq (insight-map-health-filter map) :undoc)
          (ui-button-latched-p (%iv-liv-all-btn view)) (eq (insight-map-live-filter map) :all)
          (ui-button-latched-p (%iv-liv-drift-btn view)) (eq (insight-map-live-filter map) :drift))))

;;; ---------------------------------------------------------------------------
;;; 3. Public View Control API
;;; ---------------------------------------------------------------------------

(defun insight-view-select-item (view kind id)
  "Select item of KIND (:repo, :subsystem, :module, or NIL) and ID in VIEW,
sliding open or closing the Narrative Inspector accordingly."
  (insight-map-select-item (insight-view-map view) kind id :notify-p nil)
  (%iv-refresh-inspector view)
  (when (eq (insight-view-page view) :focus) (%iv-refresh-focus-view view))
  id)

(defun insight-view-select-module (view module-id)
  "Select MODULE-ID across VIEW's Blueprint Map, Focus View, and Narrative Inspector."
  (insight-view-select-item view (if module-id :module nil) module-id))

(defun insight-view-clear-selection (view)
  "Clear VIEW's selection, returning to the calm 0-arc full-width Blueprint."
  (insight-view-select-item view nil nil))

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

(defun insight-view-set-lens (view lens)
  "Set VIEW's active Question Lens (:structure, :changed, :health, or :live),
updating the contextual sub-bar, color-swatched legend, and context-aware agy button."
  (let ((norm (%overlay-to-lens lens))
        (map (insight-view-map view)))
    (setf (insight-view-lens view) norm
          (insight-map-lens map) norm
          (insight-map-overlay map) (%lens-to-overlay norm)
          (ui-value (%iv-lens-bar view)) norm
          (ui-selected-index (%iv-sub-deck view)) (case norm (:changed 1) (:health 2) (:live 3) (t 0))
          (%legend-lens (%iv-legend-widget view)) norm)
    (%iv-sync-subbar-latches view)
    (insight-map-invalidate map)
    (%iv-refresh-inspector view)
    (ui-invalidate view)
    norm))

(defun insight-view-set-overlay (view overlay)
  "Set VIEW's active data overlay (:layers :churn :live :coupling :docs), mapped cleanly onto the 4 Question Lenses."
  (let ((map (insight-view-map view)))
    (setf (insight-map-overlay map) overlay)
    (when (eq overlay :docs)
      (setf (insight-map-health-filter map) :undoc))
    (when (eq overlay :coupling)
      (setf (insight-map-health-filter map) :all))
    (insight-view-set-lens view (%overlay-to-lens overlay))
    overlay))

(defun insight-view-set-diff-slice (view slice)
  "Set VIEW's active git diff blast-radius slice (:all, :recent-5, :recent-12, or commit hash)."
  (let ((map (insight-view-map view)))
    (setf (insight-map-diff-slice map) slice
          (insight-map-highlight-ids map) nil)
    (when (stringp slice)
      (setf (ui-label-text (%iv-chg-pick-btn view)) (format nil "Commit: ~A" slice)))
    (unless (stringp slice)
      (setf (ui-label-text (%iv-chg-pick-btn view)) "Pick Commit"))
    (%iv-sync-subbar-latches view)
    (insight-map-invalidate map)
    slice))

(defun insight-view-set-mode-25d (view enabled-p)
  "Toggle VIEW between 2D Architectural Blueprint (NIL, default) and 2.5D Isometric Elevation (T)."
  (let ((map (insight-view-map view)))
    (setf (insight-map-mode-25d-p map) (not (null enabled-p))
          (ui-button-latched-p (%iv-mode25d-btn view)) (not (null enabled-p))
          (ui-label-text (%iv-mode25d-btn view)) (if enabled-p "2.5D: ON" "2.5D: OFF"))
    (insight-map-fit map)
    (%iv-update-zoom-strip view)
    (ui-invalidate view)
    enabled-p))

(defun %iv-apply-graph (view graph)
  (setf (insight-view-graph view) graph
        (%iv-commit-pick-index view) -1)
  ;; Calm 0-arc overview on repo load: insight-map-set-graph clears selection and fits!
  (insight-map-set-graph (insight-view-map view) graph)
  (let ((total-loc (reduce #'+ (insight-graph-modules graph) :key #'insight-module-loc :initial-value 0)))
    (setf (ui-label-text (%iv-repo-btn view)) (format nil "Repo: ~A" (insight-graph-repo-id graph))
          (ui-label-text (%iv-status-lbl view))
          (format nil "~A (~A ~A) | ~D subsystems | ~D files | ~D LOC | 0 arcs (click any card to inspect)"
                  (insight-graph-repo-id graph)
                  (string-downcase (symbol-name (insight-graph-provider-id graph)))
                  (insight-graph-branch graph)
                  (length (insight-graph-subsystems graph))
                  (length (insight-graph-modules graph))
                  total-loc)))
  (%iv-update-rail-badge view)
  (%iv-refresh-inspector view)
  (%iv-refresh-focus-view view)
  (%iv-refresh-ledger view)
  graph)

(defun %iv-apply-workspace (view ws)
  (setf (insight-view-workspace view) ws)
  (insight-map-set-workspace (insight-view-map view) ws)
  (%iv-update-breadcrumbs view)
  ws)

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
  "Drain completed background index/workspace/summarize jobs into VIEW. Strictly 0 B when idle."
  (let ((items (generix.async:channel-drain (%iv-async-channel view))))
    (when items
      (dolist (it items)
        (case (first it)
          (:graph
           (when (second it) (%iv-apply-graph view (second it))))
          (:workspace
           (when (second it) (%iv-apply-workspace view (second it))))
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
  "Construct a complete v0.2 UI-CODE-INSIGHT-VIEW hosting the 2D Blueprint + 4-level
Continuous Semantic Zoom Map, 4 Question Lenses, Contextual Sub-Bar, Swatched Legend,
Focus View, Ledger, and Slide-In Narrative Inspector."
  (let* ((view (make-instance 'ui-code-insight-view :wb-app wb-app :on-detach on-detach))
         (default-target (or (ignore-errors (setting-value :code-insight-summarizer-target))
                             :side2-agy))
         (local-repos (discover-local-repos :active-path repo-path)))
    (setf (%iv-summarizer-id view) default-target
          (%iv-repo-entries view) local-repos)
    (let* ((map (make-insight-map
                 :on-select (lambda (mid) (insight-view-select-module view mid))
                 :on-select-item (lambda (kind id) (insight-view-select-item view kind id))
                 :on-activate (lambda (mid &optional (line 1)) (%iv-jump-to-module view mid line))
                 :on-open-repo (lambda (repo-id)
                                 (let ((rc (%iv-find-repo-card view repo-id)))
                                   (when rc
                                     (insight-view-load-repo view (insight-repo-card-path rc)
                                                             :provider :local-git))))
                 :on-zoom-change (lambda (z lvl)
                                   (declare (ignore z lvl))
                                   (%iv-update-zoom-strip view)
                                   (%iv-update-breadcrumbs view))
                 :on-toggle-focus (lambda (mid)
                                    (declare (ignore mid))
                                    (insight-view-set-page view
                                      (if (eq (insight-view-page view) :focus) :map :focus)))))
           ;; Primary Row 1: 4 Question Lenses + View Switch + 2.5D Toggle (compact for Workbench fit!)
           (lens-bar (make-instance 'ui-segmented-bar
                                    :id :insight-lens-bar
                                    :options '((:structure . "1 Structure")
                                               (:changed   . "2 Changed")
                                               (:health    . "3 Health")
                                               (:live      . "4 Live"))
                                    :value :structure
                                    :on-change (lambda (n val)
                                                 (declare (ignore n))
                                                 (insight-view-set-lens view val))))
           (view-bar (make-instance 'ui-segmented-bar
                                    :id :insight-view-bar
                                    :options '((:map    . "Map")
                                               (:focus  . "Focus")
                                               (:ledger . "Ledger"))
                                    :value :map
                                    :on-change (lambda (n val)
                                                 (declare (ignore n))
                                                 (insight-view-set-page view val))))
           (mode25d-btn (ui-btn "2.5D: OFF"
                                (lambda ()
                                  (insight-view-set-mode-25d view (not (insight-map-mode-25d-p map))))
                                :id :insight-mode25d-btn
                                :hint "Toggle optional 2.5D isometric elevation view"))
           (rot-btn (ui-btn "Rot 90"
                            (lambda ()
                              (unless (insight-map-mode-25d-p map)
                                (insight-view-set-mode-25d view t))
                              (insight-map-rotate map 1))
                            :id :insight-rot-btn
                            :hint "Rotate 2.5D elevation view 90 degrees (R)"))
           ;; Contextual Sub-Bar controls (one clean deck page per Question Lens!)
           (legend-widget (make-instance 'ui-color-legend :lens :structure))
           (repo-btn (ui-btn (format nil "Repo: ~A" (or (caar local-repos) "generix"))
                             (lambda ()
                               (let ((entries (%iv-repo-entries view)))
                                 (when entries
                                   (setf (%iv-repo-index view) (mod (1+ (%iv-repo-index view)) (length entries)))
                                   (let ((pair (nth (%iv-repo-index view) entries)))
                                     (setf (ui-label-text (%iv-repo-btn view)) (format nil "Repo: ~A" (car pair)))
                                     (insight-view-load-repo view (cdr pair) :provider (%iv-provider view))))))
                             :id :insight-repo-btn
                             :hint "Cycle discovered repositories (or zoom out to ~/Repos)"))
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
           (tests-btn (ui-btn "Tests: ON"
                              (lambda ()
                                (setf (insight-map-show-tests-p map) (not (insight-map-show-tests-p map))
                                      (ui-label-text (%iv-tests-btn view))
                                      (if (insight-map-show-tests-p map) "Tests: ON" "Tests: OFF"))
                                (when (insight-view-graph view)
                                  (compute-architecture-layout (insight-view-graph view)
                                                               :show-tests-p (insight-map-show-tests-p map))
                                  (%rebuild-2d-blueprint-layout map)
                                  (insight-map-invalidate map))
                                (%iv-sync-subbar-latches view))
                              :id :insight-tests-btn
                              :hint "Toggle Test Suites visibility"))
           (flow-btn (ui-btn "Sub Flow: OFF"
                             (lambda ()
                               (setf (insight-map-show-flow-p map) (not (insight-map-show-flow-p map))
                                     (ui-label-text (%iv-flow-btn view))
                                     (if (insight-map-show-flow-p map) "Sub Flow: ON" "Sub Flow: OFF"))
                               (%iv-sync-subbar-latches view)
                               (insight-map-invalidate map))
                             :id :insight-flow-btn
                             :hint "Toggle background inter-subsystem flow arcs"))
           ;; Lens 2: What Changed buttons
           (chg-7d-btn (ui-btn "Last 7d" (lambda () (insight-view-set-diff-slice view :all))
                               :id :insight-chg-7d :hint "Highlight all files touched in the last 7 days"))
           (chg-5-btn (ui-btn "Last 5 Commits" (lambda () (insight-view-set-diff-slice view :recent-5))
                              :id :insight-chg-5 :hint "Highlight files touched in the last 5 commits"))
           (chg-12-btn (ui-btn "Last 12 Commits" (lambda () (insight-view-set-diff-slice view :recent-12))
                               :id :insight-chg-12 :hint "Highlight files touched in the last 12 commits"))
           (chg-pick-btn (ui-btn "Pick Commit"
                                 (lambda ()
                                   (let* ((g (insight-view-graph view))
                                          (cs (and g (insight-graph-recent-commits g))))
                                     (when cs
                                       (let* ((nxt (mod (1+ (%iv-commit-pick-index view)) (min 12 (length cs))))
                                              (c (nth nxt cs)))
                                         (setf (%iv-commit-pick-index view) nxt)
                                         (insight-view-set-diff-slice view (insight-commit-hash c))
                                         (setf (ui-label-text (%iv-status-lbl view))
                                               (format nil "Commit ~A (~A): ~A"
                                                       (insight-commit-hash c)
                                                       (insight-commit-age c)
                                                       (insight-commit-subject c)))))))
                                 :id :insight-chg-pick
                                 :hint "Cycle recent commits to isolate single-commit blast radius"))
           ;; Lens 3: Health & Drift buttons
           (hlt-all-btn (ui-btn "All Issues"
                                (lambda () (setf (insight-map-health-filter map) :all)
                                           (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                :id :insight-hlt-all))
           (hlt-mono-btn (ui-btn "Monoliths"
                                 (lambda () (setf (insight-map-health-filter map) :monoliths)
                                            (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                 :id :insight-hlt-mono))
           (hlt-cyc-btn (ui-btn "Cycles"
                                (lambda () (setf (insight-map-health-filter map) :cycles)
                                           (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                :id :insight-hlt-cyc))
           (hlt-leak-btn (ui-btn "Leaks"
                                 (lambda () (setf (insight-map-health-filter map) :leaks)
                                            (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                 :id :insight-hlt-leak))
           (hlt-undoc-btn (ui-btn "Undoc"
                                  (lambda () (setf (insight-map-health-filter map) :undoc)
                                             (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                  :id :insight-hlt-undoc))
           ;; Lens 4: Live Image buttons
           (liv-all-btn (ui-btn "All Loaded"
                                (lambda () (setf (insight-map-live-filter map) :all)
                                           (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                :id :insight-liv-all))
           (liv-drift-btn (ui-btn "Drift Only"
                                  (lambda () (setf (insight-map-live-filter map) :drift)
                                             (%iv-sync-subbar-latches view) (insight-map-invalidate map))
                                  :id :insight-liv-drift))
           (sub-deck (make-instance 'ui-deck :id :insight-sub-deck
                                    :children
                                    (list
                                     (ui-row :padding 0 :gap 4 tests-btn flow-btn repo-btn provider-btn)
                                     (ui-row :padding 0 :gap 4 chg-7d-btn chg-5-btn chg-12-btn chg-pick-btn)
                                     (ui-row :padding 0 :gap 4 hlt-all-btn hlt-mono-btn hlt-cyc-btn hlt-leak-btn hlt-undoc-btn)
                                     (ui-row :padding 0 :gap 4 liv-all-btn liv-drift-btn))))
           ;; Breadcrumb + Semantic Zoom strip
           (repos-btn (ui-btn "~/Repos"
                              (lambda ()
                                (insight-view-set-page view :map)
                                (insight-map-zoom-to-workspace map))
                              :id :insight-repos-root-btn
                              :hint "Zoom all the way out to ~/Repos workspace overview"))
           (crumb-lbl (make-instance 'ui-label :id :insight-crumb :font :mono-small :color-role :muted
                                     :shrink-p t :weight 1 :text "> generix"))
           (zoom-stage-badge (make-instance 'ui-badge :id :insight-zoom-stage :text "SUBSYSTEM CARDS"
                                            :surface :sunken-well :color-role :warn))
           (zoom-pct-lbl (make-instance 'ui-label :id :insight-zoom-pct :font :mono-small :text "100%"))
           (zout-btn (ui-btn "-" (lambda () (%zoom-at-point map 0.78f0 (floor (max 1 (ui-w map)) 2) (floor (max 1 (ui-h map)) 2)))
                             :id :insight-zoom-out :hint "Zoom out (keep zooming out to ~/Repos)"))
           (fit-btn (ui-btn "Fit" (lambda () (insight-map-fit map))
                            :id :insight-fit-btn :hint "Fit active repository (F)"))
           (zin-btn (ui-btn "+" (lambda () (%zoom-at-point map 1.28f0 (floor (max 1 (ui-w map)) 2) (floor (max 1 (ui-h map)) 2)))
                            :id :insight-zoom-in :hint "Zoom in (Subsystems -> Files -> Symbols)"))
           (status-lbl (make-instance 'ui-label :id :insight-status :font :mono-small :color-role :muted
                                      :shrink-p t :weight 1 :text "Ready. Scroll wheel to zoom ~/Repos <-> Subsystems <-> Files <-> Symbols."))
           (banner-lbl (make-instance 'ui-label :id :insight-banner :font :mono-small :color-role :accent
                                      :shrink-p t :text ""))
           ;; 3-Column Focus View tables
           (focus-title (make-instance 'ui-label :id :insight-focus-title :font :ui-bold :text "FOCUS"))
           (focus-in (make-instance 'ui-table :id :insight-focus-in :fit-viewport-p t :weight 1 :focusable-p t
                                    :headers '("Caller" "Edge" "LOC") :column-weights '(4 1 1)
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
                                     :headers '("Dependency" "Edge" "LOC") :column-weights '(4 1 1)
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
                                                    (insight-view-set-page view :map)
                                                    (insight-view-select-module view (aref ids idx))
                                                    (insight-map-zoom-to-module map (aref ids idx) :detail-p nil))))))
           ;; Slide-In Narrative Inspector controls
           (insp-title (make-instance 'ui-label :id :insight-insp-title :font :ui-bold :text "Narrative Inspector"))
           (insp-sub (make-instance 'ui-wrapped-label :id :insight-insp-sub :font :mono-small :color-role :muted :text ""))
           (insp-live-badge (make-instance 'ui-badge :id :insight-insp-live :text "DISK" :surface :pill :color-role :ok))
           (insp-narrative (make-instance 'ui-wrapped-label :id :insight-insp-narrative :font :ui-small :text ""))
           (insp-callers-btn (ui-btn "< Callers (0)"
                                     (lambda ()
                                       (setf (insight-map-trace-callers-p map) (not (insight-map-trace-callers-p map)))
                                       (insight-map-invalidate map)
                                       (%iv-refresh-inspector view))
                                     :id :insight-trace-callers
                                     :hint "Toggle incoming caller arcs (cyan)"))
           (insp-deps-btn (ui-btn "Deps (0) >"
                                  (lambda ()
                                    (setf (insight-map-trace-deps-p map) (not (insight-map-trace-deps-p map)))
                                    (insight-map-invalidate map)
                                    (%iv-refresh-inspector view))
                                  :id :insight-trace-deps
                                  :hint "Toggle outgoing dependency arcs (amber)"))
           (insp-nav-btn (ui-btn "Zoom Into Files >"
                                 (lambda ()
                                   (let ((k (insight-map-selected-kind map))
                                         (id (insight-map-selected-id map)))
                                     (case k
                                       (:repo
                                        (let ((rc (%iv-find-repo-card view id)))
                                          (when rc (insight-view-load-repo view (insight-repo-card-path rc) :provider :local-git))))
                                       (:subsystem (insight-map-zoom-to-subsystem map id))
                                       (:module (insight-map-zoom-to-module map id :detail-p t)))))
                                 :id :insight-insp-nav))
           (insp-code-btn (ui-btn "Jump to Code"
                                  (lambda ()
                                    (let ((k (insight-map-selected-kind map))
                                          (id (insight-map-selected-id map)))
                                      (case k
                                        (:repo (insight-map-zoom-to-workspace map))
                                        (:subsystem (insight-view-set-page view :focus))
                                        (:module (%iv-jump-to-module view id 1)))))
                                  :id :insight-insp-code))
           (insp-metrics (make-instance 'ui-wrapped-label :id :insight-insp-metrics :font :mono-small :text ""))
           (insp-doc (make-instance 'ui-wrapped-label :id :insight-insp-doc :font :ui-small :text ""))
           (insp-agy-btn (ui-btn "Explain in agy (SIDE2)"
                                 (lambda ()
                                   (let* ((g (insight-view-graph view))
                                          (k (insight-map-selected-kind map))
                                          (id (insight-map-selected-id map))
                                          (obj (case k
                                                 (:repo (%iv-find-repo-card view id))
                                                 (:subsystem (and g (find-insight-subsystem g id)))
                                                 (:module (and g (find-insight-module g id))))))
                                     (when obj
                                       (let ((res (summarize-target
                                                   k obj :graph g :lens (insight-view-lens view)
                                                         :target (%iv-summarizer-id view)
                                                         :on-complete (lambda (r) (%iv-push-result view (list :summary r))))))
                                         (when (getf res :message)
                                           (setf (ui-label-text (%iv-status-lbl view)) (getf res :message)))
                                         (%iv-refresh-inspector view)))))
                                 :id :insight-run-summarize
                                 :primary t
                                 :hint "Launch fresh side2d agy session primed with deterministic IR packet"))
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
                                    :hint "Cycle pluggable Agent Summarize target"))
           (insp-sum-status (make-instance 'ui-label :id :insight-sum-status :font :mono-small :color-role :muted :text ""))
           (insp-sum-lbl (make-instance 'ui-wrapped-label :id :insight-sum-lbl :font :ui-small :text ""))
           (insp-pkt-lbl (make-instance 'ui-wrapped-label :id :insight-pkt-lbl :font :mono-small :color-role :accent :text ""))
           (insp-commits (make-instance 'ui-wrapped-label :id :insight-commits :font :mono-small :color-role :muted :text ""))
           (insp-submods (make-instance 'ui-table :id :insight-insp-submods :fit-viewport-p t :min-h 140 :focusable-p t
                                        :headers '("Item" "Info") :column-weights '(3 1)
                                        :action (lambda (n)
                                                  (let* ((idx (ui-value n))
                                                         (ids (%iv-insp-submods-ids view))
                                                         (k (insight-map-selected-kind map)))
                                                    (when (and (integerp idx) (>= idx 0) (< idx (length ids)))
                                                      (cond
                                                        ((eq k :subsystem)
                                                         (let ((mid (aref ids idx)))
                                                           (insight-view-select-module view mid)
                                                           (insight-map-zoom-to-module map mid :detail-p nil)))
                                                        ((eq k :module)
                                                         (%iv-jump-to-module view (insight-map-selected-id map)
                                                                             (aref ids idx)))))))))
           (deck (make-instance 'ui-deck :id :insight-deck :weight 1
                                :children
                                (list
                                 ;; Page 0: Blueprint / Semantic Zoom Map
                                 (ui-col :padding 0 :gap 2
                                   (ui-toolbar :padding 2
                                     repos-btn crumb-lbl zoom-stage-badge zout-btn zoom-pct-lbl fit-btn zin-btn)
                                   banner-lbl
                                   map)
                                 ;; Page 1: 3-Column Focus View
                                 (ui-col :padding 6 :gap 6
                                   (ui-row :padding 0 :gap 8
                                     focus-title
                                     (ui-btn "Back to Blueprint (Tab)" (lambda () (insight-view-set-page view :map))))
                                   (ui-row :padding 0 :gap 6 :weight 1
                                     (make-instance 'ui-section-card :title "Callers (Upstream)" :weight 1 :well-body-p t
                                                    :children (list focus-in))
                                     (make-instance 'ui-section-card :title "Top-Level Forms (Click to Jump)" :weight 1 :well-body-p t
                                                    :children (list focus-syms))
                                     (make-instance 'ui-section-card :title "Dependencies (Downstream)" :weight 1 :well-body-p t
                                                    :children (list focus-out))))
                                 ;; Page 2: Drift & Hotspot Ledger
                                 (ui-col :padding 6 :gap 4
                                   (ui-toolbar :padding 0
                                     (ui-btn "All" (lambda () (setf (%iv-ledger-filter view) :all) (%iv-refresh-ledger view)))
                                     (ui-btn "Hot Churn" (lambda () (setf (%iv-ledger-filter view) :hot) (%iv-refresh-ledger view)))
                                     (ui-btn "Live Drift" (lambda () (setf (%iv-ledger-filter view) :drift) (%iv-refresh-ledger view)))
                                     (ui-btn "Cycles/Leaks" (lambda () (setf (%iv-ledger-filter view) :cycles) (%iv-refresh-ledger view)))
                                     (ui-btn "Monoliths (>1.5k)" (lambda () (setf (%iv-ledger-filter view) :large) (%iv-refresh-ledger view))))
                                   (ui-scroll ledger-tbl :weight 1 :shrink-p t :auto-hide-p t :focusable-p nil)))))
           (inspector-pane
             (ui-scroll
              (ui-col :padding 8 :gap 8
                (make-instance 'ui-section-card :title "Plain-English Takeaway" :well-body-p t
                  :header-actions (list insp-live-badge
                                        (ui-btn "Close (Esc)"
                                                (lambda () (insight-view-clear-selection view))
                                                :id :insight-close-insp))
                  :children (list insp-title insp-sub insp-narrative
                                  (ui-row :padding 0 :gap 4 insp-callers-btn insp-deps-btn)
                                  (ui-row :padding 0 :gap 4 insp-nav-btn insp-code-btn)))
                (make-instance 'ui-section-card :title "Context Action - SIDE2" :well-body-p t
                  :children (list insp-agy-btn
                                  (ui-row :padding 0 :gap 4
                                    insp-target-btn
                                    (ui-btn "IR Packet"
                                            (lambda ()
                                              (setf (%iv-show-packet-p view) (not (%iv-show-packet-p view)))
                                              (%iv-refresh-inspector view))
                                            :id :insight-toggle-packet
                                            :hint "Inspect deterministic S-expression IR packet"))
                                  insp-sum-status
                                  insp-sum-lbl
                                  insp-pkt-lbl))
                (make-instance 'ui-section-card :title "Modules / Top-Level Forms" :well-body-p t
                  :children (list insp-submods))
                (make-instance 'ui-section-card :title "Metrics, Source Intent & Commits" :well-body-p t
                  :children (list insp-metrics insp-doc insp-commits)))
              :shrink-p t :auto-hide-p t :focusable-p nil))
           ;; Full-width Blueprint by default (:collapsed-p t); opens on click!
           (split (make-instance 'ui-split-pane
                                 :id :insight-split
                                 :orientation :horizontal
                                 :ratio 0.70
                                 :preserve-ratio-p t
                                 :collapse-side :second
                                 :collapsed-p t
                                 :hide-sash-when-collapsed-p t
                                 :weight 1
                                 :children (list deck inspector-pane)))
           (toolbar (ui-col :padding 2 :gap 2
                      ;; Row 1: 4 Question Lenses + View Switch + Optional 2.5D
                      (ui-toolbar :padding 2
                        lens-bar view-bar mode25d-btn rot-btn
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
                      ;; Row 2: Contextual Sub-Bar (per-lens) + Real Swatched Color Legend
                      (ui-toolbar :padding 2
                        sub-deck legend-widget))))
      (setf (insight-view-map view) map
            (%iv-split view) split
            (%iv-deck view) deck
            (%iv-lens-bar view) lens-bar
            (%iv-sub-deck view) sub-deck
            (%iv-legend-widget view) legend-widget
            (%iv-view-bar view) view-bar
            (%iv-mode25d-btn view) mode25d-btn
            (%iv-rot-btn view) rot-btn
            (%iv-repo-btn view) repo-btn
            (%iv-provider-btn view) provider-btn
            (%iv-tests-btn view) tests-btn
            (%iv-flow-btn view) flow-btn
            (%iv-chg-7d-btn view) chg-7d-btn
            (%iv-chg-5-btn view) chg-5-btn
            (%iv-chg-12-btn view) chg-12-btn
            (%iv-chg-pick-btn view) chg-pick-btn
            (%iv-hlt-all-btn view) hlt-all-btn
            (%iv-hlt-mono-btn view) hlt-mono-btn
            (%iv-hlt-cyc-btn view) hlt-cyc-btn
            (%iv-hlt-leak-btn view) hlt-leak-btn
            (%iv-hlt-undoc-btn view) hlt-undoc-btn
            (%iv-liv-all-btn view) liv-all-btn
            (%iv-liv-drift-btn view) liv-drift-btn
            (%iv-crumb-lbl view) crumb-lbl
            (%iv-zoom-stage-badge view) zoom-stage-badge
            (%iv-zoom-pct-lbl view) zoom-pct-lbl
            (%iv-status-lbl view) status-lbl
            (%iv-banner-lbl view) banner-lbl
            (%iv-focus-in view) focus-in
            (%iv-focus-syms view) focus-syms
            (%iv-focus-out view) focus-out
            (%iv-focus-title view) focus-title
            (%iv-ledger-table view) ledger-tbl
            (%iv-insp-title view) insp-title
            (%iv-insp-sub view) insp-sub
            (%iv-insp-live-badge view) insp-live-badge
            (%iv-insp-narrative view) insp-narrative
            (%iv-insp-callers-btn view) insp-callers-btn
            (%iv-insp-deps-btn view) insp-deps-btn
            (%iv-insp-nav-btn view) insp-nav-btn
            (%iv-insp-code-btn view) insp-code-btn
            (%iv-insp-metrics view) insp-metrics
            (%iv-insp-doc view) insp-doc
            (%iv-insp-agy-btn view) insp-agy-btn
            (%iv-insp-target-btn view) insp-target-btn
            (%iv-insp-summary-status view) insp-sum-status
            (%iv-insp-summary-lbl view) insp-sum-lbl
            (%iv-insp-packet-lbl view) insp-pkt-lbl
            (%iv-insp-commits-lbl view) insp-commits
            (%iv-insp-submods-table view) insp-submods)
      (%iv-sync-subbar-latches view)
      (ui-attach view toolbar)
      (ui-attach view split)
      (ui-attach view (ui-status-bar status-lbl))
      ;; Initial load (repo + ~/Repos workspace constellation)
      (let ((initial (or repo-path
                         (and local-repos (cdar local-repos))
                         (ignore-errors (namestring (asdf:system-source-directory :generix)))
                         (namestring (uiop:getcwd)))))
        (when initial
          (insight-view-load-repo view initial :provider provider :sync-p sync-p))
        (if sync-p
            (%iv-apply-workspace view (build-insight-workspace :entries local-repos))
            (generix.async:submit-async-job
             (lambda ()
               (handler-case
                   (let ((ws (build-insight-workspace :entries local-repos)))
                     (%iv-push-result view (list :workspace ws))
                     ws)
                 (serious-condition () nil)))
             :name "Code Insight scan ~/Repos workspace"
             :channel nil)))
      view)))

;;; ---------------------------------------------------------------------------
;;; 4. Standalone Application (`code-insight-app`)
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
  "2D Architectural Blueprint, 4-level semantic zoom (~/Repos to symbols), live SBCL introspection & SIDE2 agy."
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
;;; 5. Super-Workbench `:insight` Mode (Lazy Host + DETACH + 0-B Rail Badge)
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
    (ui-lbl "Code Insight - 2D Blueprint & Semantic Zoom Explorer" :font :ui-bold :weight 1)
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
  :description "Ctrl+Alt+I - 2D Blueprint, 4-level semantic zoom (~/Repos to symbols) & SIDE2 agy"
  :header-builder #'%build-insight-header
  :body-builder   #'%build-insight-body
  :on-enter       #'%enter-insight-mode
  :poll-fn        #'%insight-poll-cb)

;;; ---------------------------------------------------------------------------
;;; 6. Workbench MCP Extension Tools (wb_insight_status / focus / packet)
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
               "Inspect active Code Insight state in Super-Workbench (repo, provider, lens, zoom level, selected item, counts)."
               (generix.mcp-core:mcp-schema-obj (%jobj))
               (lambda (app args)
                 (declare (ignore args))
                 (let* ((v (%ensure-wb-insight-view app))
                        (g (and v (insight-view-graph v)))
                        (m (and v (insight-view-map v))))
                   (if g
                       (%jobj "repo" (insight-graph-repo-id g)
                              "provider" (string-downcase (symbol-name (insight-graph-provider-id g)))
                              "branch" (insight-graph-branch g)
                              "subsystems" (length (insight-graph-subsystems g))
                              "modules" (length (insight-graph-modules g))
                              "edges" (length (insight-graph-edges g))
                              "lens" (string-downcase (symbol-name (insight-view-lens v)))
                              "zoom_level" (string-downcase (symbol-name (insight-map-zoom-level m)))
                              "mode_25d" (not (null (insight-map-mode-25d-p m)))
                              "selected_kind" (and (insight-map-selected-kind m)
                                                   (string-downcase (symbol-name (insight-map-selected-kind m))))
                              "selected_module" (insight-map-selected-id m)
                              "overlay" (string-downcase (symbol-name (insight-map-overlay m)))
                              "live_redefined" (count :redefined (insight-graph-modules g) :key #'insight-module-live-state)
                              "cycles" (count-if #'insight-module-cycle-p (insight-graph-modules g)))
                       (%jobj "loaded" nil)))))
      (funcall reg-fn
               "wb_insight_focus"
               "Switch Super-Workbench to Code Insight and spotlight a module or set of changed modules (blast radius) with an optional lens/overlay and banner note."
               (generix.mcp-core:mcp-schema-obj
                (%jobj "module" (%jobj "type" "string" "description" "Relative module path to focus.")
                       "highlight" (%jobj "type" "array" "description" "Optional list of module paths to spotlight.")
                       "overlay" (%jobj "type" "string" "description" "Optional lens/overlay: structure, changed, health, live, layers, churn, coupling, docs.")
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
;;; 7. Tier 2 Package Version & Self-Check Hooks
;;; ---------------------------------------------------------------------------

(defun code-insight-package-version ()
  "Return the active Code Insight package SemVer string."
  "0.2.0")

(defun code-insight-package-self-check ()
  "Verify Code Insight v0.2 IR, 4-level semantic zoom layout, workspace cards,
providers, context-aware summarizer, and widget instantiation for Tier 2 worker checks."
  (let* ((m1 (make-insight-module :id "lisp/core.lisp" :name "core.lisp" :stem "core" :ext ".lisp"
                                  :subsystem "core" :subsystem-name "Core" :role :core :loc 400 :form-count 18))
         (m2 (make-insight-module :id "apps/app.lisp" :name "app.lisp" :stem "app" :ext ".lisp"
                                  :subsystem "apps" :subsystem-name "Apps" :role :app :loc 650 :form-count 24))
         (e1 (make-insight-edge :source "apps/app.lisp" :target "lisp/core.lisp" :kind :asd))
         (g (make-insight-graph :repo-id "self-check" :modules (list m1 m2) :edges (list e1)))
         (ws (make-insight-workspace
              :repos (list (make-insight-repo-card :id "self-check" :name "self-check"
                                                   :path "/tmp" :file-count 2 :commits-7d 1)))))
    (analyze-graph-metrics g)
    (compute-architecture-layout g :show-tests-p t)
    (compute-workspace-layout ws)
    (let ((map (make-insight-map :graph g :workspace ws)))
      (insight-map-set-graph map g)
      (list :ok (and (= (insight-module-fan-in m1) 1)
                     (= (insight-module-fan-out m2) 1)
                     (plusp (insight-module-ww m1))
                     (not (null (compute-subsystem-edges g)))
                     (not (insight-map-mode-25d-p map))
                     (null (insight-map-selected-id map))
                     (not (null (find-insight-provider :local-git)))
                     (not (null (find-insight-provider :code-search)))
                     (not (null (find-summarizer-target :side2-agy)))
                     (typep map 'ui-insight-map))
            :app :code-insight
            :version (code-insight-package-version)))))
