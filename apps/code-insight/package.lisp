;;;; Package definition and settings for Generix Code Insight.

(defpackage #:generix.code-insight
  (:nicknames #:code-insight)
  (:use #:cl #:generix.protocol #:generix.theme #:generix.canvas #:generix.ui)
  (:export
   ;; Truth IR structs & accessors
   #:insight-symbol #:make-insight-symbol
   #:insight-symbol-kind #:insight-symbol-name #:insight-symbol-line
   #:insight-commit #:make-insight-commit
   #:insight-commit-hash #:insight-commit-subject #:insight-commit-age #:insight-commit-files
   #:insight-module #:make-insight-module
   #:insight-module-id #:insight-module-name #:insight-module-stem #:insight-module-ext
   #:insight-module-subsystem #:insight-module-subsystem-name #:insight-module-role
   #:insight-module-package-name #:insight-module-loc #:insight-module-bytes
   #:insight-module-form-count #:insight-module-class-count #:insight-module-method-count
   #:insight-module-symbols #:insight-module-doc
   #:insight-module-commits-7d #:insight-module-commits-30d #:insight-module-recent-commits
   #:insight-module-live-state #:insight-module-live-details
   #:insight-module-handbook-topic
   #:insight-module-fan-in #:insight-module-fan-out
   #:insight-module-cycle-p #:insight-module-boundary-warn
   #:insight-module-wx #:insight-module-wy #:insight-module-ww #:insight-module-wh
   #:insight-module-stories
   #:insight-subsystem #:make-insight-subsystem
   #:insight-subsystem-id #:insight-subsystem-name #:insight-subsystem-role
   #:insight-subsystem-loc #:insight-subsystem-file-count #:insight-subsystem-commits-7d
   #:insight-subsystem-loaded-count #:insight-subsystem-redefined-count
   #:insight-subsystem-wx #:insight-subsystem-wy #:insight-subsystem-ww #:insight-subsystem-wh
   #:insight-edge #:make-insight-edge
   #:insight-edge-source #:insight-edge-target #:insight-edge-kind
   #:insight-edge-weight #:insight-edge-cycle-p #:insight-edge-warning
   #:insight-graph #:make-insight-graph
   #:insight-graph-repo-id #:insight-graph-repo-root #:insight-graph-provider-id
   #:insight-graph-branch #:insight-graph-head-sha
   #:insight-graph-subsystems #:insight-graph-modules #:insight-graph-edges
   #:insight-graph-recent-commits
   #:insight-subsystem-edge #:make-insight-subsystem-edge
   #:insight-subsystem-edge-source #:insight-subsystem-edge-target
   #:insight-subsystem-edge-weight #:insight-subsystem-edge-cycle-p
   #:insight-subsystem-edge-warning
   #:insight-repo-card #:make-insight-repo-card
   #:insight-repo-card-id #:insight-repo-card-name #:insight-repo-card-path
   #:insight-repo-card-branch #:insight-repo-card-commits-7d
   #:insight-repo-card-file-count #:insight-repo-card-primary-lang
   #:insight-repo-card-role #:insight-repo-card-wx #:insight-repo-card-wy
   #:insight-repo-card-ww #:insight-repo-card-wh
   #:insight-workspace #:make-insight-workspace
   #:insight-workspace-root-label #:insight-workspace-repos
   #:insight-workspace-world-w #:insight-workspace-world-h
   #:find-insight-module #:find-insight-subsystem
   #:module-incoming-edges #:module-outgoing-edges
   #:compute-subsystem-edges #:subsystem-blurb
   #:analyze-graph-metrics #:compute-architecture-layout
   #:compute-workspace-layout
   #:diff-slice-module-set

   ;; Pluggable data providers (local git + live SBCL + remote code-search)
   #:*insight-providers*
   #:register-insight-provider #:find-insight-provider #:list-insight-providers
   #:build-insight-graph #:build-insight-workspace
   #:annotate-graph-from-live-sbcl
   #:*code-search-http-get-fn*
   #:code-search-base-url #:list-code-search-repos
   #:discover-local-repos

   ;; Pluggable Agent Summarize (default: new side2d agy session)
   #:*summarizer-targets* #:*summary-cache* #:*side2-spawn-fn*
   #:summary-entry #:summary-entry-text #:summary-entry-target
   #:summary-entry-sha #:summary-entry-timestamp
   #:register-summarizer-target #:find-summarizer-target #:list-summarizer-targets
   #:format-insight-ir-packet #:format-subsystem-ir-packet #:format-repo-ir-packet
   #:context-agent-action
   #:lookup-module-summary #:store-module-summary #:module-summary-status
   #:summarize-module #:summarize-target

   ;; 2D Blueprint + Continuous Semantic Zoom + optional 2.5D Elevation canvas widget
   #:ui-insight-map #:make-insight-map
   #:insight-map-graph #:insight-map-workspace #:insight-map-overlay
   #:insight-map-lens #:insight-map-mode-25d-p
   #:insight-map-selected-kind #:insight-map-selected-id
   #:insight-map-hover-kind #:insight-map-hover-id
   #:insight-map-diff-slice #:insight-map-health-filter #:insight-map-live-filter
   #:insight-map-trace-callers-p #:insight-map-trace-deps-p
   #:insight-map-rotation #:insight-map-zoom #:insight-map-zoom-level
   #:insight-map-show-tests-p #:insight-map-show-flow-p
   #:insight-map-highlight-ids #:insight-map-dirty-p
   #:insight-map-set-graph #:insight-map-set-workspace
   #:insight-map-select #:insight-map-select-item #:insight-map-clear-selection
   #:insight-map-fit #:insight-map-zoom-to-workspace
   #:insight-map-zoom-to-subsystem #:insight-map-zoom-to-module
   #:insight-map-rotate #:insight-map-center-on #:insight-map-invalidate

   ;; Super-Workbench mode, standalone app, commands & Tier 2 package hooks
   #:ui-code-insight-view #:make-code-insight-view
   #:insight-view-graph #:insight-view-workspace #:insight-view-map #:insight-view-page
   #:insight-view-lens #:insight-view-set-lens
   #:insight-view-set-page #:insight-view-select-module #:insight-view-select-item
   #:insight-view-clear-selection #:insight-view-set-overlay
   #:insight-view-set-diff-slice #:insight-view-set-mode-25d
   #:insight-view-load-repo #:insight-view-poll
   #:insight-view-rail-badge #:insight-view-mcp-focus
   #:code-insight-app #:open-code-insight #:open-workbench-insight
   #:code-insight-package-version #:code-insight-package-self-check))

(in-package #:generix.code-insight)

(define-setting :code-insight-code-search-url string "https://code.watson.lan"
  "Base URL for the pluggable remote code-search gateway (Forgejo + Zoekt REST/MCP).")

(define-setting :code-insight-summarizer-target keyword :side2-agy
  "Default pluggable Agent Summarize target (:side2-agy spawns a fresh side2d agy session).")

(define-setting :code-insight-repo-paths (or list simple-vector) nil
  "Optional extra local repository directories surfaced in Code Insight's repo picker.")
