;;;; Live-updatable Tier 2 package definition for Generix Code Insight.
(asdf:defsystem "generix-pkg-code-insight"
  :description "Live-updatable Generix Workbench Code Insight v0.2: 2D Blueprint + 4-level Semantic Zoom + Live Image Explorer"
  :version "0.2.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "package")
               (:file "ir")
               (:file "providers")
               (:file "summarizer")
               (:file "canvas-widget")
               (:file "workbench-mode")))
