;;;; Live-updatable Tier 2 package definition for Generix Code Insight.
(asdf:defsystem "generix-pkg-code-insight"
  :description "Live-updatable Generix Workbench Code Insight spatial architecture & live-image explorer"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "package")
               (:file "ir")
               (:file "providers")
               (:file "summarizer")
               (:file "canvas-widget")
               (:file "workbench-mode")))
