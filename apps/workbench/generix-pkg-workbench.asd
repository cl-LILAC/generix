(asdf:defsystem "generix-pkg-workbench"
  :description "Generix Workbench feature modules"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "workbench-notes")
               (:file "workbench-terminal")
               (:file "workbench-logs")
               (:file "workbench-shaders")
               (:file "workbench-pins")
               (:file "workbench-jump")
               (:file "workbench-meta-run")
               (:file "workbench-settings")
               (:file "workbench-marginalia")
               (:file "workbench-mcp")))
