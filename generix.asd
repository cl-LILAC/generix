(asdf:defsystem "generix"
  :description "Symbolics-inspired dynamic Common Lisp desktop environment"
  :version "0.1.0"
  :serial t
  :components
  ((:module "lisp"
    :serial t
    :components
    ((:file "package")
     (:file "protocol")
     (:file "isolation")
     (:file "hal-abi")
     (:file "backend-fb")
     (:file "tier1")
     (:file "worker")
     (:file "canvas")
     (:file "theme")
     (:file "overlay")
     (:file "windows")
     (:file "ui-core")
     (:file "ui-widgets")
     (:file "apps")
     (:file "editor")
     (:file "shell")
     (:file "palette")
     (:file "settings")
     (:file "side2-client")
     (:file "front-panel")
     (:file "notifications")
     (:file "workbench-eval")
     (:file "workbench-tour")
     (:file "workbench")
     (:file "side2-ui")
     (:file "session")
     (:file "file-browser")
     (:file "process-inspector")))))
