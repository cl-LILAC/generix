(asdf:defsystem "generix-pkg-model-lab"
  :description "Live-updatable Generix Model Lab unified local LLM, Diffusion, Director, and Voice workbench"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic" "generix/image-studio")
  :serial t
  :components ((:file "package")
               (:file "params")
               (:file "fleet")
               (:file "views")
               (:file "model-lab")))
