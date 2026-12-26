(asdf:defsystem "generix-pkg-hardware-rack"
  :description "Generix Hardware Rack package"
  :version "0.1.1"
  :depends-on ("generix/base" "generix/displays" "generix/agentic")
  :serial t
  :components ((:file "protocol")
               (:file "backends")
               (:file "hardware-rack")))
