(asdf:defsystem "generix-pkg-service-manager"
  :description "Generix Service Manager package"
  :version "0.1.0"
  :depends-on ("generix/epoch")
  :serial t
  :components ((:file "service-manager")))
