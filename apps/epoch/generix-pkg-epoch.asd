(asdf:defsystem "generix-pkg-epoch"
  :description "Live-updatable Generix Epoch desktop, package, and OS recovery browser"
  :version "0.2.0"
  :depends-on ("generix/service-protocol")
  :serial t
  :components ((:file "model")
               (:file "herbarium")
               (:file "operations")
               (:file "graphics")
               (:file "widgets")
               (:file "views")
               (:file "epoch")))
