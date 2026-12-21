(asdf:defsystem "generix-pkg-akiba"
  :description "Live-updatable Generix Akiba Amazon Japan Browser package"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "protocol")
               (:file "backends")
               (:file "state")
               (:file "akiba")))
