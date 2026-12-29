(asdf:defsystem "generix-pkg-switchyard"
  :description "Live-updatable Generix Switchyard Desk & Drop package"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "switchyard-app")))
