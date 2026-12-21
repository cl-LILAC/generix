(asdf:defsystem "generix-pkg-handbook"
  :description "Generix Handbook reader and Workbench documentation panel"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "edition") (:file "article") (:file "handbook")))
