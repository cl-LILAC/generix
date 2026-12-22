(asdf:defsystem "generix-pkg-mahjong"
  :description "Mahjong Solitaire with the Lisp in Bloom tile set"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "package") (:file "bloom") (:file "turtle") (:file "save")
                (:static-file "bloom.png") (:static-file "silk.png")
                (:file "table") (:file "mahjong")))
