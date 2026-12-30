(asdf:defsystem "generix-pkg-garden"
  :description "The Garden, a living Japanese maple painted with GLisp"
  :version "0.2.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "package") (:file "maple") (:file "canopy") (:file "drawing")
               (:static-file "pot.png") (:static-file "atlas.png") (:static-file "veranda.png")
               (:file "wind") (:file "light") (:file "print")
               (:static-file "wildlife.png") (:file "wildlife")
               (:file "save") (:file "rustle") (:file "view") (:file "garden")))
