(asdf:defsystem "generix-pkg-side2"
  :description "SIDE2 Workbench terminal and chat stream recovery"
  :version "0.1.0"
  ;; The desktop already owns the client classes, native grids and open views.
  :depends-on ("generix/base")
  :serial t
  :components ((:file "side2-streams")
               (:file "side2-stream-ui")))
