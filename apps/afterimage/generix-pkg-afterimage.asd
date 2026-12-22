(asdf:defsystem "generix-pkg-afterimage"
  :description "Live Afterimage audiovisual patch editor"
  :version "0.1.1"
  :depends-on ("generix/lispamp")
  :serial t
  :components ((:file "signals") (:file "audio") (:file "patch") (:file "afterimage")))
