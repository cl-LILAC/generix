(asdf:defsystem "generix-pkg-afterimage"
  :description "Live Afterimage audiovisual patch editor"
  :version "0.4.0"
  :depends-on ("generix/lispamp")
  :serial t
  :components ((:file "signals") (:file "audio") (:file "patch")
               (:file "pictures") (:file "palette") (:file "afterimage")
               (:file "cables") (:file "library")))
