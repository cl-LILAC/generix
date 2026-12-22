(asdf:defsystem "generix-pkg-afterimage"
  :description "Live Afterimage audiovisual patch editor"
  :version "0.7.1"
  :depends-on ("generix/lispamp")
  :serial t
  :components ((:file "signals") (:file "audio") (:file "patch")
               (:file "score") (:file "pictures") (:file "palette")
               (:file "instruments") (:file "afterimage") (:file "cables")
               (:file "library") (:file "subpatch")
               (:file "perform") (:file "projector") (:file "record")
               (:file "deck") (:file "events") (:file "media")
               (:file "desktop") (:file "connections")))
