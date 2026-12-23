(asdf:defsystem "generix-pkg-lispamp"
  :description "LispAmp bitmap player with YouTube Music, MPRIS, stereo meters and GLisp visuals"
  :version "0.4.1"
  :depends-on ("generix/core" "generix/agentic" "generix/nyxt-bridge" "generix/image-studio")
  :serial t
  :components ((:file "protocol")
               (:static-file "sleeves.png")
               (:file "artwork")
               (:file "fft")
               (:file "backends")
               (:file "meters")
               (:file "buttons")
               (:file "lispamp")
               (:file "faceplate")
               (:file "scenes")
               (:file "visualizer")
               (:file "remix")
               (:file "workspace")))
