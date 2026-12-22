(asdf:defsystem "generix-pkg-lispamp"
  :description "Live-updatable LispAmp audio deck with Nyxt and MPRIS controls"
  :version "0.3.0"
  :depends-on ("generix/core" "generix/agentic" "generix/nyxt-bridge" "generix/image-studio")
  :serial t
  :components ((:file "protocol")
               (:file "artwork")
               (:file "fft")
               (:file "backends")
               (:file "meters")
               (:file "lispamp")
               (:file "scenes")
               (:file "visualizer")
               (:file "remix")
               (:file "workspace")))
