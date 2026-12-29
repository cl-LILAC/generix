(asdf:defsystem "generix-pkg-generix-tube"
  :description "Live-updatable Generix Tube: LAN YouTube companion frontend, mpv IPC player, and LispAmp audio handoff"
  :version "0.5.0"
  :depends-on ("generix/base" "generix/lispamp")
  :serial t
  :components ((:file "package")
               (:file "protocol")
               (:file "client")
               (:file "mpv-backend")
               (:file "gxbr-mpv-backend")
               (:file "tube-ui")))
