(asdf:defsystem "generix-pkg-relay"
  :description "Live-updatable Generix Relay phone companion package"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic" "generix/file-browser"
               "generix/image-studio" "generix/firefox-bridge"
               "generix/nyxt-bridge" "generix/lispamp")
  :serial t
  :components ((:file "policy")
               (:file "backend")
               (:file "model")
               (:file "relay")
               (:static-file "worker.lisp")
               (:static-file "alpine.png")))
