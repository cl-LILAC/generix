(asdf:defsystem "generix-pkg-irc"
  :description "Live-updatable Generix IRC client"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "protocol")
               (:file "client")
               (:file "state")
               (:file "irc")))
