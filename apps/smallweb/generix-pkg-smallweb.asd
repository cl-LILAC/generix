(asdf:defsystem "generix-pkg-smallweb"
  :description "Folio feed and small-web reader"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic" "sb-bsd-sockets")
  :serial t
  :components ((:file "protocol")
               (:file "addresses")
               (:file "feeds")
               (:file "pages")
               (:file "transport")
               (:file "library")
               (:file "reader")
               (:file "folio")))
