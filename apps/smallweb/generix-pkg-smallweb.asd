(asdf:defsystem "generix-pkg-smallweb"
  :description "Folio feed, small-web and Hacker News reader"
  :version "0.2.0"
  :depends-on ("generix/base" "generix/agentic" "sb-bsd-sockets")
  :serial t
  :components ((:file "protocol")
               (:file "addresses")
               (:file "feeds")
               (:file "pages")
               (:file "transport")
               (:file "library")
               (:file "reader")
               (:file "folio")
               (:module "hn" :serial t
                 :components ((:file "protocol")
                              (:file "backends")
                              (:file "store")
                              (:file "provider")
                              (:file "widgets")
                              (:file "reader")))
               (:file "package")))
