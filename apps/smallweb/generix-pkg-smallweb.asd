(asdf:defsystem "generix-pkg-smallweb"
  :description "Folio feed, small-web, Hacker News and Lobsters reader"
  :version "0.3.0"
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
                              (:file "lobsters")
                              (:file "provider")
                              (:file "matches")
                              (:file "widgets")
                              (:file "reader")))
               (:file "package")))
