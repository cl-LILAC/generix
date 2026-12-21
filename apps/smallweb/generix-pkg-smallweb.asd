(asdf:defsystem "generix-pkg-smallweb"
  :description "Folio feed, small-web, Hacker News, Lobsters and Lemmy reader"
  :version "0.4.0"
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
                              (:file "lemmy")
                              (:file "provider")
                              (:file "matches")
                              (:file "widgets")
                              (:file "communities")
                              (:file "reader")))
               (:file "package")))
