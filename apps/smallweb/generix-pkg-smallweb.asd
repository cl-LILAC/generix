(asdf:defsystem "generix-pkg-smallweb"
  :description "Folio feed, small-web, Hacker News, Lobsters, Lemmy and Mastodon reader"
  :version "0.6.0"
  :depends-on ("generix/base" "generix/agentic" "sb-bsd-sockets")
  :serial t
  :components ((:file "protocol")
               (:file "addresses")
               (:file "feeds")
               (:file "gopher-art")
               (:file "pages")
               (:file "transport")
               (:file "library")
               (:file "gopher-view")
               (:file "reader")
               (:file "folio")
               (:module "hn" :serial t
                 :components ((:file "protocol")
                              (:file "backends")
                              (:file "store")
                              (:file "lobsters")
                              (:file "lemmy")
                              (:file "mastodon")
                              (:file "provider")
                              (:file "matches")
                              (:file "widgets")
                              (:file "communities")
                              (:file "timelines")
                              (:file "reader")))
               (:file "package")))
