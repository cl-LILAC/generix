(asdf:defsystem "generix-pkg-folio-hn"
  :description "Folio integration for Hacker News"
  :version "0.1.0"
  :depends-on ("generix/smallweb" "generix/hacker-news")
  :serial t
  :components ((:file "store")
               (:file "provider")
               (:file "reader")))
