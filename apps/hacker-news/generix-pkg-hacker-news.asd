(asdf:defsystem "generix-pkg-hacker-news"
  :description "Hacker News reader and shared presentations"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :serial t
  :components ((:file "protocol")
               (:file "backends")
               (:file "state")
               (:file "widgets")
               (:file "hacker-news")))
