(asdf:defsystem "generix-pkg-calendar"
  :description "Live-updatable Generix Calendar, Clock & Agenda package"
  :version "0.2.0"
  :depends-on ("generix/base" "generix/agentic")
  :serial t
  :components ((:file "ics")
               (:file "mirrors")
               (:file "calendar")))
