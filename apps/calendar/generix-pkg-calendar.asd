(asdf:defsystem "generix-pkg-calendar"
  :description "Live-updatable Generix Calendar, Clock & Agenda package"
  :version "0.1.0"
  :depends-on ("generix/base" "generix/agentic")
  :serial t
  :components ((:file "ics")
               (:file "calendar")))
