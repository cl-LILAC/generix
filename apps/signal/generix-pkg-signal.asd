(asdf:defsystem "generix-pkg-signal"
  :description "Live-updatable Generix Signal station diagnostics, route discovery and rnsh launcher"
  :version "0.2.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "model")
               (:static-file "snapshot.py")
               (:file "telemetry")
               (:file "signal")))
