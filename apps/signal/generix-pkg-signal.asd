(asdf:defsystem "generix-pkg-signal"
  :description "Live-updatable Generix Signal station and path diagnostics"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "model")
               (:static-file "snapshot.py")
               (:file "telemetry")
               (:file "signal")))
