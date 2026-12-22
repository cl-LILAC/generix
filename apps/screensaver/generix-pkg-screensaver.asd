(asdf:defsystem "generix-pkg-screensaver"
  :description "Classic screensavers and settings for Generix"
  :version "0.2.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "scenes")
               (:file "screensaver")))
