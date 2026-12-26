(asdf:defsystem "generix-pkg-voyager"
  :description "Voyager: native Lisp-driven WPE WebKit 2.54+ browser with vertical persistent tab groups, Reform resource diet, Spacemacs leader, and :gpu-ui link hints"
  :version "0.1.3"
  :depends-on ("generix/base" "sb-bsd-sockets" "sb-posix")
  :serial t
  :components ((:file "package")
               (:file "policy")
               (:file "session-store")
               (:file "protocol")
               (:file "hints-leader")
               (:file "integrations")
               (:file "voyager-ui")))
