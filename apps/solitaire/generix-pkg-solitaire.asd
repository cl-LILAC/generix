(asdf:defsystem "generix-pkg-solitaire"
  :description "Klondike with the LILAC deck"
  :version "0.1.0"
  :depends-on ("generix/base")
  :serial t
  :components ((:file "klondike")
               (:file "history")
               (:static-file "lilac.png")
               (:file "deck")
               (:file "table")
               (:file "solitaire")))
