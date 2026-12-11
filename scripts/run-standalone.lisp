(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(generix.session:run-standalone-session :repl-port 4005 :spawn-terminal-p t)
(sb-ext:exit :code 0)
