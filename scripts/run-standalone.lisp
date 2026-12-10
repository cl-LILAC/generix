(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "lisp-de.asd" root))
  (asdf:load-system :lisp-de))

(lisp-de.session:run-standalone-session :repl-port 4005 :spawn-terminal-p t)
