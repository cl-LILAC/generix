(require :asdf)

(handler-case
    (progn
      (let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
             (root (truename (merge-pathnames "../" this-dir))))
        (asdf:load-asd (merge-pathnames "generix.asd" root))
        (asdf:load-system :generix))
      (let* ((args (rest sb-ext:*posix-argv*))
             (run-fn (find-symbol "RUN-STANDALONE-SESSION" :generix.session))
             (minimal-p (member "--minimal" args :test #'string=))
             (bridge-p (member "--with-wl-bridge" args :test #'string=))
             (b-pos (position "--backend" args :test #'string=))
             (backend (when (and b-pos (< (1+ b-pos) (length args)))
                        (intern (string-upcase (nth (1+ b-pos) args)) :keyword))))
        (unless (and run-fn (fboundp run-fn))
          (error "GENERIX.SESSION:RUN-STANDALONE-SESSION is not defined"))
        (funcall run-fn :repl-port 4005 :spawn-terminal-p t
                 :minimal-p (not (null minimal-p)) :backend backend
                 :wl-bridge-p (not (null bridge-p))))
      (sb-ext:exit :code 0))
  (error (c)
    (format *error-output* "~%generix standalone fatal error: ~A~%" c)
    (ignore-errors (sb-debug:print-backtrace :stream *error-output* :count 25))
    (finish-output *error-output*)
    (ignore-errors
      (let* ((pkg (find-package :generix.session))
             (sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg)))
             (fn  (and pkg (find-symbol "DESTROY-DESKTOP-SESSION" pkg))))
        (when (and sym (boundp sym) (symbol-value sym) fn (fboundp fn))
          (funcall fn (symbol-value sym)))))
    (sb-ext:exit :code 1)))
