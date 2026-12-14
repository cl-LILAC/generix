;;;; Clean SBCL Stdio Launcher for Generix GBC Studio + CHROMA MCP Server.
;;;; Redirects all load/compile output to *ERROR-OUTPUT* so *STANDARD-OUTPUT*
;;;; emits exclusively valid newline-delimited JSON-RPC 2.0 frames.

(defparameter *generix-mcp-real-stdout* *standard-output*)

(eval-when (:load-toplevel :execute)
  (let ((*standard-output* *error-output*)
        (*trace-output* *error-output*))
    (require :asdf)))

(let ((*standard-output* *error-output*)
      (*trace-output* *error-output*)
      (*compile-verbose* nil)
      (*load-verbose* nil)
      (*compile-print* nil)
      (*load-print* nil))
  (let* ((script-dir (make-pathname :name nil :type nil :version nil
                                    :defaults *load-truename*))
         (repo-root (make-pathname :name nil :type nil :version nil
                                   :directory (butlast (pathname-directory script-dir))
                                   :defaults script-dir))
         (argv (let ((pos (position "--" sb-ext:*posix-argv* :test #'string=)))
                 (if pos (subseq sb-ext:*posix-argv* (1+ pos)) nil)))
         (no-chroma (member "--no-chroma" argv :test #'string=)))
    (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
    (handler-bind ((warning #'muffle-warning))
      (asdf:load-system (if no-chroma "generix/gbc-studio" "generix/chroma")))
    (let* ((pkg (find-package :generix.gbc-studio))
           (parse-fn (find-symbol "%MCP-PARSE-CLI-ARGS" pkg))
           (run-fn (find-symbol "RUN-GBC-MCP-STDIO" pkg))
           (opts (funcall parse-fn argv)))
      (sb-ext:exit
       :code (funcall run-fn
                      :rom-path (getf opts :rom-path)
                      :sym-path (getf opts :sym-path)
                      :model (getf opts :model)
                      :backend (getf opts :backend)
                      :out-stream *generix-mcp-real-stdout*)))))
