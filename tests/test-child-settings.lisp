(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;;; What a program started from the desktop inherits. An installed desktop runs
;;; with settings of its own (its SBCL core, sources, libraries and display
;;; backend), and a terminal, a launched app or a Lisp Shell command must start
;;; without them. This test makes a pretend generation whose SBCL core is not a
;;; core at all, puts the settings on itself, and starts real programs.

(defpackage #:generix.child-settings-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:term #:generix.terminal) (#:shell #:generix.shell)))
(in-package #:generix.child-settings-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun wait-for (test &key (seconds 10) (poll (constantly nil)))
  "Call POLL until TEST returns true, for at most SECONDS."
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (funcall poll)
           (let ((found (funcall test))) (when found (return found)))
           (when (> (get-internal-real-time) end) (return nil))
           (sleep 0.02)))

(defun finished-text (file)
  "FILE's text once the program writing it has ended it with a line saying done."
  (let ((text (ignore-errors (uiop:read-file-string file))))
    (and text (search "done" text) text)))

(defun names (&rest options)
  (sort (copy-list (apply #'generix.async:desktop-only-settings options)) #'string<))

(defparameter *report*
  "for n in SBCL_HOME LD_LIBRARY_PATH GLISP_DIR GENERIX_HAL_BACKEND LILAC_DESKTOP_GENERATION; do eval \"echo $n=\\${$n-none}\"; done; echo pid=$$; echo done")

(defparameter *clean-report*
  (format nil "SBCL_HOME=none~%LD_LIBRARY_PATH=none~%GLISP_DIR=none~%GENERIX_HAL_BACKEND=none~%LILAC_DESKTOP_GENERATION=gen-000~%"))

(with-checks ("Child settings")
  (let ((installed '("PATH=/usr/bin" "LILAC_GENERATION_DIR=/g/gen-7" "LILAC_DESKTOP_GENERATION=gen-7"
                     "SBCL_HOME=/g/gen-7/toolchain/lib/sbcl/" "GENERIX_DIR=/g/gen-7/"
                     "LD_LIBRARY_PATH=/g/gen-7/lib:/usr/local/lib:/usr/lib"
                     "GENERIX_HAL_BACKEND=kms" "WAYLAND_DISPLAY=wayland-0")))
    (check "An installed desktop keeps its own paths and display backend to itself"
      (equal '("GENERIX_DIR" "GENERIX_HAL_BACKEND" "LD_LIBRARY_PATH" "SBCL_HOME")
             (names :environment installed)))
    (check "A path the user set elsewhere is handed on"
      (equal '("GENERIX_DIR" "GENERIX_HAL_BACKEND" "LD_LIBRARY_PATH")
             (names :environment (substitute "SBCL_HOME=/home/me/sbcl" "SBCL_HOME=/g/gen-7/toolchain/lib/sbcl/"
                                             installed :test #'equal))))
    (check "A generation whose name only begins the same is not this one"
      (null (names :environment '("LILAC_GENERATION_DIR=/g/gen-7" "SBCL_HOME=/g/gen-70/lib"))))
    (check "A desktop run from a checkout hands its paths on"
      (null (names :environment '("SBCL_HOME=/usr/lib/sbcl" "GLISP_DIR=/src/glisp" "PATH=/usr/bin"))))
    (check "What the caller sets for the program is left alone"
      (equal '("GENERIX_DIR" "LD_LIBRARY_PATH" "SBCL_HOME")
             (names :environment installed :keep '("GENERIX_HAL_BACKEND=mock")))))

  (with-temp-dir (dir "generix-child-")
    (let* ((generation (string-right-trim "/" (sb-ext:native-namestring dir)))
           (home (format nil "~A/toolchain/lib/sbcl/" generation))
           (settings (list (cons "LILAC_GENERATION_DIR" generation)
                           (cons "LILAC_DESKTOP_GENERATION" "gen-000")
                           (cons "SBCL_HOME" home)
                           (cons "LD_LIBRARY_PATH" (format nil "~A/lib:/usr/local/lib:/usr/lib" generation))
                           (cons "GLISP_DIR" (format nil "~A/sources/glisp/" generation))
                           (cons "GENERIX_HAL_BACKEND" "kms")))
           (before (mapcar (lambda (pair) (cons (car pair) (sb-ext:posix-getenv (car pair)))) settings)))
      (flet ((file (name) (format nil "~A/~A" generation name))
             (in-terminal (argv file &rest options)
               (let ((view (make-instance 'term:ui-terminal-view)))
                 (unwind-protect
                      (let ((pid (apply #'term:terminal-spawn view argv :cwd generation options)))
                        (values (wait-for (lambda () (finished-text file))
                                          :poll (lambda () (term:terminal-poll view)))
                                pid))
                   (term:terminal-destroy view)))))
        (ensure-directories-exist home)
        (with-open-file (out (concatenate 'string home "sbcl.core") :direction :output)
          (write-line "Not a core." out))
        (unwind-protect
             (progn
               (loop for (name . value) in settings do (generix.session::%posix-setenv name value 1))
               (check "The pretend generation really stops a plain sbcl"
                 (/= 0 (nth-value 2 (uiop:run-program
                                     '("sbcl" "--noinform" "--non-interactive" "--eval" "(exit)")
                                     :ignore-error-status t :input nil))))

               (multiple-value-bind (text pid)
                   (in-terminal (list "/bin/sh" "-c" (format nil "{ ~A; } > ~A" *report* (file "terminal")))
                                (file "terminal"))
                 (check "A program in a terminal starts without the desktop's settings"
                   (eql 0 (search *clean-report* text)))
                 (check "The terminal's process is the program itself"
                   (search (format nil "pid=~D~%" pid) text)))
               (check "A plain sbcl runs in a terminal"
                 (in-terminal (list "/bin/sh" "-c"
                                    (format nil "sbcl --noinform --non-interactive --eval '(write-line \"done\")' > ~A 2>&1"
                                            (file "sbcl")))
                              (file "sbcl")))
               (check "A setting the caller gives a terminal reaches its program"
                 (search "GENERIX_HAL_BACKEND=mock"
                         (in-terminal (list "/bin/sh" "-c" (format nil "{ ~A; } > ~A" *report* (file "given")))
                                      (file "given") :extra-env '("GENERIX_HAL_BACKEND=mock"))))

               (sb-ext:run-program "/usr/bin/env"
                                   (generix.palette:build-desktop-env-args
                                    "wayland-9" nil
                                    (list "/bin/sh" "-c" (format nil "{ ~A; } > ~A" *report* (file "app")))))
               (check "A launched app starts without the desktop's settings"
                 (eql 0 (search *clean-report* (finished-text (file "app")))))

               ;; The quotes, the dollar sign and the line break must arrive as typed.
               (let ((app (make-instance 'shell:lisp-shell-app))
                     (shell:*shell-program* "/bin/sh"))
                 (shell:shell-run-command
                  app (format nil "{ ~A; echo \"it's $((40 + 2))\"; } > ~A" *report* (file "shell")))
                 (let ((text (wait-for (lambda ()
                                         (let ((text (finished-text (file "shell"))))
                                           (and text (search "it's 42" text) text)))
                                       :poll (lambda () (shell:shell-poll-output app)))))
                   (check "A Lisp Shell command starts without the desktop's settings"
                     (eql 0 (search *clean-report* text)))))

               (check "The desktop keeps its own settings"
                 (loop for (name . value) in settings
                       always (equal value (sb-ext:posix-getenv name)))))
          (loop for (name . value) in before
                do (if value
                       (generix.session::%posix-setenv name value 1)
                       (generix.session::%posix-unsetenv name))))))))
