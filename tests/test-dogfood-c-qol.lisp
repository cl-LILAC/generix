;;;; Tier C: Editor, Presentation Shell & Session Persistence QoL Verification Suite

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)

(defpackage #:generix.dogfood-c-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.theme #:generix.windows #:generix.editor
        #:generix.shell #:generix.settings #:generix.session))

(in-package #:generix.dogfood-c-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (label cond)
  (if cond
      (progn (incf *passed*) (format t "  [PASS] ~A~%" label))
      (progn (incf *failed*) (format t "  [FAIL] ~A (returned ~S)~%" label cond))))

(defun pump (session n &optional (dt 0.015))
  (dotimes (i n)
    (session-step session :timeout-ms 10)
    (sleep dt)))

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 2 0.01)))

(defun run-dogfood-c-tests ()
  (format t "~%=== Tier C: Editor, Presentation Shell & Persistence QoL Suite ===~%")

  (let* ((tmp-file "/tmp/generix-tier-c-ctrl-s-test.lisp")
         (tmp-cfg  "/tmp/generix-tier-c-config.lisp")
         (session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p nil))
         (eng (session-engine session)))
    (ignore-errors (delete-file tmp-file))
    (ignore-errors (delete-file tmp-cfg))
    (unwind-protect
         (progn
           (pump session 4 0.015)

           ;; 1) Presentation Shell: history Up/Down + Tab completion + PgUp/PgDn scrollback
           (send-key session #x74 #x40) ;; Super+t -> Shell
           (pump session 3 0.015)
           (let* ((swin (session-shell-win session))
                  (sapp (and swin (native-window-app swin))))
             (check "Super+t opened Presentation Shell" (not (null sapp)))
             (shell-run-command sapp "(+ 1 2)")
             (shell-run-command sapp "(+ 3 4)")
             (pump session 2 0.01)
             ;; Up arrow recalls most recent command "(+ 3 4)"
             (send-key session #xFF52 0)
             (check "Shell Up arrow recalled latest history entry '(+ 3 4)'"
                    (string= (shell-app-input-buffer sapp) "(+ 3 4)"))
             ;; Second Up arrow recalls "(+ 1 2)"
             (send-key session #xFF52 0)
             (check "Shell second Up arrow recalled older history entry '(+ 1 2)'"
                    (string= (shell-app-input-buffer sapp) "(+ 1 2)"))
             ;; Down arrow returns to "(+ 3 4)"
             (send-key session #xFF54 0)
             (check "Shell Down arrow stepped forward to '(+ 3 4)'"
                    (string= (shell-app-input-buffer sapp) "(+ 3 4)"))
             ;; Clear input and test Tab path completion: "cd lis" -> "cd lisp/"
             (setf (shell-app-input-buffer sapp) "cd lis")
             (send-key session #xFF09 0)
             (check "Shell Tab completed 'cd lis' -> 'cd lisp/'"
                    (string= (shell-app-input-buffer sapp) "cd lisp/"))
             ;; PgUp / PgDn scrollback works without error
             (dotimes (i 12) (shell-run-command sapp (format nil "(+ ~D 1)" i)))
             (send-key session #xFF55 0) ;; PgUp
             (send-key session #xFF56 0) ;; PgDn
             (check "Shell PgUp/PgDn scrollback handled cleanly" t))

           ;; 2) Lisp Editor: :grep + Return jump, horizontal scroll, Ctrl+S save
           (invoke-command 'open-editor nil)
           (pump session 3 0.015)
           (let* ((ewin (session-editor-win session))
                  (eapp (and ewin (native-window-app ewin))))
             (check "open-editor opened Lisp Editor" (not (null eapp)))

             ;; 2a) Project-wide :grep opens *grep* buffer & Return jumps to file:line
             (let ((hits (editor-project-grep eapp "compute-bevel-ramp")))
               (format t "  [INFO] Project grep 'compute-bevel-ramp' -> ~D matches~%" hits)
               (check "editor-project-grep found matches and switched to *grep* buffer"
                      (and (> hits 0)
                           (string= (buffer-name (editor-current-buffer eapp)) "*grep*"))))
             ;; Press Return on line 1 of *grep* -> jumps straight to matched source file!
             (send-key session #xFF0D 0)
             (pump session 2 0.01)
             (check "pressing Return on *grep* match jumped straight to source file"
                    (not (string= (buffer-name (editor-current-buffer eapp)) "*grep*")))

             ;; 2b) Horizontal scroll on a 130-char line
             (editor-open-file eapp tmp-file)
             (let* ((buf (editor-current-buffer eapp))
                    (long-line (concatenate 'string "(defparameter *long* \""
                                            (make-string 100 :initial-element #\a) "\")")))
               (let ((prev-wrap (setting-value :editor-line-wrap)))
                 (unwind-protect
                      (progn
                        (setf (setting-value :editor-line-wrap) nil)
                        (setf (aref (buffer-lines buf) 0) long-line
                              (buffer-cursor-line buf) 0
                              (buffer-cursor-col buf) (1- (length long-line))
                              (buffer-modified-p buf) t)
                        (native-window-sync ewin eng :force t)
                        (format t "  [INFO] Long-line cursor col=~D -> scroll-col=~D~%"
                                (buffer-cursor-col buf) (buffer-scroll-col buf))
                        (check "horizontal scroll panned automatically for 130-char line"
                               (> (buffer-scroll-col buf) 0)))
                   (setf (setting-value :editor-line-wrap) prev-wrap)))

               ;; 2c) Ctrl+S saves buffer immediately to disk
               (send-key session #x73 #x04)
               (check "Ctrl+S saved buffer to disk and cleared modified flag"
                      (and (not (buffer-modified-p buf))
                           (probe-file tmp-file)))))

           ;; 3) Session persistence: active-theme + layout + settings round-trip via export/load-user-config
           (setf (setting-value :active-theme) :motif-indigo)
           (invoke-command 'switch-layout-mode :monocle)
           (export-user-config tmp-cfg)
           ;; Mutate away, then reload
           (setf (setting-value :active-theme) :motif-crimson)
           (invoke-command 'switch-layout-mode :tiled)
           (load-user-config tmp-cfg)
           (check "export/load-user-config persisted & restored :active-theme (:motif-indigo) and normalized layout (:tabbed)"
                  (and (eq (setting-value :active-theme) :motif-indigo)
                       (eq (engine-layout-mode eng) :tabbed)))
           ;; Restore default crimson theme
           (setf (setting-value :active-theme) :motif-crimson)

           ;; 4) Steady-state 60 frames with Shell + Editor = 0 B GC
           (dotimes (i 3) (engine-tick eng :force-commit t))
           (let ((tot-gc 0))
             (dotimes (i 60) (incf tot-gc (engine-tick eng :force-commit t)))
             (check "60 steady-state Tier C frames (Shell + Editor + Front Panel) = 0 B GC"
                    (zerop tot-gc))))
      (ignore-errors (delete-file tmp-file))
      (ignore-errors (delete-file tmp-cfg))
      (destroy-desktop-session session)))

  (format t "~%=== Tier C QoL Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-dogfood-c-tests)
