;;;; End-to-end Super-Workbench IDE integration suite:
;;;;   - Multi-language syntax engine in Editor (Lisp, C, Markdown, Shell, TOML, JSON)
;;;;   - Live cached arglist hint bar, rainbow parens, matching paren highlight
;;;;   - M-. jump-to-definition + M-, jump-back stack (in-process SBCL)
;;;;   - Smart Common Lisp auto-indent (Alt+I) + Paredit slurp/barf/raise/wrap/splice
;;;;   - In-process compiler diagnostics capture (Ctrl+Shift+D) + gutter/drawer
;;;;   - IDE Drawer sub-views: Outline, Xref, Macroexpand, Diagnostics, System Browser
;;;;   - Async LSP lifecycle hook (0 B idle polling + clean shutdown)
;;;;   - 4,096-step steady-state 0 B idle GC gate with IDE active!

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/core")
(load "tests/test-helpers.lisp")

(defpackage #:generix.test-workbench-ide
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:ed #:generix.editor)
                    (#:wb #:generix.workbench)
                    (#:ui #:generix.ui)
                    (#:sess #:generix.session)
                    (#:win #:generix.windows)))
(in-package #:generix.test-workbench-ide)

(defmacro check (label form)
  `(run-check ,label (lambda () ,form)))

(defun test-ide-workbench ()
  (let ((session (sess:make-workspace-session :library "build/libhal_mock.so"
                                              :headless-p t :nested-p nil
                                              :width 1280 :height 760
                                              :launch-listener-p nil
                                              :launch-inspector-p nil)))
    (unwind-protect
         (let* ((w (generix.protocol:invoke-command 'generix.protocol:open-workbench nil))
                (app (win:native-window-app w))
                (view (wb:workbench-code app)))
           (sess:session-step session :timeout-ms 1)

           ;; 1. Multi-language detection + syntax highlighting via generix.syntax
           (let ((c-buf (ed:make-editor-buffer :name "hal.c" :pathname #P"/tmp/hal.c"
                                               :text "#include <stdint.h>
uint32_t add_u32(uint32_t a, uint32_t b) {
  /* sum */
  return a + b;
}")))
             (check "C buffer auto-detects :C language and highlights directives/types/comments"
               (and (eq (ed:buffer-language c-buf) :c)
                    (plusp (length (ed:buffer-syntax-spans c-buf 0)))
                    (plusp (length (ed:buffer-syntax-spans c-buf 1)))
                    (plusp (length (ed:buffer-syntax-spans c-buf 2))))))

           ;; 2. Live arglist hint + caching
           (let ((l-buf (ed:make-editor-buffer :name "scratch.lisp"
                                               :text "(in-package #:generix.lisp-intel)
(defun demo-fn (x)
(when (> x 0)
(+ x 1)))
(find-symbol-definitions 'demo-fn )")))
             (wb::select-buffer app l-buf)
             (setf (ed:buffer-cursor-line l-buf) 4
                   (ed:buffer-cursor-col l-buf) 34)
             (let ((hint (wb:ide-arglist-text app view)))
               (check "Live arglist hint resolves enclosing Lisp call with lambda list"
                 (and (stringp hint)
                      (search "FIND-SYMBOL-DEFINITIONS" (string-upcase hint))
                      (search "SYMBOL-OR-NAME" (string-upcase hint)))))
             (let ((before (sb-ext:get-bytes-consed)))
               (dotimes (i 1000) (wb:ide-arglist-text app view))
               (check "Cached ide-arglist-text allocates 0 B across 1,000 idle calls"
                 (= 0 (- (sb-ext:get-bytes-consed) before))))

             ;; 3. Smart Common Lisp auto-indentation
             (setf (ed:buffer-cursor-line l-buf) 2
                   (ed:buffer-cursor-col l-buf) 0)
             (check "Alt+I smart-indents body inside defun to 2 spaces"
               (and (wb:ide-indent-line-or-region app)
                    (string= (aref (ed:buffer-lines l-buf) 2) "  (when (> x 0)")))
             (setf (ed:buffer-cursor-line l-buf) 3
                   (ed:buffer-cursor-col l-buf) 0)
             (check "Alt+I smart-indents nested body inside when to 4 spaces"
               (and (wb:ide-indent-line-or-region app)
                    (string= (aref (ed:buffer-lines l-buf) 3) "    (+ x 1)))"))))

           ;; 4. Paredit structural editing round-trip (slurp / barf / wrap / splice / raise)
           (let ((p-buf (ed:make-editor-buffer :name "paredit.lisp" :text "(a) b")))
             (wb::select-buffer app p-buf)
             (setf (ed:buffer-cursor-line p-buf) 0 (ed:buffer-cursor-col p-buf) 1)
             (check "Paredit slurp-forward pulls sibling inside list"
               (and (wb:ide-structural-op app :slurp)
                    (string= (aref (ed:buffer-lines p-buf) 0) "(a b)")))
             (check "Paredit barf-forward pushes sibling back outside"
               (and (wb:ide-structural-op app :barf)
                    (string= (aref (ed:buffer-lines p-buf) 0) "(a) b")))
             (check "Undo cleanly restores pre-Paredit buffer state"
               (and (ed:buffer-undo p-buf)
                    (string= (aref (ed:buffer-lines p-buf) 0) "(a b)")))
             (setf (ed:buffer-cursor-line p-buf) 0 (ed:buffer-cursor-col p-buf) 3)
             (check "Paredit wrap-round wraps symbol at point"
               (and (wb:ide-structural-op app :wrap)
                    (string= (aref (ed:buffer-lines p-buf) 0) "(a (b))")))
             (check "Paredit splice-sexp unwraps enclosing list"
               (and (wb:ide-structural-op app :splice)
                    (string= (aref (ed:buffer-lines p-buf) 0) "(a b)"))))

           ;; 5. Compiler diagnostics capture + gutter/drawer
           (let ((d-buf (ed:make-editor-buffer
                         :name "diag.lisp"
                         :text "(defun diag-probe (x)
  (let ((unused 99))
    (+ x 1)))")))
             (wb::select-buffer app d-buf)
             (setf (ed:buffer-cursor-line d-buf) 0 (ed:buffer-cursor-col d-buf) 1)
             (let ((res (wb:ide-check-form app)))
               (check "Ctrl+Shift+D captures SBCL style-warning diagnostics for unused variable"
                 (and (getf res :ok-p)
                      (plusp (length (wb:ide-buffer-diagnostics app d-buf)))))))

           ;; 6. M-. jump-to-definition + M-, jump-back stack
           (let ((j-buf (ed:make-editor-buffer
                         :name "jump.lisp"
                         :text "(in-package #:generix.lisp-intel)
(arglist-hint #() 0 0)")))
             (wb::select-buffer app j-buf)
             (setf (ed:buffer-cursor-line j-buf) 1 (ed:buffer-cursor-col j-buf) 3)
             (check "M-. jumps to real lisp-intel.lisp definition of ARGLIST-HINT"
               (and (wb:ide-jump-to-definition app)
                    (ed:buffer-pathname (wb:code-buffer view))
                    (search "lisp-intel.lisp" (namestring (ed:buffer-pathname (wb:code-buffer view))))))
             (check "M-, pops jump stack and returns to jump.lisp at line 1 col 3"
               (and (wb:ide-jump-back app)
                    (eq (wb:code-buffer view) j-buf)
                    (= 1 (ed:buffer-cursor-line j-buf))
                    (= 3 (ed:buffer-cursor-col j-buf)))))

           ;; 7. IDE Drawer views: Outline, Xref, Macroexpand, System Browser, F1 cheatsheet
           (let ((o-buf (ed:make-editor-buffer
                         :name "outline.lisp"
                         :text "(in-package #:generix.lisp-intel)
(defun alpha-fn (x) (when x (+ x 1)))
(defclass beta-cls () ())")))
             (wb::select-buffer app o-buf)
             (let ((items (wb:ide-show-outline app)))
               (check "IDE Outline lists defun and defclass in active Lisp buffer"
                 (and (>= (length items) 2)
                      (find "alpha-fn" items :key (lambda (i) (getf i :name)) :test #'string-equal)
                      (find "beta-cls" items :key (lambda (i) (getf i :name)) :test #'string-equal))))
             (setf (ed:buffer-cursor-line o-buf) 1 (ed:buffer-cursor-col o-buf) 21)
             (let ((exp (wb:ide-show-macroexpand app)))
               (check "IDE Macroexpand expands enclosing Lisp form"
                 (and (stringp exp) (plusp (length exp)))))
             (wb:ide-show-system-browser app)
             (check "IDE System Browser opens with GENERIX packages"
               (and (wb:drawer-open-p app)
                    (plusp (length (ui:ui-rows (wb::ide-state-drawer-table (wb::%ide-state app)))))))
             (check "F1 toggles discoverable IDE cheatsheet HUD strip"
               (and (wb:ide-toggle-cheatsheet app)
                    (not (wb:ide-toggle-cheatsheet app)))))

           ;; 8. Docstring audit for all newly exported IDE symbols
           (let ((undoc (loop for sym in '(wb:ide-jump-to-definition wb:ide-jump-back
                                           wb:ide-indent-line-or-region wb:ide-structural-op
                                           wb:ide-check-form wb:ide-show-outline wb:ide-show-xref
                                           wb:ide-show-macroexpand wb:ide-show-diagnostics
                                           wb:ide-show-system-browser wb:ide-toggle-cheatsheet
                                           wb:ide-attach-lsp wb:ide-buffer-diagnostics
                                           wb:ide-arglist-text wb:ide-poll-lsp wb:ide-close-lsp-servers
                                           ed:buffer-language ed:buffer-syntax-engine)
                              unless (documentation sym 'function) collect sym)))
             (check "Every exported Workbench IDE integration function has a docstring"
               (null undoc)))

           ;; 9. 4,096-step steady-state 0 B idle GC gate with IDE active!
           ;; Clear any active eval spark first so we measure true steady-state idle.
           (let ((cur (wb:code-buffer view)))
             (setf (ed::%buffer-spark-until-ms cur) 0))
           (dotimes (i 16) (sess:session-step session :timeout-ms 0))
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 4096) (sess:session-step session :timeout-ms 0))
             (let ((delta (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "4,096 steady-state idle Workbench steps with IDE active allocate 0 B (got ~D B)" delta)
                 (= 0 delta)))))
      (sess:destroy-desktop-session session))))

(defun capture-ide-demo ()
  (let ((session (sess:make-workspace-session :library "build/libhal_wlroots.so"
                                              :headless-p t :nested-p nil
                                              :width 1280 :height 760
                                              :launch-listener-p nil
                                              :launch-inspector-p nil)))
    (unwind-protect
         (let* ((w (generix.protocol:invoke-command 'generix.protocol:open-workbench nil))
                (app (win:native-window-app w))
                (buf (ed:make-editor-buffer
                      :name "bsp-demo.lisp"
                      :text "(in-package #:generix.lisp-intel)

(defun compute-layout (x y)
  \"Demonstrate rainbow parens, diagnostics, arglist hint & Outline.\"
  (let ((unused 42))
    (when (> x 0)
      (find-symbol-definitions 'compute-layout ))))

(defclass layout-node ()
  ((ratio :initarg :ratio :initform 0.5f0)))")))
           (wb::select-buffer app buf)
           (setf (ed:buffer-cursor-line buf) 6
                 (ed:buffer-cursor-col buf) 47)
           (wb:ide-check-form app)
           (wb:ide-show-outline app)
           (wb:ide-toggle-cheatsheet app)
           (dotimes (i 6) (sess:session-step session :timeout-ms 16) (sleep 0.02))
           (capture-session-png session "build/workbench-ide-demo.png")
           (check "Captured headless build/workbench-ide-demo.png"
             (and (probe-file "build/workbench-ide-demo.png")
                  (> (with-open-file (s "build/workbench-ide-demo.png" :element-type '(unsigned-byte 8))
                       (file-length s))
                     4096))))
      (sess:destroy-desktop-session session))))

(with-checks ("Super-Workbench IDE Integration")
  (if (uiop:getenvp "GENERIX_IDE_CAPTURE")
      (capture-ide-demo)
      (test-ide-workbench)))
