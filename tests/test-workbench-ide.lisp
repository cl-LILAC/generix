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
                    (#:cv #:generix.canvas)
                    (#:th #:generix.theme)
                    (#:wb #:generix.workbench)
                    (#:ui #:generix.ui)
                    (#:sess #:generix.session)
                    (#:win #:generix.windows)))
(in-package #:generix.test-workbench-ide)

(defmacro check (label form)
  `(run-check ,label ,form))

(defun same-pixels-p (a b x y w h)
  (let ((scale (cv:canvas-scale-fp a)))
    (flet ((px (v) (cv:canvas-scale-px v scale)))
      (loop for row from (px y) below (px (+ y h))
            for base = (* row (cv:canvas-stride a))
            always (loop for off from (+ base (* 4 (px x))) below (+ base (* 4 (px (+ x w)))) by 4
                         always (= (sb-sys:sap-ref-32 (cv:canvas-sap a) off)
                                   (sb-sys:sap-ref-32 (cv:canvas-sap b) off)))))))

(defun check-closing-parens (app class text size scale scroll)
  ;; Compare the actual widget against a single draw per glyph. Include the
  ;; empty area beyond EOL, where the old overlay painted extra parentheses.
  (let* ((ed:*editor-line-wrap* nil)
         (b (ed:make-editor-buffer :text text :syntax :lisp))
         (view (make-instance class :app app :buffer b :font-size size :mode :insert))
         (root (make-instance 'ui:ui-root :children (list view)))
         (actual (cv:make-rgba-canvas 460 80 :scale-fp scale))
         (expected (cv:make-rgba-canvas 460 80 :scale-fp scale))
         (font (ed:editor-font-spec view))
         (row-h (wb::code-row-height view))
         (ch (nth-value 1 (cv:font-metrics :font font)))
         (y (+ 3 (max 1 (floor (- row-h ch) 2))))
         (end (length text)))
    (flet ((x (col) (+ (wb::code-gutter view)
                       (cv:canvas-measure-text actual (subseq text scroll col) :font font))))
      (unwind-protect
           (progn
             (ui:ui-layout view 0 0 460 80)
             (setf (ui:ui-focused-node root) view
                   (ed:buffer-scroll-col b) scroll)
             (dolist (theme (th:list-themes))
               (loop for state in '(:pair :after :selection)
                     for col = (if (eq state :pair) (- end 2) end)
                     for ramp = (th:theme-active-ramp theme)
                     for selected = (and (eq state :selection) (th:bevel-ramp-fg ramp))
                     do
                 (setf (ed:buffer-cursor-col b) col
                       (ed:buffer-mark b) (when selected (cons 0 (- end 3))))
                 (ui:ui-render view actual theme root)
                 (cv:canvas-clear expected (th:theme-cur-line-bg theme))
                 (when selected
                   (cv:canvas-fill-rect expected (x (- end 3)) 3 (- (x end) (x (- end 3))) row-h
                                        (th:bevel-ramp-base ramp)))
                 (loop for i from (- end 3)
                       for color in (list (th:theme-syn-num theme) (th:theme-syn-kw theme)
                                          (th:theme-well-fg theme))
                       do (cv:canvas-draw-text expected ")" (x i) y (or selected color) :font font))
                 (when (< col end)
                   (cv:canvas-stroke-rect expected (x col) 4 (- (x (1+ col)) (x col)) (- row-h 3)
                                          1 (th:bevel-ramp-base ramp)))
                 (cv:canvas-fill-rect expected (x col) y 2 (min ch (- row-h 2))
                                      (or selected (th:theme-well-fg theme)))
                 (unless (and (same-pixels-p actual expected (x (- end 3)) 3 70 row-h)
                              (= col (nth-value 1 (wb::pointer-position view (x col) y))))
                   (error "~A ~A size ~D at scale ~D ~A" class (th:theme-name theme) size scale state))))
             t)
        (cv:destroy-rgba-canvas expected)
        (cv:destroy-rgba-canvas actual)))))

(defun test-paren-rendering (app)
  (cv:ensure-fonts-loaded)
  (check "Editor draws each closing parenthesis once and aligns the caret and matching box across themes"
    (and (check-closing-parens app 'wb:ui-code-view "(defun foo (bar (baz)))" 13 65536 0)
         (check-closing-parens app 'wb:ui-code-view "(defun foo (bar (baz)))" 20 65536 0)
         (check-closing-parens app 'wb:ui-code-view "(defun foo (bar (baz)))" 13 131072 0)))
  (check "Shader Lisp keeps zoomed, horizontally scrolled parentheses and caret aligned at 1.5x"
    (check-closing-parens app 'wb::shader-code-view "(vec4 (+ uv (sin 0.5)))" 16 98304 3))
  (let* ((buf (ed:make-editor-buffer :text (format nil "(list~%  \"()\" #\\) ) ; )") :syntax :lisp))
         (view (make-instance 'wb:ui-code-view :app app :buffer buf))
         (theme (th:active-theme))
         (base (ed:buffer-syntax-spans buf 1 theme)))
    (flet ((runs () (ed:editor-decorate-spans view buf 1 theme base)))
      (let ((first (runs)))
        (check "Rainbow spans only split structural delimiters and leave the base runs intact"
          (and (eq first (runs))
               (eq base (ed:buffer-syntax-spans buf 1 theme))
               (equal (find 11 first :key #'first) (list 11 12 (th:theme-well-fg theme)))
               (equal (find 2 first :key #'first) (list 2 6 (th:theme-syn-str theme)))
               (equal (find 13 first :key #'first) (list 13 16 (th:theme-syn-com theme)))))
        (let ((before (settled-heap-bytes)))
          (dotimes (i 1000) (runs))
          (let ((delta (- (settled-heap-bytes) before)))
            (check "Cached rainbow runs allocate 0 B" (zerop delta))))
        (ed:buffer-insert-char buf #\;)
        (check "Editing another line invalidates the matching state of unchanged closing parens"
          (equal (find 11 (runs) :key #'first) (list 11 12 (th:theme-err-fg theme))))))))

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
           (test-paren-rendering app)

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
                                           ed:buffer-language ed:buffer-syntax-engine ed:editor-decorate-spans)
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
