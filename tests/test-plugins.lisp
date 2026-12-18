;;;; Standalone extension lifecycle test. All plugin sources and ASDF systems
;;;; are generated outside the checkout. No external Notes service is needed.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(unless (find-package :generix.plugins)
  (load (truename "lisp/plugins.lisp")))

(defpackage #:generix.plugin-tests
  (:use #:cl #:generix.test-helpers #:generix.plugins #:generix.ui)
  (:local-nicknames (#:wb #:generix.workbench)))
(in-package #:generix.plugin-tests)

(defvar *badge* "2 RUN")
(defvar *painted* nil)
(defvar *visits* nil)
(defvar *unloads* 0)
(defclass painted-label (ui-label) ())
(defmethod ui-render :before ((node painted-label) canvas theme root)
  (push (ui-label-text node) *painted*))
(defun painted (text) (make-instance 'painted-label :text text))

(defun install-demo ()
  ;; Insert the extension between Editor and REPL. Ctrl+5 belongs to glish.
  (wb:define-workbench-mode :demo-ext :order 15 :label "Demo" :key-chord "Ctrl+Alt+5"
    :badge-fn (lambda (app) (declare (ignore app)) *badge*)
    :header-builder (lambda (app) (declare (ignore app)) (painted "Extension actions"))
    :body-builder (lambda (app) (declare (ignore app)) (painted "Extension workspace"))
    :on-enter (lambda (app) (declare (ignore app)) (push :enter *visits*))
    :on-leave (lambda (app) (declare (ignore app)) (push :leave *visits*)))
  (wb:define-workbench-drawer :demo-drawer :label "Demo drawer" :order 60
    :body-builder (lambda (app) (declare (ignore app)) (painted "Drawer body")))
  (wb:register-note-source :demo-notes :label "Plugin pages"
    :list-fn (lambda (app) (declare (ignore app)) '(("p" "Plugin note")))
    :open-fn (lambda (app id) (declare (ignore app)) (push id *visits*)))
  (generix.bar-widgets:define-bar-widget :plugin-clock :label "Clock")
  (generix.desktop-menu:ensure-desktop-menu-item :plugin-menu :label "Plugin menu"))

(defun fixture (dir relative source)
  (let ((path (merge-pathnames relative dir)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede) (write-string source out))
    (truename path)))
(defun render-studio (app)
  (let ((root (ui-app-root app)) (canvas (generix.canvas:make-rgba-canvas 1200 780)))
    (unwind-protect
         (progn (ui-layout root 0 0 1200 780)
                (ui-render root canvas (generix.theme:active-theme) root))
      (generix.canvas:destroy-rgba-canvas canvas))))

(with-checks ("External Generix plugins")
  (with-temp-dir (dir "generix-plugins")
    (let* ((app (make-instance 'wb:workbench-app))
           (code (wb:workbench-code app))
           (before (mapcar #'wb:extension-id (wb:list-workbench-modes)))
           (drop (fixture dir "demo.lisp"
                   "(in-package :generix.plugin-tests)
                    (define-generix-plugin :demo :version \"1\" :author \"Fixture\"
                      :on-load #'install-demo :on-unload (lambda () (incf *unloads*)))"))
           (asd (fixture dir "external/h3a-asdf-fixture.asd"
                  "(asdf:defsystem \"h3a-asdf-fixture\" :components ((:file \"client\")))"))
           (broken (fixture dir "broken/plugin.lisp" "(error \"broken drop-in\")")))
      (fixture dir "external/client.lisp"
               "(generix.plugins:define-generix-plugin :asdf-demo :description \"Loaded from an ASD\")")
      (unwind-protect
           (progn
             (run-check "Discovery skips ASDF component Lisp and deduplicates search roots"
               (let ((paths (discover-generix-plugins :paths (list dir dir))))
                 (and (= 3 (length paths)) (null (set-difference (list drop asd broken) paths :test #'equal)))))
             (load-generix-plugins :paths (list dir))
             (run-check "Lisp drop-in registers a named descriptor and both contributions"
               (and (eq :loaded (plugin-status (find-generix-plugin :demo)))
                    (equal drop (plugin-path (find-generix-plugin :demo)))
                    (wb:find-workbench-mode :demo-ext) (wb:find-workbench-drawer :demo-drawer)))
             (run-check "External ASDF system compiled and loaded despite another plugin failing"
               (and (equal asd (plugin-path (find-generix-plugin :asdf-demo)))
                    (eq :loaded (plugin-status (find-generix-plugin :asdf-demo)))
                    (let ((bad (find-generix-plugin "plugin")))
                      (and (eq :failed (plugin-status bad)) (search "broken drop-in" (plugin-error bad))))))
             (run-check "Rail and drawer order published into already open Workbench"
               (and (eq :code (first before)) (eq :repl (second before))
                    (equal (mapcar #'wb:extension-id (wb:list-workbench-modes))
                           (list* :code :demo-ext (rest before)))
                    (equal "Demo  2 RUN" (ui-label-text (wb::widget app :rail-demo-ext)))
                    (find "Demo drawer" (generix.ui::tab-titles (wb::widget app :right)) :test #'equal)))
             (run-check "The extension chord selects its mode from the editor"
               (and (generix.windows:app-handle-key app nil nil 0 (char-code #\5) 12 1)
                    (eq :demo-ext (wb:workbench-mode app))))
             (wb::show-drawer app :demo-drawer)
             (render-studio app)
             (run-check "Real retained header, workspace and drawer are painted"
               (every (lambda (text) (member text *painted* :test #'equal))
                      '("Extension actions" "Extension workspace" "Drawer body")))
             (setf *badge* "3 RUN")
             (wb:workbench-sync app nil)
             (run-check "Live badge updates on sync"
               (equal "Demo  3 RUN" (ui-label-text (wb::widget app :rail-demo-ext))))
             (wb:select-mode app :code)
             (run-check "Returning to Code retains editor and invokes extension lifecycle"
               (and (eq :code (wb:workbench-mode app)) (eq code (wb:workbench-code app))
                    (equal *visits* '(:leave :enter))))
             (run-check "Note source joins the existing tree and selects its own row"
               (let* ((table (wb::widget app :note-pages))
                      (state (make-instance 'wb::notes-state)))
                 (unwind-protect
                      (progn
                        (setf (wb::notes-model app) state)
                        (wb::update-note-rows app)
                        (let ((page (caar (ui-rows table))))
                          (wb::visit-note app page)
                          (wb::toggle-note-branch table :demo-notes)
                          (and (equal "p" (first *visits*))
                               (every (lambda (id) (gethash id (wb::branch-rows table)))
                                      '(:silverbullet :switchyard :demo-notes))
                               (wb::branch-collapsed-p table :demo-notes))))
                   (setf (wb::notes-model app) nil))))
             (reload-generix-plugins :paths (list dir))
             (run-check "Reload invokes old cleanup once and keeps one mode"
               (and (= 1 *unloads*) (= 1 (count :demo-ext (wb:list-workbench-modes) :key #'wb:extension-id))))
             (load-generix-plugin-file
              (fixture dir "bad-pane.lisp"
                       "(generix.plugins:define-generix-plugin :bad-pane :on-load
                          (lambda () (generix.workbench:define-workbench-mode :bad-pane :body-builder
                            (lambda (app) (declare (ignore app)) (error \"pane exploded\")))))"))
             (wb:select-mode app :bad-pane)
             (render-studio app)
             (run-check "Throwing builder leaves a renderable pane and records its owner's error"
               (let ((bad (find-generix-plugin :bad-pane)))
                 (and (eq :failed (plugin-status bad)) (search "pane exploded" (plugin-error bad)))))
             (unload-generix-plugin :bad-pane)
             (wb:select-mode app :demo-ext)
             (unload-generix-plugin :demo)
             (run-check "Unload restores Code and removes only the plugin contributions"
               (and (= 2 *unloads*) (eq :code (wb:workbench-mode app)) (eq code (wb:workbench-code app))
                    (null (wb:find-workbench-mode :demo-ext)) (null (wb:find-workbench-drawer :demo-drawer))
                    (null (wb::widget app :rail-demo-ext))
                    (null (wb:list-note-sources)) (null (generix.bar-widgets:find-bar-widget :plugin-clock))
                    (null (generix.desktop-menu:find-desktop-menu-item :plugin-menu))))
             (define-generix-plugin :bad-init :on-load
               (lambda ()
                 (wb:define-workbench-drawer :half-installed)
                 (error "initialization failed")))
             (run-check "A failed initializer rolls back partial contributions"
               (and (equal "initialization failed" (plugin-error (find-generix-plugin :bad-init)))
                    (null (wb:find-workbench-drawer :half-installed))))
             (define-generix-plugin :declarative
               :modes '((:shortcut :label "Shortcut" :order 72))
               :drawers '((:shortcut :label "Shortcut drawer")))
             (run-check "Declarative mode and drawer specs have independent namespaces"
               (and (wb:find-workbench-mode :shortcut) (wb:find-workbench-drawer :shortcut)
                    (unload-generix-plugin :declarative)
                    (null (wb:find-workbench-mode :shortcut)) (null (wb:find-workbench-drawer :shortcut))))
             (define-generix-plugin :bad-cleanup :on-unload (lambda () (error "cleanup failed")))
             (unload-generix-plugin :bad-cleanup)
             (run-check "Failed unload remains inspectable"
               (equal "cleanup failed" (plugin-error (find-generix-plugin :bad-cleanup)))))
        (dolist (p (list-generix-plugins)) (unload-generix-plugin (plugin-name p)))
        (asdf:clear-system "h3a-asdf-fixture")
        (generix.windows:app-window-closing app nil)))))
