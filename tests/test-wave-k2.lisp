(require :asdf)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/core)
(unless (boundp 'generix.workbench::*handbook-chapters*)
  (load (asdf:system-relative-pathname :generix "apps/workbench/workbench-handbook.lisp")))

(defpackage #:generix.k2-tests
  (:use #:cl #:generix.test-helpers #:generix.ui)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)
                    (#:session #:generix.session) (#:hal #:generix.hal)))
(in-package #:generix.k2-tests)

;; Use the same pure Lisp scanout seam as test-fb-backend. No compositor,
;; native font library, real Switchyard, or user's notebook is required.
(defun with-desktop (function)
  (let* ((names '(hal:load-hal-library hal:make-c-hal-backend hal:destroy-c-hal-backend
                  generix.canvas:ensure-fonts-loaded))
         (originals (mapcar #'symbol-function names)))
    (unwind-protect
         (progn
           (setf (symbol-function 'hal:load-hal-library) #'identity
                 (symbol-function 'generix.canvas:ensure-fonts-loaded) (constantly nil)
                 (symbol-function 'hal:destroy-c-hal-backend) #'hal:backend-stop
                 (symbol-function 'hal:make-c-hal-backend)
                 (lambda (&key width height refresh-hz &allow-other-keys)
                   (generix.fb-backend:make-lisp-framebuffer-backend
                    :width width :height height :refresh-hz refresh-hz)))
           (let* ((s (session:make-workspace-session :width 1440 :height 900 :headless-p t :nested-p nil
                                                    :launch-listener-p nil :launch-inspector-p nil))
                  (session:*active-session* s))
             (unwind-protect (funcall function s) (session:destroy-desktop-session s))))
      (mapc (lambda (symbol fn) (setf (symbol-function symbol) fn)) names originals))))

(defun pump (s &optional (steps 2))
  (dotimes (i steps) (session:session-step s :timeout-ms 0)))

(defun click (node)
  (let ((x (+ (ui-x node) 3)) (y (+ (ui-y node) 4)))
    (ui-handle-pointer node :press x y 272 0)
    (ui-handle-pointer node :release x y 272 0)))

(defun amber-rows-p (win app view)
  (let* ((c (generix.windows:native-window-canvas win))
         (root (ui-app-root app)) (x (ui-draw-x view root)) (y (ui-draw-y view root)))
    (flet ((pixel (dx dy)
             (sb-sys:sap-ref-32 (generix.canvas:canvas-sap c)
               (* 4 (+ x dx (* (+ y dy) (generix.canvas:canvas-width c)))))))
      (and (> (ui-w view) 16)
           (loop for dx from 0 below (ui-w view) always (= #xFFF5B942 (pixel dx 0) (pixel dx 1)))
           (/= #xFFF5B942 (pixel 8 2))))))

(defun contains-ink-p (win app node ink)
  (let* ((canvas (generix.windows:native-window-canvas win)) (root (ui-app-root app))
         (x (ui-draw-x node root)) (y (ui-draw-y node root))
         (argb (generix.canvas::%rgba->premul-argb32 ink)))
    (loop for row from y below (+ y (ui-h node)) thereis
      (loop for col from x below (+ x (ui-w node)) thereis
        (= argb (sb-sys:sap-ref-32 (generix.canvas:canvas-sap canvas)
                                    (* 4 (+ col (* row (generix.canvas:canvas-width canvas))))))))))

(defun warning-badge-painted-p (win app badge)
  (and (eq :warn (ui-badge-color-role badge))
       (eq :sunken-well (ui-badge-surface badge))
       (contains-ink-p win app badge
                       (generix.theme:theme-semantic-fg (generix.theme:active-theme) :warn :surface :well))))

(defun editor-checks (s win app dir)
  (let ((path (merge-pathnames "example.lisp" dir)))
    (with-open-file (out path :direction :output :if-does-not-exist :create) (write-string "abc" out))
    (wb::open-document app path)
    (let ((view (wb:workbench-code app)) (badge (wb::widget app :file-status)))
      (ui-handle-key view 0 (char-code #\x) 0 1)
      (pump s)
      (run-check "Editing adds a star, warning badge and precisely two amber viewport rows"
        (and (equal "example.lisp*" (ui-label-text (wb::widget app :document-name)))
             (equal "● UNSAVED" (ui-label-text badge)) (warning-badge-painted-p win app badge)
             (amber-rows-p win app view)))
      (ui-handle-key view 0 #x73 4 1)
      (pump s)
      (run-check "Ctrl+S persists text, clears the star and edge, and paints the saved badge"
        (and (equal "xabc" (uiop:read-file-string path)) (equal "✓ SAVED" (ui-label-text badge))
             (eq :ok (ui-badge-color-role badge)) (equal "example.lisp" (ui-label-text (wb::widget app :document-name)))
             (not (amber-rows-p win app view)))))))

(defun notes-checks (s win app)
  ;; Seed the already-read model. No request is needed to open or edit a cached note.
  (let* ((state (make-instance 'wb::notes-state))
         (page (wb:make-page :id "sample" :revision "1" :kind :switchyard :title "Sample"))
         (entry (make-instance 'wb::note-entry :page page :revision "1" :content "text"))
         (badge (wb::widget app :note-status)))
    (setf (wb::notes-model app) state (wb::note-entries state) (list entry))
    (wb::update-note-rows app)
    (wb::open-entry app entry)
    (let ((view (wb::widget app :note-view)))
      (ui-handle-key view 0 (char-code #\x) 0 1)
      (pump s)
      (run-check "An unsent Switchyard edit marks its tree row, sync badge and viewport"
        (let ((row (find page (wb::page-rows (wb::widget app :note-pages)) :key #'ui-object)))
          (and (wb::entry-dirty-p entry) (equal "● Sample" (ui-label-text row))
               (equal "● UNSYNCED" (ui-badge-caption badge)) (warning-badge-painted-p win app badge)
               (contains-ink-p win app row
                               (generix.theme:theme-semantic-fg (generix.theme:active-theme) :warn
                                 :surface (if (eq page (ui-value (wb::widget app :note-pages)))
                                              :active :chrome)))
               (amber-rows-p win app view))))
      (setf (wb::entry-sending entry) (ed:buffer-revision (wb:code-buffer view)))
      (wb::update-note-status app)
      (run-check "An outstanding publish has a syncing accent badge"
        (and (equal "● SYNCING…" (ui-badge-caption badge)) (eq :accent (ui-badge-color-role badge))))
      (setf (wb::entry-sending entry) nil (wb::entry-conflict-p entry) t)
      (wb::update-note-status app)
      (run-check "A rejected revision has a conflict error badge"
        (and (equal "! CONFLICT" (ui-badge-caption badge)) (eq :err (ui-badge-color-role badge))))
      (setf (wb::entry-sending entry) (ed:buffer-revision (wb:code-buffer view))
            (wb::entry-sent-text entry) (ed:buffer-text (wb:code-buffer view)))
      (wb::finish-publish app state entry :ok (wb:make-page :kind :switchyard :id "sample" :revision "2" :title "Sample"))
      (wb::update-note-status app)
      (pump s)
      (run-check "Acknowledgement removes the tree bullet and dirty edge and shows synced"
        (and (equal "✓ SYNCED" (ui-badge-caption badge)) (eq :ok (ui-badge-color-role badge))
             (equal "Sample" (ui-label-text (find page (wb::page-rows (wb::widget app :note-pages)) :key #'ui-object)))
             (not (amber-rows-p win app view)))))))

(defun guide-checks (s app)
  (wb:select-mode app :repl)
  (let ((lines (generix.shell:shell-app-lines (wb::shell-model app))))
    (run-check "Fresh REPL introduces the runtime, executable introspection and guide links"
      (and (= 3 (length lines))
           (loop for entry across lines for expected in '(";;; Generix Live Lisp Workstation — SBCL"
                                                          ";;; Introspect live:" ";;; Click a guide link")
                 always (uiop:string-prefix-p expected (generix.shell::shell-line-raw entry)))
           (stringp (session::describe-command 'generix.protocol:switch-layout-mode))))
    (loop for id in '(:repl-handbook :repl-tour :repl-keymaps) for index in '(2 1 0) do
      (wb:select-mode app :repl) (pump s)
      (click (wb::widget app id)) (pump s)
      (run-check (format nil "~A opens its Docs page" id)
        (and (eq :docs (wb:workbench-mode app)) (= index (ui-selected-index (wb::widget app :docs-deck)))
             (or (plusp index) (eq :keymaps (wb::docs-section app))))))
    (run-check "Re-entering the REPL preserves its transcript" (= 3 (length lines))))
  (wb:open-workbench-handbook) (pump s)
  (let ((keys '(:quickstart :window-management :live-hacking :ui-toolkit :plugins :architecture)))
    (run-check "Handbook offers all six chapters in reading order"
      (equal keys (mapcar #'first (ui-rows (wb::widget app :chapters)))))
    (dolist (key keys)
      (click (find key (ui-children (wb::widget app :chapters)) :key #'ui-object))
      (pump s)
      (let ((article (wb::widget app :chapter-text)) (chapter (assoc key wb::*handbook-chapters*)))
        (run-check (second chapter)
          (and (eq key (wb::handbook-chapter app))
               (equal (second chapter) (ui-label-text (wb::widget app :chapter-title)))
               (equal (third chapter) (subseq (ui-label-text article) 0 (length (third chapter))))
               (> (length (generix.ui::wrapped-cached-lines article)) 3) (plusp (ui-h article))))))))

(defun standalone-editor-check (s dir)
  (let* ((win (session:open-editor nil)) (app (generix.windows:native-window-app win))
         (entry (generix.windows:window-entry win)))
    (ed:editor-open-file app (merge-pathnames "example.lisp" dir))
    (flet ((edge ()
             (setf (generix.windows:native-window-dirty-p win) t)
             (pump s)
             (let* ((box (find :code-viewport (generix.windows:native-window-hit-boxes win)
                               :key #'generix.canvas:presentation-box-object))
                    (x (- (generix.canvas:presentation-box-x box) (generix.tier1:surface-entry-x entry)))
                    (y (- (generix.canvas:presentation-box-y box) (generix.tier1:surface-entry-y entry)))
                    (c (generix.windows:native-window-canvas win)))
               (loop for row from y below (+ y 2) always
                 (loop for dx below (generix.canvas:presentation-box-w box) always
                   (= #xFFF5B942 (sb-sys:sap-ref-32 (generix.canvas:canvas-sap c)
                                      (* 4 (+ x dx (* row (generix.canvas:canvas-width c)))))))))))
      (ed:buffer-insert-char (ed:editor-current-buffer app) #\y)
      (run-check "Standalone editor marks the top two rows of its actual code viewport" (edge))
      (ed:buffer-save (ed:editor-current-buffer app))
      (run-check "Standalone editor clears the viewport edge after save" (not (edge))))))

(defun run-desktop-checks (dir s)
  (let* ((win (session:open-workbench nil)) (app (generix.windows:native-window-app win)))
    (setf (wb:drawer-open-p app) nil)
    (pump s)
    (run-check "Editor rail retains its :code identity and shortcut"
      (and (eq :code (wb:workbench-mode app)) (equal "Editor" (ui-label-text (wb::widget app :rail-code)))
           (equal "Ctrl+1 · Text, Lisp & source file editor" (wb:extension-description (wb:find-workbench-mode :code)))))
    (editor-checks s win app dir)
    (notes-checks s win app)
    (guide-checks s app)
    (let ((article (wb::widget app :chapter-text)) (badge (wb::widget app :note-status))
          (root (ui-app-root app)) (canvas (generix.windows:native-window-canvas win))
          (theme (generix.theme:active-theme)))
      (flet ((draw ()
               (ui-render article canvas theme root)
               (ui-render badge canvas theme root)
               (ed::paint-unsaved-edge canvas 0 0 240)))
        (dotimes (i 16) (draw))
        (let ((before (sb-ext:get-bytes-consed)))
          (dotimes (i 256) (draw))
          (let ((bytes (- (sb-ext:get-bytes-consed) before)))
            (record-check "256 steady chapter, badge and dirty-edge repaints allocate 0 B"
                          (zerop bytes) bytes)))))
    (generix.notifications:dismiss-notification :all)
    (pump s 32)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump s 256)
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (record-check "256 idle software-backed frames with the Handbook open allocate 0 B" (zerop bytes) bytes)))
    (standalone-editor-check s dir)))

(with-checks ("Wave K2")
  (let* ((package (make-package (gensym "AUDIT-") :use nil))
         (symbol (intern "MISSING-HELP" package)))
    (unwind-protect
         (progn
           (setf (symbol-function symbol) (lambda () nil))
           (export symbol package)
           (run-check "The docstring audit identifies an undocumented public function"
             (equal (list (list package symbol :function)) (wb:audit-exported-docstrings package))))
      (delete-package package)))
  (let ((missing (wb:audit-exported-docstrings '(:generix.workbench :generix.workbench-tour :generix.editor))))
    (record-check "Workbench, Tour and Editor exports have documentation" (null missing) missing))
  (with-temp-dir (dir "generix-k2-")
    (let ((wb:*notes-dir* dir) (wb:*notes-outbox-dir* (merge-pathnames "outbox/" dir))
          (wb::*notes-cache-dir* (merge-pathnames "cache/" dir))
          (wb:*notes-clock-fn* (constantly 1500))
          (wb:*switchyard-notes-provider* (lambda (&rest args) (error "Unexpected provider call ~S" args))))
      (with-desktop (lambda (s) (run-desktop-checks dir s))))))
