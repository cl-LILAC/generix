;;;; File Browser v2 + promoted ui-breadcrumb-bar / ui-confirm-banner test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-file-browser-v2.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.file-browser-v2-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:fb #:generix.file-browser) (#:ed #:generix.editor)))
(in-package #:generix.file-browser-v2-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defun write-sample-png (path &optional (w 32) (h 32))
  (let ((rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y h)
      (dotimes (x w)
        (let ((o (* 4 (+ x (* y w)))))
          (setf (aref rgba o) (min 255 (+ 80 (* x 5)))
                (aref rgba (+ o 1)) (min 255 (+ 60 (* y 6)))
                (aref rgba (+ o 2)) (if (evenp (+ (floor x 4) (floor y 4))) 220 90)
                (aref rgba (+ o 3)) 255))))
    (generix.image:write-rgba-png path rgba w h)))

(defun write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(defun preview-tests (dir)
  (let* ((path (merge-pathnames "preview.txt" dir))
         (app (allocate-instance (find-class 'fb:file-browser-app)))
         (saves 0))
    (setf (slot-value app 'fb::status) (make-instance 'ui-label))
    (labels ((contents ()
               (with-open-file (in path :element-type '(unsigned-byte 8))
                 (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                   (read-sequence bytes in)
                   bytes)))
             (visit (bytes state)
               (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output
                                         :if-exists :supersede)
                 (write-sequence bytes out))
               (let* ((entry (fb:intern-fs-entry path))
                      (nodes (fb::build-embedded-editor-preview app entry))
                      (view (fb::preview-editor-widget app)))
                 (assert (eq state (nth-value 1 (fb:preview-file-text entry))))
                 (assert (eq (typep (first nodes) 'ui-wrapped-label) (not (eq state :complete))))
                 (assert (ed:editor-view-read-only-p view))
                 (setf (ed::editor-view-on-save view) (lambda (buf) (declare (ignore buf)) (incf saves)))
                 (ed:editor-ex-command view "w" nil nil nil)
                 (assert (equalp bytes (contents)))
                 ;; Even a client that clears the lock cannot save a prefix.
                 (setf (ed:editor-view-read-only-p view) nil)
                 view))
             (rejected (bytes state)
               (let* ((view (visit bytes state))
                      (buffer (ed:editor-view-buffer view))
                      (before saves))
                 (ed:buffer-replace-text buffer "discarded")
                 (ed:editor-ex-command view "wq" nil nil nil)
                 (ui-handle-key view 0 #x73 4 1)
                 (check (format nil "~A preview cannot write through :wq, Ctrl+S or BUFFER-SAVE" state)
                   (and (handler-case (progn (ed:buffer-save buffer path) nil) (error () t))
                        (ed:buffer-modified-p buffer) (= before saves)
                        (search "Save failed" (ed:editor-status-message view))
                        (equalp bytes (contents)))))))
      (dolist (n '(0 65535 65536))
        (let* ((bytes (make-array n :element-type '(unsigned-byte 8) :initial-element 65))
               (view (visit bytes :complete)))
          (ed:editor-ex-command view "w" nil nil nil)
          (check (format nil "~D bytes is a complete editable file" n)
            (equalp bytes (contents)))))
      (assert (= saves 3))
      (rejected (make-array 65537 :element-type '(unsigned-byte 8) :initial-element 65) :truncated)
      (rejected (sb-ext:string-to-octets (concatenate 'string (make-string 65535 :initial-element #\a) "λ")
                                         :external-format :utf-8) :truncated)
      (rejected #(97 255 98) :lossy)
      (let* ((view (visit #(97 98) :complete))
             (buf (ed:editor-view-buffer view)))
        (ed:buffer-replace-text buf "λ")
        (let ((other (merge-pathnames "other.txt" dir)))
          (dolist (command '("w" "write" "wq"))
            (ed:editor-ex-command view command (namestring other) nil nil)
            (check (format nil "Embedded :~A <path> leaves both files alone" command)
              (and (ed:buffer-modified-p buf) (= saves 3) (not (probe-file other))
                   (equal "ab" (uiop:read-file-string path))
                   (search "Save As" (ed:editor-status-message view))))))
        (ed:editor-ex-command view "write" nil nil nil)
        (ed:buffer-replace-text buf "ab")
        (ui-handle-key view 0 #x73 4 1)
        (check "Consecutive writes recheck the last saved UTF-8 bytes"
          (and (= saves 5) (equal "ab" (uiop:read-file-string path))))
        (write-text path "cd")
        (ed:buffer-replace-text buf "ef")
        (ed:editor-ex-command view "w" nil nil nil)
        (check "A same-size external edit survives and local work remains dirty"
          (and (= saves 5) (ed:buffer-modified-p buf)
               (equal "ef" (ed:buffer-text buf)) (equal "cd" (uiop:read-file-string path))))
        (delete-file path)))))

(defun unit-tests (dir)
  ;; 1. Promoted ui-confirm-banner tests
  (let* ((got nil)
         (banner (make-instance 'ui-confirm-banner)))
    (banner-open banner "Create:" :input-p t :initial-text "demo" :confirm-label "Go"
                 :on-confirm (lambda (txt) (setf got txt)))
    (check "ui-confirm-banner opens with prefilled input text"
      (and (ui-visible-p banner) (string= "demo" (ui-value (banner-input banner)))))
    (generix.ui::banner-trigger-confirm banner)
    (check "ui-confirm-banner confirm delivers text and hides"
      (and (string= "demo" got) (not (ui-visible-p banner)))))
  ;; 2. Local file operations
  (let* ((sub (fb:fs-mkdir dir "workspace"))
         (src-path (merge-pathnames "hello.lisp" (fb:entry-path sub))))
    (write-text src-path "(defun greet () :generix)")
    (let* ((e (fb:intern-fs-entry src-path))
           (renamed (fb:fs-rename e "greet.lisp"))
           (copied (fb:fs-copy-entry renamed (fb:entry-path sub))))
      (check "fs-mkdir, fs-rename, and fs-copy-entry (with unique suffix) work cleanly"
        (and (typep sub 'fb:fs-directory)
             (string= "greet.lisp" (fb:entry-name renamed))
             (string= "greet-copy1.lisp" (fb:entry-name copied))
             (probe-file (fb:entry-path copied))))
      (fb:fs-delete-entry copied)
      (check "fs-delete-entry removes target file" (not (probe-file (fb:entry-path copied))))
      (check "Invalid filenames and root deletion are rejected"
        (and (handler-case (progn (fb:fs-mkdir dir "bad/name") nil) (error () t))
             (handler-case (progn (fb:fs-delete-entry (fb:intern-fs-entry "/")) nil) (error () t))))
      ;; 3. Safe Lisp predicate filtering
      (check "Safe Lisp predicate filter matches typed fields and size"
        (and (fb:entry-matches-filter-p renamed "(and lisp-p (> size 10))")
             (not (fb:entry-matches-filter-p sub "(and lisp-p)"))
             (fb:entry-matches-filter-p sub "(and dir-p)")
             (fb:entry-matches-filter-p renamed "(and marked-p)" t)
             (not (fb:entry-matches-filter-p renamed "(and marked-p)" nil))))
      (check "Lisp file filter blocks reader dispatch macros safely"
        (multiple-value-bind (pred note) (fb:compile-file-filter "(#.(error \"boom\"))")
          (and (functionp pred) (stringp note) (funcall pred renamed nil)))))))

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun compositor-tests (s dir)
  (write-text (merge-pathnames "engine.lisp" dir)
              "(in-package #:generix)~%(defun pulse ()~%  (format nil \"Generix File Browser v2\"))~%")
  (write-text (merge-pathnames "README.md" dir) "# Demo Folder~%Notes for preview.~%")
  (write-text (merge-pathnames ".env-sample" dir) "DEMO=1~%")
  (write-sample-png (merge-pathnames "sprite-sheet.png" dir) 32 32)
  (let* ((win (invoke-command 'fb:open-file-browser nil))
         (app (native-window-app win))
         (eng (session-engine s)))
    (fb:navigate-directory app dir)
    (pump s 4)
    ;; Select PNG -> embedded shared Image Viewer panel + live Dolphin thumbnails!
    (let ((img-entry (fb:intern-fs-entry (merge-pathnames "sprite-sheet.png" dir)))
          (lisp-entry (fb:intern-fs-entry (merge-pathnames "engine.lisp" dir))))
      (fb::select-entry app img-entry)
      (fb:toggle-entry-mark app lisp-entry)
      (fb:toggle-entry-mark app img-entry)
      (pump s 6)
      (check "Dolphin Icon Grid is default and caches live PNG thumbnails on image tiles"
        (and (eq :grid (fb:browser-view-mode app))
             (find-if (lambda (tile) (and (eq (ui-object tile) img-entry)
                                          (generix.ui::tile-thumbnail tile)))
                      (ui-children (fb:browser-grid app)))))
      (check "Selecting a PNG embeds the shared Image Viewer panel (ui-image-viewport + controls)"
        (labels ((has-vp (node)
                   (or (typep node 'ui-image-viewport)
                       (and (typep node 'ui-container)
                            (some #'has-vp (ui-children node))))))
          (has-vp (fb::preview app))))
      (check "Dired marks track multiple selected entries across both grid tiles and details rows"
        (and (= 2 (length (fb:browser-marks app)))
             (find-if (lambda (r) (search "[*]" (second r))) (ui-rows (fb::browser-details-table app)))
             (find-if #'generix.ui::tile-marked-p (ui-children (fb:browser-grid app)))))
      (capture s "build/file-browser-v3-dolphin-image.png")
      ;; Toggle Grid -> List -> Grid via 'v'
      (app-handle-key app win eng 0 #x76 0 1)
      (check "Key 'v' toggles from Dolphin Icon Grid to Details List view"
        (and (eq :list (fb:browser-view-mode app))
             (ui-visible-p (fb::table-scroller app))
             (not (ui-visible-p (fb::grid-scroller app)))))
      (app-handle-key app win eng 0 #x76 0 1)
      (check "Key 'v' toggles back to Dolphin Icon Grid"
        (eq :grid (fb:browser-view-mode app)))
      ;; Batch splice marked entries into Listener!
      (fb:splice-selected-or-marked app)
      (let ((listener (session-listener-win s)))
        (check "Batch Splice sends list of marked pathnames to the Listener"
          (and listener
               (loop for val being the hash-values of
                     (generix.apps:listener-app-splice-table (native-window-app listener))
                     thereis (and (listp val) (= 2 (length val))))))
        (when listener (invoke-command 'close-window (window-entry listener))))
      ;; Copy marked entries into workspace/ subfolder
      (fb::copy-targets-to-file-clipboard app :copy)
      (fb:navigate-directory app (merge-pathnames "workspace/" dir))
      (fb::paste-from-file-clipboard app)
      (check "Dired batch Copy/Paste copies marked files into target directory"
        (and (probe-file (merge-pathnames "workspace/engine.lisp" dir))
             (probe-file (merge-pathnames "workspace/sprite-sheet.png" dir))))
      ;; Keyboard shortcuts: Backspace up, '.' hide dots
      (app-handle-key app win eng 0 #xff08 0 1) ; Backspace -> parent dir
      (check "Backspace navigates up to parent directory"
        (equal (truename dir) (fb:browser-directory app)))
      (let ((count-all (length (ui-rows (fb::browser-table app)))))
        (app-handle-key app win eng 0 #x2e 0 1) ; '.' toggle hidden
        (check "Key '.' toggles dotfile visibility"
          (< (length (ui-rows (fb::browser-table app))) count-all))
        (app-handle-key app win eng 0 #x2e 0 1)) ; restore dotfiles
      ;; Navigate to repo lisp/ -> verify embedded ui-editor-view preview + read-only guard!
      (fb:navigate-directory app (truename "lisp/"))
      (fb::select-entry app (fb:intern-fs-entry (truename "lisp/image-codec.lisp")))
      (fb:pin-current-directory app)
      (pump s 6)
      (check "Selecting a Lisp file embeds a real read-only ui-editor-view with syntax buffer"
        (let ((ed (fb::preview-editor-widget app)))
          (and (typep ed 'generix.editor:ui-editor-view)
               (generix.editor:editor-view-read-only-p ed)
               (eq :lisp (generix.editor:buffer-syntax (generix.editor:editor-view-buffer ed))))))
      (capture s "build/file-browser-v3-dolphin-editor.png")
      ;; Strict 0 B idle allocation gate
      (generix.notifications:dismiss-notification :all)
      (sb-ext:gc :full t)
      (pump s 12)
      (dotimes (i 60) (session-step s :timeout-ms 0))
      (let* ((root (ui-app-root app))
             (paints-before (ui-paint-count root))
             (bytes-before (sb-ext:get-bytes-consed)))
        (dotimes (i 4096) (session-step s :timeout-ms 0))
        (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
          (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
          (check "4096 idle session steps allocate 0 B with 0 repaints"
            (and (zerop bytes) (= paints-before (ui-paint-count root)))))))))

(ensure-directories-exist "build/")
(with-checks ("File Browser v2")
  (with-temp-dir (dir "file-browser-v2-" :in "build/")
    (preview-tests dir)
    (unit-tests dir)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&File Browser v2 checks passed.~%")
