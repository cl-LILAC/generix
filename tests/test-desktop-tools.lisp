;;;; Run from the repository root with sbcl --non-interactive --load tests/test-desktop-tools.lisp.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(unless (find-package :generix.file-browser)
  (load "apps/file-browser/file-browser.lisp"))
(unless (find-package :generix.process-inspector)
  (load "apps/process-inspector/process-inspector.lisp"))

(defpackage #:generix.desktop-tools-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session #:generix.tier1 #:generix.hal)
  (:local-nicknames (#:fb #:generix.file-browser) (#:pi-app #:generix.process-inspector)))
(in-package #:generix.desktop-tools-tests)

(defmacro check (label &body body)
  `(progn (assert (progn ,@body) () "Failed: ~A" ,label)
          (format t "~&[PASS] ~A~%" ,label)))

(defun write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(defun file-tests (dir)
  (ensure-directories-exist (merge-pathnames "src/" dir))
  (dolist (name '("alpha.lisp" "notes.txt" "frame.png" ".hidden"))
    (write-text (merge-pathnames name dir) "(+ 20 22)"))
  (sb-posix:symlink "missing" (merge-pathnames "broken" dir))
  (sb-posix:mkfifo (merge-pathnames "pipe.txt" dir) #o600)
  (let* ((app (make-instance 'fb:file-browser-app :directory dir))
         (table (fb::browser-table app)) (tree (fb::browser-tree app))
         (field (fb::browser-filter app)) (path (merge-pathnames "alpha.lisp" dir))
         (source (fb:intern-fs-entry path)))
    (check "Directory enumeration includes dotfiles, links and special files"
      (= 7 (length (fb:browser-entries app))))
    (check "Typed, interned presentations carry filesystem metadata and typed commands"
      (and (eq source (find "alpha.lisp" (fb:browser-entries app) :key #'fb:entry-name :test #'equal))
           (eq 'fb:fs-lisp-file (present-object source))
           (find 'fb:edit-lisp-file (find-commands-for-type (present-object source)) :key #'command-name)
           (typep (fb:intern-fs-entry (merge-pathnames "frame.png" dir)) 'fb:fs-image-file)
           (typep (fb:intern-fs-entry (merge-pathnames "notes.txt" dir)) 'fb:fs-text-file)
           (string= "FIFO" (fb:entry-kind (fb:intern-fs-entry (merge-pathnames "pipe.txt" dir))))
           (= 9 (fb:entry-size source)) (= 4 (length (fb:entry-permissions source)))))
    (setf (ui-value field) "ALP")
    (generix.ui::activate (first (ui-children table)))
    (check "Filtering, retained row selection and bounded text preview"
      (and (= 1 (length (ui-rows table))) (eq source (fb:browser-selection app))
           (find "(+ 20 22)" (ui-children (fb::preview app)) :test #'equal :key #'ui-label-text)))
    (setf (ui-value field) "")
    (generix.ui::activate (find "src" (ui-children tree) :key #'ui-label-text :test #'equal))
    (check "Tree navigates into empty subdirectory" (equal (merge-pathnames "src/" dir) (fb:browser-directory app)))
    (let ((parent (find dir (ui-children (fb::crumbs app)) :test #'equal
                        :key (lambda (n) (fb:entry-path (ui-object n))))))
      (generix.ui::activate parent))
    (check "Breadcrumb restores parent directory and interned rows"
      (and (equal dir (fb:browser-directory app)) (assoc source (ui-rows table))))
    (check "Vanished directory leaves the last valid listing usable"
      (and (null (fb:navigate-directory app (merge-pathnames "gone/" dir)))
           (assoc source (ui-rows table))))))

(defun process-tests ()
  (let* ((app (make-instance 'pi-app:process-inspector-app))
         (table (pi-app::process-table app))
         (self (pi-app:read-process (sb-posix:getpid))))
    (check "Direct procfs snapshot of current SBCL PID"
      (and (eq 'pi-app:os-process (present-object self)) (plusp (pi-app:process-rss self))
           (plusp (pi-app:process-start self)) (not (minusp (pi-app:process-cpu self)))
           (find (sb-posix:getpid) (pi-app::processes app) :key #'pi-app:process-pid)))
    (ui-layout table 0 0 400 240)
    (ui-handle-pointer table :press 101 4 272 0)
    (check "Column header sorts CPU numerically"
      (and (eq :cpu (pi-app::sort-key app))
           (apply #'>= (mapcar (lambda (r) (pi-app:process-cpu (car r))) (ui-rows table)))))
    (pi-app:sort-processes app :rss)
    (check "RSS sort compares numbers" (apply #'>= (mapcar (lambda (r) (pi-app:process-rss (car r))) (ui-rows table))))
    (pi-app:sort-processes app :name)
    (check "Name sort compares case-insensitively"
      (loop for (a b) on (ui-rows table) while b always
        (not (string-lessp (pi-app:process-name (first b)) (pi-app:process-name (first a))))))
    (setf (ui-value (pi-app::process-filter-input app)) (write-to-string (sb-posix:getpid)))
    (generix.ui::activate (find (sb-posix:getpid) (ui-children table) :key (lambda (n) (pi-app:process-pid (ui-object n)))))
    (pi-app:request-sigterm app)
    (check "Current process and PID 1 are protected"
      (and (not (ui-enabled-p (pi-app::terminate-button app))) (not (pi-app::armed app))
           (not (pi-app::signal-eligible-p (pi-app:read-process 1)))))
    ;; Exercise the signal path only against this test's own disposable child.
    (let* ((child (sb-ext:run-program "/bin/sleep" '("30") :wait nil))
           (pid (sb-ext:process-pid child)))
      (unwind-protect
           (progn
             (setf (ui-value (pi-app::process-filter-input app)) (write-to-string pid))
             (pi-app:refresh-processes app)
             (let ((row (find pid (ui-children table) :key (lambda (n) (pi-app:process-pid (ui-object n))))))
               (generix.ui::activate row)
               (pi-app:request-sigterm app)
               (check "First SIGTERM arms a PID-specific confirmation"
                 (and (sb-ext:process-alive-p child) (eq (ui-object row) (pi-app::armed app))))
               (pi-app:refresh-processes app)
               (check "Refresh disarms the confirmation" (not (pi-app::armed app)))
               (let ((stale (pi-app:read-process pid)))
                 (incf (slot-value stale 'pi-app::start))
                 (check "Start-time mismatch refuses a stale PID before signaling"
                   (and (handler-case (progn (pi-app::terminate-selected-process stale) nil)
                          (error () t)) (sb-ext:process-alive-p child))))
               (pi-app:request-sigterm app) (pi-app:request-sigterm app)
               (sb-ext:with-timeout 3 (sb-ext:process-wait child))
               (check "Confirmed SIGTERM reaches only the test-owned child"
                 (and (eq :signaled (sb-ext:process-status child)) (= sb-posix:sigterm (sb-ext:process-exit-code child))))))
        (when (sb-ext:process-alive-p child) (sb-ext:process-kill child sb-posix:sigterm))
        (sb-ext:process-close child)))))

(defun service-tests (dir)
  (let ((path (namestring (merge-pathnames "control.sock" dir)))
        (server (make-instance 'sb-bsd-sockets:local-socket :type :stream))
        (record '(:name :console :command ("/bin/getty") :dependencies (:mounts) :autostart t
                  :state :running :pid 88 :cgroup "/sys/fs/cgroup/cl-init/console" :cgroup-stats nil
                  :restart-policy :on-failure :restart-count 2 :max-restarts 5 :exit-status nil
                  :description "Console service" :last-fault nil)))
    (check "Absent supervisor produces a read-only empty view"
      (multiple-value-bind (rows status) (pi-app:read-init-services path)
        (and (null rows) (search "No lilac-init" status))))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind server path)
           (sb-bsd-sockets:socket-listen server 1)
           (flet ((serve (pid1-p)
                    (let ((client (sb-bsd-sockets:socket-accept server)))
                      (unwind-protect
                           (let ((io (sb-bsd-sockets:socket-make-stream client :input t :output t :element-type 'character))
                                 (*read-eval* nil) (*print-pretty* nil))
                             (loop for op in (if pid1-p '(:ping :list-services) '(:ping)) for id from 1
                                   for request = (read-from-string (read-line io)) do
                                     (assert (equal request (list :id id :op op :args nil)))
                                     (format io "~S~%" (list :id id :ok t :result
                                           (if (eq op :ping)
                                               (list :pong t :protocol-version 0 :pid (if pid1-p 1 42) :pid1-p pid1-p)
                                               (list record))))
                                     (finish-output io)))
                        (sb-bsd-sockets:socket-close client)))))
             (let ((thread (sb-thread:make-thread (lambda () (serve nil)))))
               (multiple-value-bind (rows status) (pi-app:read-init-services path)
                 (check "A non-PID-1 supervisor never supplies live system service rows"
                   (and (null rows) (search "No lilac-init PID 1" status))))
               (sb-thread:join-thread thread :timeout 2 :default nil))
             (let* ((app (make-instance 'pi-app:process-inspector-app :service-reader
                                        (lambda () (pi-app:read-init-services path))))
                    (thread (sb-thread:make-thread (lambda () (serve t)))))
               (setf (ui-selected-index (first (ui-children (ui-app-root app)))) 1)
               (sb-thread:join-thread thread :timeout 2 :default nil)
               (let* ((row (first (ui-rows (pi-app::service-table app)))) (obj (first row))
                      (body (make-instance 'generix.apps::item-list)))
                 (check "Services tab consumes the v0 PID 1 handshake and exact service plist"
                   (and (typep obj 'pi-app:init-service) (equal record (pi-app:service-properties obj))
                        (equal (rest row) '(:console :running 88 2))))
                 (inspect-object obj body)
                 (check "Service inspection retains restart policy and dependencies"
                   (find-if (lambda (n) (search "DEPENDENCIES" (ui-label-text n))) (ui-children body)))))))
      (sb-bsd-sockets:socket-close server))))


(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun click-node (s win node button &optional (mods 0))
  (pump s)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win))
         (x (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) 5))
         (y (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) 7))
         (backend (session-backend s)))
    (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0))
    (pump s)
    (hal-inject-pointer-button backend button 1 mods)
    (pump s)
    (hal-inject-pointer-button backend button 0 mods)
    (pump s)))

(defun close-tool (win) (invoke-command 'close-window (window-entry win)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.025))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    ;; Python only encodes the real RGBA readback from wlroots.
    (uiop:with-temporary-file (:pathname raw :stream out :directory (truename "build/")
                               :element-type '(unsigned-byte 8))
      (write-sequence rgba out) (finish-output out)
      (uiop:run-program
       (list "python3" "-c"
             "import sys,struct,zlib
from pathlib import Path
w,h=map(int,sys.argv[1:3])
raw=Path(sys.argv[3]).read_bytes()
def chunk(tag,data):
 return struct.pack('>I',len(data))+tag+data+struct.pack('>I',zlib.crc32(tag+data))
rows=b''.join(bytes(1)+raw[i:i+4*w] for i in range(0,len(raw),4*w))
Path(sys.argv[4]).write_bytes(bytes.fromhex('89504e470d0a1a0a')+chunk(b'IHDR',struct.pack('>IIBBBBB',w,h,8,6,0,0,0))+chunk(b'IDAT',zlib.compress(rows))+chunk(b'IEND',b''))"
             (write-to-string w) (write-to-string h) (namestring raw) path))))
  (format t "~&Captured ~A~%" path))

(defun idle-test (s a b)
  (generix.notifications:dismiss-notification :all)
  ;; Let post-GC finalizers from closed fixture streams and windows finish
  ;; while wlroots drains pending input and damage, before sampling idle.
  (sb-ext:gc :full t)
  (pump s 12)
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (let ((pa (ui-paint-count a)) (pb (ui-paint-count b)))
    (let ((start (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) start)))
        (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
        (assert (zerop bytes))))
    (assert (and (= pa (ui-paint-count a)) (= pb (ui-paint-count b))))))

(defun reload-in-fixture (dir)
  ;; The system reload also loads executable user configuration. Point it
  ;; at this standalone test's private configuration location.
  (let* ((symbol 'generix.settings:settings-default-config-path)
         (saved (symbol-function symbol)))
    (unwind-protect
         (progn
           (setf (symbol-function symbol) (lambda () (merge-pathnames "config.lisp" dir)))
           (invoke-command 'reload-generix nil))
      (setf (symbol-function symbol) saved))))

(defun desktop-tests (s dir)
  (let* ((bw (invoke-command 'fb:open-file-browser nil)) (app (native-window-app bw))
         (table (fb::browser-table app)) (src (fb:intern-fs-entry (merge-pathnames "alpha.lisp" dir))))
    (fb:navigate-directory app dir)
    (setf (ui-value (fb::browser-filter app)) "alpha")
    (flet ((row () (first (ui-children table))))
      (click-node s bw (row) 272)
      (check "Left click selects the actual filesystem presentation" (eq src (fb:browser-selection app)))
      (click-node s bw (row) 274)
      (let ((listener (session-listener-win s)))
        (check "Middle click splices the pathname object into the Listener"
          (and listener (loop for value being the hash-values of
                            (generix.apps:listener-app-splice-table (native-window-app listener))
                          thereis (equal value (fb:entry-path src)))))
        (close-tool listener))
      (click-node s bw (row) 273 #x40)
      (check "Super+right click inspects the typed entry"
        (eq src (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))
      (close-tool (session-inspector-win s))
      (let ((ew (invoke-command 'fb:edit-lisp-file src)))
        (check "Typed Edit source command opens the selected file"
          (equal (fb:entry-path src) (generix.editor:buffer-pathname (generix.editor:editor-current-buffer (native-window-app ew)))))
        (close-tool ew))
      (let* ((sw (invoke-command 'fb:shell-at-directory (fb:intern-fs-entry dir))))
        (check "Shell opens at the selected directory"
          (equal dir (truename (generix.shell:shell-app-cwd (native-window-app sw)))))
        (close-tool sw))
      (let* ((win (invoke-command 'open-workbench nil))
             (view (generix.workbench:workbench-code (native-window-app win))))
        (click-node s bw (row) 274)
        (check "Workbench middle click inserts a readable pathname literal"
          (search (write-to-string (fb:entry-path src))
                  (generix.editor:buffer-text (generix.workbench:code-buffer view))))
        (close-tool win)))
    (setf (ui-value (fb::browser-filter app)) "")
    (fb:navigate-directory app (truename "lisp/"))
    (fb::select-entry app (fb:intern-fs-entry (truename "lisp/apps.lisp")))
    (pump s)
    (capture s "build/file-browser-demo.png")
    (let* ((pw (invoke-command 'pi-app:open-process-inspector nil)) (process-app (native-window-app pw))
           (pt (pi-app::process-table process-app)) (pr (ui-app-root process-app)))
      (setf (ui-value (pi-app::process-filter-input process-app)) (write-to-string (sb-posix:getpid)))
      (pump s)
      (click-node s pw (first (ui-children pt)) 273 #x40)
      (check "Super+right-click process rows inspect os-process objects"
        (typep (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))) 'pi-app:os-process))
      (close-tool (session-inspector-win s))
      ;; A bound NIL on a table row is data, even in these extension apps.
      (setf (ui-rows pt) '((nil "NIL")))
      (click-node s pw (first (ui-children pt)) 274)
      (check "NIL splice retains its presence bit"
        (multiple-value-bind (v present)
            (gethash 1 (generix.apps:listener-app-splice-table (native-window-app (session-listener-win s))))
          (and present (null v))))
      (close-tool (session-listener-win s))
      (click-node s pw (first (ui-children pt)) 273 #x40)
      (check "NIL remains a valid inspected object"
        (let ((ins (native-window-app (session-inspector-win s))))
          (and (null (generix.apps:inspector-app-target ins)) (generix.apps::inspector-chosen-p ins))))
      (close-tool (session-inspector-win s))
      (setf (ui-value (pi-app::process-filter-input process-app)) "")
      (pi-app:sort-processes process-app :rss)
      (load "apps/file-browser/file-browser.lisp") (load "apps/process-inspector/process-inspector.lisp")
      (check "Live reload preserves both open retained apps"
        (and (reload-in-fixture dir) (eq pt (pi-app::process-table process-app))
             (eq table (fb::browser-table app)) (eq pr (ui-app-root process-app))
             (eq (fb:intern-fs-entry (truename "lisp/apps.lisp")) (fb:browser-selection app))))
      (idle-test s (ui-app-root app) pr)
      (close-tool bw)
      (generix.ui::activate (first (ui-children pt)))
      (pump s)
      (capture s "build/process-inspector-demo.png"))))

(ensure-directories-exist "build/")
(let ((dir (uiop:ensure-directory-pathname
            (sb-posix:mkdtemp (namestring (merge-pathnames "build/desktop-tools-XXXXXX" (uiop:getcwd)))))))
  (unwind-protect
       (progn
         (file-tests dir) (process-tests) (service-tests dir)
         (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
           (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
         (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                          :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
           (unwind-protect (desktop-tests s dir) (destroy-desktop-session s))))
    (uiop:delete-directory-tree dir :validate t)))
(format t "~&Desktop tools checks passed.~%")
