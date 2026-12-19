;;;; make test-microbench-gui. No USB discovery or toolchains. Even lock
;;;; resolution and worker threads use a private by-id directory and state.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.microbench-gui-tests
  (:use #:cl #:generix.test-helpers #:generix.ui #:generix.protocol
        #:generix.microbench #:generix.windows #:generix.theme #:generix.session)
  (:local-nicknames (#:gui #:generix.microbench.ui) (#:dm #:generix.desktop-menu)
                    (#:wb #:generix.workbench) (#:ed #:generix.editor)))
(in-package #:generix.microbench-gui-tests)

(defclass mock (microbench-backend)
  ((eval-p :initform nil :accessor eval-p)
   (called :initform nil :accessor called)
   (writes :initform nil :accessor writes)
   (gate :initform (sb-thread:make-semaphore) :reader gate)))

(defmethod backend-available-p ((b mock)) t)
(defmethod backend-detect-p ((b mock) dir) (search "mb-gui-" (namestring dir)))
(defmethod backend-environments ((b mock) dir) (declare (ignore dir)) '("debug" "release"))
(defmethod backend-monitor-baud ((b mock) dir &key env)
  (declare (ignore dir env)) 57600)
(defmethod backend-ulisp-p ((b mock)) (eval-p b))
(defmethod backend-ulisp-eval ((b mock) s form &key timeout-ms)
  (declare (ignore timeout-ms))
  (push (list :eval (session-board-id s) form) (called b))
  (values "8192 bytes free" t))

(defmethod backend-decode-backtrace ((b mock) addresses &key project-dir env elf-path)
  (declare (ignore project-dir env elf-path))
  (loop for pair in addresses for i from 2
        collect (make-backtrace-frame :pc (car pair) :sp (cdr pair) :file "sensor.lisp"
                                      :function (if (= i 2) "sample" "loop") :line i)))

(defmethod backend-partitions ((b mock) &key project-dir env board port)
  (declare (ignore project-dir board port))
  (let ((csv (format nil "nvs,data,nvs,0x9000,24K~%app0,app,ota_0,,1536K~%app1,app,ota_1,,1536K~%data,data,spiffs,,960K")))
    (if (equal env "debug") csv (parse-partitions-csv csv))))

(defmethod backend-fs-list ((b mock) &key project-dir env board port partition)
  (declare (ignore project-dir env board port partition))
  (list (make-fs-entry :path "/init.lisp" :size 6 :partition "data" :fs-type :littlefs)
        (make-fs-entry :path "/index.html" :size 1248 :partition "www" :fs-type :spiffs)))

(defmethod backend-fs-read ((b mock) path &key project-dir env board port partition)
  (declare (ignore project-dir env board port))
  (push (list :read path partition) (called b))
  (sb-ext:string-to-octets "(room)"))

(defmethod backend-fs-write ((b mock) path octets &key project-dir env board port partition)
  (declare (ignore project-dir env board port))
  (push (list path partition (sb-ext:octets-to-string octets)) (writes b)))

(defmethod backend-build ((b mock) dir &key env board on-line)
  (declare (ignore on-line))
  (push (list :build (board-id board) dir env) (called b))
  (make-bench-job :status :success :output-lines '("Compiling sensor.c" "Linking firmware.elf")
                  :summary "Build complete"))

(defmethod backend-flash ((b mock) dir &key env board port on-line)
  (declare (ignore dir))
  (push (list :flash (board-id board) env port) (called b))
  (funcall on-line "Writing firmware at 0x10000")
  (unless (sb-thread:wait-on-semaphore (gate b) :timeout 10) (error "Test timeout"))
  (make-bench-job :status :success :summary "Verified"))

(defmethod backend-erase ((b mock) &key board port on-line)
  (declare (ignore board port on-line))
  (push :erase (called b))
  (error "Mock erase failure"))

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 2)))

(defun settle (s tab)
  (loop repeat 400 do (pump s 1)
        until (not (or (gui::tab-busy tab) (gui::tab-decoding tab)))
        finally (when (gui::tab-busy tab) (error "Job did not finish")))
  (pump s))

(defun click (node)
  (let ((x (+ (ui-x node) (floor (ui-w node) 2))) (y (+ (ui-y node) (floor (ui-h node) 2))))
    (ui-handle-pointer node :press x y 272 0)
    (ui-handle-pointer node :release x y 272 0)))

(defun capture (s name)
  (when (uiop:getenvp "GENERIX_MICROBENCH_CAPTURE")
    (session-sync-workspace s :force t)
    (pump s)
    (capture-session-png s (format nil "build/microbench-~A.png" name))))

(defun serial-write (fd text)
  (let ((bytes (sb-ext:string-to-octets text)))
    (sb-sys:with-pinned-objects (bytes)
      (assert (= (length bytes) (mb::%mb-serial-write fd (sb-sys:vector-sap bytes) (length bytes)))))))

(defun serial-read (fd)
  (when (sb-unix:unix-simple-poll fd :input 100)
    (let* ((bytes (make-array 256 :element-type '(unsigned-byte 8)))
           (n (sb-sys:with-pinned-objects (bytes)
                (mb::%mb-serial-read fd (sb-sys:vector-sap bytes) 256))))
      (when (plusp n) (sb-ext:octets-to-string bytes :end n)))))

(defun contains (log text)
  (loop for row across (gui::visible log) thereis (search text (gui::row-text row))))

(defun idle-gate (s app label)
  (generix.notifications:dismiss-notification :all)
  (pump s 10)
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (sb-ext:gc :full t)
  (let* ((root (ui-app-root app)) (paints (ui-paint-count root)) (before (settled-heap-bytes)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (settled-heap-bytes) before)))
      (run-check (format nil "~A / 4096 idle session steps, ~D bytes and no paints" label bytes)
        (and (zerop bytes) (= paints (ui-paint-count root)))))))

(defun render-gate (s app tab)
  (let* ((root (ui-app-root app)) (original (active-theme))
         (canvas (generix.canvas:make-rgba-canvas (ui-w root) (ui-h root))))
    (unwind-protect
         (loop for page below 3 for name in '("monitor" "build" "repl") do
           (setf (ui-selected-index (gui::widget tab :views)) page)
           (set-active-theme :litho-stone)
           (ui-invalidate root :layout t)
           (pump s)
           (capture s name)
           (idle-gate s app name)
           (dolist (theme (list-themes))
             (set-active-theme theme)
             (ui-invalidate root :layout t)
             (pump s)
             (dotimes (i 6) (ui-render root canvas theme root))
             (let ((before (settled-heap-bytes)))
               (dotimes (i 32) (ui-render root canvas theme root))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (run-check (format nil "~A / ~A, 32 steady renders, ~D bytes" name (theme-name theme) bytes)
                   (zerop bytes))))))
      (set-active-theme original)
      (generix.canvas:destroy-rgba-canvas canvas))))

(defun exercise (s dir master path mock)
  (let* ((window (invoke-command 'open-microbench nil)) (app (native-window-app window))
         (id "usb-Espressif-A") (other "usb-M5Stack-B"))
    (pump s)
    (run-check "Open with no boards or backends. Re-open raises the same window"
      (and (null (gui::tabs app)) (eq window (open-microbench nil))))
    (idle-gate s app "empty")
    (sb-posix:symlink path (namestring (merge-pathnames id *serial-by-id-dir*)))
    (set-board-alias id "Atlas")
    (set-board-alias other "Beacon")
    (with-open-file (out (merge-pathnames other *serial-by-id-dir*) :direction :output)
      (write-line "offline fixture" out))
    (click (ui-widget app :refresh)) (pump s)
    (let* ((tab (gui::current app)) (serial (gui::tab-serial tab))
           (monitor (gui::widget tab :monitor)) (log (gui::widget tab :output)))
      (flet ((w (id) (gui::widget tab id))
             (press (id) (click (gui::widget tab id)) (pump s))
             (confirm (text)
               (let ((banner (gui::widget tab :prompt)))
                 (setf (ui-value (banner-input banner)) text)
                 (click (third (ui-children banner))) (pump s))))
        (run-check "Two discovered board labels, no implicit connections"
          (and (= 2 (length (gui::tabs app))) (eq :disconnected (session-state serial))
               (search "Atlas" (ui-label-text (gui::tab-button tab)))))
        (press :build)
        (run-check "Absent toolchain is recoverable" (search "No toolchain" (ui-label-text (w :status))))
        (setf (ui-value (w :project)) (namestring dir))
        (press :browse)
        (run-check "Browse lists the private project's subdirectories"
          (and (ui-visible-p (w :directories)) (find *serial-by-id-dir* (ui-rows (w :folders))
                                                    :key #'first :test #'equal)))
        (press :apply-project) (settle s tab)
        (run-check "Local partitions.csv works without a backend"
          (and (not (ui-visible-p (w :directories))) (= 1 (length (gui::regions (w :map))))))
        (register-backend mock)
        (press :apply-project) (settle s tab)
        (run-check "Detect registered backend, project, baud, parsed CSV and both filesystems"
          (and (eq mock (gui::tab-backend tab)) (equal "debug" (gui::tab-env tab))
               (equal (namestring dir) (board-project-dir id)) (= 57600 (session-baud serial))
               (= 4 (length (gui::regions (w :map)))) (= 2 (length (ui-rows (w :files))))))
        (click (first (ui-children (w :env)))) (settle s tab)
        (run-check "Switch environment and accept partition objects"
          (and (equal "release" (gui::tab-env tab)) (= 4 (length (gui::regions (w :map))))))
        (press :build) (settle s tab)
        (run-check "Build receives project parameters and shows nonstreamed output"
          (and (equal (first (called mock)) (list :build id (namestring dir) "release"))
               (contains log "Linking firmware")))
        (setf (ui-selected-index (w :views)) 0) (pump s)
        (press :connect)
        (run-check "Explicit connect opens the private PTY" (eq :connected (session-state serial)))
        (pump s 16)
        (run-check "Idle nonblocking reads keep the same monitor connected"
          (and (eq :connected (session-state serial)) (eq serial (find-active-session id))))
        (press :pause)
        (serial-write master (format nil "~C[32mI (1) wifi: connected~C[0m~%W (2) sensor: noisy~%D (3) uart: debug~%V (4) io: verbose~%E (5) panic: Backtrace: 0x400d1234:0x3ffb1000 0x400d5678:0x3ffb1020~%"
                                     #\Escape #\Escape))
        (pump s)
        (run-check "Pause suppresses polling" (zerop (length (gui::visible monitor))))
        (press :pause) (settle s tab)
        (run-check "Resume strips ANSI, applies five roles, indexes two decoded frames"
          (and (= 7 (length (gui::visible monitor)))
               (equal (map 'list #'gui::row-role (gui::lines monitor)) '(:ok :warn :accent :muted :err))
               (not (find #\Escape (gui::row-text (aref (gui::visible monitor) 0))))
               (contains monitor "sensor.lisp:3") (plusp (gui::tab-rx tab))))
        (ui-handle-key (w :severity) 0 #xff53 0 1)
        (setf (ui-value (w :filter)) "PANIC")
        (run-check "Case-insensitive severity and text filters retain frames"
          (= 3 (length (gui::visible monitor))))
        (setf (ui-value (w :filter)) "wifi")
        (run-check "Combined filters exclude wrong level" (zerop (length (gui::visible monitor))))
        (ui-handle-key (w :severity) 0 #xff51 0 1)
        (run-check "Clearing level preserves text filter" (= 1 (length (gui::visible monitor))))
        (setf (ui-value (w :filter)) "" (ui-value (w :command)) "ping")
        (press :macro-save) (confirm "Ping") (press :macro-run)
        (run-check "Macro persists and transmits CR+LF"
          (and (equal (board-macros id) '(("Ping" . "ping")))
               (equal (serial-read master) (format nil "ping~C~%" #\Return))))
        (press :ending) (press :send)
        (run-check "LF selector and send update TX"
          (and (equal (serial-read master) (format nil "ping~%")) (= 11 (gui::tab-tx tab))))
        (serial-write master (with-output-to-string (out)
                               (dotimes (i 40) (format out "I (~D) sensor: pulse~%" (+ 6 i)))))
        (pump s)
        (run-check "Monitor follows incoming rows" (plusp (ui-scroll-y (ui-parent monitor))))
        (press :follow)
        (ui-scroll-to (ui-parent monitor) :y 0)
        (serial-write master (format nil "I (46) sensor: pulse~%")) (pump s)
        (run-check "Disabling follow holds scrollback while data arrives"
          (zerop (ui-scroll-y (ui-parent monitor))))
        (setf (ui-value (w :command)) "draft")
        (click (gui::tab-button (second (gui::tabs app)))) (pump s)
        (run-check "Independent drafts and sessions"
          (and (equal other (gui::id-of (gui::current app)))
               (equal "" (gui::field (gui::current app) :command))))
        (click (ui-widget app :ignore)) (pump s)
        (run-check "Ignore persists, preserving the first board's draft"
          (and (eq tab (gui::current app)) (equal "draft" (ui-value (w :command)))
               (not (find-board other :boards (discover-boards)))))
        (click (ui-widget app :ignored)) (pump s)
        (click (ui-widget app :alias)) (pump s) (confirm "Atlas S3")
        (run-check "Refresh preserves selected session and updates alias"
          (and (eq tab (gui::current app)) (search "Atlas S3" (ui-label-text (gui::tab-button tab)))))
        (let ((lease (acquire-board-lock id :holder "MCP agent" :scope "flash" :pid 1)))
          (unwind-protect
               (progn
                 (pump s)
                 (run-check "Foreign lock yields FD, shows badge and rejects command"
                   (and (eq :yielded (session-state serial)) (minusp (session-fd serial))
                        (ui-visible-p (gui::tab-badge tab)) (search "MCP agent" (ui-label-text (w :lock)))
                        (not (microbench-send-form-to-ulisp "(room)"))))
                 (capture s "locked"))
            (release-board-lock (lease-id lease))))
        (pump s)
        (run-check "Lock release reclaims the previously connected monitor"
          (and (eq :connected (session-state serial)) (not (ui-visible-p (w :lock)))))
        (press :flash)
        (unwind-protect
             (progn
               (loop repeat 60 until (contains log "Writing firmware") do (pump s 1))
               (run-check "Flash owns a local lease, yields, and streams while running"
                 (and (eq :yielded (session-state serial)) (board-lock-status id)
                      (ui-visible-p (gui::tab-badge tab)) (contains log "Writing firmware"))))
          (sb-thread:signal-semaphore (gate mock)))
        (settle s tab)
        (run-check "Successful flash releases and reconnects"
          (and (not (board-lock-status id)) (eq :connected (session-state serial)) (contains log "Verified")))
        (press :erase)
        (run-check "Erase waits for confirmation" (not (member :erase (called mock))))
        (confirm "") (settle s tab)
        (run-check "Backend failure releases and reconnects"
          (and (not (board-lock-status id)) (eq :connected (session-state serial))
               (contains log "Mock erase failure")))
        (run-check "Public command falls back to direct serial"
          (and (invoke-command 'microbench-send-form-to-ulisp "(+ 1 2)")
               (equal (serial-read master) (format nil "(+ 1 2)~%"))))
        (serial-write master (format nil "3~%")) (pump s)
        (setf (eval-p mock) t)
        (press :room) (settle s tab)
        (run-check "Backend eval, direct response and history"
          (and (equal (first (called mock)) (list :eval id "(room)"))
               (contains (w :repl) "8192") (contains (w :repl) "3")
               (equal (gui::tab-history tab) '("(room)" "(+ 1 2)"))))
        (press :older)
        (run-check "Recall a form" (equal "(room)" (ui-value (w :form))))
        (let* ((root (ui-app-root app)) (width (ui-w root)) (height (ui-h root))
               (viewport (ui-widget app :viewport)))
          (unwind-protect
               (progn
                 (setf (ui-selected-index (w :views)) 1)
                 (ui-layout root 0 0 300 400)
                 (ui-scroll-to viewport :x most-positive-fixnum)
                 (ui-layout root 0 0 300 400)
                 (run-check "Narrow Editor tile preserves Sync and scrolls to the last toolbar action"
                   (and (plusp (ui-w (w :sync))) (plusp (ui-scroll-x viewport))
                        (< 0 (ui-x (w :pause)) 300))))
            (ui-scroll-to viewport :x 0)
            (ui-layout root 0 0 width height)))
        (render-gate s app tab)
        (setf (ui-selected-index (w :views)) 0) (pump s)
        (ui-handle-pointer monitor :press (+ 16 (ui-x monitor))
                           (+ 8 (ui-y monitor) (* 5 (gui::row-height monitor))) 272 0)
        (pump s)
        (run-check "First decoded frame selects the second source line"
          (= 1 (ed:buffer-cursor-line
                (wb:code-buffer (wb:workbench-code (native-window-app (session-workbench-win s)))))))
        (ui-handle-pointer monitor :press (+ 16 (ui-x monitor))
                           (+ 8 (ui-y monitor) (* 6 (gui::row-height monitor))) 272 0)
        (pump s)
        (run-check "Click the second decoded frame to visit its exact line in Workbench"
          (let ((buf (wb:code-buffer (wb:workbench-code (native-window-app (session-workbench-win s))))))
            (and (= 2 (ed:buffer-cursor-line buf)) (equal "sensor.lisp" (ed:buffer-name buf)))))
        (run-check "Workbench can send the form at point to the active board"
          (invoke-command 'microbench-send-form-to-ulisp nil))
        (settle s tab)
        (run-check "Workbench source reaches backend verbatim"
          (equal (list :eval id "(loop)") (first (called mock))))
        (setf (ui-selected-index (w :views)) 1) (pump s)
        (press :fs-open) (settle s tab)
        (let ((buf (gethash '("data" "/init.lisp") (gui::tab-buffers tab))))
          (run-check "Open the backend file in a Workbench buffer"
            (and buf (equal (ed:buffer-text buf) "(room)")
                 (eq buf (wb:code-buffer (wb:workbench-code (native-window-app (session-workbench-win s)))))))
          (when buf (ed:buffer-insert-text buf "; edit ")))
        (press :sync) (settle s tab)
        (run-check "Sync sends edits to the same partition and path"
          (equal (first (writes mock)) '("/init.lisp" "data" "; edit (room)")))
        (press :upload)
        (confirm (namestring (merge-pathnames "sensor.lisp" dir)))
        (confirm "") (settle s tab)
        (run-check "Upload sends the chosen local file to the selected partition"
          (equal (first (writes mock)) (list "/sensor.lisp" "data"
                                            (uiop:read-file-string (merge-pathnames "sensor.lisp" dir)))))
        (press :connect)
        (let ((lease (acquire-board-lock id :holder "Local tool" :scope "maintenance")))
          (unwind-protect
               (progn
                 (pump s)
                 (run-check "A local lease on a disconnected board blocks Connect"
                   (and (ui-visible-p (gui::tab-badge tab)) (not (ui-enabled-p (w :connect)))
                        (eq :disconnected (session-state serial)))))
            (release-board-lock (lease-id lease))))
        (pump s)
        (run-check "A disconnected board stays disconnected after release"
          (and (eq :disconnected (session-state serial)) (ui-enabled-p (w :connect))))
        (press :connect)
        (invoke-command 'close-window (window-entry window)) (pump s)
        (run-check "Close unregisters the monitor, poller and watcher"
          (and (not (find-active-session id)) (minusp (session-fd serial)) (null (gui::watch app))
               (not (assoc :microbench *session-step-pollers*))
               (not (microbench-send-form-to-ulisp "(room)"))))))))

(with-checks ("MicroBench GUI")
  (run-check "App, desktop commands and public docstrings"
    (and (find-application 'microbench) (find-command 'open-microbench)
         (find-command 'microbench-send-form-to-ulisp)
         (equal "OPEN-MICROBENCH" (dm:desktop-menu-item-command (dm:find-desktop-menu-item :microbench)))
         (null (wb:audit-exported-docstrings :generix.microbench.ui))))
  (with-temp-dir (dir "mb-gui-" :in "build/")
    (let* ((*serial-by-id-dir* (merge-pathnames "devices/" dir))
           (*sys-tty-dir* (namestring (merge-pathnames "sys/" dir)))
           (*config-path-override* (merge-pathnames "config.lisp" dir))
           (*state-dir-override* (merge-pathnames "state/" dir))
           (*backends* nil) (mb::*active-sessions* nil)
           (mock (make-instance 'mock :name :mock)))
      (ensure-directories-exist *serial-by-id-dir*)
      (with-open-file (out (merge-pathnames "sensor.lisp" dir) :direction :output)
        (format out "; sensor~%(sample)~%(loop)~%"))
      (with-open-file (out (merge-pathnames "partitions.csv" dir) :direction :output)
        (write-line "data,data,spiffs,0x10000,1M" out))
      (multiple-value-bind (master slave path) (open-pty-pair)
        (unwind-protect
             (let ((s (make-workspace-session :nested-p nil :headless-p t :width 1100 :height 700
                                              :launch-listener-p nil :launch-inspector-p nil)))
               (unwind-protect (exercise s dir master path mock) (destroy-desktop-session s)))
          (sb-posix:close master)
          (sb-posix:close slave))))))
