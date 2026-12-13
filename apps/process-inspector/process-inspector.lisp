;;;; On-demand Linux process snapshots and the read-only cl-init v0 control protocol.
(defpackage #:generix.process-inspector
  (:use #:cl #:generix.protocol #:generix.ui)
  (:export #:process-inspector #:process-inspector-app #:open-process-inspector
           #:os-process #:process-pid #:process-name #:process-start #:process-rss
           #:process-cpu #:read-process #:list-processes #:refresh-processes #:sort-processes
           #:init-service #:service-name #:service-state #:service-properties
           #:read-init-services #:refresh-services #:request-sigterm))
(in-package #:generix.process-inspector)

(defclass os-process ()
  ((pid :initarg :pid :reader process-pid) (name :initarg :name :reader process-name)
   (state :initarg :state :reader process-state) (uid :initarg :uid :reader process-uid)
   (start :initarg :start :reader process-start) (rss :initarg :rss :reader process-rss)
   (cpu :initarg :cpu :reader process-cpu)))
(define-presentation-type os-process (presentation-object) "A Linux process identified by PID and start ticks.")
(defmethod present-object ((p os-process))
  (values 'os-process (format nil "~A [~D]" (process-name p) (process-pid p))))
(defmethod inspect-object ((p os-process) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (nth-value 1 (present-object p)) (format nil "State ~A   UID ~D" (process-state p) (process-uid p))
          (format nil "Resident memory   ~:D bytes" (process-rss p))
          (format nil "Lifetime CPU   ~:[unavailable~;~:*~,2F%~]" (process-cpu p))
          (format nil "Started at tick ~D after boot" (process-start p)))))

(defun clock-ticks-per-second ()
  ;; Linux supplies AT_CLKTCK (17) in its native-word auxiliary vector.
  (with-open-file (in "/proc/self/auxv" :element-type '(unsigned-byte 8))
    (let* ((stride sb-vm:n-word-bytes)
           (pair (make-array (* stride 2) :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (pair)
        (loop while (= (length pair) (read-sequence pair in))
              for sap = (sb-sys:vector-sap pair)
              when (= 17 (sb-sys:sap-ref-word sap 0)) return (sb-sys:sap-ref-word sap stride)
              finally (error "Linux AT_CLKTCK unavailable"))))))
(defvar *clock-hz* nil)
(defun clock-hz ()
  ;; Some containers hide auxv. Keep process identity and RSS available there.
  (or *clock-hz*
      (setf *clock-hz* (or (ignore-errors (clock-ticks-per-second)) :unavailable))))
(defvar *page-bytes* (sb-posix:getpagesize))

(defun uptime-seconds ()
  (with-open-file (in "/proc/uptime")
    (let* ((s (read-line in)) (end (position #\Space s)) (dot (position #\. s :end end)))
      (if dot (+ (parse-integer s :end dot)
                 (/ (parse-integer s :start (1+ dot) :end end) (expt 10 (- end dot 1))))
          (parse-integer s :end end)))))

(defun read-process (pid &optional (uptime (uptime-seconds)))
  "Read one process, returning NIL if it disappears or procfs denies access."
  (check-type pid (integer 1 *))
  (let ((path (format nil "/proc/~D/stat" pid)))
    (handler-case
        (with-open-file (in path :element-type '(unsigned-byte 8))
          (let* ((bytes (make-array 8192 :element-type '(unsigned-byte 8)))
                 (n (read-sequence bytes in))
                 (s (sb-ext:octets-to-string bytes :end n :external-format '(:utf-8 :replacement #\?)))
                 (left (position #\( s)) (right (position #\) s :from-end t))
                 ;; comm is parenthesized but may itself contain spaces, LF or ')'.
                 (fields (and left right (< left right) (< (+ right 2) n)
                              (coerce (uiop:split-string (subseq s (+ right 2)) :separator " ") 'vector))))
            (unless (>= (length fields) 22) (return-from read-process nil))
            (flet ((field (i) (parse-integer (aref fields (- i 3)))))
              (let* ((start (field 22)) (hz (clock-hz))
                     (age (and (numberp hz) (- (* uptime hz) start))))
                (make-instance 'os-process :pid pid :name (subseq s (1+ left) right)
                  :state (aref fields 0) :uid (sb-posix:stat-uid (sb-posix:fstat (sb-sys:fd-stream-fd in)))
                  :rss (* *page-bytes* (max 0 (field 24))) :start start
                  :cpu (when age (if (plusp age) (/ (* 100d0 (+ (field 14) (field 15))) age) 0d0)))))))
      (file-error () nil) (stream-error () nil) (sb-posix:syscall-error () nil))))

(defun list-processes ()
  (let ((uptime (uptime-seconds)) result)
    (sb-ext:map-directory
     (lambda (p)
       (let ((name (file-namestring p)))
         (when (and (plusp (length name)) (every #'digit-char-p name))
           (let ((proc (read-process (parse-integer name) uptime)))
             (when proc (push proc result))))))
     #p"/proc/" :files nil :directories :as-files :classify-symlinks nil)
    result))

(defun same-process-p (a b)
  (and a b (= (process-pid a) (process-pid b)) (= (process-start a) (process-start b))))
(defun signal-eligible-p (p)
  (and p (> (process-pid p) 1) (/= (process-pid p) (sb-posix:getpid))
       (= (process-uid p) (sb-posix:geteuid))))

(sb-alien:define-alien-routine ("pidfd_open" %pidfd-open) sb-alien:int
  (pid sb-alien:int) (flags sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("pidfd_send_signal" %pidfd-send) sb-alien:int
  (fd sb-alien:int) (signal sb-alien:int) (info sb-sys:system-area-pointer) (flags sb-alien:unsigned-int))

(defun terminate-selected-process (p)
  (unless (signal-eligible-p p) (error "Protected process"))
  (let ((fd (%pidfd-open (process-pid p) 0)))
    (when (minusp fd) (error "Cannot acquire PID ~D (errno ~D)" (process-pid p) (sb-alien:get-errno)))
    (unwind-protect
         (let ((live (read-process (process-pid p))))
           (unless (and (same-process-p p live) (signal-eligible-p live))
             (error "Selected process has exited or changed owner"))
           (when (minusp (%pidfd-send fd sb-posix:sigterm (sb-sys:int-sap 0) 0))
             (error "SIGTERM refused (errno ~D)" (sb-alien:get-errno))))
      (sb-posix:close fd))))

(defclass init-service ()
  ((properties :initarg :properties :reader service-properties)))
(defun service-name (s) (getf (service-properties s) :name))
(defun service-state (s) (getf (service-properties s) :state))
(define-presentation-type init-service (presentation-object) "A read-only lilac-init service snapshot.")
(defmethod present-object ((s init-service)) (values 'init-service (princ-to-string (service-name s))))
(defmethod inspect-object ((s init-service) (body generix.apps::item-list))
  (let ((*print-circle* t) (*print-level* 6) (*print-length* 32))
    (generix.apps::show-rows body
      (loop for (key value) on (service-properties s) by #'cddr
            collect (format nil "~A   ~S" key value)))))

(defun control-reply (stream id op)
  (format stream "(:id ~D :op :~A :args nil)~%" id (symbol-name op))
  (finish-output stream)
  (let* ((line (with-output-to-string (out)
                 (loop repeat 65536 for ch = (read-char stream) until (char= ch #\Newline)
                       do (write-char ch out) finally
                          (unless (char= ch #\Newline) (error "Oversized cl-init response")))))
         (*read-eval* nil) (*readtable* (copy-readtable nil))
         (*package* (find-package :generix.process-inspector)))
    ;; Protocol v0 service summaries are data plists. Disallow all dispatch
    ;; reader syntax, including circular labels and structure constructors.
    (set-macro-character #\# (lambda (s c) (declare (ignore s c)) (error "Invalid service data")))
    (multiple-value-bind (reply end) (read-from-string line)
      (unless (and (every (lambda (c) (member c '(#\Space #\Tab #\Return))) (subseq line end))
                   (eql id (getf reply :id)) (eq t (getf reply :ok)))
        (error "Unexpected cl-init response to ~S" op))
      (getf reply :result))))

(defun read-init-services (&optional (path "/run/cl-init/control.sock"))
  "Return service snapshots and a source/status string. Only query a v0 PID 1 supervisor."
  (handler-case
      (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (unwind-protect
             (sb-ext:with-timeout 0.75
               (sb-bsd-sockets:socket-connect socket path)
               (let* ((io (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                              :element-type 'character :external-format :utf-8))
                      (ping (control-reply io 1 :ping)))
                 (if (and (getf ping :pong) (eq t (getf ping :pid1-p))
                          (eql 1 (getf ping :pid)) (eql 0 (getf ping :protocol-version)))
                     (values (loop for plist in (control-reply io 2 :list-services)
                                   do (unless (and (getf plist :name) (getf plist :state))
                                        (error "Incomplete service record"))
                                   collect (make-instance 'init-service :properties plist))
                             "lilac-init PID 1 · read-only")
                     (values nil "No lilac-init PID 1 supervisor"))))
          (sb-bsd-sockets:socket-close socket)))
    (sb-bsd-sockets:socket-error (e)
      (values nil (if (probe-file path) (format nil "lilac-init unavailable · ~A" e)
                      "No lilac-init control socket on this host")))
    (sb-ext:timeout () (values nil "lilac-init request timed out"))
    (error (e) (values nil (format nil "Service status unavailable · ~A" e)))))

(defclass process-grid (ui-table) ((app :initarg :app :reader grid-app)))
(defmethod ui-measure ((table process-grid) w h)
  (declare (ignore h))
  ;; Keep all four columns visible, even when one /proc comm is very long.
  (values (max 320 w) (* 24 (1+ (length (ui-children table))))))
(declaim (ftype function sort-processes))
(defmethod ui-handle-pointer ((table process-grid) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272) (<= 0 (- y (ui-y table)) 23)
             (<= 0 (- x (ui-x table)) (1- (ui-w table))))
    (let ((column (min 3 (floor (- x (ui-x table)) (max 1 (floor (ui-w table) 4))))))
      (sort-processes (grid-app table) (nth column '(:pid :cpu :rss :name)))
      t)))
(defmethod ui-pointer-action ((table process-grid) (button (eql 272))) (values :sort "Sort column"))

(defclass process-filter (ui-text-input) ((app :initarg :app :reader filter-app)))
(defclass inspector-tabs (ui-tab-view) ((app :initarg :app :reader tabs-app)))
(defclass process-inspector-app (ui-window-app)
  ((processes :initform nil :accessor processes)
   (sort-key :initform :pid :accessor sort-key)
   (ascending :initform t :accessor ascending-p)
   (table :reader process-table)
   (filter :reader process-filter-input)
   (status :initform (make-instance 'ui-label :id :status) :reader status-label)
   (terminate :reader terminate-button)
   (armed :initform nil :accessor armed)
   (services :initform (make-instance 'ui-table :id :services :headers '("Service" "State" "PID" "Restarts"))
             :reader service-table)
   (service-status :initform (make-instance 'ui-label :id :service-status) :reader service-status)
   (service-reader :initarg :service-reader :initform #'read-init-services :reader service-reader))
  (:default-initargs :title "Process & Service Inspector"))

(defun disarm (app)
  (setf (armed app) nil (ui-label-text (terminate-button app)) "SIGTERM"
        (ui-enabled-p (terminate-button app)) (signal-eligible-p (ui-value (process-table app)))))

(defun request-sigterm (app)
  (let ((p (ui-value (process-table app))))
    (cond ((not (signal-eligible-p p)) (disarm app))
          ((same-process-p p (armed app))
           (disarm app)
           (handler-case
               (progn (terminate-selected-process p)
                      (setf (ui-label-text (status-label app)) (format nil "Sent SIGTERM to ~D" (process-pid p))))
             (error (e) (setf (ui-label-text (status-label app)) (princ-to-string e)))))
          (t (setf (armed app) p (ui-label-text (terminate-button app))
                   (format nil "Confirm SIGTERM ~D" (process-pid p)))))))

(defun display-processes (app)
  (let* ((query (ui-value (process-filter-input app)))
         (selected (ui-value (process-table app)))
         (key (ecase (sort-key app) (:name #'process-name) (:pid #'process-pid)
                (:cpu (lambda (p) (or (process-cpu p) -1))) (:rss #'process-rss)))
         (less (if (eq :name (sort-key app)) #'string-lessp #'<))
         (filtered (loop for p in (processes app)
                         when (or (search query (process-name p) :test #'char-equal)
                                  (search query (write-to-string (process-pid p)))) collect p))
         (ordered (stable-sort filtered (if (ascending-p app) less (lambda (a b) (funcall less b a))) :key key)))
    (setf (ui-rows (process-table app))
          (loop for p in ordered collect (list p (process-pid p) (format nil "~:[—~;~:*~,2F~]" (process-cpu p))
                                               (format nil "~,1F" (/ (process-rss p) 1048576d0)) (process-name p)))
          (ui-value (process-table app)) (find selected ordered :test #'same-process-p)
          (ui-label-text (status-label app))
          (format nil "~D processes   ·   ~A ~A" (length ordered) (sort-key app)
                  (if (ascending-p app) "ascending" "descending")))
    (disarm app)))

(defun refresh-processes (app)
  (setf (processes app) (list-processes))
  (display-processes app))
(defun sort-processes (app key)
  (setf (ascending-p app) (if (eq key (sort-key app)) (not (ascending-p app)) (member key '(:pid :name)))
        (sort-key app) key)
  (display-processes app))
(defmethod (setf ui-value) :after (text (input process-filter))
  (when (slot-boundp (filter-app input) 'filter) (display-processes (filter-app input))))

(defun refresh-services (app)
  (multiple-value-bind (services status) (funcall (service-reader app))
    (setf (ui-rows (service-table app))
          (loop for s in services for props = (service-properties s)
                collect (list s (service-name s) (service-state s)
                              (or (getf props :pid) "—") (getf props :restart-count 0)))
          (ui-value (service-table app)) nil
          (ui-label-text (service-status app)) status)))
(defmethod (setf ui-selected-index) :after (value (tabs inspector-tabs))
  (disarm (tabs-app tabs))
  (if (= value 1) (refresh-services (tabs-app tabs)) (refresh-processes (tabs-app tabs))))

(defun inspect-row (table)
  (when (ui-value table)
    (invoke-command 'open-inspector nil)
    (invoke-command 'inspect-anything (ui-value table))))
(defun action-button (name fn)
  (make-instance 'ui-button :text name :action (lambda (n) (declare (ignore n)) (funcall fn))))
(defun scroller (table) (make-instance 'ui-scroll-view :weight 1 :children (list table)))
(defmethod initialize-instance :after ((app process-inspector-app) &key)
  (let* ((table (make-instance 'process-grid :app app :id :processes
                               :headers '("PID" "CPU % (lifetime)" "RSS (MiB)" "Name")))
         (field (make-instance 'process-filter :app app :id :filter :weight 1))
         (kill (action-button "SIGTERM" (lambda () (request-sigterm app))))
         (tools (make-instance 'ui-hstack :children
                  (list (make-instance 'ui-label :text "Filter") field
                        (action-button "Refresh" (lambda () (refresh-processes app)))
                        (action-button "Inspect" (lambda () (inspect-row table))) kill)))
         (sorting (make-instance 'ui-hstack :children
                    (cons (make-instance 'ui-label :text "Sort by")
                          (loop for key in '(:pid :cpu :rss :name)
                                collect (let ((k key))
                                          (action-button (if (eq k :name) "Name" (symbol-name k)) (lambda () (sort-processes app k))))))))
         (process-view (make-instance 'ui-vstack :children (list tools sorting (status-label app) (scroller table))))
         (service-tools (make-instance 'ui-hstack :children
                         (list (action-button "Refresh" (lambda () (refresh-services app)))
                               (action-button "Inspect" (lambda () (inspect-row (service-table app)))))))
         (service-view (make-instance 'ui-vstack :children
                        (list service-tools (service-status app) (scroller (service-table app))))))
    (setf (slot-value app 'table) table (slot-value app 'filter) field (slot-value app 'terminate) kill
          (ui-action table) (lambda (n) (declare (ignore n)) (disarm app)))
    (ui-attach (ui-app-root app) (make-instance 'inspector-tabs :app app :id :tabs
                                  :titles '("Processes" "Services") :children (list process-view service-view)))
    (refresh-processes app)))

(define-application process-inspector (:title "Process & Service Inspector" :default-activity :dev)
  "Inspect Linux processes and lilac-init services."
  (make-instance 'process-inspector-app))

(define-command open-process-inspector ((object presentation-object)) ()
  "Open a live Process & Service Inspector in the current Activity."
  (declare (ignore object))
  (let ((s generix.session:*active-session*))
    (when s
      (let ((win (generix.windows:launch-application 'process-inspector (generix.session:session-engine s))))
        (push win (generix.session:session-native-windows s))
        win))))
