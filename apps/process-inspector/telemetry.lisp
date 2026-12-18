;;;; Pure-Lisp Linux procfs/sysfs telemetry, process drill-down, safe Lisp
;;;; predicate filtering, and live SBCL runtime introspection.
;;;;
;;;; Privacy invariant: never reads /proc/PID/environ so process secrets never
;;;; enter presentations, inspectors, or agent context packets.

(defpackage #:generix.process-inspector
  (:use #:cl #:generix.protocol #:generix.ui)
  (:export
   ;; Core application & commands
   #:process-inspector #:process-inspector-app #:open-process-inspector
   ;; Process model & actions
   #:os-process #:process-pid #:process-ppid #:process-name #:process-state
   #:process-uid #:process-start #:process-rss #:process-vsize #:process-cpu
   #:process-delta-cpu #:process-threads #:process-nice #:process-total-ticks
   #:read-process #:list-processes #:refresh-processes #:sort-processes
   #:request-sigterm #:request-signal #:send-signal-to-process
   ;; Process drill-down presentations
   #:process-detail #:read-process-detail
   #:process-fd #:fd-number #:fd-kind #:fd-target
   #:process-map #:map-range #:map-perms #:map-size #:map-pathname
   #:process-thread #:thread-tid #:thread-name #:thread-state #:thread-ticks
   ;; Safe Lisp predicate filter
   #:compile-process-filter #:process-matches-filter-p
   ;; Services (lilac-init v0)
   #:init-service #:service-name #:service-state #:service-properties
   #:read-init-services #:refresh-services
   ;; Host & SBCL telemetry
   #:host-telemetry #:make-host-telemetry #:sample-host-telemetry
   #:telemetry-cpu-pct #:telemetry-cpu-sys-pct #:telemetry-core-pcts
   #:telemetry-cpu-history #:telemetry-cpu-sys-history
   #:telemetry-mem-total-kib #:telemetry-mem-used-kib #:telemetry-mem-avail-kib
   #:telemetry-mem-cached-kib #:telemetry-mem-pct #:telemetry-mem-history
   #:telemetry-swap-total-kib #:telemetry-swap-used-kib #:telemetry-swap-pct
   #:telemetry-psi-cpu #:telemetry-psi-mem #:telemetry-psi-io
   #:telemetry-gpu-name #:telemetry-gpu-pct #:telemetry-gpu-vram-used
   #:telemetry-gpu-vram-total #:telemetry-gpu-temp-c #:telemetry-gpu-history
   #:telemetry-disk-read-bps #:telemetry-disk-write-bps #:telemetry-disk-history
   #:telemetry-net-rx-bps #:telemetry-net-tx-bps #:telemetry-net-history
   #:telemetry-loadavg #:telemetry-thermals
   #:telemetry-sbcl-used-bytes #:telemetry-sbcl-limit-bytes #:telemetry-sbcl-cons-bps
   #:telemetry-sbcl-gc-ms #:telemetry-sbcl-history #:telemetry-sbcl-threads
   #:lisp-thread-entry #:lisp-thread-name #:lisp-thread-alive-p #:lisp-thread-object
   ;; Hardware Device Tree (/sys)
   #:hw-device #:hw-device-subsystem #:hw-device-id #:hw-device-name
   #:hw-device-driver #:hw-device-summary #:hw-device-attributes
   #:scan-device-tree #:device-tree-groups))

(in-package #:generix.process-inspector)

;;; ---------------------------------------------------------------------------
;;; Formatting helpers
;;; ---------------------------------------------------------------------------

(defun format-bytes-short (bytes)
  (let ((b (max 0 (or bytes 0))))
    (cond ((>= b (* 1024 1024 1024)) (format nil "~,2F GiB" (/ b 1073741824d0)))
          ((>= b (* 1024 1024)) (format nil "~,1F MiB" (/ b 1048576d0)))
          ((>= b 1024) (format nil "~,1F KiB" (/ b 1024d0)))
          (t (format nil "~D B" b)))))

(defun format-rate-short (bps)
  (let ((b (max 0d0 (float (or bps 0) 0d0))))
    (cond ((>= b 1048576d0) (format nil "~,1F MB/s" (/ b 1048576d0)))
          ((>= b 1024d0) (format nil "~,1F KB/s" (/ b 1024d0)))
          (t (format nil "~D B/s" (round b))))))

(defun trim-line (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline #\Nul) (or s "")))

(defun read-file-string-bounded (path &optional (limit 8192))
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let* ((buf (make-array limit :element-type '(unsigned-byte 8)))
               (n (read-sequence buf in)))
          (sb-ext:octets-to-string buf :end n :external-format '(:utf-8 :replacement #\?))))
    (error () nil)))

(defun read-first-line (path)
  (let ((text (read-file-string-bounded path 512)))
    (when text
      (let ((nl (position #\Newline text)))
        (trim-line (if nl (subseq text 0 nl) text))))))

(defun read-int-file (path)
  (let ((s (read-first-line path)))
    (when (and s (plusp (length s)))
      (ignore-errors (parse-integer s :junk-allowed t)))))

(defun read-symlink-safe (path)
  (handler-case (sb-posix:readlink path)
    (error () nil)))

(defun split-whitespace (s)
  (let ((res nil) (n (length s)) (i 0))
    (loop while (< i n) do
      (loop while (and (< i n) (member (char s i) '(#\Space #\Tab #\Return #\Newline))) do (incf i))
      (let ((start i))
        (loop while (and (< i n) (not (member (char s i) '(#\Space #\Tab #\Return #\Newline)))) do (incf i))
        (when (> i start) (push (subseq s start i) res))))
    (nreverse res)))

;;; ---------------------------------------------------------------------------
;;; OS Process Model & /proc Readers
;;; ---------------------------------------------------------------------------

(defclass os-process ()
  ((pid :initarg :pid :reader process-pid)
   (ppid :initarg :ppid :initform 0 :reader process-ppid)
   (name :initarg :name :reader process-name)
   (state :initarg :state :reader process-state)
   (uid :initarg :uid :reader process-uid)
   (start :initarg :start :reader process-start)
   (rss :initarg :rss :reader process-rss)
   (vsize :initarg :vsize :initform 0 :reader process-vsize)
   (threads :initarg :threads :initform 1 :reader process-threads)
   (nice :initarg :nice :initform 0 :reader process-nice)
   (total-ticks :initarg :total-ticks :initform 0 :reader process-total-ticks)
   (cpu :initarg :cpu :reader process-cpu)
   (delta-cpu :initarg :delta-cpu :initform nil :accessor process-delta-cpu)))

(define-presentation-type os-process (presentation-object)
  "A Linux process identified by PID and start ticks.")

(defmethod present-object ((p os-process))
  (values 'os-process (format nil "~A [~D]" (process-name p) (process-pid p))))

(defmethod inspect-object ((p os-process) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (nth-value 1 (present-object p))
          (format nil "PID ~D   PPID ~D   State ~A   UID ~D"
                  (process-pid p) (process-ppid p) (process-state p) (process-uid p))
          (format nil "Threads ~D   Nice ~D" (process-threads p) (process-nice p))
          (format nil "Resident memory   ~:D bytes (~A)" (process-rss p) (format-bytes-short (process-rss p)))
          (format nil "Virtual memory    ~A" (format-bytes-short (process-vsize p)))
          (format nil "Live CPU          ~:[sampling...~;~:*~,1F%~]" (process-delta-cpu p))
          (format nil "Lifetime CPU      ~:[unavailable~;~:*~,2F%~]" (process-cpu p))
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
              (let* ((start (field 22))
                     (hz (clock-hz))
                     (ticks (+ (field 14) (field 15)))
                     (age (and (numberp hz) (- (* uptime hz) start))))
                (make-instance 'os-process
                  :pid pid
                  :ppid (field 4)
                  :name (subseq s (1+ left) right)
                  :state (aref fields 0)
                  :uid (sb-posix:stat-uid (sb-posix:fstat (sb-sys:fd-stream-fd in)))
                  :nice (field 19)
                  :threads (max 1 (field 20))
                  :vsize (max 0 (field 23))
                  :rss (* *page-bytes* (max 0 (field 24)))
                  :start start
                  :total-ticks ticks
                  :cpu (when age (if (plusp age) (/ (* 100d0 ticks) age) 0d0)))))))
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

(defun send-signal-to-process (p signal &optional (signal-name "signal"))
  "Race-safely send SIGNAL to P using pidfd_open + start-tick verification."
  (unless (signal-eligible-p p) (error "Protected process"))
  (let ((fd (%pidfd-open (process-pid p) 0)))
    (when (minusp fd) (error "Cannot acquire PID ~D (errno ~D)" (process-pid p) (sb-alien:get-errno)))
    (unwind-protect
         (let ((live (read-process (process-pid p))))
           (unless (and (same-process-p p live) (signal-eligible-p live))
             (error "Selected process has exited or changed owner"))
           (when (minusp (%pidfd-send fd signal (sb-sys:int-sap 0) 0))
             (error "~A refused (errno ~D)" signal-name (sb-alien:get-errno))))
      (sb-posix:close fd))))

(defun terminate-selected-process (p)
  (send-signal-to-process p sb-posix:sigterm "SIGTERM"))

;;; ---------------------------------------------------------------------------
;;; Process Drill-Down Presentations (FDs, Memory Maps, Threads, Detail)
;;; ---------------------------------------------------------------------------

(defclass process-fd ()
  ((number :initarg :number :reader fd-number)
   (kind :initarg :kind :reader fd-kind)
   (target :initarg :target :reader fd-target)))

(define-presentation-type process-fd (presentation-object)
  "An open file descriptor owned by a Linux process.")

(defmethod present-object ((fd process-fd))
  (values 'process-fd (format nil "fd ~D (~A) -> ~A" (fd-number fd) (fd-kind fd) (fd-target fd))))

(defmethod inspect-object ((fd process-fd) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "FD ~D" (fd-number fd))
          (format nil "Kind   ~A" (fd-kind fd))
          (format nil "Target ~A" (fd-target fd)))))

(defclass process-map ()
  ((range :initarg :range :reader map-range)
   (perms :initarg :perms :reader map-perms)
   (size :initarg :size :reader map-size)
   (pathname :initarg :pathname :reader map-pathname)))

(define-presentation-type process-map (presentation-object)
  "A virtual memory mapping from /proc/PID/maps.")

(defmethod present-object ((m process-map))
  (values 'process-map (format nil "~A ~A ~A" (map-perms m) (format-bytes-short (map-size m)) (map-pathname m))))

(defmethod inspect-object ((m process-map) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Range  ~A" (map-range m))
          (format nil "Perms  ~A" (map-perms m))
          (format nil "Size   ~A (~:D bytes)" (format-bytes-short (map-size m)) (map-size m))
          (format nil "Backing ~A" (map-pathname m)))))

(defclass process-thread ()
  ((tid :initarg :tid :reader thread-tid)
   (name :initarg :name :reader thread-name)
   (state :initarg :state :reader thread-state)
   (ticks :initarg :ticks :reader thread-ticks)))

(define-presentation-type process-thread (presentation-object)
  "A Linux kernel thread (task) belonging to a process.")

(defmethod present-object ((th process-thread))
  (values 'process-thread (format nil "~A [tid ~D]" (thread-name th) (thread-tid th))))

(defmethod inspect-object ((th process-thread) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "TID ~D   ~A" (thread-tid th) (thread-name th))
          (format nil "State ~A   CPU ticks ~:D" (thread-state th) (thread-ticks th)))))

(defstruct process-detail
  (pid 0)
  (cmdline "")
  (exe nil)
  (cwd nil)
  (cgroup "")
  (vm-peak-kib 0)
  (vm-size-kib 0)
  (vm-rss-kib 0)
  (rss-anon-kib 0)
  (rss-file-kib 0)
  (vm-swap-kib 0)
  (vol-ctxt 0)
  (nonvol-ctxt 0)
  (io-read-bytes nil)
  (io-write-bytes nil)
  (fds nil)
  (maps nil)
  (tasks nil))

(defun classify-fd-target (target)
  (cond ((null target) :unknown)
        ((and (>= (length target) 7) (string= target "socket:" :end1 7)) :socket)
        ((and (>= (length target) 5) (string= target "pipe:" :end1 5)) :pipe)
        ((and (>= (length target) 11) (string= target "anon_inode:" :end1 11)) :anon)
        ((and (>= (length target) 5) (string= target "/dev/" :end1 5)) :device)
        ((and (plusp (length target)) (char= (char target 0) #\/)) :file)
        (t :other)))

(defun read-process-cmdline (pid)
  (handler-case
      (with-open-file (in (format nil "/proc/~D/cmdline" pid) :element-type '(unsigned-byte 8))
        (let* ((buf (make-array 1024 :element-type '(unsigned-byte 8)))
               (n (read-sequence buf in)))
          (if (zerop n) ""
              (let ((s (sb-ext:octets-to-string buf :end n :external-format '(:utf-8 :replacement #\?))))
                (trim-line (substitute #\Space #\Nul s))))))
    (error () "")))

(defun parse-kib-line (line)
  (let ((colon (position #\: line)))
    (when colon
      (or (ignore-errors (parse-integer line :start (1+ colon) :junk-allowed t)) 0))))

(defun read-process-fds (pid &optional (limit 200))
  (let ((dir (format nil "/proc/~D/fd/" pid))
        (result nil) (count 0))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (when (< count limit)
           (let ((name (file-namestring p)))
             (when (and (plusp (length name)) (every #'digit-char-p name))
               (let ((target (read-symlink-safe (format nil "/proc/~D/fd/~A" pid name))))
                 (when target
                   (incf count)
                   (push (make-instance 'process-fd
                           :number (parse-integer name)
                           :kind (classify-fd-target target)
                           :target target)
                         result)))))))
       dir :files :as-files :directories nil :classify-symlinks nil))
    (sort result #'< :key #'fd-number)))

(defun read-process-maps (pid &optional (limit 120))
  (let ((result nil) (count 0))
    (ignore-errors
      (with-open-file (in (format nil "/proc/~D/maps" pid))
        (loop for line = (read-line in nil nil)
              while (and line (< count limit)) do
                (let* ((sp1 (position #\Space line))
                       (dash (and sp1 (position #\- line :end sp1)))
                       (sp2 (and sp1 (position #\Space line :start (1+ sp1)))))
                  (when (and sp1 dash sp2)
                    (let* ((start (ignore-errors (parse-integer line :end dash :radix 16)))
                           (end (ignore-errors (parse-integer line :start (1+ dash) :end sp1 :radix 16)))
                           (perms (subseq line (1+ sp1) sp2))
                           ;; Pathname starts after the 5th whitespace-delimited field, if present.
                           (parts (split-whitespace line))
                           (backing (if (> (length parts) 5)
                                        (let ((p5 (search (sixth parts) line)))
                                          (if p5 (trim-line (subseq line p5)) "[anonymous]"))
                                        "[anonymous]")))
                      (when (and start end (>= end start))
                        (incf count)
                        (push (make-instance 'process-map
                                :range (subseq line 0 sp1)
                                :perms perms
                                :size (- end start)
                                :pathname backing)
                              result))))))))
    (nreverse result)))

(defun read-process-tasks (pid &optional (limit 128))
  (let ((dir (format nil "/proc/~D/task/" pid))
        (result nil) (count 0))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (when (< count limit)
           (let ((name (file-namestring p)))
             (when (and (plusp (length name)) (every #'digit-char-p name))
               (let ((raw (read-file-string-bounded (format nil "/proc/~D/task/~A/stat" pid name) 2048)))
                 (when raw
                   (let* ((left (position #\( raw)) (right (position #\) raw :from-end t))
                          (fields (and left right (< left right) (< (+ right 2) (length raw))
                                       (coerce (uiop:split-string (subseq raw (+ right 2)) :separator " ") 'vector))))
                     (when (and fields (>= (length fields) 14))
                       (incf count)
                       (push (make-instance 'process-thread
                               :tid (parse-integer name)
                               :name (subseq raw (1+ left) right)
                               :state (aref fields 0)
                               :ticks (+ (or (ignore-errors (parse-integer (aref fields 11))) 0)
                                         (or (ignore-errors (parse-integer (aref fields 12))) 0)))
                             result)))))))))
       dir :files nil :directories :as-files :classify-symlinks nil))
    (sort result #'< :key #'thread-tid)))

(defun read-process-detail (proc)
  "Read rich drill-down information for OS-PROCESS without reading /proc/PID/environ."
  (let* ((pid (process-pid proc))
         (detail (make-process-detail
                  :pid pid
                  :cmdline (read-process-cmdline pid)
                  :exe (read-symlink-safe (format nil "/proc/~D/exe" pid))
                  :cwd (read-symlink-safe (format nil "/proc/~D/cwd" pid))
                  :cgroup (or (read-first-line (format nil "/proc/~D/cgroup" pid)) "")
                  :fds (read-process-fds pid)
                  :maps (read-process-maps pid)
                  :tasks (read-process-tasks pid))))
    (ignore-errors
      (with-open-file (in (format nil "/proc/~D/status" pid))
        (loop for line = (read-line in nil nil) while line do
          (cond ((and (>= (length line) 7) (string= line "VmPeak:" :end1 7))
                 (setf (process-detail-vm-peak-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 7) (string= line "VmSize:" :end1 7))
                 (setf (process-detail-vm-size-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 6) (string= line "VmRSS:" :end1 6))
                 (setf (process-detail-vm-rss-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 8) (string= line "RssAnon:" :end1 8))
                 (setf (process-detail-rss-anon-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 8) (string= line "RssFile:" :end1 8))
                 (setf (process-detail-rss-file-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 7) (string= line "VmSwap:" :end1 7))
                 (setf (process-detail-vm-swap-kib detail) (parse-kib-line line)))
                ((and (>= (length line) 24) (string= line "voluntary_ctxt_switches:" :end1 24))
                 (setf (process-detail-vol-ctxt detail) (parse-kib-line line)))
                ((and (>= (length line) 27) (string= line "nonvoluntary_ctxt_switches:" :end1 27))
                 (setf (process-detail-nonvol-ctxt detail) (parse-kib-line line)))))))
    (ignore-errors
      (with-open-file (in (format nil "/proc/~D/io" pid))
        (loop for line = (read-line in nil nil) while line do
          (cond ((and (>= (length line) 11) (string= line "read_bytes:" :end1 11))
                 (setf (process-detail-io-read-bytes detail) (parse-kib-line line)))
                ((and (>= (length line) 12) (string= line "write_bytes:" :end1 12))
                 (setf (process-detail-io-write-bytes detail) (parse-kib-line line)))))))
    detail))

;;; ---------------------------------------------------------------------------
;;; Safe Lisp Predicate Filter (MIT-Hacker Query DSL)
;;; ---------------------------------------------------------------------------

(defun eval-process-expr (expr proc)
  "Safely evaluate a whitelisted Lisp predicate EXPR against OS-PROCESS."
  (cond
    ((or (numberp expr) (stringp expr) (characterp expr) (eq expr t) (null expr)) expr)
    ((symbolp expr)
     (let ((key (symbol-name expr)))
       (cond ((string-equal key "PID") (process-pid proc))
             ((string-equal key "PPID") (process-ppid proc))
             ((string-equal key "NAME") (process-name proc))
             ((string-equal key "STATE") (process-state proc))
             ((string-equal key "UID") (process-uid proc))
             ((string-equal key "RSS") (/ (process-rss proc) 1048576d0))
             ((string-equal key "RSS-BYTES") (process-rss proc))
             ((string-equal key "VSIZE") (/ (process-vsize proc) 1048576d0))
             ((string-equal key "CPU") (or (process-delta-cpu proc) (process-cpu proc) 0d0))
             ((string-equal key "LIFETIME-CPU") (or (process-cpu proc) 0d0))
             ((string-equal key "DELTA-CPU") (or (process-delta-cpu proc) 0d0))
             ((string-equal key "THREADS") (process-threads proc))
             ((string-equal key "NICE") (process-nice proc))
             (t (error "Unknown field ~A" key)))))
    ((consp expr)
     (let ((op (and (symbolp (car expr)) (symbol-name (car expr))))
           (args (cdr expr)))
       (unless op (error "Operator must be a symbol"))
       (cond
         ((string-equal op "AND") (every (lambda (a) (eval-process-expr a proc)) args))
         ((string-equal op "OR") (some (lambda (a) (eval-process-expr a proc)) args))
         ((string-equal op "NOT") (not (eval-process-expr (first args) proc)))
         ((string-equal op "=") (apply #'= (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "/=") (apply #'/= (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "<") (apply #'< (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "<=") (apply #'<= (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op ">") (apply #'> (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op ">=") (apply #'>= (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "+") (apply #'+ (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "-") (apply #'- (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "*") (apply #'* (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "/") (apply #'/ (mapcar (lambda (a) (eval-process-expr a proc)) args)))
         ((string-equal op "SEARCH")
          (let ((needle (princ-to-string (eval-process-expr (first args) proc)))
                (hay (princ-to-string (eval-process-expr (second args) proc))))
            (not (null (search needle hay :test #'char-equal)))))
         ((or (string-equal op "STRING-EQUAL") (string-equal op "EQUAL"))
          (string-equal (princ-to-string (eval-process-expr (first args) proc))
                        (princ-to-string (eval-process-expr (second args) proc))))
         (t (error "Unsupported operator ~A" op)))))
    (t (error "Unsupported expression ~S" expr))))

(defun compile-process-filter (query)
  "Return (values predicate mode-note). If QUERY starts with '(', parse as a safe
Lisp predicate over os-process fields (pid, ppid, name, state, uid, rss [MiB],
cpu, threads, nice). Otherwise use case-insensitive substring matching."
  (let ((trimmed (trim-line query)))
    (cond
      ((zerop (length trimmed))
       (values (constantly t) nil))
      ((char= (char trimmed 0) #\()
       (handler-case
           (let ((*read-eval* nil)
                 (*readtable* (copy-readtable nil))
                 (*package* (find-package :generix.process-inspector)))
             (set-macro-character #\# (lambda (s c) (declare (ignore s c)) (error "Dispatch macro disallowed")))
             (multiple-value-bind (form end) (read-from-string trimmed)
               (if (< end (length trimmed))
                   (values (constantly t) "Lisp filter: trailing characters")
                   (values (lambda (p) (ignore-errors (not (null (eval-process-expr form p)))))
                           (format nil "Lisp predicate: ~A" trimmed)))))
         (error ()
           (values (constantly t) "Lisp filter: editing..."))))
      (t
       (values (lambda (p)
                 (or (search trimmed (process-name p) :test #'char-equal)
                     (search trimmed (write-to-string (process-pid p)))))
               nil)))))

(defun process-matches-filter-p (proc query)
  (funcall (compile-process-filter query) proc))

;;; ---------------------------------------------------------------------------
;;; lilac-init PID 1 v0 Control Socket (read-only)
;;; ---------------------------------------------------------------------------

(defclass init-service ()
  ((properties :initarg :properties :reader service-properties)))

(defun service-name (s) (getf (service-properties s) :name))
(defun service-state (s) (getf (service-properties s) :state))

(define-presentation-type init-service (presentation-object)
  "A read-only lilac-init service snapshot.")

(defmethod present-object ((s init-service))
  (values 'init-service (princ-to-string (service-name s))))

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

;;; ---------------------------------------------------------------------------
;;; SBCL Thread Presentation
;;; ---------------------------------------------------------------------------

(defclass lisp-thread-entry ()
  ((name :initarg :name :reader lisp-thread-name)
   (alive-p :initarg :alive-p :reader lisp-thread-alive-p)
   (thread :initarg :thread :reader lisp-thread-object)))

(define-presentation-type lisp-thread-entry (presentation-object)
  "A live Common Lisp thread inside the Generix SBCL image.")

(defmethod present-object ((e lisp-thread-entry))
  (values 'lisp-thread-entry (format nil "~A (~A)" (lisp-thread-name e) (if (lisp-thread-alive-p e) "alive" "dead"))))

(defmethod inspect-object ((e lisp-thread-entry) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "SBCL Thread: ~A" (lisp-thread-name e))
          (format nil "Status: ~A" (if (lisp-thread-alive-p e) "Alive" "Terminated"))
          (format nil "Object: ~S" (lisp-thread-object e)))))

;;; ---------------------------------------------------------------------------
;;; Host & SBCL Hardware Telemetry Sampler (Ring Buffers)
;;; ---------------------------------------------------------------------------

(defconstant +telemetry-history-len+ 60)

(defun make-ring (&optional (n +telemetry-history-len+))
  (make-array n :initial-element 0f0))

(defun push-ring (vec val)
  (let ((n (length vec))
        (fv (float (or val 0) 0f0)))
    (loop for i from 0 below (1- n) do (setf (aref vec i) (aref vec (1+ i))))
    (setf (aref vec (1- n)) fv)
    vec))

(defstruct (host-telemetry (:conc-name telemetry-))
  ;; Timing & previous counters
  (last-sample-ms nil)
  (prev-cpu nil)           ; alist of (tag total idle sys)
  (prev-proc-total nil)    ; aggregate ticks paired with prev-proc-ticks
  (prev-proc-ticks (make-hash-table :test #'eql))
  (prev-disk nil)          ; (read-sectors . write-sectors)
  (prev-net nil)           ; (rx-bytes . tx-bytes)
  (prev-consed nil)
  ;; CPU
  (cpu-pct 0)
  (cpu-sys-pct 0)
  (core-pcts #())
  (cpu-history (make-ring))
  (cpu-sys-history (make-ring))
  ;; Memory & Swap
  (mem-total-kib 0)
  (mem-used-kib 0)
  (mem-avail-kib 0)
  (mem-cached-kib 0)
  (mem-pct 0)
  (mem-history (make-ring))
  (swap-total-kib 0)
  (swap-used-kib 0)
  (swap-pct 0)
  ;; Linux PSI (some avg10 / full avg10)
  (psi-cpu nil)
  (psi-mem nil)
  (psi-io nil)
  ;; GPU
  (gpu-name nil)
  (gpu-pct nil)
  (gpu-vram-used nil)
  (gpu-vram-total nil)
  (gpu-temp-c nil)
  (gpu-history (make-ring))
  ;; Disk & Net I/O
  (disk-read-bps 0d0)
  (disk-write-bps 0d0)
  (disk-history (make-ring))
  (net-rx-bps 0d0)
  (net-tx-bps 0d0)
  (net-history (make-ring))
  ;; Load & Thermals
  (loadavg "")
  (thermals nil)           ; list of (label . temp-c)
  ;; SBCL Lisp VM
  (sbcl-used-bytes 0)
  (sbcl-limit-bytes 1)
  (sbcl-cons-bps 0d0)
  (sbcl-gc-ms 0)
  (sbcl-history (make-ring))
  (sbcl-threads nil))

(defun parse-proc-stat ()
  (let ((rows nil))
    (ignore-errors
      (with-open-file (in "/proc/stat")
        (loop for line = (read-line in nil nil) while line do
          (when (and (>= (length line) 3) (string= line "cpu" :end1 3))
            (let* ((parts (split-whitespace line))
                   (tag (first parts))
                   (nums (mapcar (lambda (x) (or (ignore-errors (parse-integer x)) 0)) (rest parts))))
              (when (>= (length nums) 4)
                (let* ((user (nth 0 nums))
                       (nice (nth 1 nums))
                       (sys (nth 2 nums))
                       (idle (nth 3 nums))
                       (iowait (or (nth 4 nums) 0))
                       (irq (or (nth 5 nums) 0))
                       (softirq (or (nth 6 nums) 0))
                       (steal (or (nth 7 nums) 0))
                       (total (+ user nice sys idle iowait irq softirq steal))
                       (idle-all (+ idle iowait))
                       (sys-all (+ sys irq softirq)))
                  (push (list tag total idle-all sys-all) rows))))))))
    (nreverse rows)))

(defun parse-proc-meminfo ()
  (let ((tbl (make-hash-table :test #'equal)))
    (ignore-errors
      (with-open-file (in "/proc/meminfo")
        (loop for line = (read-line in nil nil) while line do
          (let ((colon (position #\: line)))
            (when colon
              (setf (gethash (subseq line 0 colon) tbl) (parse-kib-line line)))))))
    tbl))

(defun parse-psi-avg10 (path)
  (let ((some-v nil) (full-v nil))
    (ignore-errors
      (with-open-file (in path)
        (loop for line = (read-line in nil nil) while line do
          (let ((pos (search "avg10=" line)))
            (when pos
              (let ((val (ignore-errors (read-from-string line nil nil :start (+ pos 6)))))
                (when (numberp val)
                  (cond ((and (>= (length line) 4) (string= line "some" :end1 4)) (setf some-v (float val 0f0)))
                        ((and (>= (length line) 4) (string= line "full" :end1 4)) (setf full-v (float val 0f0)))))))))))
    (when (or some-v full-v) (cons (or some-v 0f0) (or full-v 0f0)))))

(defun read-gpu-snapshot ()
  (let ((best nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (let ((name (file-namestring p)))
           (when (and (>= (length name) 5) (string= name "card" :end1 4)
                      (every #'digit-char-p (subseq name 4)))
             (let* ((dev (format nil "/sys/class/drm/~A/device/" name))
                    (busy (read-int-file (concatenate 'string dev "gpu_busy_percent")))
                    (vused (read-int-file (concatenate 'string dev "mem_info_vram_used")))
                    (vtot (read-int-file (concatenate 'string dev "mem_info_vram_total")))
                    (temp nil))
               (when (or busy vtot)
                 (ignore-errors
                   (sb-ext:map-directory
                    (lambda (hp)
                      (let ((t1 (read-int-file (format nil "~Atemp1_input" (namestring hp)))))
                        (when (and t1 (null temp)) (setf temp (round t1 1000)))))
                    (concatenate 'string dev "hwmon/") :files nil :directories :as-files))
                 (unless best
                   (setf best (list :name name :busy busy :vram-used vused :vram-total vtot :temp temp))))))))
       #p"/sys/class/drm/" :files :as-files :directories :as-files :classify-symlinks nil))
    best))

(defun read-thermal-sensors (&optional (limit 8))
  (let ((res nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (hp)
         (let* ((dir (uiop:ensure-directory-pathname hp))
                (chip (or (read-first-line (merge-pathnames "name" dir)) (file-namestring hp))))
           (loop for i from 1 to 6
                 for raw = (read-int-file (merge-pathnames (format nil "temp~D_input" i) dir))
                 when (and raw (> raw 0) (< raw 160000)) do
                   (let* ((lbl (read-first-line (merge-pathnames (format nil "temp~D_label" i) dir)))
                          (full (if (and lbl (plusp (length lbl)))
                                    (format nil "~A/~A" chip lbl)
                                    (format nil "~A #~D" chip i))))
                     (push (cons full (round raw 1000)) res)))))
       #p"/sys/class/hwmon/" :files nil :directories :as-files :classify-symlinks nil))
    (subseq (sort res #'> :key #'cdr) 0 (min limit (length res)))))

(defun real-block-dev-p (name)
  (and (plusp (length name))
       (or (and (>= (length name) 4) (string= name "nvme" :end1 4) (null (search "p" name :start2 4)))
           (and (>= (length name) 3) (member (subseq name 0 2) '("sd" "vd" "hd") :test #'string=)
                (every #'alpha-char-p name))
           (and (>= (length name) 7) (string= name "mmcblk" :end1 6) (null (search "p" name :start2 6))))))

(defun parse-disk-sectors ()
  (let ((read-s 0) (write-s 0))
    (ignore-errors
      (with-open-file (in "/proc/diskstats")
        (loop for line = (read-line in nil nil) while line do
          (let ((parts (split-whitespace line)))
            (when (and (>= (length parts) 10) (real-block-dev-p (third parts)))
              (incf read-s (or (ignore-errors (parse-integer (nth 5 parts))) 0))
              (incf write-s (or (ignore-errors (parse-integer (nth 9 parts))) 0)))))))
    (cons read-s write-s)))

(defun parse-net-bytes ()
  (let ((rx 0) (tx 0))
    (ignore-errors
      (with-open-file (in "/proc/net/dev")
        (read-line in nil nil) (read-line in nil nil)
        (loop for line = (read-line in nil nil) while line do
          (let ((colon (position #\: line)))
            (when colon
              (let ((iface (trim-line (subseq line 0 colon))))
                (unless (string= iface "lo")
                  (let ((parts (split-whitespace (subseq line (1+ colon)))))
                    (when (>= (length parts) 9)
                      (incf rx (or (ignore-errors (parse-integer (nth 0 parts))) 0))
                      (incf tx (or (ignore-errors (parse-integer (nth 8 parts))) 0)))))))))))
    (cons rx tx)))

(defun monotonic-ms ()
  (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun sample-cpu-telemetry (tel stat processes)
  "Update CPU histories from parsed /proc/stat rows and any concurrent process survey."
  (let ((prev (telemetry-prev-cpu tel))
        (agg-total nil))
    ;; 1. CPU aggregate + per-core deltas
    (let ((core-list nil))
      (dolist (row stat)
        (destructuring-bind (tag total idle sys) row
          (let ((old (assoc tag prev :test #'string=)))
            (let* ((dt (if old (max 0 (- total (second old))) 0))
                   (di (if old (max 0 (- idle (third old))) 0))
                   (ds (if old (max 0 (- sys (fourth old))) 0))
                   (pct (if (plusp dt) (max 0 (min 100 (round (* 100 (- dt di)) dt))) 0))
                   (spct (if (plusp dt) (max 0 (min 100 (round (* 100 ds) dt))) 0)))
              (if (string= tag "cpu")
                  (progn
                    (when (and old (< total (second old)))
                      (setf (telemetry-prev-proc-total tel) nil))
                    (setf agg-total total
                          (telemetry-cpu-pct tel) pct
                          (telemetry-cpu-sys-pct tel) spct))
                  (push pct core-list))))))
      (setf (telemetry-core-pcts tel) (coerce (nreverse core-list) 'vector)
            (telemetry-prev-cpu tel) stat)
      (push-ring (telemetry-cpu-history tel) (telemetry-cpu-pct tel))
      (push-ring (telemetry-cpu-sys-history tel) (telemetry-cpu-sys-pct tel)))
    ;; Hardware and Lisp VM advance prev-cpu without a process survey.
    ;; Compare the process counters only across two corresponding totals.
    (when processes
      (let* ((ncores (max 1 (length (telemetry-core-pcts tel))))
             (old-total (telemetry-prev-proc-total tel))
             (agg-delta (if (and agg-total old-total) (- agg-total old-total) 0))
             (prev-tbl (telemetry-prev-proc-ticks tel))
             (next-tbl (make-hash-table :test #'eql)))
        (dolist (p processes)
          (let* ((pid (process-pid p))
                 (cur (cons (process-start p) (process-total-ticks p)))
                 (old (gethash pid prev-tbl)))
            (setf (gethash pid next-tbl) cur)
            (setf (process-delta-cpu p)
                  (when (and old (= (car old) (car cur)) (plusp agg-delta))
                    (let ((dp (max 0 (- (cdr cur) (cdr old)))))
                      (min (* 100d0 ncores) (/ (* 100d0 ncores dp) agg-delta)))))))
        (setf (telemetry-prev-proc-ticks tel) next-tbl
              (telemetry-prev-proc-total tel) agg-total)))))

(defun sample-host-telemetry (tel &optional processes)
  "Collect a fresh host + SBCL telemetry snapshot, updating ring buffers and
optional per-process delta CPU percentages in PROCESSES."
  (let* ((now (monotonic-ms))
         (dt-sec (if (telemetry-last-sample-ms tel)
                     (max 0.05d0 (/ (- now (telemetry-last-sample-ms tel)) 1000d0))
                     1.0d0)))
    (sample-cpu-telemetry tel (parse-proc-stat) processes)
    ;; 3. Memory & Swap
    (let* ((mem (parse-proc-meminfo))
           (total (gethash "MemTotal" mem 0))
           (avail (gethash "MemAvailable" mem (gethash "MemFree" mem 0)))
           (cached (+ (gethash "Cached" mem 0) (gethash "Buffers" mem 0)))
           (used (max 0 (- total avail)))
           (pct (if (plusp total) (round (* 100 used) total) 0))
           (stotal (gethash "SwapTotal" mem 0))
           (sfree (gethash "SwapFree" mem 0))
           (sused (max 0 (- stotal sfree)))
           (spct (if (plusp stotal) (round (* 100 sused) stotal) 0)))
      (setf (telemetry-mem-total-kib tel) total
            (telemetry-mem-used-kib tel) used
            (telemetry-mem-avail-kib tel) avail
            (telemetry-mem-cached-kib tel) cached
            (telemetry-mem-pct tel) pct
            (telemetry-swap-total-kib tel) stotal
            (telemetry-swap-used-kib tel) sused
            (telemetry-swap-pct tel) spct)
      (push-ring (telemetry-mem-history tel) pct))
    ;; 4. PSI
    (setf (telemetry-psi-cpu tel) (parse-psi-avg10 "/proc/pressure/cpu")
          (telemetry-psi-mem tel) (parse-psi-avg10 "/proc/pressure/memory")
          (telemetry-psi-io tel) (parse-psi-avg10 "/proc/pressure/io"))
    ;; 5. GPU & Thermals
    (let ((gpu (read-gpu-snapshot)))
      (if gpu
          (setf (telemetry-gpu-name tel) (getf gpu :name)
                (telemetry-gpu-pct tel) (getf gpu :busy)
                (telemetry-gpu-vram-used tel) (getf gpu :vram-used)
                (telemetry-gpu-vram-total tel) (getf gpu :vram-total)
                (telemetry-gpu-temp-c tel) (getf gpu :temp))
          (setf (telemetry-gpu-name tel) nil (telemetry-gpu-pct tel) nil))
      (push-ring (telemetry-gpu-history tel) (or (telemetry-gpu-pct tel) 0)))
    (setf (telemetry-thermals tel) (read-thermal-sensors 8))
    ;; 6. Disk & Net I/O
    (let ((disk (parse-disk-sectors)))
      (when (telemetry-prev-disk tel)
        (let ((rbps (/ (* 512d0 (max 0 (- (car disk) (car (telemetry-prev-disk tel))))) dt-sec))
              (wbps (/ (* 512d0 (max 0 (- (cdr disk) (cdr (telemetry-prev-disk tel))))) dt-sec)))
          (setf (telemetry-disk-read-bps tel) rbps
                (telemetry-disk-write-bps tel) wbps)
          (push-ring (telemetry-disk-history tel) (/ (+ rbps wbps) 1048576d0))))
      (setf (telemetry-prev-disk tel) disk))
    (let ((net (parse-net-bytes)))
      (when (telemetry-prev-net tel)
        (let ((rx (/ (max 0 (- (car net) (car (telemetry-prev-net tel)))) dt-sec))
              (tx (/ (max 0 (- (cdr net) (cdr (telemetry-prev-net tel)))) dt-sec)))
          (setf (telemetry-net-rx-bps tel) rx
                (telemetry-net-tx-bps tel) tx)
          (push-ring (telemetry-net-history tel) (/ (+ rx tx) 1024d0))))
      (setf (telemetry-prev-net tel) net))
    ;; 7. Loadavg
    (setf (telemetry-loadavg tel) (or (read-first-line "/proc/loadavg") ""))
    ;; 8. SBCL VM telemetry
    (let* ((used (sb-kernel:dynamic-usage))
           (limit (max 1 (sb-ext:dynamic-space-size)))
           (consed (sb-ext:get-bytes-consed))
           (cons-bps (if (telemetry-prev-consed tel)
                         (/ (max 0 (- consed (telemetry-prev-consed tel))) dt-sec)
                         0d0))
           (gc-ms (truncate (* 1000 sb-ext:*gc-run-time*) internal-time-units-per-second)))
      (setf (telemetry-sbcl-used-bytes tel) used
            (telemetry-sbcl-limit-bytes tel) limit
            (telemetry-sbcl-cons-bps tel) cons-bps
            (telemetry-sbcl-gc-ms tel) gc-ms
            (telemetry-prev-consed tel) consed
            (telemetry-sbcl-threads tel)
            (loop for th in (sb-thread:list-all-threads)
                  collect (make-instance 'lisp-thread-entry
                            :name (or (sb-thread:thread-name th) "unnamed")
                            :alive-p (sb-thread:thread-alive-p th)
                            :thread th)))
      (push-ring (telemetry-sbcl-history tel) (/ used 1048576d0)))
    (setf (telemetry-last-sample-ms tel) now)
    tel))
