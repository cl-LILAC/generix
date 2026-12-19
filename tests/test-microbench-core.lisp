;;;; Headless test suite for generix/microbench-core (zero Wayland/GUI deps).

(require :asdf)
(asdf:load-asd (merge-pathnames "generix.asd" *default-pathname-defaults*))
(asdf:load-system "generix/microbench-core")

(defpackage #:generix.microbench-core-tests
  (:use #:cl #:generix.microbench))

(in-package #:generix.microbench-core-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (name ok)
  (if ok
      (progn (incf *pass*) (format t "  [PASS] ~A~%" name))
      (progn (incf *fail*) (format t "  [FAIL] ~A~%" name))))

(defun %temp-dir ()
  (let ((dir (format nil "/tmp/mb-core-test-~D-~D/"
                     (sb-posix:getpid) (get-internal-real-time))))
    (ensure-directories-exist (merge-pathnames "sentinel" dir))
    dir))

(defun %rm-rf (dir)
  (when (probe-file dir)
    (ignore-errors
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname dir)
                                  :validate t :if-does-not-exist :ignore))))

;;; ============================================================================
;;; 1. Shim & PTY Serial Session (Read, Write, GC-Barrier Safety, Log Parsing)
;;; ============================================================================
(format t "=== MicroBench Core Tests ===~%")
(check "shim-loads" (ensure-microbench-shim))
(check "monotonic-ms-positive" (> (monotonic-ms) 0))
(check "pid-alive-self" (pid-alive-p (sb-posix:getpid)))
(check "pid-alive-dead" (not (pid-alive-p 9999999)))

(multiple-value-bind (mfd sfd spath) (open-pty-pair)
  (unwind-protect
       (progn
         (check "pty-pair-opened" (and (>= mfd 0) (>= sfd 0) (plusp (length spath))))
         (let ((sess (make-serial-session "test-esp32" :device-path spath :baud 115200))
               (hooked nil))
           (session-add-line-hook sess (lambda (s ln)
                                         (declare (ignore s))
                                         (push (serial-line-text ln) hooked)))
           (check "session-connect-pty" (session-connect sess))
           (check "session-registered" (eq sess (find-active-session "test-esp32")))
           ;; Force full GC so read-buf survives into older generation (tests bounce buffer!)
           (sb-ext:gc :full t)
           ;; Write ESP-IDF ANSI log + uLisp prompt from master side into slave side
           (let* ((msg (format nil "~C[0;32mI (1234) wifi: connected rssi=-54 heap=182000~C[0m~%E (1300) panic: Backtrace: 0x400d1234:0x3ffb1000 0x400d5678:0x3ffb1020~%12345> ~%"
                               #\Escape #\Escape))
                  (octets (sb-ext:string-to-octets msg :external-format :utf-8)))
             (sb-sys:with-pinned-objects (octets)
               (generix.microbench::%mb-serial-write mfd (sb-sys:vector-sap octets) (length octets))))
           (sleep 0.05)
           (let ((lines (session-poll sess)))
             (check "session-polled-3-lines" (= (length lines) 3))
             (check "esp-idf-info-parsed"
                    (and (eq (serial-line-level (first lines)) :info)
                         (string= (serial-line-tag (first lines)) "wifi")
                         (serial-line-ansi-p (first lines))
                         (search "connected rssi=-54" (serial-line-text (first lines)))))
             (check "esp-idf-error-parsed"
                    (and (eq (serial-line-level (second lines)) :error)
                         (string= (serial-line-tag (second lines)) "panic")))
             (check "ulisp-prompt-detected" (session-ulisp-detected-p sess))
             (check "line-hook-fired" (= (length hooked) 3)))
           ;; Zero-alloc idle poll when no data waiting
           (check "session-poll-idle-empty" (null (session-poll sess)))
           ;; Filter by level and substring
           (check "session-lines-filter-level"
                  (= (length (session-lines sess :level :error)) 1))
           (check "session-lines-filter-text"
                  (= (length (session-lines sess :filter "wifi")) 1))
           ;; Write from session -> read back on master side
           (session-send-string sess "(+ 1 2)" :line-ending :lf)
           (sleep 0.05)
           (let ((rbuf (make-array 64 :element-type '(unsigned-byte 8))))
             (let ((n (sb-sys:with-pinned-objects (rbuf)
                        (generix.microbench::%mb-serial-read mfd (sb-sys:vector-sap rbuf) 64))))
               (check "session-tx-received"
                      (and (> n 0)
                           (string= (sb-ext:octets-to-string rbuf :end n :external-format :utf-8)
                                    (format nil "(+ 1 2)~%"))))))
           (session-disconnect sess)
           (unregister-active-session sess)
           (check "session-disconnected" (eq (session-state sess) :disconnected))))
    (generix.microbench::%mb-serial-close mfd)
    (generix.microbench::%mb-serial-close sfd)))

;;; ============================================================================
;;; 2. Parsers: Backtrace, Telemetry, Partitions CSV, USB Classification
;;; ============================================================================
(let ((bt (extract-backtrace-addresses
           "Backtrace: 0x400d1234:0x3ffb1000 0x400d5678:0x3ffb1020")))
  (check "backtrace-pairs"
         (and (= (length bt) 2)
              (equal (first bt) '("0x400d1234" . "0x3ffb1000"))
              (equal (second bt) '("0x400d5678" . "0x3ffb1020")))))

(let ((tel (extract-telemetry-pairs "I (10) sensor: rssi=-54, temp=34.5 heap:182000 ok=true")))
  (check "telemetry-pairs"
         (and (= (length tel) 3)
              (= (cdr (assoc "rssi" tel :test #'string=)) -54)
              (= (cdr (assoc "heap" tel :test #'string=)) 182000))))

(let ((parts (parse-partitions-csv
              (format nil "# Name, Type, SubType, Offset, Size, Flags~%~
                           nvs,      data, nvs,     0x9000,  0x5000,~%~
                           otadata,  data, ota,     0xe000,  0x2000,~%~
                           app0,     app,  ota_0,   0x10000, 1536K,~%~
                           spiffs,   data, spiffs,  ,        1M,~%"))))
  (check "partitions-csv-count" (= (length parts) 4))
  (check "partitions-csv-nvs"
         (and (string= (partition-name (first parts)) "nvs")
              (= (partition-offset (first parts)) #x9000)
              (= (partition-size (first parts)) #x5000)))
  (check "partitions-csv-spiffs-auto-offset"
         (let ((sp (fourth parts)))
           (and (string= (partition-name sp) "spiffs")
                (= (partition-offset sp) (+ #x10000 (* 1536 1024)))
                (= (partition-size sp) (* 1024 1024))))))

(check "ignore-valve-steam-puck"
       (default-ignored-usb-p :vid "28de"
                              :by-id-name "usb-Valve_Software_Steam_Controller_Puck_FTJ1162202609-if00"))
(check "keep-espressif-jtag"
       (not (default-ignored-usb-p :vid "303a" :pid "1001"
                                   :by-id-name "usb-Espressif_USB_JTAG_serial_debug_unit_7C:4F:AD:B0:4A:10-if00")))
(check "classify-espressif-jtag"
       (string= (classify-usb-board :vid "303a" :pid "1001") "ESP32 USB-JTAG"))
(check "classify-m5stack"
       (string= (classify-usb-board :by-id-name "usb-Hades2001_M5stack_6152AED04F-if00-port0")
                "M5Stack / ESP32"))
(check "classify-cp2102"
       (string= (classify-usb-board :vid "10c4" :pid "ea60") "ESP32 / CP210x"))

;;; ============================================================================
;;; 3. Config Persistence, Local Board Locks, Dead-PID Reaping & Yield/Reclaim
;;; ============================================================================
(let* ((tmp (%temp-dir))
       (*serial-by-id-dir* (merge-pathnames "by-id/" tmp))
       (*config-path-override* (merge-pathnames "config/microbench.lisp" tmp))
       (*state-dir-override* (merge-pathnames "state/" tmp)))
  (unwind-protect
       (progn
         ;; Aliases, ignore rules, projects, macros
         (set-board-alias "usb-Hades2001_M5stack_6152AED04F-if00-port0" "m5atom")
         (set-board-project "usb-Hades2001_M5stack_6152AED04F-if00-port0" "/tmp/proj-m5")
         (set-board-macros "usb-Hades2001_M5stack_6152AED04F-if00-port0" '(("Ping" . "ping")))
         (let ((cfg (load-microbench-config)))
           (check "config-alias-persisted"
                  (string= (cdr (assoc "usb-Hades2001_M5stack_6152AED04F-if00-port0"
                                       (getf cfg :aliases) :test #'string=))
                           "m5atom"))
           (check "config-project-persisted"
                  (string= (board-project-dir "usb-Hades2001_M5stack_6152AED04F-if00-port0")
                           "/tmp/proj-m5"))
           (check "config-macros-persisted"
                  (equal (board-macros "usb-Hades2001_M5stack_6152AED04F-if00-port0")
                         '(("Ping" . "ping")))))

         ;; Exclusive lock acquire, contention, renew, release
         (multiple-value-bind (l1 busy1)
             (acquire-board-lock "board-a" :holder "agent-1" :scope "flash" :ttl-seconds 60)
           (check "lock-acquired" (and (board-lease-p l1) (null busy1)))
           (multiple-value-bind (l2 busy2)
               (acquire-board-lock "board-a" :holder "agent-2" :scope "monitor" :ttl-seconds 60)
             (check "lock-contention-refused"
                    (and (null l2) (board-lease-p busy2)
                         (string= (lease-holder busy2) "agent-1"))))
           (let ((renewed (renew-board-lock (lease-id l1) :ttl-seconds 120)))
             (check "lock-renewed" (and renewed (> (lease-expires-at renewed) (lease-acquired-at renewed)))))
           (check "lock-listed" (= (length (list-board-locks)) 1))
           (check "lock-released" (release-board-lock (lease-id l1)))
           (check "lock-cleared" (null (board-lock-status "board-a"))))

         ;; Dead-PID stale lock auto-reaped
         (acquire-board-lock "board-stale" :holder "ghost" :scope "crashed" :pid 9999999 :ttl-seconds 300)
         (check "stale-dead-pid-reaped" (null (board-lock-status "board-stale")))

         ;; with-board-lock automatically yields & reclaims an active serial session
         (multiple-value-bind (mfd sfd spath) (open-pty-pair)
           (unwind-protect
                (let ((sess (make-serial-session "board-yield" :device-path spath)))
                  (session-connect sess)
                  (let ((state-inside nil))
                    (with-board-lock ("board-yield" :holder "flasher" :scope "pio upload" :session sess)
                      (setf state-inside (session-state sess)))
                    (check "with-board-lock-yielded-session" (eq state-inside :yielded))
                    (check "with-board-lock-reclaimed-session" (eq (session-state sess) :connected))
                    (check "with-board-lock-released-lock" (null (board-lock-status "board-yield"))))
                  ;; Cross-process external lock detection (different live PID = 1)
                  (acquire-board-lock "board-yield" :holder "ext-mcp" :scope "eval" :pid 1 :ttl-seconds 60)
                  (check "external-lock-triggers-yield"
                         (and (eq (session-check-external-lock sess) :yielded)
                              (eq (session-state sess) :yielded)))
                  (release-board-lock nil :force t :board-id "board-yield")
                  (check "external-lock-release-reclaims"
                         (and (eq (session-check-external-lock sess) :reclaimed)
                              (eq (session-state sess) :connected)))
                  (session-disconnect sess)
                  (unregister-active-session sess))
             (generix.microbench::%mb-serial-close mfd)
             (generix.microbench::%mb-serial-close sfd))))
    (%rm-rf tmp)))

;;; ============================================================================
;;; 4. CLOS Toolchain Backend Registry
;;; ============================================================================
(defclass mock-backend (microbench-backend) ())
(defmethod backend-available-p ((b mock-backend)) t)
(defmethod backend-detect-p ((b mock-backend) dir) (and dir (search "mock-proj" (namestring dir)) t))
(defmethod backend-environments ((b mock-backend) dir) (declare (ignore dir)) '("esp32s3"))

(let ((b (make-instance 'mock-backend :name :mock-test :description "Mock" :priority 99)))
  (unwind-protect
       (progn
         (register-backend b)
         (check "backend-registered" (eq (find-backend :mock-test) b))
         (check "backend-detected" (eq (detect-project-backend "/tmp/mock-proj/") b))
         (check "backend-envs" (equal (backend-environments b "/tmp/mock-proj/") '("esp32s3"))))
    (unregister-backend :mock-test)))

(format t "MicroBench Core: ~D passed, ~D failed~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
