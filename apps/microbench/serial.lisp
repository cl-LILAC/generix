;;;; MicroBench Serial FFI, USB Board Discovery, Config Persistence,
;;;; ESP-IDF/Backtrace/Telemetry/Partition Parsers, and Serial Sessions.

(in-package #:generix.microbench)

;;; ============================================================================
;;; Native Shim FFI (libgenerix_microbench.so)
;;; ============================================================================

(defconstant +poll-in+  1)
(defconstant +poll-out+ 2)
(defconstant +poll-err+ 4)
(defconstant +poll-hup+ 8)

(defvar *microbench-shim-path* nil)
(defvar *microbench-shim-loaded* nil)

(defun %find-microbench-shim ()
  (let* ((env-path (sb-ext:posix-getenv "GENERIX_MICROBENCH_SHIM"))
         (sys-dir (ignore-errors (asdf:system-source-directory "generix/microbench-core")))
         (candidates
           (remove nil
                   (list (when (and *microbench-shim-path* (plusp (length (namestring *microbench-shim-path*))))
                           (pathname *microbench-shim-path*))
                         (when (and env-path (plusp (length env-path)))
                           (pathname env-path))
                         (when sys-dir
                           (merge-pathnames "build/libgenerix_microbench.so" sys-dir))
                         (merge-pathnames "build/libgenerix_microbench.so" *default-pathname-defaults*)
                         #P"/usr/local/lib/generix/libgenerix_microbench.so"))))
    (or (find-if #'probe-file candidates)
        (first candidates))))

(defun ensure-microbench-shim ()
  (unless *microbench-shim-loaded*
    (let ((path (%find-microbench-shim)))
      (unless (and path (probe-file path))
        (error 'microbench-error
               :message (format nil "libgenerix_microbench.so not found (checked ~A; run 'make microbench')"
                                path)))
      (sb-alien:load-shared-object path)
      (setf *microbench-shim-loaded* t)))
  t)

(pushnew (lambda () (setf *microbench-shim-loaded* nil)) sb-ext:*save-hooks*)

(sb-alien:define-alien-routine ("mb_serial_open" %mb-serial-open)
    sb-alien:int (path sb-alien:c-string) (baud sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_set_baud" %mb-serial-set-baud)
    sb-alien:int (fd sb-alien:int) (baud sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_close" %mb-serial-close)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_read" %mb-serial-read)
    sb-alien:int (fd sb-alien:int) (buf (* sb-alien:unsigned-char)) (cap sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_write" %mb-serial-write)
    sb-alien:int (fd sb-alien:int) (buf (* sb-alien:unsigned-char)) (len sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_flush" %mb-serial-flush)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_poll" %mb-serial-poll)
    sb-alien:int
  (fds (* sb-alien:int))
  (n sb-alien:int)
  (timeout-ms sb-alien:int)
  (revents-out (* sb-alien:unsigned-short)))

(sb-alien:define-alien-routine ("mb_serial_set_lines" %mb-serial-set-lines)
    sb-alien:int (fd sb-alien:int) (dtr sb-alien:int) (rts sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_get_lines" %mb-serial-get-lines)
    sb-alien:int (fd sb-alien:int) (dtr-out (* sb-alien:int)) (rts-out (* sb-alien:int)))

(sb-alien:define-alien-routine ("mb_serial_pulse_reset" %mb-serial-pulse-reset)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_serial_pulse_bootloader" %mb-serial-pulse-bootloader)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_monotonic_ms" %mb-monotonic-ms)
    (sb-alien:signed 64))

(sb-alien:define-alien-routine ("mb_pid_alive" %mb-pid-alive)
    sb-alien:int (pid sb-alien:int))

(sb-alien:define-alien-routine ("mb_open_pty_pair" %mb-open-pty-pair)
    sb-alien:int
  (master-fd (* sb-alien:int))
  (slave-fd (* sb-alien:int))
  (slave-path (* sb-alien:char))
  (path-cap sb-alien:int))

(sb-alien:define-alien-routine ("mb_tty_enter_raw" %mb-tty-enter-raw)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_tty_leave_raw" %mb-tty-leave-raw)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("mb_tty_size" %mb-tty-size)
    sb-alien:int (fd sb-alien:int) (rows-out (* sb-alien:int)) (cols-out (* sb-alien:int)))

(defun %ensure-writable-octets (buf cap)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum cap))
  (let ((n (min cap (length buf))))
    (declare (type fixnum n))
    (when (> n 0)
      (loop for i of-type fixnum from 0 below n by 4096
            do (setf (aref buf i) 0))
      (setf (aref buf (the fixnum (1- n))) 0)))
  (values))

(defun monotonic-ms ()
  (if *microbench-shim-loaded*
      (%mb-monotonic-ms)
      (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second)))

(defun pid-alive-p (pid)
  (when (and (integerp pid) (> pid 0))
    (if *microbench-shim-loaded*
        (not (zerop (%mb-pid-alive pid)))
        (handler-case (progn (sb-posix:kill pid 0) t)
          (sb-posix:syscall-error (e)
            (= (sb-posix:syscall-errno e) sb-posix:eperm))))))

(defun open-pty-pair ()
  "Open a non-blocking PTY pair for headless serial/TUI testing.
Returns (values master-fd slave-fd slave-path)."
  (ensure-microbench-shim)
  (sb-alien:with-alien ((m sb-alien:int -1)
                        (s sb-alien:int -1)
                        (path (sb-alien:array sb-alien:char 256)))
    (let ((rc (%mb-open-pty-pair (sb-alien:addr m) (sb-alien:addr s)
                                 (sb-alien:cast path (* sb-alien:char)) 256)))
      (unless (zerop rc)
        (error 'microbench-error :message "openpty() failed"))
      (values m s (sb-alien:cast path sb-alien:c-string)))))

(defun tty-enter-raw (&optional (fd 0))
  (ensure-microbench-shim)
  (zerop (%mb-tty-enter-raw fd)))

(defun tty-leave-raw (&optional (fd 0))
  (ensure-microbench-shim)
  (zerop (%mb-tty-leave-raw fd)))

(defun tty-size (&optional (fd 1))
  (ensure-microbench-shim)
  (sb-alien:with-alien ((r sb-alien:int 24)
                        (c sb-alien:int 80))
    (if (zerop (%mb-tty-size fd (sb-alien:addr r) (sb-alien:addr c)))
        (values r c)
        (values 24 80))))

(defun poll-fds (fd-list timeout-ms)
  (ensure-microbench-shim)
  (let ((n (length fd-list)))
    (if (zerop n)
        #()
        (sb-alien:with-alien ((fds (sb-alien:array sb-alien:int 64))
                              (revs (sb-alien:array sb-alien:unsigned-short 64)))
          (let ((count (min n 64)))
            (loop for i below count
                  for fd in fd-list
                  do (setf (sb-alien:deref fds i) (or fd -1)))
            (%mb-serial-poll (sb-alien:cast fds (* sb-alien:int))
                             count timeout-ms
                             (sb-alien:cast revs (* sb-alien:unsigned-short)))
            (let ((out (make-array count :initial-element 0)))
              (loop for i below count do (setf (aref out i) (sb-alien:deref revs i)))
              out))))))

;;; ============================================================================
;;; Config & State Paths + Persistent Board Aliases / Ignore Rules
;;; ============================================================================

(defvar *config-path-override* nil)
(defvar *state-dir-override* nil)
(defvar *serial-by-id-dir* "/dev/serial/by-id/")
(defvar *sys-tty-dir* "/sys/class/tty/")

(defun %xdg-dir (env-var fallback-rel)
  (let ((v (sb-ext:posix-getenv env-var)))
    (if (and v (plusp (length v)))
        (uiop:ensure-directory-pathname v)
        (merge-pathnames fallback-rel (user-homedir-pathname)))))

(defun microbench-config-path ()
  (if *config-path-override*
      (pathname *config-path-override*)
      (merge-pathnames "generix/microbench.lisp" (%xdg-dir "XDG_CONFIG_HOME" ".config/"))))

(defun microbench-state-dir ()
  (if *state-dir-override*
      (uiop:ensure-directory-pathname *state-dir-override*)
      (merge-pathnames "generix/microbench/" (%xdg-dir "XDG_STATE_HOME" ".local/state/"))))

(defun %default-config ()
  (list :aliases nil :ignored nil :unignored nil :projects nil :macros nil))

(defun load-microbench-config ()
  (let ((path (microbench-config-path)))
    (if (probe-file path)
        (handler-case
            (with-open-file (in path :direction :input :external-format :utf-8)
              (let ((*read-eval* nil))
                (let ((form (read in nil nil)))
                  (if (and (listp form) (evenp (length form)))
                      form
                      (%default-config)))))
          (error () (%default-config)))
        (%default-config))))

(defun save-microbench-config (plist)
  (let* ((path (microbench-config-path))
         (tmp (make-pathname :name (format nil ".~A.tmp.~D" (pathname-name path) (sb-posix:getpid))
                             :defaults path)))
    (ensure-directories-exist path)
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil)
            (*print-pretty* t)
            (*package* (find-package :keyword)))
        (prin1 plist out)
        (terpri out)))
    (rename-file tmp path)
    plist))

(defun %alist-put (alist key value)
  (cons (cons key value) (remove key alist :key #'car :test #'string=)))

(defun %alist-get (alist key)
  (cdr (assoc key alist :test #'string=)))

(defun set-board-alias (board-id alias)
  "Assign friendly ALIAS to BOARD-ID (persisted to microbench.lisp)."
  (let* ((cfg (copy-list (load-microbench-config)))
         (aliases (remove alias (getf cfg :aliases) :key #'cdr :test #'string-equal)))
    (setf (getf cfg :aliases) (%alist-put aliases board-id alias))
    (save-microbench-config cfg)
    alias))

(defun remove-board-alias (board-id)
  (let ((cfg (copy-list (load-microbench-config))))
    (setf (getf cfg :aliases) (remove board-id (getf cfg :aliases) :key #'car :test #'string=))
    (save-microbench-config cfg)
    t))

(defun set-board-ignored (board-id ignored-p)
  (let ((cfg (copy-list (load-microbench-config))))
    (if ignored-p
        (progn
          (setf (getf cfg :ignored) (adjoin board-id (getf cfg :ignored) :test #'string=))
          (setf (getf cfg :unignored) (remove board-id (getf cfg :unignored) :test #'string=)))
        (progn
          (setf (getf cfg :ignored) (remove board-id (getf cfg :ignored) :test #'string=))
          (setf (getf cfg :unignored) (adjoin board-id (getf cfg :unignored) :test #'string=))))
    (save-microbench-config cfg)
    ignored-p))

(defun set-board-project (board-id project-dir)
  (let ((cfg (copy-list (load-microbench-config))))
    (setf (getf cfg :projects)
          (if project-dir
              (%alist-put (getf cfg :projects) board-id (namestring project-dir))
              (remove board-id (getf cfg :projects) :key #'car :test #'string=)))
    (save-microbench-config cfg)
    project-dir))

(defun board-project-dir (board-id)
  (%alist-get (getf (load-microbench-config) :projects) board-id))

(defun board-macros (board-id)
  "Return saved quick-command macro alist ((label . cmd) ...) for BOARD-ID."
  (%alist-get (getf (load-microbench-config) :macros) board-id))

(defun set-board-macros (board-id macros)
  (let ((cfg (copy-list (load-microbench-config))))
    (setf (getf cfg :macros) (%alist-put (getf cfg :macros) board-id macros))
    (save-microbench-config cfg)
    macros))

;;; ============================================================================
;;; USB Board Classification & Discovery
;;; ============================================================================

(defparameter *default-ignored-usb-vids*
  '("28de") ; Valve Software (Steam Controller Puck, etc.)
  "USB Vendor IDs ignored by default so MicroBench never touches non-MCU CDC devices.")

(defun default-ignored-usb-p (&key vid pid manufacturer product by-id-name)
  "Return T when USB descriptors indicate a known non-MCU device (e.g. Valve Steam Puck)."
  (declare (ignore pid))
  (let ((v (and vid (string-downcase vid)))
        (m (and manufacturer (string-downcase manufacturer)))
        (p (and product (string-downcase product)))
        (b (and by-id-name (string-downcase by-id-name))))
    (or (and v (member v *default-ignored-usb-vids* :test #'string=))
        (and m (search "valve" m))
        (and p (search "steam controller" p))
        (and b (search "valve_software" b)))))

(defun classify-usb-board (&key vid pid manufacturer product by-id-name)
  "Infer friendly chip/adapter family from USB VID:PID and descriptors."
  (let ((v (and vid (string-downcase vid)))
        (p (and pid (string-downcase pid)))
        (m (and manufacturer (string-downcase manufacturer)))
        (prod (and product (string-downcase product)))
        (b (and by-id-name (string-downcase by-id-name))))
    (cond
      ((or (and m (search "m5stack" m)) (and prod (search "m5stack" prod))
           (and b (search "m5stack" b)))
       "M5Stack / ESP32")
      ((string= v "303a")
       (cond ((string= p "1001") "ESP32 USB-JTAG")
             ((string= p "0002") "ESP32-S2 USB")
             ((string= p "0009") "ESP32-S3 USB")
             (t "Espressif ESP32")))
      ((string= v "10c4") "ESP32 / CP210x")
      ((string= v "1a86") "ESP32 / CH34x")
      ((string= v "0403") "FTDI UART")
      ((string= v "2e8a") "RP2040 / Pico")
      ((and b (search "espressif" b)) "ESP32 USB-JTAG")
      ((and b (search "cp210" b)) "ESP32 / CP210x")
      ((and b (search "ch34" b)) "ESP32 / CH34x")
      ((and b (search "ch910" b)) "ESP32 / CH9102")
      (t "Serial MCU"))))

(defun %read-trimmed-file (path)
  (when (probe-file path)
    (ignore-errors
      (with-open-file (in path :direction :input :external-format :utf-8)
        (let ((line (read-line in nil nil)))
          (when line
            (string-trim '(#\Space #\Tab #\Return #\Newline) line)))))))

(defun %sysfs-usb-props (tty-name)
  "Walk /sys/class/tty/<tty-name>/device upwards to read USB VID/PID/product/serial."
  (let* ((base (ignore-errors (truename (format nil "~A~A/device" *sys-tty-dir* tty-name)))))
    (when base
      (loop repeat 5
            for dir = base then (uiop:pathname-parent-directory-pathname dir)
            for vid = (%read-trimmed-file (merge-pathnames "idVendor" dir))
            when vid
              return (list :vid vid
                           :pid (%read-trimmed-file (merge-pathnames "idProduct" dir))
                           :manufacturer (%read-trimmed-file (merge-pathnames "manufacturer" dir))
                           :product (%read-trimmed-file (merge-pathnames "product" dir))
                           :serial (%read-trimmed-file (merge-pathnames "serial" dir)))))))

(defun %extract-by-id-serial (name)
  (let ((if-pos (search "-if" name)))
    (when (and if-pos (> if-pos 4))
      (let ((us (position #\_ name :end if-pos :from-end t)))
        (when (and us (< (1+ us) if-pos))
          (subseq name (1+ us) if-pos))))))

(defun discover-boards (&key include-ignored)
  "Discover attached USB-serial boards via /dev/serial/by-id and sysfs metadata.
Applies persisted aliases and ignore rules (ignoring non-MCU devices like Valve Steam Puck)."
  (let* ((cfg (load-microbench-config))
         (aliases (getf cfg :aliases))
         (ignored-ids (getf cfg :ignored))
         (unignored-ids (getf cfg :unignored))
         (now (monotonic-ms))
         (by-id-dir (uiop:ensure-directory-pathname *serial-by-id-dir*))
         (entries (when (probe-file by-id-dir)
                    (ignore-errors
                      (directory (merge-pathnames (make-pathname :name :wild :type :wild) by-id-dir)
                                 :resolve-symlinks nil))))
         (boards nil))
    (dolist (entry entries)
      (let* ((name (file-namestring entry))
             (by-id-path (namestring entry))
             (resolved (ignore-errors (namestring (truename entry))))
             (tty-name (and resolved (file-namestring (pathname resolved))))
             (props (and tty-name (%sysfs-usb-props tty-name)))
             (vid (getf props :vid))
             (pid (getf props :pid))
             (mfr (getf props :manufacturer))
             (prod (getf props :product))
             (ser (or (getf props :serial) (%extract-by-id-serial name)))
             (auto-ign (default-ignored-usb-p :vid vid :pid pid :manufacturer mfr
                                              :product prod :by-id-name name))
             (is-ignored (cond
                           ((member name ignored-ids :test #'string=) t)
                           ((member name unignored-ids :test #'string=) nil)
                           (t auto-ign)))
             (board (make-board-info
                     :id name
                     :by-id-path by-id-path
                     :device-path resolved
                     :alias (%alist-get aliases name)
                     :vid vid
                     :pid pid
                     :manufacturer mfr
                     :product prod
                     :serial-number ser
                     :chip-family (classify-usb-board :vid vid :pid pid :manufacturer mfr
                                                      :product prod :by-id-name name)
                     :ignored-p (not (null is-ignored))
                     :online-p (not (null resolved))
                     :last-seen-ms now)))
        (when (or include-ignored (not (board-ignored-p board)))
          (push board boards))))
    (sort boards #'string< :key (lambda (b) (or (board-alias b) (board-device-path b) (board-id b))))))

(defun find-board (identifier &key (boards (discover-boards :include-ignored t)))
  "Look up a BOARD-INFO by alias, exact id, device path (/dev/ttyACM1), or basename (ttyACM1)."
  (when (and identifier (plusp (length identifier)))
    (or (find identifier boards :key #'board-alias :test (lambda (a b) (and b (string-equal a b))))
        (find identifier boards :key #'board-id :test #'string=)
        (find identifier boards :key #'board-by-id-path :test (lambda (a b) (and b (string= a b))))
        (find identifier boards :key #'board-device-path :test (lambda (a b) (and b (string= a b))))
        (find identifier boards
              :key (lambda (b) (and (board-device-path b)
                                    (file-namestring (pathname (board-device-path b)))))
              :test (lambda (a b) (and b (string= a b)))))))

(defun resolve-board-id (identifier &key boards)
  "Resolve alias/device/id to canonical board-id (falling back to IDENTIFIER if offline)."
  (let ((b (find-board identifier :boards (or boards (discover-boards :include-ignored t)))))
    (if b (board-id b) identifier)))

;;; ============================================================================
;;; ANSI Stripper, ESP-IDF Log Parser, Backtrace & Telemetry Parsers, Partitions CSV
;;; ============================================================================

(defun strip-ansi (str)
  "Remove ANSI CSI/OSC escape sequences from STR. Returns (values clean ansi-present-p)."
  (let ((len (length str))
        (has-esc (position #\Escape str)))
    (if (null has-esc)
        (values str nil)
        (values
         (with-output-to-string (out)
           (let ((i 0))
             (loop while (< i len) do
               (let ((ch (char str i)))
                 (cond
                   ((char= ch #\Escape)
                    (incf i)
                    (when (< i len)
                      (let ((next (char str i)))
                        (cond
                          ((char= next #\[)
                           (incf i)
                           (loop while (and (< i len) (not (<= #x40 (char-code (char str i)) #x7e)))
                                 do (incf i))
                           (when (< i len) (incf i)))
                          ((char= next #\])
                           (incf i)
                           (loop while (< i len) do
                             (let ((c (char str i)))
                               (incf i)
                               (when (char= c #\Bel) (return))
                               (when (and (char= c #\Escape) (< i len) (char= (char str i) #\\))
                                 (incf i) (return)))))
                          (t (incf i))))))
                   (t (write-char ch out) (incf i)))))))
         t))))

(defun %parse-esp-idf-prefix (text)
  "Parse standard ESP-IDF log format: 'E (12345) tag: message'.
Returns (values level tag) or (values :raw nil)."
  (let ((len (length text)))
    (if (and (>= len 7)
             (member (char text 0) '(#\E #\W #\I #\D #\V))
             (char= (char text 1) #\Space)
             (char= (char text 2) #\())
        (let ((rparen (position #\) text :start 3)))
          (if (and rparen (> rparen 3)
                   (every #'digit-char-p (subseq text 3 rparen))
                   (< (+ rparen 2) len)
                   (char= (char text (1+ rparen)) #\Space))
              (let* ((tag-start (+ rparen 2))
                     (colon (position #\: text :start tag-start))
                     (tag (when (and colon (> colon tag-start) (<= (- colon tag-start) 40))
                            (subseq text tag-start colon)))
                     (lvl (ecase (char text 0)
                            (#\E :error) (#\W :warn) (#\I :info) (#\D :debug) (#\V :verbose))))
                (values lvl tag))
              (values :raw nil)))
        (values :raw nil))))

(defun parse-serial-line (raw &key (seq 0) (timestamp-ms (monotonic-ms)))
  (let ((trimmed (string-right-trim '(#\Return #\Newline) raw)))
    (multiple-value-bind (clean ansi-p) (strip-ansi trimmed)
      (multiple-value-bind (level tag) (%parse-esp-idf-prefix clean)
        (make-serial-line :seq seq
                          :timestamp-ms timestamp-ms
                          :raw trimmed
                          :text clean
                          :level level
                          :tag tag
                          :ansi-p ansi-p)))))

(defun %hex-char-p (ch)
  (or (digit-char-p ch 16) nil))

(defun extract-backtrace-addresses (line-text)
  "Extract ESP32 'Backtrace: 0x400d...:0x3ffb...' PC:SP hex pairs from LINE-TEXT."
  (let ((pos (search "Backtrace:" line-text :test #'char-equal)))
    (when pos
      (let ((rest (subseq line-text (+ pos 10)))
            (pairs nil)
            (i 0))
        (let ((n (length rest)))
          (loop while (< i n) do
            (let ((ox (search "0x" rest :start2 i :test #'char-equal)))
              (unless ox (return))
              (let ((j (+ ox 2)))
                (loop while (and (< j n) (%hex-char-p (char rest j))) do (incf j))
                (let ((pc (subseq rest ox j))
                      (sp nil))
                  (when (and (< (+ j 2) n)
                             (char= (char rest j) #\:)
                             (string-equal "0x" rest :start2 (1+ j) :end2 (min n (+ j 3))))
                    (let ((k (+ j 3)))
                      (loop while (and (< k n) (%hex-char-p (char rest k))) do (incf k))
                      (setf sp (subseq rest (1+ j) k)
                            j k)))
                  (when (> (length pc) 2)
                    (push (cons pc sp) pairs))
                  (setf i j))))))
        (nreverse pairs)))))

(defun %parse-number-token (s)
  (when (and s (plusp (length s)))
    (let ((dot-seen nil) (ok t) (start 0))
      (when (member (char s 0) '(#\- #\+)) (setf start 1))
      (when (>= start (length s)) (return-from %parse-number-token nil))
      (loop for i from start below (length s)
            for c = (char s i) do
              (cond ((digit-char-p c) nil)
                    ((and (char= c #\.) (not dot-seen)) (setf dot-seen t))
                    (t (setf ok nil) (return))))
      (when ok
        (let ((*read-eval* nil))
          (ignore-errors (read-from-string s)))))))

(defun extract-telemetry-pairs (line-text)
  "Extract numeric key=val or key:val pairs (e.g. 'rssi=-54 heap=182000 temp=34.2')."
  (let ((pairs nil)
        (len (length line-text))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len) (member (char line-text i) '(#\Space #\Tab #\, #\;)))
            do (incf i))
      (let ((start i))
        (loop while (and (< i len) (not (member (char line-text i) '(#\Space #\Tab #\, #\;))))
              do (incf i))
        (when (> i start)
          (let* ((tok (subseq line-text start i))
                 (sep (or (position #\= tok) (position #\: tok))))
            (when (and sep (> sep 0) (< (1+ sep) (length tok)))
              (let* ((k (subseq tok 0 sep))
                     (v (%parse-number-token (subseq tok (1+ sep)))))
                (when (and v (alpha-char-p (char k 0)))
                  (push (cons k v) pairs))))))))
    (nreverse pairs)))

(defun %parse-partition-size (str)
  (let* ((s (string-trim '(#\Space #\Tab #\Return) str))
         (len (length s)))
    (cond
      ((zerop len) nil)
      ((and (> len 2) (string-equal "0x" s :end2 2))
       (parse-integer s :start 2 :radix 16 :junk-allowed t))
      ((member (char s (1- len)) '(#\k #\K))
       (let ((n (parse-integer s :end (1- len) :junk-allowed t)))
         (and n (* n 1024))))
      ((member (char s (1- len)) '(#\m #\M))
       (let ((n (parse-integer s :end (1- len) :junk-allowed t)))
         (and n (* n 1024 1024))))
      (t (parse-integer s :junk-allowed t)))))

(defun %split-csv-fields (line)
  (let ((fields nil) (start 0) (len (length line)))
    (loop for i from 0 to len do
      (when (or (= i len) (char= (char line i) #\,))
        (push (string-trim '(#\Space #\Tab #\Return) (subseq line start i)) fields)
        (setf start (1+ i))))
    (nreverse fields)))

(defun %align-up (addr align)
  (let ((rem (mod addr align)))
    (if (zerop rem) addr (+ addr (- align rem)))))

(defun parse-partitions-csv (text)
  "Parse an ESP-IDF / PlatformIO partitions.csv string into a list of PARTITION-ENTRY."
  (let ((entries nil)
        (cursor #x9000))
    (with-input-from-string (in text)
      (loop for raw = (read-line in nil nil)
            while raw do
              (let ((line (string-trim '(#\Space #\Tab #\Return) raw)))
                (when (and (plusp (length line)) (char/= (char line 0) #\#))
                  (let* ((cols (%split-csv-fields line))
                         (name (first cols))
                         (ptype (or (second cols) ""))
                         (subtype (or (third cols) ""))
                         (off-s (or (fourth cols) ""))
                         (size-s (or (fifth cols) ""))
                         (flags (or (sixth cols) ""))
                         (size (%parse-partition-size size-s)))
                    (when (and name (plusp (length name)) size)
                      (let* ((align (if (string-equal ptype "app") #x10000 #x1000))
                             (off (or (%parse-partition-size off-s) (%align-up cursor align))))
                        (setf cursor (+ off size))
                        (push (make-partition-entry :name name
                                                    :type ptype
                                                    :subtype subtype
                                                    :offset off
                                                    :size size
                                                    :flags flags)
                              entries))))))))
    (nreverse entries)))

;;; ============================================================================
;;; Serial Session & Active Session Registry
;;; ============================================================================

(defclass serial-session ()
  ((board-id :initarg :board-id :accessor session-board-id)
   (device-path :initarg :device-path :initform nil :accessor session-device-path)
   (baud :initarg :baud :initform 115200 :accessor session-baud)
   (fd :initform -1 :accessor session-fd)
   (state :initform :disconnected :accessor session-state)
   (yield-reason :initform nil :accessor session-yield-reason)
   (yielded-by-external-lock :initform nil :accessor %session-ext-yield)
   (rx-bytes :initform 0 :accessor session-rx-bytes)
   (tx-bytes :initform 0 :accessor session-tx-bytes)
   (next-seq :initform 1 :accessor %session-next-seq)
   (ring-cap :initarg :ring-cap :initform 4000 :reader %session-ring-cap)
   (lines :initform (make-array 256 :adjustable t :fill-pointer 0) :accessor %session-lines-vec)
   (partial :initform "" :accessor %session-partial)
   (read-buf :initform (make-array 4096 :element-type '(unsigned-byte 8)) :reader %session-read-buf)
   (line-hooks :initform nil :accessor %session-line-hooks)
   (auto-reconnect-p :initarg :auto-reconnect-p :initform t :accessor session-auto-reconnect-p)
   (last-reconnect-ms :initform 0 :accessor %session-last-reconnect-ms)
   (ulisp-detected-p :initform nil :accessor session-ulisp-detected-p)))

(defun make-serial-session (board-id &key device-path (baud 115200) (auto-reconnect-p t) (ring-cap 4000))
  (make-instance 'serial-session
                 :board-id board-id
                 :device-path device-path
                 :baud baud
                 :auto-reconnect-p auto-reconnect-p
                 :ring-cap ring-cap))

(defvar *active-sessions* nil)

(defun register-active-session (session)
  (pushnew session *active-sessions* :test #'eq)
  session)

(defun unregister-active-session (session)
  (setf *active-sessions* (remove session *active-sessions* :test #'eq)))

(defun find-active-session (board-id)
  (find board-id *active-sessions* :key #'session-board-id :test #'string=))

(defun list-active-sessions ()
  (copy-list *active-sessions*))

(defun session-add-line-hook (session fn)
  (pushnew fn (%session-line-hooks session) :test #'eq)
  fn)

(defun session-remove-line-hook (session fn)
  (setf (%session-line-hooks session) (remove fn (%session-line-hooks session) :test #'eq)))

(defun %session-resolve-path (session)
  (or (let ((p (session-device-path session)))
        (when (and p (probe-file p)) p))
      (let ((b (find-board (session-board-id session) :boards (discover-boards :include-ignored t))))
        (when b
          (setf (session-device-path session) (or (board-device-path b) (board-by-id-path b)))))))

(defun session-connect (session)
  (ensure-microbench-shim)
  (when (>= (session-fd session) 0)
    (return-from session-connect t))
  (let ((path (%session-resolve-path session)))
    (unless (and path (probe-file path))
      (setf (session-state session) :reconnecting)
      (return-from session-connect nil))
    (let ((fd (%mb-serial-open path (session-baud session))))
      (if (>= fd 0)
          (progn
            (setf (session-fd session) fd
                  (session-state session) :connected
                  (session-yield-reason session) nil
                  (%session-ext-yield session) nil)
            (register-active-session session)
            t)
          (progn
            (setf (session-state session) :reconnecting)
            nil)))))

(defun session-disconnect (session)
  (when (>= (session-fd session) 0)
    (%mb-serial-close (session-fd session))
    (setf (session-fd session) -1))
  (setf (session-state session) :disconnected
        (session-yield-reason session) nil
        (%session-ext-yield session) nil)
  t)

(defun session-set-baud (session baud)
  (setf (session-baud session) baud)
  (when (>= (session-fd session) 0)
    (zerop (%mb-serial-set-baud (session-fd session) baud))))

(defun session-yield (session &optional (reason "port yielded"))
  "Temporarily close the serial FD so flashing or an MCP lock holder can use the port."
  (when (>= (session-fd session) 0)
    (%mb-serial-close (session-fd session))
    (setf (session-fd session) -1))
  (setf (session-state session) :yielded
        (session-yield-reason session) reason)
  t)

(defun session-reclaim (session)
  "Re-open the serial FD after a yield."
  (setf (session-yield-reason session) nil
        (%session-ext-yield session) nil)
  (session-connect session))

(defun %ulisp-prompt-p (text)
  "Detect uLisp prompt lines like '12345> ' or 'uLisp 4.6'."
  (or (search "uLisp" text :test #'char-equal)
      (let* ((s (string-trim '(#\Space #\Tab) text))
             (n (length s)))
        (and (>= n 2)
             (char= (char s (1- n)) #\>)
             (every #'digit-char-p (subseq s 0 (1- n)))))))

(defun %session-push-line (session raw)
  (let* ((seq (prog1 (%session-next-seq session) (incf (%session-next-seq session))))
         (line (parse-serial-line raw :seq seq :timestamp-ms (monotonic-ms)))
         (vec (%session-lines-vec session))
         (cap (%session-ring-cap session)))
    (when (%ulisp-prompt-p (serial-line-text line))
      (setf (session-ulisp-detected-p session) t))
    (when (>= (length vec) cap)
      ;; Drop oldest 10% in one shift to keep steady-state amortized O(1)
      (let ((drop (max 1 (truncate cap 10))))
        (replace vec vec :start1 0 :start2 drop)
        (setf (fill-pointer vec) (- (length vec) drop))))
    (vector-push-extend line vec)
    (dolist (fn (%session-line-hooks session))
      (ignore-errors (funcall fn session line)))
    line))

(defun %session-ingest-text (session chunk)
  (let* ((combined (if (plusp (length (%session-partial session)))
                       (concatenate 'string (%session-partial session) chunk)
                       chunk))
         (len (length combined))
         (start 0)
         (emitted nil))
    (loop for i from 0 below len do
      (when (char= (char combined i) #\Newline)
        (push (%session-push-line session (subseq combined start i)) emitted)
        (setf start (1+ i))))
    (setf (%session-partial session) (if (< start len) (subseq combined start) ""))
    (when (and (plusp (length (%session-partial session)))
               (%ulisp-prompt-p (%session-partial session)))
      (setf (session-ulisp-detected-p session) t))
    (nreverse emitted)))

(defun session-poll (session)
  "Non-blocking poll/drain of available serial bytes. Returns list of new SERIAL-LINEs.
Zero-alloc when idle (no bytes available and no reconnect due)."
  (cond
    ((eq (session-state session) :yielded) nil)
    ((< (session-fd session) 0)
     (when (and (eq (session-state session) :reconnecting)
                (session-auto-reconnect-p session))
       (let ((now (monotonic-ms)))
         (when (>= (- now (%session-last-reconnect-ms session)) 1000)
           (setf (%session-last-reconnect-ms session) now)
           (session-connect session))))
     nil)
    (t
     (let ((buf (%session-read-buf session))
           (fd (session-fd session))
           (new-lines nil))
       (loop
         (let ((n (sb-sys:with-pinned-objects (buf)
                    (%ensure-writable-octets buf (length buf))
                    (%mb-serial-read fd (sb-sys:vector-sap buf) (length buf)))))
           (cond
             ((> n 0)
              (incf (session-rx-bytes session) n)
              (let ((s (sb-ext:octets-to-string buf :end n :external-format :latin-1)))
                (setf new-lines (nconc new-lines (%session-ingest-text session s)))))
             ((= n -2) (return)) ; EAGAIN — quiet
             (t
              ;; EOF or device unplug error -> close & enter auto-reconnect
              (%mb-serial-close fd)
              (setf (session-fd session) -1
                    (session-state session) (if (session-auto-reconnect-p session)
                                                :reconnecting :disconnected))
              (return)))))
       new-lines))))

(defun session-send-bytes (session octets)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (ensure-microbench-shim)
  (let ((fd (session-fd session)))
    (when (< fd 0)
      (error 'microbench-error :message "Serial session is not connected"))
    (let ((len (length octets)))
      (when (zerop len) (return-from session-send-bytes 0))
      (let ((n (sb-sys:with-pinned-objects (octets)
                 (%mb-serial-write fd (sb-sys:vector-sap octets) len))))
        (when (> n 0) (incf (session-tx-bytes session) n))
        n))))

(defun session-send-string (session text &key (line-ending :crlf))
  (let* ((suffix (ecase line-ending
                   (:none "")
                   (:lf (string #\Newline))
                   (:cr (string #\Return))
                   (:crlf (coerce (list #\Return #\Newline) 'string))))
         (full (if (plusp (length suffix)) (concatenate 'string text suffix) text))
         (bytes (sb-ext:string-to-octets full :external-format :utf-8)))
    (session-send-bytes session bytes)))

(defun session-reset (session)
  (ensure-microbench-shim)
  (let ((fd (session-fd session)))
    (when (< fd 0)
      (error 'microbench-error :message "Serial session is not connected"))
    (zerop (%mb-serial-pulse-reset fd))))

(defun session-enter-bootloader (session)
  (ensure-microbench-shim)
  (let ((fd (session-fd session)))
    (when (< fd 0)
      (error 'microbench-error :message "Serial session is not connected"))
    (zerop (%mb-serial-pulse-bootloader fd))))

(defun session-lines (session &key limit level filter)
  "Return captured SERIAL-LINE list, optionally filtered by LEVEL, substring FILTER, and tail LIMIT."
  (let* ((vec (%session-lines-vec session))
         (n (length vec))
         (out nil))
    (loop for i from 0 below n
          for ln = (aref vec i)
          when (and (or (null level) (eq level :all) (eq (serial-line-level ln) level))
                    (or (null filter) (zerop (length filter))
                        (search filter (serial-line-text ln) :test #'char-equal)))
            do (push ln out))
    (setf out (nreverse out))
    (if (and limit (> (length out) limit))
        (last out limit)
        out)))

(defun session-clear-lines (session)
  (setf (fill-pointer (%session-lines-vec session)) 0
        (%session-partial session) "")
  t)
