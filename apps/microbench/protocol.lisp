;;;; MicroBench Core Models, Conditions, and CLOS Toolchain Backend Protocol.

(in-package #:generix.microbench)

(defstruct (board-lease (:conc-name lease-))
  (id "" :type string)
  (board-id "" :type string)
  (holder "" :type string)
  (scope "" :type string)
  (pid 0 :type integer)
  (acquired-at 0 :type integer)
  (expires-at 0 :type integer)
  (mode :exclusive :type keyword))

(defun lease-expired-p (lease &optional (now (get-universal-time)))
  (and (board-lease-p lease)
       (plusp (lease-expires-at lease))
       (>= now (lease-expires-at lease))))

;;; ============================================================================
;;; Conditions
;;; ============================================================================

(define-condition microbench-error (error)
  ((message :initarg :message :initform "" :reader microbench-error-message))
  (:report (lambda (c s)
             (format s "MicroBench error: ~A" (microbench-error-message c)))))

(define-condition board-locked-error (microbench-error)
  ((board-id :initarg :board-id :reader board-locked-error-board-id)
   (lease :initarg :lease :reader board-locked-error-lease))
  (:report (lambda (c s)
             (let ((l (board-locked-error-lease c)))
               (format s "Board ~A is locked by ~A (lease ~A, scope: ~A)"
                       (board-locked-error-board-id c)
                       (if l (lease-holder l) "unknown")
                       (if l (lease-id l) "none")
                       (if l (lease-scope l) ""))))))

(define-condition board-not-found-error (microbench-error)
  ((board-id :initarg :board-id :reader board-not-found-error-board-id))
  (:report (lambda (c s)
             (format s "Board not found: ~A" (board-not-found-error-board-id c)))))

(define-condition backend-unavailable-error (microbench-error)
  ((backend-name :initarg :backend-name :reader backend-unavailable-error-name))
  (:report (lambda (c s)
             (format s "MicroBench backend unavailable (~A): ~A"
                     (backend-unavailable-error-name c)
                     (microbench-error-message c)))))

;;; ============================================================================
;;; Core Data Models
;;; ============================================================================

(defstruct (board-info (:conc-name board-))
  (id "" :type string)
  (by-id-path nil :type (or null string))
  (device-path nil :type (or null string))
  (alias nil :type (or null string))
  (vid nil :type (or null string))
  (pid nil :type (or null string))
  (manufacturer nil :type (or null string))
  (product nil :type (or null string))
  (serial-number nil :type (or null string))
  (chip-family "Unknown" :type string)
  (ignored-p nil :type boolean)
  (online-p nil :type boolean)
  (last-seen-ms 0 :type integer))

(defun board-display-label (board)
  "Human-friendly label for UI tabs and listings."
  (let* ((alias (board-alias board))
         (dev (and (board-device-path board)
                   (file-namestring (pathname (board-device-path board)))))
         (family (board-chip-family board))
         (prod (board-product board)))
    (cond
      ((and alias (plusp (length alias)) dev)
       (format nil "~A (~A · ~A)" alias dev family))
      ((and alias (plusp (length alias)))
       (format nil "~A (~A)" alias family))
      ((and dev (plusp (length family)) (not (string= family "Unknown")))
       (format nil "~A · ~A" dev family))
      ((and dev prod (plusp (length prod)))
       (format nil "~A · ~A" dev prod))
      (dev dev)
      (t (board-id board)))))

(defstruct (partition-entry (:conc-name partition-))
  (name "" :type string)
  (type "" :type string)
  (subtype "" :type string)
  (offset 0 :type integer)
  (size 0 :type integer)
  (flags "" :type string))

(defstruct (fs-entry (:conc-name fs-entry-))
  (path "" :type string)
  (size 0 :type integer)
  (kind :file :type keyword)
  (partition "" :type string)
  (fs-type :spiffs :type keyword))

(defstruct (serial-line (:conc-name serial-line-))
  (seq 0 :type integer)
  (timestamp-ms 0 :type integer)
  (raw "" :type string)
  (text "" :type string)
  (level :raw :type keyword)
  (tag nil :type (or null string))
  (ansi-p nil :type boolean))

(defstruct (backtrace-frame (:conc-name backtrace-frame-))
  (pc "" :type string)
  (sp nil :type (or null string))
  (function nil :type (or null string))
  (file nil :type (or null string))
  (line nil :type (or null integer)))

(defstruct (bench-job (:conc-name job-))
  (id "" :type string)
  (kind :build :type keyword)
  (board-id nil :type (or null string))
  (project-dir nil :type (or null string))
  (status :pending :type keyword)
  (exit-code nil :type (or null integer))
  (started-ms 0 :type integer)
  (finished-ms 0 :type integer)
  (output-lines nil :type list)
  (summary "" :type string))

;;; ============================================================================
;;; CLOS Toolchain Backend Abstraction Protocol
;;; ============================================================================

(defclass microbench-backend ()
  ((name :initarg :name :reader backend-name)
   (description :initarg :description :initform "" :reader backend-description)
   (priority :initarg :priority :initform 50 :reader backend-priority))
  (:documentation "Base class for pluggable microcontroller toolchain backends
(PlatformIO, ESP-IDF, Arduino CLI, uLisp, MicroPython, etc.)."))

(defvar *backends* nil
  "Registered MICROBENCH-BACKEND instances ordered by descending priority.")

(defun register-backend (backend)
  "Register or replace BACKEND by BACKEND-NAME."
  (check-type backend microbench-backend)
  (let ((name (backend-name backend)))
    (setf *backends*
          (sort (cons backend (remove name *backends* :key #'backend-name :test #'eq))
                #'> :key #'backend-priority)))
  backend)

(defun unregister-backend (name)
  (setf *backends* (remove name *backends* :key #'backend-name :test #'eq)))

(defun find-backend (name)
  (find name *backends* :key #'backend-name :test #'eq))

(defun list-backends ()
  (copy-list *backends*))

(defgeneric backend-available-p (backend)
  (:documentation "Return T when BACKEND's external toolchain/runtime is usable.")
  (:method ((backend microbench-backend)) nil))

(defgeneric backend-detect-p (backend project-dir)
  (:documentation "Return T when PROJECT-DIR looks like a project for BACKEND.")
  (:method ((backend microbench-backend) project-dir)
    (declare (ignore project-dir))
    nil))

(defgeneric backend-environments (backend project-dir)
  (:documentation "Return list of environment/target names in PROJECT-DIR.")
  (:method ((backend microbench-backend) project-dir)
    (declare (ignore project-dir))
    nil))

(defgeneric backend-build (backend project-dir &key env board on-line)
  (:documentation "Build firmware in PROJECT-DIR. Returns a BENCH-JOB.")
  (:method ((backend microbench-backend) project-dir &key env board on-line)
    (declare (ignore project-dir env board on-line))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "build not implemented")))

(defgeneric backend-flash (backend project-dir &key env board port on-line)
  (:documentation "Flash firmware in PROJECT-DIR onto BOARD/PORT. Returns a BENCH-JOB.")
  (:method ((backend microbench-backend) project-dir &key env board port on-line)
    (declare (ignore project-dir env board port on-line))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "flash not implemented")))

(defgeneric backend-erase (backend &key board port on-line)
  (:documentation "Erase flash on BOARD/PORT. Returns a BENCH-JOB.")
  (:method ((backend microbench-backend) &key board port on-line)
    (declare (ignore board port on-line))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "erase not implemented")))

(defgeneric backend-partitions (backend &key project-dir env board port)
  (:documentation "Return list of PARTITION-ENTRY objects from project or live chip.")
  (:method ((backend microbench-backend) &key project-dir env board port)
    (declare (ignore project-dir env board port))
    nil))

(defgeneric backend-fs-list (backend &key project-dir env board port partition)
  (:documentation "List FS-ENTRY items in SPIFFS/LittleFS partition or local data dir.")
  (:method ((backend microbench-backend) &key project-dir env board port partition)
    (declare (ignore project-dir env board port partition))
    nil))

(defgeneric backend-fs-read (backend path &key project-dir env board port partition)
  (:documentation "Read PATH from SPIFFS/LittleFS as an (unsigned-byte 8) vector.")
  (:method ((backend microbench-backend) path &key project-dir env board port partition)
    (declare (ignore path project-dir env board port partition))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "fs-read not implemented")))

(defgeneric backend-fs-write (backend path octets &key project-dir env board port partition)
  (:documentation "Write OCTETS to PATH in SPIFFS/LittleFS and optionally sync to chip.")
  (:method ((backend microbench-backend) path octets &key project-dir env board port partition)
    (declare (ignore path octets project-dir env board port partition))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "fs-write not implemented")))

(defgeneric backend-elf-path (backend project-dir &key env)
  (:documentation "Return namestring of the compiled .elf binary for backtrace decoding, or NIL.")
  (:method ((backend microbench-backend) project-dir &key env)
    (declare (ignore project-dir env))
    nil))

(defgeneric backend-monitor-baud (backend project-dir &key env)
  (:documentation "Return default serial monitor baud rate for PROJECT-DIR (default 115200).")
  (:method ((backend microbench-backend) project-dir &key env)
    (declare (ignore project-dir env))
    115200))

(defgeneric backend-decode-backtrace (backend addresses &key project-dir env elf-path)
  (:documentation "Decode list of PC/SP hex addresses into BACKTRACE-FRAME objects.")
  (:method ((backend microbench-backend) addresses &key project-dir env elf-path)
    (declare (ignore project-dir env elf-path))
    (mapcar (lambda (pair)
              (if (consp pair)
                  (make-backtrace-frame :pc (car pair) :sp (cdr pair))
                  (make-backtrace-frame :pc pair)))
            addresses)))

(defgeneric backend-ulisp-p (backend)
  (:documentation "Return T if BACKEND supports live uLisp S-expression evaluation.")
  (:method ((backend microbench-backend)) nil))

(defgeneric backend-ulisp-eval (backend session form &key timeout-ms)
  (:documentation "Evaluate uLisp FORM over SERIAL-SESSION; returns (values output-string ok-p).")
  (:method ((backend microbench-backend) session form &key timeout-ms)
    (declare (ignore session form timeout-ms))
    (error 'backend-unavailable-error
           :backend-name (backend-name backend)
           :message "uLisp eval not supported by this backend")))

(defun detect-project-backend (project-dir)
  "Return the highest-priority registered backend matching PROJECT-DIR, or NIL."
  (when project-dir
    (find-if (lambda (b) (ignore-errors (backend-detect-p b project-dir)))
             *backends*)))
