;;;; PlatformIO and shared ESP toolchain support. Only port operations take
;;;; a board lock. Project inspection never invokes a build or opens a device.

(in-package #:generix.microbench)

(export '(platformio-backend))

(defclass esp-backend (microbench-backend) ())

(defclass platformio-backend (esp-backend) ()
  (:default-initargs :name :platformio :priority 90 :description "PlatformIO")
  (:documentation "PlatformIO projects with per-environment metadata and uploadfs."))

(defun %bench-error (control &rest args)
  (error 'microbench-error :message (apply #'format nil control args)))

(defun %trim (text)
  (string-trim '(#\Space #\Tab #\Return #\Newline) text))

(defun %project-file (dir path)
  (merge-pathnames path (uiop:ensure-directory-pathname dir)))

(defun %executable (path)
  (when (and path (uiop:file-exists-p path)
             (ignore-errors (zerop (sb-posix:access path sb-posix:x-ok))))
    (uiop:native-namestring (merge-pathnames path))))

(defun %path-tool (name)
  (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "") :separator '(#\:))
        thereis (and (plusp (length dir)) (%executable (%project-file dir name)))))

(defun %home-files (pattern)
  (directory (merge-pathnames pattern (user-homedir-pathname)) :resolve-symlinks nil))

(defun %pio-packages (pattern)
  (let ((core (uiop:getenvp "PLATFORMIO_CORE_DIR"))
        (relative (concatenate 'string "packages/" pattern)))
    (append (when core (directory (%project-file core relative) :resolve-symlinks nil))
            (%home-files (concatenate 'string ".platformio/" relative))
            (%home-files (concatenate 'string ".local/share/*/platformio/" relative)))))

(defun %pio ()
  ;; Some installations are standalone executables, others are Python venvs.
  (or (%path-tool "pio")
      (%executable (merge-pathnames ".platformio/penv/bin/pio" (user-homedir-pathname)))
      (some #'%executable (%home-files ".local/share/*/pio"))
      (some #'%executable (%home-files ".local/share/*/pio/bin/pio"))))

(defun %require-tool (backend program name)
  (or program
      (error 'backend-unavailable-error :backend-name (backend-name backend)
             :message (format nil "Cannot find executable ~A" name))))

(defun %board-id (board)
  (etypecase board
    (null nil)
    (board-info (when (plusp (length (board-id board))) (board-id board)))
    (string (when (plusp (length board)) (resolve-board-id board)))))

(defun %same-port-p (a b)
  (or (equal a b)
      (and a b (let ((file (probe-file a))) (and file (equal file (probe-file b)))))))

(defun %device (board port)
  "Resolve both the lock identity and an explicit serial port. Never auto-probe."
  (let* ((id (%board-id board))
         (info (if (board-info-p board) board (and id (find-board id))))
         (monitor (and id (find-active-session id)))
         (known (or (and info (or (board-device-path info) (board-by-id-path info)))
                    (and monitor (session-device-path monitor))
                    (and id (uiop:string-prefix-p "/dev/" id) id)))
         (path (or port known)))
    (unless (and path (plusp (length (%trim path))) (char/= (char path 0) #\-)
                 (not (find-if (lambda (c) (find c "*?[]")) path)))
      (error 'board-not-found-error :board-id (or id port "no explicit board or port")))
    (let* ((target (find-board path))
           (session (or monitor (find path (list-active-sessions)
                                      :key #'session-device-path :test #'%same-port-p)))
           (target-id (cond (target (board-id target))
                            (session (resolve-board-id (session-board-id session))))))
      (when (or (and info (board-ignored-p info)) (and target (board-ignored-p target)))
        (%bench-error "Board on ~A is ignored" path))
      (when (or (and known (not (%same-port-p path known)))
                (and id target-id (not (equal id target-id))))
        (%bench-error "Port ~A does not match board ~A" path id))
      (values (or id target-id path) path session))))

(defmacro %with-device ((id path board port operation) &body body)
  (let ((session (gensym)))
    `(multiple-value-bind (,id ,path ,session) (%device ,board ,port)
       (with-board-lock (,id :scope ,operation :session ,session :ttl-seconds 1800)
         ,@body))))

(defun %run-job (kind dir id on-line &rest commands)
  "Run argv lists in sequence, streaming merged output. Stop at the first failure."
  (let* ((directory (when dir (uiop:ensure-directory-pathname dir)))
         (job (make-bench-job :id (format nil "mb-~D-~A" (sb-posix:getpid) (gensym))
                              :kind kind :board-id id :project-dir (and directory (namestring directory))
                              :started-ms (monotonic-ms) :status :running))
         (lines nil)
         (code 0))
    (flet ((collect-output (stream)
             (loop for line = (read-line stream nil) while line
                   for text = (string-right-trim '(#\Return) line)
                   do (push text lines)
                      (when on-line (funcall on-line text)))))
      (dolist (command commands)
        (setf code (nth-value 2 (uiop:run-program command :directory directory
                                  :output #'collect-output :error-output :output
                                  :ignore-error-status t :force-shell nil
                                  :external-format '(:utf-8 :replacement #\?))))
        (unless (eql code 0) (return))))
    (setf (job-status job) (if (eql code 0) :success :failed)
          (job-finished-ms job) (monotonic-ms)
          (job-output-lines job) (nreverse lines)
          (job-exit-code job) code
          (job-summary job) (format nil "~(~A ~A~) (exit ~A)" kind (job-status job) code))
    job))

;;; Read project metadata without evaluating configuration or running scripts.
;;; Sections in declaration order, options last assignment first. Also used for
;;; the unsectioned KEY="value" assignments in ESP-IDF sdkconfig.

(defun %settings (path)
  (let* ((current (list "")) (sections (list current)))
    (when (uiop:file-exists-p path)
      (dolist (line (uiop:read-file-lines path))
        (let* ((text (%trim (subseq line 0 (position-if (lambda (c) (find c ";#")) line))))
               (eq (position #\= text)))
          (cond
            ((and (uiop:string-prefix-p "[" text) (uiop:string-suffix-p text "]"))
             (setf current (list (%trim (subseq text 1 (1- (length text))))))
             (push current sections))
            (eq
             (let ((value (string-trim '(#\" #\') (%trim (subseq text (1+ eq))))))
               (when (plusp (length value))
                 (push (cons (%trim (subseq text 0 eq)) value) (cdr current)))))))))
    (nreverse sections)))

(defun %setting (settings key &optional (section ""))
  (cdr (assoc key (cdr (assoc section settings :test #'string-equal)) :test #'string-equal)))

(defun %baud (text)
  (let ((n (and text (ignore-errors (parse-integer text)))))
    (if (and n (plusp n)) n 115200)))

(defun %pio-settings (dir)
  (%settings (%project-file dir "platformio.ini")))

(defun %pio-envs (ini)
  (loop for (name) in ini
        when (and (> (length name) 4) (string-equal "env:" name :end2 4))
          collect (subseq name 4)))

(defun %pio-env (ini env)
  (or env
      (let ((defaults (%setting ini "default_envs" "platformio")))
        (when defaults (first (%split-csv-fields defaults))))
      (first (%pio-envs ini))))

(defun %pio-option (ini env key)
  (labels ((lookup (section seen)
             (unless (member section seen :test #'string-equal)
               (or (%setting ini key section)
                   (let ((parents (%setting ini "extends" section)))
                     (when parents
                       (loop for parent in (reverse (%split-csv-fields parents))
                             thereis (lookup parent (cons section seen)))))))))
    (or (lookup (concatenate 'string "env:" (%pio-env ini env)) nil)
        (%setting ini key "env"))))

(defmethod backend-available-p ((backend platformio-backend))
  (not (null (%pio))))

(defmethod backend-detect-p ((backend platformio-backend) dir)
  (and dir (uiop:file-exists-p (%project-file dir "platformio.ini")) t))

(defmethod backend-environments ((backend platformio-backend) dir)
  (%pio-envs (%pio-settings dir)))

(defmethod backend-monitor-baud ((backend platformio-backend) dir &key env)
  (%baud (%pio-option (%pio-settings dir) env "monitor_speed")))

(defun %pio-command (backend dir env &optional target port)
  ;; Without -e, pio run can upload several firmwares to the same port.
  ;; Use the same single environment as for partition and ELF inspection.
  (let ((selected (or env (and target (%pio-env (%pio-settings dir) nil)))))
    (append (list (%require-tool backend (%pio) "pio") "run")
            (when selected (list "-e" selected))
            (when target (list "-t" target))
            (when port (list "--upload-port" port)))))

(defmethod backend-build ((backend platformio-backend) dir &key env board on-line)
  (%run-job :build dir (%board-id board) on-line (%pio-command backend dir env)))

(defmethod backend-flash ((backend platformio-backend) dir &key env board port on-line)
  (%with-device (id path board port "pio upload")
    (%run-job :flash dir id on-line (%pio-command backend dir env "upload" path))))

(defun %esptool-erase-command (port)
  (let ((tool (or (%path-tool "esptool") (%path-tool "esptool.py")
                  (some #'%executable (%home-files ".local/share/*/tools/bin/esptool")))))
    (when tool
      (list tool "--port" port (if (uiop:string-suffix-p tool ".py") "erase_flash" "erase-flash")))))

(defmethod backend-erase ((backend platformio-backend) &key board port on-line project-dir env)
  (%with-device (id path board port "pio erase")
    (let ((dir (or project-dir (board-project-dir id) *default-pathname-defaults*)))
      (%run-job :erase dir id on-line
                (or (unless (backend-detect-p backend dir) (%esptool-erase-command path))
                    (%pio-command backend dir env "erase" path))))))

(defmethod backend-elf-path ((backend platformio-backend) dir &key env)
  (let* ((name (%pio-env (%pio-settings dir) env))
         (file (%project-file dir (format nil ".pio/build/~A/firmware.elf" name))))
    (when (uiop:file-exists-p file) (namestring file))))

(defparameter *pio-default-partitions*
  "nvs,data,nvs,0x9000,0x5000
otadata,data,ota,0xe000,0x2000
app0,app,ota_0,0x10000,0x140000
app1,app,ota_1,0x150000,0x140000
spiffs,data,spiffs,0x290000,0x160000
coredump,data,coredump,0x3f0000,0x10000"
  "Arduino ESP32 default.csv for a 4 MiB flash.")

(defun %partitions (dir filename fallback &key default-name search-dirs)
  (let ((file (loop for base in (cons dir search-dirs)
                    thereis (and base (uiop:file-exists-p
                                       (%project-file base (or filename "partitions.csv")))))))
    (cond (file (parse-partitions-csv (uiop:read-file-string file)))
          ((and filename (not (string-equal filename default-name)))
           (%bench-error "Partition table ~A not found" filename))
          (t (parse-partitions-csv fallback)))))

(defmethod backend-partitions ((backend platformio-backend) &key project-dir env board port)
  (declare (ignore board port))
  (let ((csv (and project-dir
                  (%pio-option (%pio-settings project-dir) env "board_build.partitions"))))
    (%partitions project-dir csv *pio-default-partitions* :default-name "default.csv"
                 :search-dirs (when (and csv (not (find #\/ csv)))
                                (%pio-packages "framework-arduinoespressif32/tools/partitions/")))))

;;; Both toolchains expose a local filesystem tree. Writes with a target
;;; additionally upload the complete image, never individual raw flash bytes.

(defgeneric %data-settings (backend dir env))
(defgeneric %sync-fs (backend dir env board port partition type on-line))
(defgeneric %chip (backend dir env))

(defmethod %data-settings ((backend platformio-backend) dir env)
  (let ((ini (%pio-settings dir)))
    (values (or (%setting ini "data_dir" "platformio")
                (%pio-option ini env "data_dir") "data")
            (%pio-option ini env "board_build.filesystem"))))

(defun %file-mode (path)
  ;; LSTAT even on a dangling link. Never follow links out of a staging tree.
  (handler-case
      ;; A trailing slash forces even lstat(2) to follow a directory symlink.
      (sb-posix:stat-mode (sb-posix:lstat (string-right-trim "/" (uiop:native-namestring path))))
    (sb-posix:syscall-error (e)
      (unless (= (sb-posix:syscall-errno e) sb-posix:enoent) (error e)))))

(defun %child-path (root name &key directory)
  (let ((base root)
        (parts (uiop:split-string (string-trim "/" name) :separator '(#\/))))
    (loop for (part . rest) on parts
          for subdir = (or rest directory)
          do (when (or (member part '("" "." "..") :test #'string=)
                       (find #\Null part) (find #\\ part))
               (%bench-error "Invalid filesystem path ~S" name))
             (let* ((path (%project-file base (uiop:parse-native-namestring part)))
                    (mode (%file-mode path)))
               (when (and mode (not (if subdir (sb-posix:s-isdir mode)
                                        (sb-posix:s-isreg mode))))
                 (%bench-error "Unsafe filesystem path ~A" path))
               (setf base (if subdir (uiop:ensure-directory-pathname path) path))))
    base))

(defun %fs-type (name)
  (cond ((string-equal name "littlefs") :littlefs)
        ((member name '("fat" "fatfs" "ffat") :test #'string-equal) :fatfs)
        ((string-equal name "spiffs") :spiffs)))

(defun %fs-partition-p (entry)
  (and (string-equal (partition-type entry) "data") (%fs-type (partition-subtype entry))))

(defun %fs-info (backend dir env partition)
  (unless dir (%bench-error "A project directory is required for file operations"))
  (multiple-value-bind (data fs) (%data-settings backend dir env)
    (let* ((parts (remove-if-not #'%fs-partition-p
                                 (backend-partitions backend :project-dir dir :env env)))
           (name (if (partition-entry-p partition) (partition-name partition) partition))
           (part (if name (find name parts :key #'partition-name :test #'string=) (first parts)))
           (type (or (%fs-type fs) (and part (%fs-type (partition-subtype part))) :spiffs))
           (root (truename (uiop:ensure-directory-pathname dir))))
      (when (and name (null part)) (%bench-error "Unknown filesystem partition ~A" name))
      (when (uiop:absolute-pathname-p data)
        (setf data (or (and (uiop:subpathp data root) (enough-namestring data root))
                       (%bench-error "Data directory must be inside ~A" root))))
      (when (uiop:string-prefix-p "./" data) (setf data (subseq data 2)))
      (values (%child-path root data :directory t) part type))))

(defun %fs-entry (root file part type)
  (make-fs-entry :path (concatenate 'string "/" (uiop:native-namestring
                                                 (uiop:subpathp file root)))
                 :size (sb-posix:stat-size (sb-posix:lstat (uiop:native-namestring file)))
                 :partition (if part (partition-name part) "") :fs-type type))

(defmethod backend-fs-list ((backend esp-backend) &key project-dir env board port partition)
  (declare (ignore board port))
  (multiple-value-bind (root part type) (%fs-info backend project-dir env partition)
    (let ((entries nil))
      (labels ((walk (base)
                 (dolist (path (directory (%project-file base "*.*") :resolve-symlinks nil))
                   (let ((mode (%file-mode path)))
                     (cond ((and mode (sb-posix:s-isdir mode)) (walk path))
                           ((and mode (sb-posix:s-isreg mode))
                            (push (%fs-entry root path part type) entries)))))))
        (when (probe-file root) (walk root)))
      (sort entries #'string< :key #'fs-entry-path))))

(defmethod backend-fs-read ((backend esp-backend) path &key project-dir env board port partition)
  (declare (ignore board port))
  (with-open-file (in (%child-path (%fs-info backend project-dir env partition) path)
                      :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defmethod backend-fs-write ((backend esp-backend) path octets
                             &key project-dir env board port partition (sync (or board port)) on-line)
  "Return the local FS-ENTRY, or an upload BENCH-JOB if BOARD or PORT is given.
Pass :SYNC NIL to stage files locally even with a board selected."
  (multiple-value-bind (root part type) (%fs-info backend project-dir env partition)
    (when (and sync (null part)) (%bench-error "No filesystem partition in this project"))
    (let ((file (%child-path root path)))
      (ensure-directories-exist file)
      (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                :if-exists :supersede)
        (write-sequence octets out))
      (if sync
          (%sync-fs backend project-dir env board port part type on-line)
          (%fs-entry root file part type)))))

(defmethod %sync-fs ((backend platformio-backend) dir env board port part type on-line)
  (declare (ignore part type))
  ;; uploadfs has no partition selector. Don't silently target a different image.
  (unless (= 1 (count-if #'%fs-partition-p (backend-partitions backend :project-dir dir :env env)))
    (%bench-error "PlatformIO uploadfs needs one unambiguous filesystem partition"))
  (%with-device (id path board port "pio uploadfs")
    (%run-job :uploadfs dir id on-line (%pio-command backend dir env "uploadfs" path))))

;;; Symbolication is optional. Keep the core's PC and SP for missing tools,
;;; missing symbols, and incomplete addr2line output.

(defmethod %chip ((backend platformio-backend) dir env)
  (let ((ini (%pio-settings dir)))
    (or (%pio-option ini env "board_build.mcu") (%pio-option ini env "board") env)))

(defun %addr2line (chip)
  (let* ((target (remove #\- (string-downcase (or chip ""))))
         (names '("xtensa-esp32-elf-addr2line" "xtensa-esp-elf-addr2line"
                  "xtensa-esp32s3-elf-addr2line" "xtensa-esp32s2-elf-addr2line"
                  "riscv32-esp-elf-addr2line" "xtensa-lx106-elf-addr2line"))
         (preferred (cond ((search "esp32s3" target) (third names))
                          ((search "esp32s2" target) (fourth names))
                          ((search "esp8266" target) (sixth names))
                          ((or (search "riscv" target)
                               (loop for family in '("esp32c" "esp32h" "esp32p")
                                     for i = (search family target)
                                     thereis (and i (< (+ i 6) (length target))
                                                  (digit-char-p (char target (+ i 6))))))
                           (fifth names))
                          (t (first names)))))
    (loop for name in (cons preferred (remove preferred names))
          thereis (or (%path-tool name)
                      (some #'%executable (%pio-packages (concatenate 'string "toolchain-*/bin/" name)))
                      (some #'%executable (%home-files
                                           (concatenate 'string ".espressif/tools/*/*/*/bin/" name)))))))

(defun %symbolicate (frames tool elf)
  (let ((lines (uiop:run-program
                (append (list tool "-f" "-C" "-e" (namestring elf))
                        (mapcar #'backtrace-frame-pc frames))
                :output :lines :error-output nil)))
    (loop for frame in frames
          for (fn location) on lines by #'cddr
          while location
          for colon = (position #\: location :from-end t)
          for line = (and colon (parse-integer location :start (1+ colon) :junk-allowed t))
          do (unless (string= fn "??") (setf (backtrace-frame-function frame) fn))
             (when (and colon (not (uiop:string-prefix-p "??:" location)))
               (setf (backtrace-frame-file frame) (subseq location 0 colon)))
             (when (and line (plusp line)) (setf (backtrace-frame-line frame) line)))))

(defmethod backend-decode-backtrace ((backend esp-backend) addresses &key project-dir env elf-path)
  (let* ((frames (call-next-method))
         (elf (or elf-path (when project-dir (backend-elf-path backend project-dir :env env)))))
    (when (and frames elf (uiop:file-exists-p elf)
               (every (lambda (frame)
                        (let* ((pc (backtrace-frame-pc frame))
                               (start (if (uiop:string-prefix-p "0x" (string-downcase pc)) 2 0)))
                          (and (< start (length pc)) (every #'%hex-char-p (subseq pc start)))))
                      frames))
      (let ((tool (%addr2line (or (and project-dir (%chip backend project-dir env)) env))))
        (when tool
          (handler-case (%symbolicate frames tool elf)
            (uiop:subprocess-error () nil)))))
    frames))

(register-backend (make-instance 'platformio-backend))
