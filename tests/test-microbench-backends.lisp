;;;; Headless integration checks. Use isolated PATH, HOME and serial discovery,
;;;; argv-recording tools and a PTY. No physical device or SDK is required.

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system "generix/microbench-backends")

(defpackage #:generix.microbench-backend-tests
  (:use #:cl #:generix.microbench))
(in-package #:generix.microbench-backend-tests)

(defvar *checks* 0)
(defvar *root*)
(defvar *pio* (find-backend :platformio))
(defvar *idf* (find-backend :espidf))
(defvar *ulisp* (find-backend :ulisp))

(defmacro check (form)
  `(progn (assert ,form) (incf *checks*)))

(defmacro signals (type &body body)
  `(check (handler-case (progn ,@body nil) (,type () t))))

(defun path (name &optional (root *root*))
  (merge-pathnames name root))

(defun fixture (name text &optional (root *root*))
  (let ((file (path name root)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (write-string text out))
    file))

(defun tool (name &optional (body "echo \"$*\"
echo diagnostics >&2
if [ -f fail ]; then exit 23; fi"))
  (let ((file (fixture name (format nil "#!/bin/sh~%~A~%" body))))
    (sb-posix:chmod file #o700)
    file))

(defun test-discovery ()
  (check (equal (mapcar #'backend-name (list-backends)) '(:platformio :espidf :ulisp)))
  (check (equal (mapcar #'mb::backend-priority (list-backends)) '(90 80 60)))
  (check (and (typep *pio* 'platformio-backend) (typep *idf* 'espidf-backend)
              (typep *ulisp* 'ulisp-backend)))
  (check (not (find-package :generix.ui)))
  (check (not (backend-available-p *pio*)))
  (check (not (backend-available-p *idf*)))
  (check (and (backend-available-p *ulisp*) (backend-ulisp-p *ulisp*)))
  (signals backend-unavailable-error (backend-build *pio* *root*))
  (signals backend-unavailable-error (backend-build *idf* *root*))
  (let ((file (tool ".local/share/lab/pio/bin/pio")))
    (check (equal (mb::%pio) (namestring file)))
    (delete-file file))
  (let ((file (tool ".local/share/another/pio")))
    (check (equal (mb::%pio) (namestring file))))
  (let ((file (tool ".platformio/penv/bin/pio")))
    (check (equal (mb::%pio) (namestring file))))
  (let ((file (tool "bin/pio")))
    (check (equal (mb::%pio) (namestring file)))
    (check (backend-available-p *pio*)))
  (tool "sdk/tools/idf.py")
  (check (backend-available-p *idf*))
  (tool "bin/idf.py")
  (tool "bin/parttool.py")
  (tool "bin/esptool"))

(defun test-projects (pio idf)
  (fixture "CMakeLists.txt" "project(other)" idf)
  (check (null (detect-project-backend idf)))
  (fixture "sdkconfig" "CONFIG_IDF_TARGET=\"esp32c3\"
CONFIG_ESPTOOLPY_MONITOR_BAUD=460800
CONFIG_PARTITION_TABLE_CUSTOM_FILENAME=\"layout/table.csv\"
" idf)
  (fixture "layout/table.csv" "nvs,data,nvs,0x9000,16K
factory,app,factory,,1M
assets,data,spiffs,,512K
" idf)
  (check (eq *idf* (detect-project-backend idf)))
  (check (equal (backend-environments *idf* idf) '("esp32c3")))
  (check (= 460800 (backend-monitor-baud *idf* idf)))
  (check (null (backend-elf-path *idf* idf)))
  (let ((elf (fixture "build/sensor.elf" "" idf)))
    (check (equal (namestring elf) (backend-elf-path *idf* idf))))
  (check (equal (mapcar #'partition-name (backend-partitions *idf* :project-dir idf))
                '("nvs" "factory" "assets")))
  (let ((other (path "other/")))
    (fixture "sdkconfig" "CONFIG_PARTITION_TABLE_FILENAME=\"partitions_singleapp.csv\"" other)
    (check (= 3 (length (backend-partitions *idf* :project-dir other))))
    (fixture "platformio.ini" "[env:board]
board_build.partitions = custom.csv
" other)
    (signals microbench-error (backend-partitions *pio* :project-dir other))
    (fixture "custom.csv" "factory,app,factory,0x10000,1M"
             (path "core/packages/framework-arduinoespressif32/tools/partitions/"))
    (check (equal "factory" (partition-name (first (backend-partitions *pio* :project-dir other)))))
    (signals microbench-error (backend-fs-write *pio* "file" #(1) :project-dir other :port "sim")))
  (check (find "factory" (backend-partitions *idf*) :key #'partition-name :test #'string=))
  (fixture "CMakeLists.txt" "include($ENV{IDF_PATH}/tools/cmake/project.cmake)" pio)
  (check (backend-detect-p *idf* pio))
  (fixture "platformio.ini" "[platformio]
default_envs = bench, cardputer
data_dir = www
[env]
monitor_speed = 230400 ; shared
[env:cardputer]
board = esp32-s3-devkitc-1
board_build.partitions = boards/layout.csv
board_build.filesystem = littlefs
[env:bench] ; inherits the Cardputer layout
extends = env:cardputer
monitor_speed = 921600
[env:minimal]
monitor_speed = invalid
" pio)
  (fixture "boards/layout.csv" "# Custom
firmware, app, factory, 0x10000, 1M
storage, data, spiffs, , 256K, encrypted
" pio)
  (check (eq *pio* (detect-project-backend (string-right-trim "/" (namestring pio)))))
  (check (equal '("cardputer" "bench" "minimal") (backend-environments *pio* pio)))
  (check (= 921600 (backend-monitor-baud *pio* pio)))
  (check (= 230400 (backend-monitor-baud *pio* pio :env "cardputer")))
  (check (= 115200 (backend-monitor-baud *pio* pio :env "minimal")))
  (let ((part (second (backend-partitions *pio* :project-dir pio))))
    (check (and (equal "storage" (partition-name part))
                (= #x110000 (partition-offset part)) (= #x40000 (partition-size part))
                (equal "encrypted" (partition-flags part)))))
  (check (find "spiffs" (backend-partitions *pio* :project-dir pio :env "minimal")
               :key #'partition-name :test #'string=))
  (fixture "partitions.csv" "other,data,fat,0x9000,1M" pio)
  (check (equal "other" (partition-name
                         (first (backend-partitions *pio* :project-dir pio :env "minimal")))))
  (check (not (backend-elf-path *pio* pio)))
  (let ((elf (fixture ".pio/build/bench/firmware.elf" "" pio)))
    (check (equal (namestring elf) (backend-elf-path *pio* pio)))
    (check (null (backend-elf-path *pio* pio :env "cardputer")))))

(defun test-builds (pio idf)
  (let* ((lines nil)
         (job (backend-build *pio* pio :env "bench" :board "mock"
                             :on-line (lambda (line) (push line lines)))))
    (check (and (bench-job-p job) (eq (job-kind job) :build)
                (eq (job-status job) :success) (zerop (job-exit-code job))
                (equal "mock" (job-board-id job)) (equal (namestring pio) (job-project-dir job))
                (plusp (length (job-id job))) (plusp (length (job-summary job)))
                (<= (job-started-ms job) (job-finished-ms job))))
    (check (equal (reverse lines) (job-output-lines job)))
    (check (equal (job-output-lines job) '("run -e bench" "diagnostics"))))
  (check (equal (first (job-output-lines (backend-build *idf* idf :env "esp32c3")))
                "-D IDF_TARGET=esp32c3 build"))
  (let ((fail (fixture "fail" "" idf)))
    (let ((job (backend-build *idf* idf)))
      (check (and (eq (job-status job) :failed) (= 23 (job-exit-code job))
                  (equal (job-output-lines job) '("build" "diagnostics")))))
    (delete-file fail))
  (signals board-not-found-error (backend-flash *pio* pio))
  (signals board-not-found-error (backend-erase *idf* :port ""))
  (signals board-not-found-error (backend-flash *pio* pio :port "/dev/tty*")))

(defun test-files (dir backend partition type data-dir)
  (let* ((bytes (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(0 10 128 255)))
         (file (format nil "~A/deep/one.bin" data-dir)))
    (check (null (backend-fs-list backend :project-dir dir)))
    (check (fs-entry-p (backend-fs-write backend "/deep/one.bin" bytes :project-dir dir)))
    (check (probe-file (path file dir)))
    (let ((*default-pathname-defaults* dir))
      (check (equalp bytes (backend-fs-read backend "deep/one.bin" :project-dir "."))))
    (backend-fs-write backend "hello" #(1 2) :project-dir dir :partition partition)
    (let* ((entries (backend-fs-list backend :project-dir dir))
           (first (first entries)))
      (check (equal (mapcar #'fs-entry-path entries) '("/deep/one.bin" "/hello")))
      (check (and (eq :file (fs-entry-kind first)) (= 4 (fs-entry-size first))
                  (eq type (fs-entry-fs-type first)) (equal partition (fs-entry-partition first)))))
    (let ((read (backend-fs-read backend "deep/one.bin" :project-dir dir)))
      (check (and (typep read '(vector (unsigned-byte 8))) (equalp bytes read))))
    (signals microbench-error (backend-fs-read backend "../sdkconfig" :project-dir dir))
    (signals microbench-error (backend-fs-write backend "/../../outside" bytes :project-dir dir))
    (signals microbench-error (backend-fs-write backend "invalid" bytes :project-dir dir
                                               :partition "firmware"))
    (let ((link (path (format nil "~A/link" data-dir) dir)))
      (sb-posix:symlink (namestring *root*) link)
      (signals microbench-error (backend-fs-write backend "link/out" bytes :project-dir dir))
      (check (= 2 (length (backend-fs-list backend :project-dir dir))))
      (delete-file link)
      (sb-posix:symlink (namestring (path "absent")) link)
      (signals microbench-error (backend-fs-write backend "link" bytes :project-dir dir))
      (delete-file link))))

(defun test-decode (pio idf)
  (let* ((pcs (extract-backtrace-addresses "Backtrace: 0x400d1234:0x3ffb1000 0x400d5678:0x3ffb1020"))
         (raw (first (backend-decode-backtrace *pio* pcs :project-dir pio))))
    (check (and (not (backtrace-frame-function raw)) (equal "0x400d1234" (backtrace-frame-pc raw))
                (equal "0x3ffb1000" (backtrace-frame-sp raw))))
    (tool "bin/xtensa-esp32s3-elf-addr2line"
          "[ \"$1 $2 $3 $5 $6\" = '-f -C -e 0x400d1234 0x400d5678' ] || exit 1
echo 'Sensor::start()'
echo '/src/main.cpp:123 (discriminator 1)'
echo '??'
echo '??:0'")
    (tool "bin/riscv32-esp-elf-addr2line" "echo boot
echo 'app.c:15'")
    (let* ((frames (backend-decode-backtrace *pio* pcs :project-dir pio))
           (start (first frames)) (unknown (second frames)))
      (check (and (equal "Sensor::start()" (backtrace-frame-function start))
                  (equal "/src/main.cpp" (backtrace-frame-file start))
                  (= 123 (backtrace-frame-line start))))
      (check (and (null (backtrace-frame-line unknown)) (null (backtrace-frame-function unknown))
                  (equal "0x3ffb1020" (backtrace-frame-sp unknown)))))
    (let ((frame (first (backend-decode-backtrace *idf* '("0x40012345") :project-dir idf))))
      (check (and (equal "boot" (backtrace-frame-function frame))
                  (equal "app.c" (backtrace-frame-file frame))
                  (= 15 (backtrace-frame-line frame)))))
    (tool "bin/riscv32-esp-elf-addr2line" "exit 2")
    (check (null (backtrace-frame-function
                  (first (backend-decode-backtrace *idf* pcs :project-dir idf)))))))

(defun test-device-jobs (session pio idf)
  (let* ((id (session-board-id session))
         (port (session-device-path session))
         (board (make-board-info :id id :device-path port))
         (seen 0))
    (flet ((observe (line)
             (declare (ignore line))
             (check (and (eq :yielded (session-state session)) (= -1 (session-fd session))
                         (board-lock-status id)))
             (incf seen))
           (released ()
             (check (and (eq :connected (session-state session))
                         (not (board-lock-status id))))))
      (signals microbench-error (backend-flash *pio* pio :board board :port "/wrong/port"))
      (signals microbench-error (backend-erase *idf* :board "other" :port port))
      (signals microbench-error (backend-erase *pio* :board (make-board-info :id id
                                                                          :device-path port
                                                                          :ignored-p t)))
      (check (fs-entry-p (backend-fs-write *pio* "stage" #(5) :board board :sync nil
                                           :project-dir pio)))
      (released)
      (let ((job (backend-flash *pio* pio :board board :on-line #'observe)))
        (check (eq :flash (job-kind job)))
        (check (equal (first (job-output-lines job)) (format nil "run -e bench -t upload --upload-port ~A" port)))
        (check (= 2 seen))
        (released))
      (let ((job (backend-erase *pio* :port port :on-line #'observe)))
        (check (equal (first (job-output-lines job)) (format nil "--port ~A erase-flash" port)))
        (released))
      (set-board-project id pio)
      (let ((job (backend-erase *pio* :board id :on-line #'observe)))
        (check (equal (job-project-dir job) (namestring pio)))
        (check (equal (first (job-output-lines job)) (format nil "run -e bench -t erase --upload-port ~A" port)))
        (released))
      (let ((job (backend-fs-write *pio* "upload" #(1 2) :project-dir pio :env "bench"
                                   :port port :on-line #'observe)))
        (check (eq (job-kind job) :uploadfs))
        (check (equal (first (job-output-lines job)) (format nil "run -e bench -t uploadfs --upload-port ~A" port)))
        (released))
      (let ((job (backend-flash *idf* idf :board id :port port :on-line #'observe)))
        (check (equal (first (job-output-lines job)) (format nil "-p ~A flash" port)))
        (released))
      (let ((job (backend-erase *idf* :port port :on-line #'observe)))
        (check (equal (first (job-output-lines job)) (format nil "--port ~A erase-flash" port)))
        (released))
      (delete-file (path "bin/esptool"))
      (let ((job (backend-erase *idf* :port port :project-dir idf)))
        (check (equal (first (job-output-lines job)) (format nil "-p ~A erase-flash" port)))
        (released))
      (let ((job (backend-fs-write *idf* "conf" #(42) :project-dir idf :board board
                                   :partition "assets" :on-line #'observe)))
        (check (equal (first (job-output-lines job)) "spiffs_assets_bin"))
        (check (equal (third (job-output-lines job))
                      (format nil "--port ~A write_partition --partition-name assets --input build/assets.bin"
                              port)))
        (released))
      (let ((fail (fixture "fail" "" idf)))
        (let ((job (backend-fs-write *idf* "conf" #(1) :project-dir idf :board board)))
          (check (and (= 23 (job-exit-code job)) (= 2 (length (job-output-lines job))))))
        (check (eq :failed (job-status (backend-flash *idf* idf :board board :on-line #'observe))))
        (released)
        (delete-file fail))
      (let ((lease (acquire-board-lock id :holder "busy")))
        (unwind-protect
             (progn
               (signals board-locked-error (backend-flash *pio* pio :port port))
               (signals board-locked-error (backend-erase *idf* :board board))
               (check (eq :connected (session-state session))))
          (release-board-lock (lease-id lease))))
      (released))))

(defun test-preset ()
  (let* ((dir (path "preset/"))
         (ino (fixture "ulisp-esp.ino" "object *symbol (symbol_t s) { return nil; }
void setup() {}
void loop() {}
")))
    (multiple-value-bind (ini source) (generate-ulisp-preset dir :sketch ino)
      (check (and (probe-file ini) (probe-file source)))
      (check (search "object* symbol" (uiop:read-file-string source)))
      (check (search "object *symbol" (uiop:read-file-string ino)))
      (check (backend-detect-p *ulisp* dir))
      (check (eq *pio* (detect-project-backend dir)))
      (check (equal (backend-environments *pio* dir) '("ulisp")))
      (check (= 9600 (backend-monitor-baud *pio* dir)))
      (check (search "board_build.filesystem = littlefs" (uiop:read-file-string ini)))
      (signals microbench-error (generate-ulisp-preset dir :sketch ino))
      (signals microbench-error (generate-ulisp-preset (path "bad/") :env "foo]")))
    (fixture "script.ulisp" "(room)" (path "scripts/"))
    (check (eq *ulisp* (detect-project-backend (path "scripts/"))))))

(defun test-repl (session master)
  (let ((hook-lines nil))
    (session-add-line-hook session (lambda (s line) (declare (ignore s))
                                           (push (serial-line-text line) hook-lines)))
    (flet ((send (text)
             (write-string text master)
             (finish-output master)))
      (send (format nil "uLisp 4.9a~%9200> "))
      (check (= (ulisp-send-form session "(list \"a)b\" #\\()") 17))
      (check (equal (read-line master) "(list \"a)b\" #\\()"))
      (signals microbench-error (ulisp-send-form session "(+ 1 2"))
      (signals microbench-error (ulisp-send-form session "(room) (save-image)"))
      (signals microbench-error (ulisp-send-form session "(print \"unterminated)"))
      (let ((worker
              (sb-thread:make-thread
               (lambda ()
                 (handler-case
                     (loop for (form reply) in
                           '(("(+ 1 2)" "3") ("(globals)" "(led count)") ("(room)" "9191")
                             ("(save-image)" "72") ("(load-image)" "t")
                             ("(print 12)" "12
12")
                             ("(oops)" "Error [oops]: undefined")
                             ("(name)" "café")
                             ("(read)" "#.(error \"unsafe\")"))
                           for received = (read-line master)
                           do (assert (equal form received))
                              (send (format nil "~A~C~%~A~C~%~%91" form #\Return reply #\Return))
                              (sleep 0.005)
                              (send "90> ")
                           finally (return t))
                   (error (c) c)))
               :name "simulated ESP32 uLisp")))
        (unwind-protect
             (progn
               (check (equal (multiple-value-list (backend-ulisp-eval *ulisp* session '(+ 1 2)))
                             '("3" t)))
               (check (session-ulisp-detected-p session))
               (check (equal (multiple-value-list (ulisp-globals session)) '("(led count)" t)))
               (check (equal (multiple-value-list (ulisp-room session)) '("9191" t)))
               (check (equal (multiple-value-list (ulisp-save-image session)) '("72" t)))
               (check (equal (multiple-value-list (ulisp-load-image session)) '("t" t)))
               (check (equal (multiple-value-list (ulisp-eval session "(print 12)"))
                             (list (format nil "12~%12") t)))
               (check (equal (multiple-value-list (ulisp-eval session "(oops)"))
                             '("Error [oops]: undefined" nil)))
               (check (equal (ulisp-eval session "(name)") "café"))
               (check (equal (ulisp-eval session "(read)") "#.(error \"unsafe\")"))
               (check (find "3" hook-lines :test #'equal))
               (check (session-lines session :filter "uLisp 4.9a")))
          (let ((result (sb-thread:join-thread worker)))
            (when (typep result 'error) (error result)))))
      (let ((start (monotonic-ms)))
        (multiple-value-bind (text ok) (ulisp-eval session "(hang)" :timeout-ms 45)
          (check (and (not ok) (search "timeout" text)))
          (check (<= 35 (- (monotonic-ms) start) 1000))))
      (check (equal (read-line master) "(hang)"))
      ;; The previous prompt may still be in the partial line. An echo-free
      ;; board can send a bare prompt with a newline after this next result.
      (let ((worker (sb-thread:make-thread
                     (lambda ()
                       (let ((form (read-line master)))
                         (send (format nil "nil~%> ~%"))
                         form)))))
        (unwind-protect
             (check (equal (multiple-value-list (ulisp-eval session "(quiet)")) '("nil" t)))
          (check (equal (sb-thread:join-thread worker) "(quiet)"))))
      (session-disconnect session)
      (check (not (nth-value 1 (ulisp-room session)))))))

(defun test-pty (pio idf)
  (multiple-value-bind (mfd sfd port) (open-pty-pair)
    (let ((session (make-serial-session "pty-esp32" :device-path port)))
      (unwind-protect
           (with-open-stream (master (sb-sys:make-fd-stream mfd :input t :output t
                                                           :element-type 'character :timeout 3))
             (check (session-connect session))
             (test-device-jobs session pio idf)
             (test-repl session master))
        (session-disconnect session)
        (unregister-active-session session)
        (sb-posix:close sfd)))))

(let* ((*root* (uiop:ensure-directory-pathname (sb-posix:mkdtemp "/tmp/mb-backends-XXXXXX")))
       (*config-path-override* (path "config.lisp"))
       (*state-dir-override* (path "state/"))
       (*serial-by-id-dir* (path "empty/"))
       (*sys-tty-dir* (path "empty/"))
       (pio (path "PIO project/"))
       (idf (path "IDF project/")))
  (unwind-protect
       (progn
         ;; This SBCL invocation exits immediately after the suite. Even if
         ;; developer tools are installed they cannot be invoked by these tests.
         (sb-posix:setenv "HOME" (namestring *root*) 1)
         (sb-posix:setenv "PATH" (namestring (path "bin/")) 1)
         (sb-posix:setenv "IDF_PATH" (namestring (path "sdk/")) 1)
         (sb-posix:setenv "PLATFORMIO_CORE_DIR" (namestring (path "core/")) 1)
         (test-discovery)
         (test-projects pio idf)
         (test-builds pio idf)
         (test-files pio *pio* "storage" :littlefs "www")
         (test-files idf *idf* "assets" :spiffs "data")
         (test-decode pio idf)
         (test-preset)
         (test-pty pio idf))
    (uiop:delete-directory-tree *root* :validate t)))

(format t "MicroBench backends: ~D checks passed~%" *checks*)
