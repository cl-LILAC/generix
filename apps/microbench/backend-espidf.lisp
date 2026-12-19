;;;; ESP-IDF projects. Use the configured SDK's tools without sourcing export.sh.

(in-package #:generix.microbench)

(export '(espidf-backend))

(defclass espidf-backend (esp-backend) ()
  (:default-initargs :name :espidf :priority 80 :description "Espressif ESP-IDF")
  (:documentation "ESP-IDF builds, flash operations and partition image uploads."))

(defun %idf-file (relative)
  (let ((root (uiop:getenvp "IDF_PATH")))
    (and root (%project-file root relative))))

(defun %idf-tool (name relative)
  (let* ((file (%idf-file relative))
         (program (or (%path-tool name) (%executable file))))
    (cond (program (list program))
          ((and file (uiop:file-exists-p file) (%path-tool "python3"))
           (list (%path-tool "python3") (namestring file))))))

(defun %idf ()
  (%idf-tool "idf.py" "tools/idf.py"))

(defun %sdkconfig (dir)
  (%settings (%project-file dir "sdkconfig")))

(defmethod backend-available-p ((backend espidf-backend))
  (not (null (%idf))))

(defmethod backend-detect-p ((backend espidf-backend) dir)
  (let ((cmake (and dir (%project-file dir "CMakeLists.txt"))))
    (and cmake (uiop:file-exists-p cmake)
         (or (uiop:file-exists-p (%project-file dir "sdkconfig"))
             (uiop:file-exists-p (%project-file dir "idf.py"))
             (search "project.cmake" (uiop:read-file-string cmake) :test #'char-equal))
         t)))

(defmethod %chip ((backend espidf-backend) dir env)
  (or env (%setting (%sdkconfig dir) "CONFIG_IDF_TARGET") "esp32"))

(defmethod backend-environments ((backend espidf-backend) dir)
  (list (%chip backend dir nil)))

(defmethod backend-monitor-baud ((backend espidf-backend) dir &key env)
  (declare (ignore env))
  (let ((cfg (%sdkconfig dir)))
    (%baud (or (%setting cfg "CONFIG_ESPTOOLPY_MONITOR_BAUD")
               (%setting cfg "CONFIG_ESP_CONSOLE_UART_BAUDRATE")
               (%setting cfg "CONFIG_CONSOLE_UART_BAUDRATE")))))

(defmethod backend-elf-path ((backend espidf-backend) dir &key env)
  (declare (ignore env))
  (let ((files (directory (%project-file dir "build/*.elf"))))
    (when files (namestring (first files)))))

(defun %idf-command (backend env action &optional port)
  (append (%require-tool backend (%idf) "idf.py")
          (when env (list "-D" (concatenate 'string "IDF_TARGET=" env)))
          (when port (list "-p" port))
          (list action)))

(defmethod backend-build ((backend espidf-backend) dir &key env board on-line)
  (%run-job :build dir (%board-id board) on-line (%idf-command backend env "build")))

(defmethod backend-flash ((backend espidf-backend) dir &key env board port on-line)
  (%with-device (id path board port "idf.py flash")
    (%run-job :flash dir id on-line (%idf-command backend env "flash" path))))

(defmethod backend-erase ((backend espidf-backend) &key board port on-line project-dir)
  (%with-device (id path board port "ESP-IDF erase")
    (%run-job :erase (or project-dir (board-project-dir id) *default-pathname-defaults*)
              id on-line (or (%esptool-erase-command path)
                             (%idf-command backend nil "erase-flash" path)))))

(defparameter *idf-default-partitions*
  "nvs,data,nvs,0x9000,0x6000
phy_init,data,phy,0xf000,0x1000
factory,app,factory,0x10000,1M"
  "ESP-IDF single factory application layout.")

(defmethod backend-partitions ((backend espidf-backend) &key project-dir env board port)
  (declare (ignore env board port))
  (let* ((cfg (and project-dir (%sdkconfig project-dir)))
         (filename (or (%setting cfg "CONFIG_PARTITION_TABLE_FILENAME")
                       (%setting cfg "CONFIG_PARTITION_TABLE_CUSTOM_FILENAME")))
         (sdk-dir (%idf-file "components/partition_table/")))
    (%partitions project-dir filename *idf-default-partitions*
                 :default-name "partitions_singleapp.csv" :search-dirs (list sdk-dir))))

(defmethod %data-settings ((backend espidf-backend) dir env)
  (declare (ignore dir env))
  (values "data" nil))

(defmethod %sync-fs ((backend espidf-backend) dir env board port part type on-line)
  "Requires spiffs_create_partition_image or littlefs_create_partition_image
in the project's CMake config, pointing at the project data/ directory."
  (unless (member type '(:spiffs :littlefs))
    (%bench-error "No ESP-IDF image target for ~A" type))
  (let* ((tool (%require-tool backend
                              (%idf-tool "parttool.py" "components/partition_table/parttool.py")
                              "parttool.py"))
         (name (partition-name part))
         (target (format nil "~(~A~)_~A_bin" type name))
         (image (format nil "build/~A.bin" name)))
    (when (or (find #\/ name) (find #\\ name))
      (%bench-error "Invalid partition label ~S" name))
    (%with-device (id path board port "ESP-IDF upload filesystem")
      (%run-job :uploadfs dir id on-line
                (%idf-command backend env target)
                (append tool (list "--port" path "write_partition"
                                   "--partition-name" name "--input" image))))))

(register-backend (make-instance 'espidf-backend))
