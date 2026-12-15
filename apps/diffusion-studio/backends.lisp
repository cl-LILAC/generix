;;;; Generix Diffusion Studio — Backend implementations of image-gen-backend-protocol:
;;;;   1. bc250-playground-backend  (bc250-1:8190 playground_server.py persistent queue & gallery)
;;;;   2. sd-a1111-backend          (bc250-1:8189 direct sd-server / A1111 /sdapi/v1/*)
;;;;   3. comfyui-workflow-backend  (chungus2:8188 ComfyUI saved API workflow runner)
;;;;   4. mock-diffusion-backend    (deterministic zero-network procedural PNG backend)
;;;;
;;;; Explicit non-Lisp exception: live network backends invoke `curl` via
;;;; generix.async:run-bounded-command (strict argv, stdin JSON, binary PNG fetch).

(in-package #:generix.diffusion-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Shared HTTP Helpers (Bounded curl, strict argv, no shell)
;;; ---------------------------------------------------------------------------

(defun %strip-trailing-slash (url)
  (let ((s (or url "")))
    (if (and (plusp (length s)) (char= (char s (1- (length s))) #\/))
        (subseq s 0 (1- (length s)))
        s)))

(defun %diff-url-encode (text)
  (let ((bytes (sb-ext:string-to-octets (or text "") :external-format :utf-8)))
    (with-output-to-string (out)
      (loop for b across bytes do
        (if (or (<= #x30 b #x39) (<= #x41 b #x5a) (<= #x61 b #x7a)
                (member b '(#x2d #x2e #x5f #x7e)))
            (write-char (code-char b) out)
            (format out "%~2,'0X" b))))))

(defun %curl-request (method url &key (timeout 15) json-body binary-output)
  "Invoke curl via generix.async:run-bounded-command (strict argv, no shell)."
  (let ((argv (append (list "curl" "-fsSL" "--max-time" (format nil "~D" (max 2 timeout))
                            "-X" method)
                      (when json-body
                        (list "-H" "Content-Type: application/json" "--data-binary" "@-"))
                      (list url))))
    (multiple-value-bind (stdout stderr exit-code)
        (async:run-bounded-command
         argv
         :timeout (+ (max 2 timeout) 3)
         :input json-body
         :binary-output binary-output
         :output-limit (* 48 1024 1024)
         :error-limit 16384)
      (unless (zerop exit-code)
        (error "HTTP ~A ~A failed (exit ~D): ~A"
               method url exit-code
               (subseq stderr 0 (min 180 (length stderr)))))
      stdout)))

(defun %curl-json (method url &key (timeout 15) json-body)
  (let ((raw (%curl-request method url :timeout timeout :json-body json-body)))
    (if (plusp (length (%trim-ws raw)))
        (json:parse-json raw)
        nil)))

(defun %read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((sz (file-length in))
           (buf (make-array sz :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun %encode-image-data-uri (path)
  "Read image file PATH and encode as data:image/png;base64,... (converting non-PNG if needed)."
  (when (and path (probe-file path))
    (let* ((p (pathname path))
           (raw (%read-file-octets p))
           (png-bytes
             (if (and (>= (length raw) 8)
                      (null (mismatch raw #(137 80 78 71 13 10 26 10) :end1 8)))
                 raw
                 (let ((im (load-image-file p)))
                   (encode-rgba-png (image-rgba im) (image-width im) (image-height im))))))
      (concatenate 'string "data:image/png;base64," (base64-encode-octets png-bytes)))))

(defun %write-octets-atomic (octets target-path)
  (let* ((target (pathname target-path))
         (dir (uiop:pathname-directory-pathname target)))
    (ensure-directories-exist target)
    (uiop:with-temporary-file (:stream out :pathname tmp
                               :directory dir :direction :output :prefix ".diff-img-"
                               :element-type '(unsigned-byte 8))
      (write-sequence octets out)
      (finish-output out)
      (close out)
      (uiop:rename-file-overwriting-target tmp target))
    target))

(defun %safe-filename-slug (text)
  (let ((s (with-output-to-string (out)
             (loop for ch across (princ-to-string (or text "img")) do
               (if (or (alphanumericp ch) (member ch '(#\- #\_ #\.)))
                   (write-char ch out)
                   (write-char #\_ out))))))
    (if (plusp (length s)) s "img")))

(defun %normalize-job-status (raw)
  (cond
    ((keywordp raw) raw)
    ((stringp raw)
     (let ((s (string-downcase (%trim-ws raw))))
       (cond
         ((member s '("done" "completed" "complete" "finished" "ok" "success") :test #'string=) :done)
         ((member s '("running" "active" "generating" "processing" "in_progress") :test #'string=) :running)
         ((member s '("queued" "pending" "waiting") :test #'string=) :queued)
         ((member s '("cancelled" "canceled" "aborted") :test #'string=) :cancelled)
         ((member s '("failed" "error") :test #'string=) :failed)
         (t :queued))))
    (t :queued)))

(defun %normalize-job-mode (raw)
  (cond
    ((eq raw :img2img) :img2img)
    ((and (stringp raw) (search "img2img" (string-downcase raw))) :img2img)
    (t :txt2img)))

(defun %parse-lora-list (raw-vec)
  (when (vectorp raw-vec)
    (loop for item across raw-vec
          for name = (cond
                       ((stringp item) item)
                       ((hash-table-p item)
                        (or (json:json-field item "name")
                            (json:json-field item "alias")
                            (json:json-field item "filename")))
                       (t nil))
          when (and (stringp name) (plusp (length name)))
            collect (let* ((clean (let ((dot (position #\. name :from-end t)))
                                    (if (and dot (member (string-downcase (subseq name (1+ dot)))
                                                         '("safetensors" "pt" "ckpt" "gguf")
                                                         :test #'string=))
                                        (subseq name 0 dot)
                                        name)))
                           (w (or (and (hash-table-p item) (json:json-field item "weight")) 0.8f0)))
                      (make-lora-spec clean :weight (if (numberp w) (float w 1.0f0) 0.8f0))))))

(defun %parse-string-list (raw-vec)
  (when (vectorp raw-vec)
    (loop for item across raw-vec
          for s = (cond
                    ((stringp item) item)
                    ((hash-table-p item) (or (json:json-field item "name") (json:json-field item "id")))
                    (t nil))
          when (and (stringp s) (plusp (length s)))
            collect s)))

(defun %ensure-number (val default)
  (cond
    ((numberp val) val)
    ((stringp val) (or (ignore-errors
                         (let ((*read-eval* nil))
                           (let ((v (read-from-string val)))
                             (when (numberp v) v))))
                       default))
    (t default)))

(defun %ensure-integer (val default)
  (cond
    ((integerp val) val)
    ((numberp val) (round val))
    ((stringp val) (or (ignore-errors (parse-integer (%trim-ws val))) default))
    (t default)))

(defun %resolve-seed (seed-val)
  (let ((s (%ensure-integer seed-val -1)))
    (if (< s 0) (1+ (random 2147483646)) s)))

;;; ---------------------------------------------------------------------------
;;; 2. Base Backend Class
;;; ---------------------------------------------------------------------------

(defclass diffusion-backend ()
  ((endpoint :initarg :endpoint :initform nil :accessor backend-endpoint)
   (base-url :initarg :base-url :initform "http://192.168.1.67:8190" :accessor backend-base-url)
   (timeout :initarg :timeout :initform 15 :accessor backend-timeout)
   (sync-p :initarg :sync-p :initform nil :accessor backend-sync-p)))

(defmethod initialize-instance :after ((b diffusion-backend) &key)
  (when (and (backend-endpoint b) (endpoint-base-url (backend-endpoint b)))
    (setf (backend-base-url b) (%strip-trailing-slash (endpoint-base-url (backend-endpoint b)))))
  (setf (backend-base-url b) (%strip-trailing-slash (backend-base-url b))))

(defun %backend-endpoint-id (backend fallback)
  (or (and (backend-endpoint backend) (endpoint-id (backend-endpoint backend)))
      fallback))

;;; ---------------------------------------------------------------------------
;;; 3. BC-250 Playground Backend (http://192.168.1.67:8190)
;;; ---------------------------------------------------------------------------

(defclass bc250-playground-backend (diffusion-backend)
  ()
  (:default-initargs :base-url "http://192.168.1.67:8190" :timeout 15)
  (:documentation "Client for bc250-1:8190 playground_server.py persistent queue & gallery REST API."))

(defun bc250-build-job-payload (params &key (batch-count 1))
  "Build JSON payload string for POST /api/jobs on bc250-1:8190 playground_server.py."
  (let* ((mode (%normalize-job-mode (getf params :mode :txt2img)))
         (src-path (getf params :src-image-path))
         (batch (max 1 (min 12 (%ensure-integer (or batch-count (getf params :batch) 1) 1))))
         (pairs
           (list (cons "mode" (if (eq mode :img2img) "img2img" "txt2img"))
                 (cons "prompt" (or (getf params :prompt) ""))
                 (cons "negative_prompt" (or (getf params :negative-prompt) ""))
                 (cons "width" (%ensure-integer (getf params :width) 832))
                 (cons "height" (%ensure-integer (getf params :height) 640))
                 (cons "steps" (%ensure-integer (getf params :steps) 24))
                 (cons "cfg_scale" (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0))
                 (cons "sampler" (or (getf params :sampler) "euler_a"))
                 (cons "scheduler" (or (getf params :scheduler) "karras"))
                 (cons "seed" (%ensure-integer (getf params :seed) -1))
                 (cons "batch" batch))))
    (when (eq mode :img2img)
      (setf pairs
            (append pairs
                    (list (cons "denoising_strength"
                                (float (%ensure-number (getf params :denoising-strength) 0.65f0) 1.0f0)))
                    (let ((data-uri (or (getf params :init-image-data-uri)
                                        (and src-path (%encode-image-data-uri src-path)))))
                      (when data-uri
                        (list (cons "init_image" data-uri)))))))
    (diffusion-json-encode pairs)))

(defun bc250-parse-sd-info (json-or-table)
  "Parse GET /api/sd-info response (JSON string or parsed hash-table) into backend info plist."
  (let ((data (if (stringp json-or-table) (json:parse-json json-or-table) json-or-table)))
    (if (not (hash-table-p data))
        (list :online-p nil :model "" :loras nil
              :samplers *diffusion-default-samplers*
              :schedulers *diffusion-default-schedulers*
              :workflows nil :status-text "OFFLINE")
        (let* ((online (not (eq (json:json-field data "online" t) :false)))
               (model (or (json:json-field data "model")
                          (json:json-field data "active_model")
                          (json:json-field data "checkpoint")
                          "sd-server"))
               (loras (%parse-lora-list (json:json-field data "loras")))
               (samplers (or (%parse-string-list (json:json-field data "samplers"))
                             *diffusion-default-samplers*))
               (schedulers (or (%parse-string-list (json:json-field data "schedulers"))
                               *diffusion-default-schedulers*)))
          (list :online-p online
                :model (if (stringp model) model (princ-to-string model))
                :loras loras
                :samplers samplers
                :schedulers schedulers
                :workflows nil
                :status-text (if online "ONLINE" "SD OFFLINE"))))))

(defun %bc250-resolve-image-url (base-url rec)
  (let ((direct (or (json:json-field rec "image_url")
                    (json:json-field rec "url")))
        (file (or (json:json-field rec "image")
                  (json:json-field rec "filename")
                  (json:json-field rec "file"))))
    (cond
      ((and (stringp direct) (plusp (length direct)))
       (if (or (uiop:string-prefix-p "http://" direct) (uiop:string-prefix-p "https://" direct))
           direct
           (format nil "~A~:[~;/~]~A" (%strip-trailing-slash base-url)
                   (not (char= (char direct 0) #\/)) direct)))
      ((and (stringp file) (plusp (length file)))
       (if (or (uiop:string-prefix-p "http://" file) (uiop:string-prefix-p "https://" file))
           file
           (if (uiop:string-prefix-p "/" file)
               (format nil "~A~A" (%strip-trailing-slash base-url) file)
               (format nil "~A/api/images/~A" (%strip-trailing-slash base-url)
                       (%diff-url-encode file)))))
      (t nil))))

(defun %bc250-record-to-job (rec &key (base-url "http://192.168.1.67:8190")
                                      (endpoint-id "bc250-playground")
                                      default-status)
  (when (hash-table-p rec)
    (let* ((params (let ((p (json:json-field rec "params")))
                     (if (hash-table-p p) p rec)))
           (id (princ-to-string (or (json:json-field rec "id")
                                    (json:json-field rec "job_id")
                                    "0")))
           (status (let ((st (json:json-field rec "status")))
                     (if st (%normalize-job-status st) (or default-status :done))))
           (mode (%normalize-job-mode (or (json:json-field rec "mode")
                                          (json:json-field params "mode")
                                          :txt2img)))
           (prompt (or (json:json-field rec "prompt") (json:json-field params "prompt") ""))
           (neg (or (json:json-field rec "negative_prompt")
                    (json:json-field params "negative_prompt") ""))
           (w (%ensure-integer (or (json:json-field rec "width") (json:json-field params "width")) 832))
           (h (%ensure-integer (or (json:json-field rec "height") (json:json-field params "height")) 640))
           (steps (%ensure-integer (or (json:json-field rec "steps") (json:json-field params "steps")) 24))
           (cfg (float (%ensure-number (or (json:json-field rec "cfg_scale")
                                           (json:json-field params "cfg_scale")
                                           (json:json-field rec "cfg"))
                                       6.5f0)
                       1.0f0))
           (sampler (or (json:json-field rec "sampler") (json:json-field params "sampler") "euler_a"))
           (sched (or (json:json-field rec "scheduler") (json:json-field params "scheduler") "karras"))
           (seed (%ensure-integer (or (json:json-field rec "seed") (json:json-field params "seed")) -1))
           (denoise (float (%ensure-number (or (json:json-field rec "denoising_strength")
                                               (json:json-field params "denoising_strength"))
                                           0.65f0)
                           1.0f0))
           (model (or (json:json-field rec "model") (json:json-field params "model") ""))
           (elapsed (float (%ensure-number (or (json:json-field rec "elapsed_s")
                                               (json:json-field rec "elapsed")
                                               (json:json-field rec "duration"))
                                           0.0f0)
                           1.0f0))
           (created (%ensure-integer (or (json:json-field rec "created_at")
                                         (json:json-field rec "finished_at"))
                                     (diff-now-unix)))
           (err (json:json-field rec "error"))
           (remote-url (%bc250-resolve-image-url base-url rec)))
      (make-diffusion-job
       :id id :status status :mode mode :endpoint-id endpoint-id
       :model (if (stringp model) model "")
       :prompt (if (stringp prompt) prompt "")
       :negative-prompt (if (stringp neg) neg "")
       :width w :height h :steps steps :cfg-scale cfg
       :sampler (if (stringp sampler) sampler "euler_a")
       :scheduler (if (stringp sched) sched "karras")
       :seed seed :denoising-strength denoise
       :remote-image-url remote-url
       :elapsed-s elapsed
       :error-text (and (stringp err) (plusp (length err)) err)
       :created-at created))))

(defun bc250-parse-state (json-or-table &key (base-url "http://192.168.1.67:8190")
                                             (endpoint-id "bc250-playground"))
  "Parse GET /api/state JSON string or hash-table into (VALUES QUEUE-JOBS HISTORY-JOBS)."
  (let ((data (if (stringp json-or-table) (json:parse-json json-or-table) json-or-table))
        (queue nil)
        (history nil))
    (when (hash-table-p data)
      ;; Single active/current running job object
      (let ((cur (or (json:json-field data "active")
                     (json:json-field data "current")
                     (json:json-field data "running"))))
        (cond
          ((hash-table-p cur)
           (let ((j (%bc250-record-to-job cur :base-url base-url :endpoint-id endpoint-id
                                              :default-status :running)))
             (when j (push j queue))))
          ((vectorp cur)
           (loop for rec across cur
                 for j = (%bc250-record-to-job rec :base-url base-url :endpoint-id endpoint-id
                                                   :default-status :running)
                 when j do (push j queue)))))
      ;; Queued jobs array
      (let ((qvec (or (json:json-field data "queue")
                      (json:json-field data "queued"))))
        (when (vectorp qvec)
          (loop for rec across qvec
                for j = (%bc250-record-to-job rec :base-url base-url :endpoint-id endpoint-id
                                                  :default-status :queued)
                when j do (push j queue))))
      ;; Completed / history gallery array
      (let ((hvec (or (json:json-field data "history")
                      (json:json-field data "completed")
                      (json:json-field data "gallery"))))
        (when (vectorp hvec)
          (loop for rec across hvec
                for j = (%bc250-record-to-job rec :base-url base-url :endpoint-id endpoint-id
                                                  :default-status :done)
                when j do (push j history))))
      ;; Unified "jobs" array fallback (partition by status)
      (let ((jvec (json:json-field data "jobs")))
        (when (and (vectorp jvec) (null queue) (null history))
          (loop for rec across jvec
                for j = (%bc250-record-to-job rec :base-url base-url :endpoint-id endpoint-id)
                when j do
                  (if (member (job-status j) '(:queued :running))
                      (push j queue)
                      (push j history))))))
    (values (nreverse queue) (nreverse history))))

(defmethod diff-fetch-info ((b bc250-playground-backend))
  (handler-case
      (let ((data (%curl-json "GET" (format nil "~A/api/sd-info" (backend-base-url b))
                              :timeout (backend-timeout b))))
        (bc250-parse-sd-info data))
    (error (e)
      (list :online-p nil :model "" :loras nil
            :samplers *diffusion-default-samplers*
            :schedulers *diffusion-default-schedulers*
            :workflows nil
            :status-text (format nil "OFFLINE (~A)" (%truncate-str (princ-to-string e) 32))))))

(defmethod diff-fetch-state ((b bc250-playground-backend))
  (let ((data (%curl-json "GET" (format nil "~A/api/state" (backend-base-url b))
                          :timeout (backend-timeout b))))
    (bc250-parse-state data :base-url (backend-base-url b)
                            :endpoint-id (%backend-endpoint-id b "bc250-playground"))))

(defmethod diff-submit-job ((b bc250-playground-backend) params &key (batch-count 1))
  (let* ((payload (bc250-build-job-payload params :batch-count batch-count))
         (resp (%curl-json "POST" (format nil "~A/api/jobs" (backend-base-url b))
                           :timeout (max 20 (backend-timeout b))
                           :json-body payload))
         (ep-id (%backend-endpoint-id b "bc250-playground")))
    (cond
      ((and (hash-table-p resp) (vectorp (json:json-field resp "jobs")))
       (loop for rec across (json:json-field resp "jobs")
             for j = (%bc250-record-to-job rec :base-url (backend-base-url b)
                                               :endpoint-id ep-id :default-status :queued)
             when j collect j))
      ((and (hash-table-p resp) (hash-table-p (json:json-field resp "job")))
       (list (%bc250-record-to-job (json:json-field resp "job")
                                   :base-url (backend-base-url b)
                                   :endpoint-id ep-id :default-status :queued)))
      ((hash-table-p resp)
       (list (%bc250-record-to-job resp :base-url (backend-base-url b)
                                        :endpoint-id ep-id :default-status :queued)))
      (t nil))))

(defmethod diff-cancel-queued ((b bc250-playground-backend) &optional job-id)
  (if job-id
      (progn
        (%curl-request "DELETE" (format nil "~A/api/jobs/~A" (backend-base-url b)
                                        (%diff-url-encode (princ-to-string job-id)))
                       :timeout (backend-timeout b))
        t)
      (progn
        (%curl-request "POST" (format nil "~A/api/jobs/cancel-queued" (backend-base-url b))
                       :timeout (backend-timeout b)
                       :json-body "{}")
        t)))

(defmethod diff-delete-job ((b bc250-playground-backend) job-id)
  (%curl-request "DELETE" (format nil "~A/api/jobs/~A" (backend-base-url b)
                                  (%diff-url-encode (princ-to-string job-id)))
                 :timeout (backend-timeout b))
  t)

(defmethod diff-fetch-image-file ((b bc250-playground-backend) job cache-dir)
  (let* ((dir (uiop:ensure-directory-pathname (or cache-dir (resolve-diffusion-cache-dir))))
         (existing (job-image-path job)))
    (when (and existing (probe-file existing))
      (return-from diff-fetch-image-file (pathname existing)))
    (let* ((fname (format nil "~A-~A.png"
                          (%safe-filename-slug (job-endpoint-id job))
                          (%safe-filename-slug (job-id job))))
           (dest (merge-pathnames fname dir)))
      (when (probe-file dest)
        (setf (job-image-path job) dest)
        (return-from diff-fetch-image-file dest))
      (let ((url (job-remote-image-url job)))
        (when (and (stringp url) (plusp (length url)))
          (let ((bytes (%curl-request "GET" url :timeout (max 20 (backend-timeout b))
                                                :binary-output t)))
            (%write-octets-atomic bytes dest)
            (setf (job-image-path job) dest)
            dest))))))

;;; ---------------------------------------------------------------------------
;;; 4. Direct sd-server / A1111 Backend (http://192.168.1.67:8189)
;;; ---------------------------------------------------------------------------

(defclass sd-a1111-backend (diffusion-backend)
  ((local-history :initform nil :accessor a1111-local-history)
   (next-seq :initform 1 :accessor a1111-next-seq)
   (cache-dir :initarg :cache-dir :initform nil :accessor a1111-cache-dir)
   (active-model :initform "sd-server" :accessor a1111-active-model))
  (:default-initargs :base-url "http://192.168.1.67:8189" :timeout 180)
  (:documentation "Direct client for sd-server / Automatic1111 /sdapi/v1/* endpoints."))

(defmethod diff-fetch-info ((b sd-a1111-backend))
  (handler-case
      (let* ((base (backend-base-url b))
             (models (ignore-errors (%curl-json "GET" (format nil "~A/sdapi/v1/sd-models" base) :timeout 8)))
             (loras-raw (ignore-errors (%curl-json "GET" (format nil "~A/sdapi/v1/loras" base) :timeout 8)))
             (samplers-raw (ignore-errors (%curl-json "GET" (format nil "~A/sdapi/v1/samplers" base) :timeout 8)))
             (model-name
               (or (and (vectorp models) (plusp (length models))
                        (let ((m0 (aref models 0)))
                          (if (hash-table-p m0)
                              (or (json:json-field m0 "model_name")
                                  (json:json-field m0 "title"))
                              (princ-to-string m0))))
                   (a1111-active-model b))))
        (setf (a1111-active-model b) model-name)
        (list :online-p (not (null (or models samplers-raw loras-raw)))
              :model model-name
              :loras (%parse-lora-list loras-raw)
              :samplers (or (%parse-string-list samplers-raw) *diffusion-default-samplers*)
              :schedulers *diffusion-default-schedulers*
              :workflows nil
              :status-text (if (or models samplers-raw loras-raw) "ONLINE" "OFFLINE")))
    (error (e)
      (list :online-p nil :model "" :loras nil
            :samplers *diffusion-default-samplers*
            :schedulers *diffusion-default-schedulers*
            :workflows nil
            :status-text (format nil "OFFLINE (~A)" (%truncate-str (princ-to-string e) 32))))))

(defmethod diff-fetch-state ((b sd-a1111-backend))
  (values nil (copy-list (a1111-local-history b))))

(defmethod diff-submit-job ((b sd-a1111-backend) params &key (batch-count 1))
  (let* ((mode (%normalize-job-mode (getf params :mode :txt2img)))
         (batch (max 1 (min 12 (%ensure-integer batch-count 1))))
         (base-seed (%ensure-integer (getf params :seed) -1))
         (src-path (getf params :src-image-path))
         (ep-id (%backend-endpoint-id b "bc250-sd"))
         (cache-dir (or (a1111-cache-dir b) (resolve-diffusion-cache-dir)))
         (submitted nil))
    (dotimes (i batch)
      (let* ((seed (if (< base-seed 0) (%resolve-seed -1) (+ base-seed i)))
             (t0 (get-internal-real-time))
             (pairs
               (append
                (list (cons "prompt" (or (getf params :prompt) ""))
                      (cons "negative_prompt" (or (getf params :negative-prompt) ""))
                      (cons "width" (%ensure-integer (getf params :width) 832))
                      (cons "height" (%ensure-integer (getf params :height) 640))
                      (cons "steps" (%ensure-integer (getf params :steps) 24))
                      (cons "cfg_scale" (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0))
                      (cons "sampler_name" (or (getf params :sampler) "euler_a"))
                      (cons "scheduler" (or (getf params :scheduler) "karras"))
                      (cons "seed" seed)
                      (cons "batch_size" 1)
                      (cons "n_iter" 1))
                (when (eq mode :img2img)
                  (let ((uri (and src-path (%encode-image-data-uri src-path))))
                    (append (list (cons "denoising_strength"
                                        (float (%ensure-number (getf params :denoising-strength) 0.65f0) 1.0f0)))
                            (when uri (list (cons "init_images" (vector uri)))))))))
             (endpoint-path (if (eq mode :img2img) "/sdapi/v1/img2img" "/sdapi/v1/txt2img"))
             (resp (%curl-json "POST" (format nil "~A~A" (backend-base-url b) endpoint-path)
                               :timeout (max 60 (backend-timeout b))
                               :json-body (diffusion-json-encode pairs)))
             (elapsed (float (/ (- (get-internal-real-time) t0) internal-time-units-per-second) 1.0f0))
             (images (and (hash-table-p resp) (json:json-field resp "images")))
             (jid (format nil "sd-~A-~D" (diff-format-timestamp) (incf (a1111-next-seq b))))
             (dest (merge-pathnames (format nil "~A.png" jid) cache-dir)))
        (when (and (vectorp images) (plusp (length images)) (stringp (aref images 0)))
          (%write-octets-atomic (base64-decode-string (aref images 0)) dest))
        (let ((job (make-diffusion-job
                    :id jid :status (if (probe-file dest) :done :failed)
                    :mode mode :endpoint-id ep-id :model (a1111-active-model b)
                    :prompt (or (getf params :prompt) "")
                    :negative-prompt (or (getf params :negative-prompt) "")
                    :width (%ensure-integer (getf params :width) 832)
                    :height (%ensure-integer (getf params :height) 640)
                    :steps (%ensure-integer (getf params :steps) 24)
                    :cfg-scale (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0)
                    :sampler (or (getf params :sampler) "euler_a")
                    :scheduler (or (getf params :scheduler) "karras")
                    :seed seed
                    :denoising-strength (float (%ensure-number (getf params :denoising-strength) 0.65f0) 1.0f0)
                    :src-image-path src-path
                    :image-path (when (probe-file dest) dest)
                    :elapsed-s elapsed)))
          (push job (a1111-local-history b))
          (push job submitted))))
    (nreverse submitted)))

(defmethod diff-cancel-queued ((b sd-a1111-backend) &optional job-id)
  (declare (ignore job-id))
  (ignore-errors
    (%curl-request "POST" (format nil "~A/sdapi/v1/interrupt" (backend-base-url b))
                   :timeout 5 :json-body "{}"))
  t)

(defmethod diff-delete-job ((b sd-a1111-backend) job-id)
  (let ((before (length (a1111-local-history b))))
    (setf (a1111-local-history b)
          (remove (princ-to-string job-id) (a1111-local-history b)
                  :key #'job-id :test #'string=))
    (< (length (a1111-local-history b)) before)))

(defmethod diff-fetch-image-file ((b sd-a1111-backend) job cache-dir)
  (declare (ignore b cache-dir))
  (and (job-image-path job) (probe-file (job-image-path job)) (pathname (job-image-path job))))

;;; ---------------------------------------------------------------------------
;;; 5. ComfyUI Saved Workflow Runner Backend (http://192.168.1.104:8188)
;;; ---------------------------------------------------------------------------

(defvar *comfy-workflows-dir* nil
  "Optional override directory for user-saved ComfyUI API workflow JSON files.
Defaults to ~/.config/generix/comfy-workflows/.")

(defun resolve-comfy-workflows-dir ()
  (uiop:ensure-directory-pathname
   (or *comfy-workflows-dir*
       (merge-pathnames ".config/generix/comfy-workflows/" (user-homedir-pathname)))))

(defun %extract-first-lora-from-prompt (prompt)
  "Extract (VALUES CLEAN-PROMPT LORA-NAME LORA-WEIGHT) if PROMPT contains <lora:NAME:WEIGHT>."
  (let* ((p (or prompt ""))
         (start (search "<lora:" (string-downcase p))))
    (if (null start)
        (values p nil 0.8f0)
        (let ((end (position #\> p :start (+ start 6))))
          (if (null end)
              (values p nil 0.8f0)
              (let* ((inner (subseq p (+ start 6) end))
                     (colon (position #\: inner))
                     (name (if colon (subseq inner 0 colon) inner))
                     (weight (if colon
                                 (float (%ensure-number (subseq inner (1+ colon)) 0.8f0) 1.0f0)
                                 0.8f0))
                     (cleaned (%trim-ws (concatenate 'string
                                                     (subseq p 0 start) " "
                                                     (subseq p (1+ end))))))
                (values cleaned name weight)))))))

(defun %make-ht (&rest kv-pairs)
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on kv-pairs by #'cddr do
      (setf (gethash k ht) v))
    ht))

(defun %bundled-comfy-workflow (name)
  "Return a fresh hash-table ComfyUI API workflow graph for NAME."
  (let ((key (string-downcase (or name "01-z-image-turbo"))))
    (cond
      ((string= key "02-z-image-gguf")
       (%make-ht
        "1" (%make-ht "class_type" "UnetLoaderGGUF"
                      "_meta" (%make-ht "title" "Load Z-Image GGUF")
                      "inputs" (%make-ht "unet_name" "z-image-turbo-Q4_K_M.gguf"))
        "2" (%make-ht "class_type" "CLIPLoader"
                      "_meta" (%make-ht "title" "Load CLIP")
                      "inputs" (%make-ht "clip_name" "qwen_3_4b.safetensors" "type" "lumina2"))
        "3" (%make-ht "class_type" "VAELoader"
                      "_meta" (%make-ht "title" "Load VAE")
                      "inputs" (%make-ht "vae_name" "ae.safetensors"))
        "4" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Positive Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 0)))
        "5" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Negative Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 0)))
        "6" (%make-ht "class_type" "EmptySD3LatentImage"
                      "_meta" (%make-ht "title" "Latent Size")
                      "inputs" (%make-ht "width" 1024 "height" 1024 "batch_size" 1))
        "7" (%make-ht "class_type" "KSampler"
                      "_meta" (%make-ht "title" "Sampler")
                      "inputs" (%make-ht "seed" 42 "steps" 8 "cfg" 1.0f0
                                         "sampler_name" "euler" "scheduler" "simple" "denoise" 1.0f0
                                         "model" #("1" 0) "positive" #("4" 0)
                                         "negative" #("5" 0) "latent_image" #("6" 0)))
        "8" (%make-ht "class_type" "VAEDecode"
                      "_meta" (%make-ht "title" "Decode")
                      "inputs" (%make-ht "samples" #("7" 0) "vae" #("3" 0)))
        "9" (%make-ht "class_type" "SaveImage"
                      "_meta" (%make-ht "title" "Save Image")
                      "inputs" (%make-ht "filename_prefix" "generix_z_gguf" "images" #("8" 0)))))
      ((string= key "03-sdxl-lora")
       (%make-ht
        "1" (%make-ht "class_type" "CheckpointLoaderSimple"
                      "_meta" (%make-ht "title" "Load SDXL Checkpoint")
                      "inputs" (%make-ht "ckpt_name" "juggernautXL_v9.safetensors"))
        "2" (%make-ht "class_type" "LoraLoader"
                      "_meta" (%make-ht "title" "Load LoRA")
                      "inputs" (%make-ht "lora_name" "painterly-rpg.safetensors"
                                         "strength_model" 0.8f0 "strength_clip" 0.8f0
                                         "model" #("1" 0) "clip" #("1" 1)))
        "3" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Positive Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 1)))
        "4" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Negative Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 1)))
        "5" (%make-ht "class_type" "EmptyLatentImage"
                      "_meta" (%make-ht "title" "Latent Size")
                      "inputs" (%make-ht "width" 1024 "height" 1024 "batch_size" 1))
        "6" (%make-ht "class_type" "KSampler"
                      "_meta" (%make-ht "title" "KSampler")
                      "inputs" (%make-ht "seed" 42 "steps" 24 "cfg" 6.5f0
                                         "sampler_name" "euler_ancestral" "scheduler" "karras" "denoise" 1.0f0
                                         "model" #("2" 0) "positive" #("3" 0)
                                         "negative" #("4" 0) "latent_image" #("5" 0)))
        "7" (%make-ht "class_type" "VAEDecode"
                      "_meta" (%make-ht "title" "Decode")
                      "inputs" (%make-ht "samples" #("6" 0) "vae" #("1" 2)))
        "8" (%make-ht "class_type" "SaveImage"
                      "_meta" (%make-ht "title" "Save Image")
                      "inputs" (%make-ht "filename_prefix" "generix_sdxl_lora" "images" #("7" 0)))))
      ((string= key "04-qwen-image-lora")
       (%make-ht
        "1" (%make-ht "class_type" "UNETLoader"
                      "_meta" (%make-ht "title" "Load Qwen-Image")
                      "inputs" (%make-ht "unet_name" "qwen_image_fp8.safetensors" "weight_dtype" "fp8_e4m3fn"))
        "2" (%make-ht "class_type" "CLIPLoader"
                      "_meta" (%make-ht "title" "Load Qwen CLIP")
                      "inputs" (%make-ht "clip_name" "qwen_2.5_vl_7b_fp8.safetensors" "type" "qwen_image"))
        "3" (%make-ht "class_type" "VAELoader"
                      "_meta" (%make-ht "title" "Load VAE")
                      "inputs" (%make-ht "vae_name" "qwen_image_vae.safetensors"))
        "4" (%make-ht "class_type" "LoraLoader"
                      "_meta" (%make-ht "title" "Load LoRA")
                      "inputs" (%make-ht "lora_name" "ink-litho.safetensors"
                                         "strength_model" 0.8f0 "strength_clip" 0.8f0
                                         "model" #("1" 0) "clip" #("2" 0)))
        "5" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Positive Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("4" 1)))
        "6" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Negative Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("4" 1)))
        "7" (%make-ht "class_type" "EmptySD3LatentImage"
                      "_meta" (%make-ht "title" "Latent Size")
                      "inputs" (%make-ht "width" 1024 "height" 1024 "batch_size" 1))
        "8" (%make-ht "class_type" "KSampler"
                      "_meta" (%make-ht "title" "KSampler")
                      "inputs" (%make-ht "seed" 42 "steps" 20 "cfg" 4.0f0
                                         "sampler_name" "euler" "scheduler" "simple" "denoise" 1.0f0
                                         "model" #("4" 0) "positive" #("5" 0)
                                         "negative" #("6" 0) "latent_image" #("7" 0)))
        "9" (%make-ht "class_type" "VAEDecode"
                      "_meta" (%make-ht "title" "Decode")
                      "inputs" (%make-ht "samples" #("8" 0) "vae" #("3" 0)))
        "10" (%make-ht "class_type" "SaveImage"
                       "_meta" (%make-ht "title" "Save Image")
                       "inputs" (%make-ht "filename_prefix" "generix_qwen_lora" "images" #("9" 0)))))
      (t ; "01-z-image-turbo" default
       (%make-ht
        "1" (%make-ht "class_type" "UNETLoader"
                      "_meta" (%make-ht "title" "Load Z-Image Turbo")
                      "inputs" (%make-ht "unet_name" "z_image_turbo_bf16.safetensors" "weight_dtype" "default"))
        "2" (%make-ht "class_type" "CLIPLoader"
                      "_meta" (%make-ht "title" "Load CLIP")
                      "inputs" (%make-ht "clip_name" "qwen_3_4b.safetensors" "type" "lumina2"))
        "3" (%make-ht "class_type" "VAELoader"
                      "_meta" (%make-ht "title" "Load VAE")
                      "inputs" (%make-ht "vae_name" "ae.safetensors"))
        "4" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Positive Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 0)))
        "5" (%make-ht "class_type" "CLIPTextEncode"
                      "_meta" (%make-ht "title" "Negative Prompt")
                      "inputs" (%make-ht "text" "" "clip" #("2" 0)))
        "6" (%make-ht "class_type" "EmptySD3LatentImage"
                      "_meta" (%make-ht "title" "Latent Size")
                      "inputs" (%make-ht "width" 1024 "height" 1024 "batch_size" 1))
        "7" (%make-ht "class_type" "KSampler"
                      "_meta" (%make-ht "title" "KSampler")
                      "inputs" (%make-ht "seed" 42 "steps" 8 "cfg" 1.0f0
                                         "sampler_name" "euler" "scheduler" "simple" "denoise" 1.0f0
                                         "model" #("1" 0) "positive" #("4" 0)
                                         "negative" #("5" 0) "latent_image" #("6" 0)))
        "8" (%make-ht "class_type" "VAEDecode"
                      "_meta" (%make-ht "title" "Decode")
                      "inputs" (%make-ht "samples" #("7" 0) "vae" #("3" 0)))
        "9" (%make-ht "class_type" "SaveImage"
                      "_meta" (%make-ht "title" "Save Image")
                      "inputs" (%make-ht "filename_prefix" "generix_z_turbo" "images" #("8" 0))))))))

(defun comfyui-list-workflows (&optional (templates-dir (resolve-comfy-workflows-dir)))
  "Return available ComfyUI saved workflow names (bundled defaults + user ~/.config/generix/comfy-workflows/*.json)."
  (let ((names (copy-list *diffusion-default-workflows*)))
    (when (and templates-dir (uiop:directory-exists-p templates-dir))
      (dolist (f (uiop:directory-files templates-dir))
        (when (string-equal "json" (or (pathname-type f) ""))
          (let ((stem (pathname-name f)))
            (unless (member stem names :test #'string-equal)
              (setf names (append names (list stem))))))))
    names))

(defun %load-comfy-workflow-graph (workflow-name &optional (templates-dir (resolve-comfy-workflows-dir)))
  (let ((user-file (and templates-dir
                        (merge-pathnames (format nil "~A.json" workflow-name)
                                         (uiop:ensure-directory-pathname templates-dir)))))
    (if (and user-file (probe-file user-file))
        (json:parse-json (uiop:read-file-string user-file :external-format :utf-8))
        (%bundled-comfy-workflow workflow-name))))

(defun %comfy-map-sampler (sampler)
  (let ((s (string-downcase (or sampler "euler"))))
    (cond
      ((string= s "euler_a") "euler_ancestral")
      ((string= s "dpm++2m") "dpmpp_2m")
      ((string= s "dpm++2s_a") "dpmpp_2s_ancestral")
      (t s))))

(defun comfyui-build-workflow (workflow-name params &key (templates-dir (resolve-comfy-workflows-dir)))
  "Load saved ComfyUI API workflow WORKFLOW-NAME, inject PARAMS (prompt, negative, width,
height, steps, cfg, sampler, scheduler, seed, optional LoRA), and return
(VALUES PAYLOAD-JSON-STRING GRAPH-HASH-TABLE RESOLVED-SEED)."
  (let* ((graph (%load-comfy-workflow-graph workflow-name templates-dir))
         (raw-prompt (or (getf params :prompt) ""))
         (neg (or (getf params :negative-prompt) ""))
         (w (%ensure-integer (getf params :width) 1024))
         (h (%ensure-integer (getf params :height) 1024))
         (steps (%ensure-integer (getf params :steps) 20))
         (cfg (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0))
         (sampler (%comfy-map-sampler (getf params :sampler "euler")))
         (scheduler (or (getf params :scheduler) "karras"))
         (seed (%resolve-seed (getf params :seed -1)))
         (denoise (float (%ensure-number (getf params :denoising-strength) 1.0f0) 1.0f0)))
    (multiple-value-bind (clean-prompt extracted-lora extracted-weight)
        (%extract-first-lora-from-prompt raw-prompt)
      (let ((lora-name (or (getf params :lora-name) extracted-lora))
            (lora-weight (or (getf params :lora-weight) extracted-weight))
            (clip-nodes nil))
        (when (hash-table-p graph)
          (maphash
           (lambda (nid node)
             (when (hash-table-p node)
               (let* ((ctype (or (json:json-field node "class_type") ""))
                      (meta (json:json-field node "_meta"))
                      (title (string-downcase (or (and (hash-table-p meta) (json:json-field meta "title")) "")))
                      (inputs (json:json-field node "inputs")))
                 (when (hash-table-p inputs)
                   ;; Replace explicit template placeholders if user template uses them
                   (maphash (lambda (ik iv)
                              (when (stringp iv)
                                (cond
                                  ((string= iv "{{PROMPT}}") (setf (gethash ik inputs) clean-prompt))
                                  ((string= iv "{{NEGATIVE}}") (setf (gethash ik inputs) neg)))))
                            inputs)
                   (cond
                     ((string= ctype "CLIPTextEncode")
                      (push (list nid title inputs) clip-nodes))
                     ((member ctype '("EmptyLatentImage" "EmptySD3LatentImage") :test #'string=)
                      (setf (gethash "width" inputs) w
                            (gethash "height" inputs) h))
                     ((member ctype '("KSampler" "KSamplerAdvanced") :test #'string=)
                      (setf (gethash "seed" inputs) seed
                            (gethash "steps" inputs) steps
                            (gethash "cfg" inputs) cfg
                            (gethash "sampler_name" inputs) sampler
                            (gethash "scheduler" inputs) scheduler)
                      (when (eq (%normalize-job-mode (getf params :mode :txt2img)) :img2img)
                        (setf (gethash "denoise" inputs) denoise)))
                     ((and (string= ctype "LoraLoader") lora-name)
                      (let ((lname (if (search "." lora-name)
                                       lora-name
                                       (concatenate 'string lora-name ".safetensors"))))
                        (setf (gethash "lora_name" inputs) lname
                              (gethash "strength_model" inputs) (float lora-weight 1.0f0)
                              (gethash "strength_clip" inputs) (float lora-weight 1.0f0)))))))))
           graph)
          ;; Inject positive / negative CLIPTextEncode nodes cleanly by title or order
          (let ((sorted (sort clip-nodes #'string< :key #'first))
                (pos-done nil)
                (neg-done nil))
            (dolist (entry sorted)
              (destructuring-bind (_nid title inputs) entry
                (declare (ignore _nid))
                (cond
                  ((search "neg" title)
                   (setf (gethash "text" inputs) neg neg-done t))
                  ((search "pos" title)
                   (setf (gethash "text" inputs) clean-prompt pos-done t)))))
            (unless pos-done
              (when (first sorted)
                (setf (gethash "text" (third (first sorted))) clean-prompt)))
            (unless neg-done
              (when (second sorted)
                (setf (gethash "text" (third (second sorted))) neg)))))
        (let ((payload (diffusion-json-encode
                        (list (cons "prompt" graph)
                              (cons "client_id" "generix-diffusion-studio")))))
          (values payload graph seed))))))

(defclass comfyui-workflow-backend (diffusion-backend)
  ((submitted-jobs :initform (make-hash-table :test 'equal) :accessor comfy-submitted-jobs)
   (templates-dir :initarg :templates-dir :initform nil :accessor comfy-templates-dir))
  (:default-initargs :base-url "http://192.168.1.104:8188" :timeout 15)
  (:documentation "Client for Chungus2 ComfyUI (:8188) saved API workflow runner."))

(defmethod diff-fetch-info ((b comfyui-workflow-backend))
  (let ((wfs (comfyui-list-workflows (or (comfy-templates-dir b) (resolve-comfy-workflows-dir)))))
    (handler-case
        (let* ((base (backend-base-url b))
               (stats (%curl-json "GET" (format nil "~A/system_stats" base) :timeout 6))
               (lora-info (ignore-errors (%curl-json "GET" (format nil "~A/object_info/LoraLoader" base) :timeout 6)))
               (loras (when (hash-table-p lora-info)
                        (let* ((ll (json:json-field lora-info "LoraLoader"))
                               (inp (and (hash-table-p ll) (json:json-field ll "input")))
                               (req (and (hash-table-p inp) (json:json-field inp "required")))
                               (ln (and (hash-table-p req) (json:json-field req "lora_name"))))
                          (when (and (vectorp ln) (plusp (length ln)) (vectorp (aref ln 0)))
                            (%parse-lora-list (aref ln 0))))))
               (devices (and (hash-table-p stats) (json:json-field stats "devices")))
               (gpu (if (and (vectorp devices) (plusp (length devices)) (hash-table-p (aref devices 0)))
                        (or (json:json-field (aref devices 0) "name") "ComfyUI")
                        "ComfyUI")))
          (list :online-p (not (null stats))
                :model gpu
                :loras loras
                :samplers *diffusion-default-samplers*
                :schedulers *diffusion-default-schedulers*
                :workflows wfs
                :status-text (if stats "ONLINE" "OFFLINE")))
      (error (e)
        (list :online-p nil :model "ComfyUI" :loras nil
              :samplers *diffusion-default-samplers*
              :schedulers *diffusion-default-schedulers*
              :workflows wfs
              :status-text (format nil "OFFLINE (~A)" (%truncate-str (princ-to-string e) 28)))))))

(defmethod diff-submit-job ((b comfyui-workflow-backend) params &key (batch-count 1))
  (let* ((wf (or (getf params :workflow)
                 (and (backend-endpoint b) (endpoint-default-workflow (backend-endpoint b)))
                 "01-z-image-turbo"))
         (batch (max 1 (min 12 (%ensure-integer batch-count 1))))
         (base-seed (%ensure-integer (getf params :seed) -1))
         (ep-id (%backend-endpoint-id b "chungus2-comfy"))
         (submitted nil))
    (dotimes (i batch)
      (let* ((p (copy-list params))
             (this-seed (if (< base-seed 0) -1 (+ base-seed i))))
        (setf (getf p :seed) this-seed)
        (multiple-value-bind (payload _graph resolved-seed)
            (comfyui-build-workflow wf p :templates-dir (or (comfy-templates-dir b) (resolve-comfy-workflows-dir)))
          (declare (ignore _graph))
          (let* ((resp (%curl-json "POST" (format nil "~A/prompt" (backend-base-url b))
                                   :timeout (backend-timeout b)
                                   :json-body payload))
                 (pid (or (and (hash-table-p resp) (json:json-field resp "prompt_id"))
                          (format nil "comfy-~A-~D" (diff-format-timestamp) i)))
                 (job (make-diffusion-job
                       :id pid :status :queued
                       :mode (%normalize-job-mode (getf params :mode :txt2img))
                       :endpoint-id ep-id :model wf
                       :prompt (or (getf params :prompt) "")
                       :negative-prompt (or (getf params :negative-prompt) "")
                       :width (%ensure-integer (getf params :width) 1024)
                       :height (%ensure-integer (getf params :height) 1024)
                       :steps (%ensure-integer (getf params :steps) 20)
                       :cfg-scale (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0)
                       :sampler (or (getf params :sampler) "euler")
                       :scheduler (or (getf params :scheduler) "karras")
                       :seed resolved-seed)))
            (setf (gethash pid (comfy-submitted-jobs b)) job)
            (push job submitted)))))
    (nreverse submitted)))

(defmethod diff-fetch-state ((b comfyui-workflow-backend))
  (let* ((base (backend-base-url b))
         (ep-id (%backend-endpoint-id b "chungus2-comfy"))
         (qdata (ignore-errors (%curl-json "GET" (format nil "~A/queue" base) :timeout (backend-timeout b))))
         (hdata (ignore-errors (%curl-json "GET" (format nil "~A/history?max_items=30" base) :timeout (backend-timeout b))))
         (queue nil)
         (history nil))
    (when (hash-table-p qdata)
      (dolist (pair '(("queue_running" . :running) ("queue_pending" . :queued)))
        (let ((vec (json:json-field qdata (car pair))))
          (when (vectorp vec)
            (loop for entry across vec
                  when (and (vectorp entry) (>= (length entry) 2)) do
                    (let* ((pid (princ-to-string (aref entry 1)))
                           (known (or (gethash pid (comfy-submitted-jobs b))
                                      (make-diffusion-job :id pid :endpoint-id ep-id :model "ComfyUI"))))
                      (setf (job-status known) (cdr pair))
                      (push known queue)))))))
    (when (hash-table-p hdata)
      (maphash
       (lambda (pid rec)
         (when (hash-table-p rec)
           (let* ((outputs (json:json-field rec "outputs"))
                  (img-url nil))
             (when (hash-table-p outputs)
               (maphash (lambda (_nid node-out)
                          (declare (ignore _nid))
                          (let ((imgs (and (hash-table-p node-out) (json:json-field node-out "images"))))
                            (when (and (null img-url) (vectorp imgs) (plusp (length imgs))
                                       (hash-table-p (aref imgs 0)))
                              (let* ((im0 (aref imgs 0))
                                     (fn (json:json-field im0 "filename"))
                                     (sf (or (json:json-field im0 "subfolder") ""))
                                     (tp (or (json:json-field im0 "type") "output")))
                                (when fn
                                  (setf img-url
                                        (format nil "~A/view?filename=~A&subfolder=~A&type=~A"
                                                base (%diff-url-encode fn) (%diff-url-encode sf)
                                                (%diff-url-encode tp))))))))
                        outputs))
             (let ((job (or (gethash pid (comfy-submitted-jobs b))
                            (make-diffusion-job :id pid :endpoint-id ep-id :model "ComfyUI"))))
               (setf (job-status job) :done)
               (when img-url (setf (job-remote-image-url job) img-url))
               (push job history)))))
       hdata))
    (values (nreverse queue)
            (sort history #'> :key #'job-created-at))))

(defmethod diff-cancel-queued ((b comfyui-workflow-backend) &optional job-id)
  (let ((body (if job-id
                  (diffusion-json-encode (list (cons "delete" (vector (princ-to-string job-id)))))
                  "{\"clear\":true}")))
    (%curl-request "POST" (format nil "~A/queue" (backend-base-url b))
                   :timeout (backend-timeout b) :json-body body)
    t))

(defmethod diff-delete-job ((b comfyui-workflow-backend) job-id)
  (remhash (princ-to-string job-id) (comfy-submitted-jobs b))
  (ignore-errors
    (%curl-request "POST" (format nil "~A/history" (backend-base-url b))
                   :timeout (backend-timeout b)
                   :json-body (diffusion-json-encode
                               (list (cons "delete" (vector (princ-to-string job-id)))))))
  t)

(defmethod diff-fetch-image-file ((b comfyui-workflow-backend) job cache-dir)
  (let* ((dir (uiop:ensure-directory-pathname (or cache-dir (resolve-diffusion-cache-dir))))
         (existing (job-image-path job)))
    (when (and existing (probe-file existing))
      (return-from diff-fetch-image-file (pathname existing)))
    (let* ((fname (format nil "comfy-~A.png" (%safe-filename-slug (job-id job))))
           (dest (merge-pathnames fname dir)))
      (when (probe-file dest)
        (setf (job-image-path job) dest)
        (return-from diff-fetch-image-file dest))
      (let ((url (job-remote-image-url job)))
        (when (and (stringp url) (plusp (length url)))
          (let ((bytes (%curl-request "GET" url :timeout (max 20 (backend-timeout b))
                                                :binary-output t)))
            (%write-octets-atomic bytes dest)
            (setf (job-image-path job) dest)
            dest))))))

;;; ---------------------------------------------------------------------------
;;; 6. Deterministic Zero-Network Mock Backend (Procedural Artwork PNGs!)
;;; ---------------------------------------------------------------------------

(defun %clamp-u8 (v)
  (max 0 (min 255 (round v))))

(defun make-procedural-diffusion-image (width height seed &key (mode :txt2img) src-image-path prompt)
  "Synthesize a crisp, deterministic Chroma-Lithograph-inspired procedural RGBA artwork
unique to SEED (blending SRC-IMAGE-PATH when MODE is :IMG2IMG)."
  (declare (ignore prompt))
  (let* ((w (max 32 (min 512 width)))
         (h (max 32 (min 512 height)))
         (buf (make-array (* 4 w h) :element-type '(unsigned-byte 8)))
         (s (logand #xFFFFFF (abs (or seed 42))))
         (palette-idx (mod s 4))
         ;; 4 rich editorial palettes: (sky-top sky-bot ridge1 ridge2 orb)
         (pal (case palette-idx
                (0 '((24 38 72)   (212 77 40)  (34 42 52)  (22 26 32)  (245 232 198)))
                (1 '((18 52 74)   (33 125 148) (22 68 58)  (16 34 38)  (242 186 82)))
                (2 '((58 28 76)   (196 123 14) (42 30 56)  (22 18 32)  (252 246 226)))
                (otherwise '((28 46 38) (188 92 48) (40 48 44) (22 25 24) (245 224 166)))))
         (sky0 (first pal))
         (sky1 (second pal))
         (mtn1 (third pal))
         (mtn2 (fourth pal))
         (orb  (fifth pal))
         (orb-x (+ (floor w 4) (mod (* s 17) (max 1 (floor w 2)))))
         (orb-y (+ (floor h 5) (mod (* s 31) (max 1 (floor h 4)))))
         (orb-r (max 10 (floor (min w h) 7)))
         (phase1 (* 0.015d0 (1+ (mod s 7))))
         (phase2 (* 0.023d0 (1+ (mod (ash s -3) 7))))
         (src-img (when (and (eq mode :img2img) src-image-path (probe-file src-image-path))
                    (ignore-errors (load-image-file src-image-path)))))
    (dotimes (y h)
      (let* ((ty (/ (float y 1.0d0) (max 1 (1- h))))
             ;; Sky vertical gradient
             (sr (+ (* (first sky0) (- 1.0d0 ty)) (* (first sky1) ty)))
             (sg (+ (* (second sky0) (- 1.0d0 ty)) (* (second sky1) ty)))
             (sb (+ (* (third sky0) (- 1.0d0 ty)) (* (third sky1) ty)))
             (horizon1 (+ (* h 0.56d0) (* h 0.11d0 (sin (+ (* y 0.0d0) phase1)))))
             (row-off (* y w)))
        (declare (ignore horizon1))
        (dotimes (x w)
          (let* ((dx (- x orb-x))
                 (dy (- y orb-y))
                 (dist2 (+ (* dx dx) (* dy dy)))
                 (r1 (+ (* h 0.54d0)
                        (* h 0.12d0 (sin (+ (* x phase1) (mod s 13))))
                        (* h 0.04d0 (cos (+ (* x phase2) 1.3d0)))))
                 (r2 (+ (* h 0.68d0)
                        (* h 0.09d0 (sin (+ (* x (* phase2 1.3d0)) 2.7d0)))))
                 (r sr) (g sg) (b sb))
            ;; Sun / moon litho disc with subtle halftone ring
            (when (<= dist2 (* orb-r orb-r))
              (setf r (first orb) g (second orb) b (third orb)))
            ;; Subtle litho halftone dots in upper sky
            (when (and (< y r1) (zerop (mod (+ x (mod y 4)) 8)) (zerop (mod y 8)))
              (setf r (min 255 (+ r 18)) g (min 255 (+ g 14)) b (min 255 (+ b 10))))
            ;; Distant mountain ridge
            (when (>= y r1)
              (setf r (first mtn1) g (second mtn1) b (third mtn1)))
            ;; Foreground ridge
            (when (>= y r2)
              (setf r (first mtn2) g (second mtn2) b (third mtn2)))
            ;; Crisp litho registration frame inside edges
            (when (or (= x 4) (= x (- w 5)) (= y 4) (= y (- h 5)))
              (setf r 245 g 242 b 232))
            ;; If img2img, blend 40% of source image pixels
            (when src-img
              (let* ((sw (image-width src-img))
                     (sh (image-height src-img))
                     (sx (min (1- sw) (floor (* x sw) w)))
                     (sy (min (1- sh) (floor (* y sh) h))))
                (multiple-value-bind (ir ig ib ia) (image-pixel-rgba src-img sx sy)
                  (declare (ignore ia))
                  (setf r (+ (* 0.60d0 r) (* 0.40d0 ir))
                        g (+ (* 0.60d0 g) (* 0.40d0 ig))
                        b (+ (* 0.60d0 b) (* 0.40d0 ib))))))
            (let ((off (* 4 (+ row-off x))))
              (setf (aref buf off) (%clamp-u8 r)
                    (aref buf (+ off 1)) (%clamp-u8 g)
                    (aref buf (+ off 2)) (%clamp-u8 b)
                    (aref buf (+ off 3)) 255))))))
    (make-generix-image w h buf :format :png
                                :name (format nil "render-seed-~D.png" seed))))

(defclass mock-diffusion-backend (diffusion-backend)
  ((model :initarg :model :initform "Juggernaut-XL-v9 + ChromaLitho" :accessor mock-model)
   (loras :initarg :loras :initform nil :accessor mock-loras)
   (queue :initarg :queue :initform nil :accessor mock-backend-queue)
   (history :initarg :history :initform nil :accessor mock-backend-history)
   (cache-dir :initarg :cache-dir :initform nil :accessor mock-cache-dir)
   (auto-complete-p :initarg :auto-complete-p :initform t :accessor mock-auto-complete-p)
   (next-id :initform 1001 :accessor mock-next-id))
  (:default-initargs :base-url "mock://local" :sync-p t)
  (:documentation "Deterministic zero-network diffusion backend generating real procedural PNGs on disk."))

(defun %mock-render-job-to-disk (backend job)
  (let* ((dir (uiop:ensure-directory-pathname
               (or (mock-cache-dir backend) (resolve-diffusion-cache-dir))))
         (fname (format nil "mock-~A-s~D.png" (%safe-filename-slug (job-id job)) (job-seed job)))
         (dest (merge-pathnames fname dir))
         ;; Keep mock test PNGs fast to encode (capped at 256px on longest edge, preserving aspect)
         (aspect (/ (float (max 64 (job-width job)) 1.0f0)
                    (float (max 64 (job-height job)) 1.0f0)))
         (rw (if (>= aspect 1.0f0) 240 (max 96 (round (* 180 aspect)))))
         (rh (if (>= aspect 1.0f0) (max 96 (round (/ 240 aspect))) 180))
         (im (make-procedural-diffusion-image rw rh (job-seed job)
                                              :mode (job-mode job)
                                              :src-image-path (job-src-image-path job)
                                              :prompt (job-prompt job))))
    (write-rgba-png dest (image-rgba im) (image-width im) (image-height im))
    (setf (job-image-path job) dest
          (job-status job) :done
          (job-elapsed-s job) (+ 2.4f0 (* 0.08f0 (job-steps job))))
    dest))

(defmethod initialize-instance :after ((b mock-diffusion-backend) &key (seed-demo-p t))
  (unless (backend-endpoint b)
    (setf (backend-endpoint b)
          (make-diffusion-endpoint :id "mock-darkroom"
                                   :name "Mock Darkroom (Offline)"
                                   :kind :mock
                                   :base-url "mock://local")))
  (unless (mock-loras b)
    (setf (mock-loras b)
          (list (make-lora-spec "painterly-rpg" :weight 0.8f0)
                (make-lora-spec "ink-litho" :weight 0.7f0)
                (make-lora-spec "soft-cinematic" :weight 0.6f0))))
  (when (and seed-demo-p (null (mock-backend-history b)))
    (let* ((now (diff-now-unix))
           (demos
             (list
              (make-diffusion-job
               :id "job-1003" :status :done :mode :txt2img :endpoint-id "mock-darkroom"
               :model (mock-model b)
               :prompt "chroma lithograph editorial print of a coastal lighthouse at dusk, archival ivory paper, vermilion cobalt amber spot color register <lora:ink-litho:0.7>"
               :negative-prompt "blurry, watermark, lowres"
               :width 832 :height 640 :steps 24 :cfg-scale 6.5f0
               :sampler "euler_a" :scheduler "karras" :seed 421984
               :created-at (- now 120))
              (make-diffusion-job
               :id "job-1002" :status :done :mode :txt2img :endpoint-id "mock-darkroom"
               :model (mock-model b)
               :prompt "sandy, expressive character portrait, painterly RPG illustration, golden harbor sunset, amber scarf <lora:painterly-rpg:0.8>"
               :negative-prompt "bad anatomy, blurry"
               :width 640 :height 832 :steps 28 :cfg-scale 7.0f0
               :sampler "dpm++2m" :scheduler "karras" :seed 884210
               :created-at (- now 360))
              (make-diffusion-job
               :id "job-1001" :status :done :mode :txt2img :endpoint-id "mock-darkroom"
               :model (mock-model b)
               :prompt "lyra, cobalt cloak with brass clasp, cinematic 35mm film still in a misty alpine observatory <lora:soft-cinematic:0.6>"
               :negative-prompt "oversaturated, noise"
               :width 896 :height 512 :steps 22 :cfg-scale 6.0f0
               :sampler "euler" :scheduler "ays" :seed 193055
               :created-at (- now 720)))))
      (dolist (j demos)
        (%mock-render-job-to-disk b j))
      (setf (mock-backend-history b) demos
            (mock-next-id b) 1004))))

(defun mock-complete-next-job (backend)
  "Advance the mock queue by completing the first running/queued job and writing its PNG."
  (let ((q (mock-backend-queue backend)))
    (when q
      (let ((job (first q))
            (rest (rest q)))
        (%mock-render-job-to-disk backend job)
        (when rest
          (setf (job-status (first rest)) :running))
        (setf (mock-backend-queue backend) rest)
        (push job (mock-backend-history backend))
        job))))

(defun mock-complete-all-jobs (backend)
  "Complete every pending job in BACKEND's mock queue."
  (loop while (mock-backend-queue backend)
        collect (mock-complete-next-job backend)))

(defmethod diff-fetch-info ((b mock-diffusion-backend))
  (list :online-p t
        :model (mock-model b)
        :loras (copy-list (mock-loras b))
        :samplers *diffusion-default-samplers*
        :schedulers *diffusion-default-schedulers*
        :workflows *diffusion-default-workflows*
        :status-text "ONLINE"))

(defmethod diff-fetch-state ((b mock-diffusion-backend))
  (values (copy-list (mock-backend-queue b))
          (copy-list (mock-backend-history b))))

(defmethod diff-submit-job ((b mock-diffusion-backend) params &key (batch-count 1))
  (let* ((batch (max 1 (min 12 (%ensure-integer batch-count 1))))
         (base-seed (%ensure-integer (getf params :seed) -1))
         (mode (%normalize-job-mode (getf params :mode :txt2img)))
         (ep-id (%backend-endpoint-id b "mock-darkroom"))
         (submitted nil))
    (dotimes (i batch)
      (let* ((jid (format nil "job-~D" (prog1 (mock-next-id b) (incf (mock-next-id b)))))
             (seed (if (< base-seed 0) (+ 100000 (* 97 (mock-next-id b)) i) (+ base-seed i)))
             (job (make-diffusion-job
                   :id jid
                   :status (if (and (null (mock-backend-queue b)) (zerop i)) :running :queued)
                   :mode mode
                   :endpoint-id ep-id
                   :model (mock-model b)
                   :prompt (or (getf params :prompt) "")
                   :negative-prompt (or (getf params :negative-prompt) "")
                   :width (%ensure-integer (getf params :width) 832)
                   :height (%ensure-integer (getf params :height) 640)
                   :steps (%ensure-integer (getf params :steps) 24)
                   :cfg-scale (float (%ensure-number (getf params :cfg-scale) 6.5f0) 1.0f0)
                   :sampler (or (getf params :sampler) "euler_a")
                   :scheduler (or (getf params :scheduler) "karras")
                   :seed seed
                   :denoising-strength (float (%ensure-number (getf params :denoising-strength) 0.65f0) 1.0f0)
                   :src-image-path (getf params :src-image-path)
                   :created-at (diff-now-unix))))
        (setf (mock-backend-queue b) (append (mock-backend-queue b) (list job)))
        (push job submitted)))
    (when (mock-auto-complete-p b)
      (mock-complete-all-jobs b))
    (nreverse submitted)))

(defmethod diff-cancel-queued ((b mock-diffusion-backend) &optional job-id)
  (let ((before (length (mock-backend-queue b))))
    (if job-id
        (let ((target (find (princ-to-string job-id) (mock-backend-queue b)
                            :key #'job-id :test #'string=)))
          (when target
            (setf (job-status target) :cancelled
                  (mock-backend-queue b) (remove target (mock-backend-queue b)))))
        (setf (mock-backend-queue b)
              (loop for j in (mock-backend-queue b)
                    if (eq (job-status j) :queued)
                      do (setf (job-status j) :cancelled)
                    else collect j)))
    (< (length (mock-backend-queue b)) before)))

(defmethod diff-delete-job ((b mock-diffusion-backend) job-id)
  (let* ((id-str (princ-to-string job-id))
         (before (+ (length (mock-backend-queue b)) (length (mock-backend-history b)))))
    (setf (mock-backend-queue b)
          (remove id-str (mock-backend-queue b) :key #'job-id :test #'string=)
          (mock-backend-history b)
          (remove id-str (mock-backend-history b) :key #'job-id :test #'string=))
    (< (+ (length (mock-backend-queue b)) (length (mock-backend-history b))) before)))

(defmethod diff-fetch-image-file ((b mock-diffusion-backend) job cache-dir)
  (declare (ignore cache-dir))
  (or (and (job-image-path job) (probe-file (job-image-path job)) (pathname (job-image-path job)))
      (%mock-render-job-to-disk b job)))

;;; ---------------------------------------------------------------------------
;;; 7. Endpoint -> Backend Factory
;;; ---------------------------------------------------------------------------

(defun make-backend-for-endpoint (endpoint &key cache-dir)
  "Instantiate the appropriate IMAGE-GEN-BACKEND-PROTOCOL implementation for ENDPOINT."
  (ecase (endpoint-kind endpoint)
    (:bc250-playground
     (make-instance 'bc250-playground-backend :endpoint endpoint))
    (:sd-a1111
     (make-instance 'sd-a1111-backend :endpoint endpoint :cache-dir cache-dir))
    (:comfyui
     (make-instance 'comfyui-workflow-backend :endpoint endpoint))
    (:mock
     (make-instance 'mock-diffusion-backend :endpoint endpoint :cache-dir cache-dir))))
