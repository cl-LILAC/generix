;;;; Save from the shader canvas, never from the compositor or a capture
;;;; device. Only the encoder worker waits on I/O. Its queue is one deep.
(in-package #:generix.afterimage)

(defvar *output-directory* nil)
(defvar *video-encoder* "ffmpeg")

(defun output-directory ()
  (or *output-directory* (merge-pathnames "Videos/Afterimage/" (user-homedir-pathname))))

(defun output-file (app type &rest siblings)
  (multiple-value-bind (s m h day month year) (get-decoded-time)
    (let* ((name (or (ignore-errors (pathname-name (patch-path (ui-value (patch-name app))))) "Untitled"))
           (base (format nil "~A-~D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D" name year month day h m s)))
      (loop for i from 1 for label = (if (= 1 i) base (format nil "~A-~D" base i))
            for path = (merge-pathnames (make-pathname :name label :type type) (output-directory))
            unless (or (probe-file path)
                       (loop for ext in siblings thereis (probe-file (make-pathname :defaults path :type ext))))
              return (ensure-directories-exist path)))))

(defun show-file (app path)
  (setf (last-file app) path)
  (message-line app (format nil "Saved ~A" (namestring path)))
  path)

(defun save-still (app)
  (unwind-protect
       (let* ((image (start-stage app)) (w (canvas-pixel-width image)) (h (canvas-pixel-height image))
              (bytes (make-array (* 4 w h) :element-type '(unsigned-byte 8)))
              (file (output-file app "png")))
         (sb-kernel:copy-ub8-from-system-area (canvas-sap image) 0 bytes 0 (length bytes))
         (loop for i below (length bytes) by 4 do (rotatef (aref bytes i) (aref bytes (+ 2 i))))
         (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
           (write-sequence (generix.image:encode-rgba-png bytes w h) out))
         (show-file app file))
    (retire-stage app)))

(defun export-program (app)
  ;; Export exactly the last successfully linked source. A table of the
  ;; current uniform values lets another GLisp host reproduce this frame.
  (let* ((p (current-patch app)) (program (patch-program p)) (view (preview app))
         (source (output-file app "glisp" "frag" "sexp"))
         (fragment (make-pathname :defaults source :type "frag"))
         (settings (make-pathname :defaults source :type "sexp"))
         (glsl (gx.shader:shader-glsl-for program :version :es300))
         (inputs
           (loop for spec in (gx.shader:shader-uniform-specs program)
                 for id = (gx.shader:shader-uniform-name spec)
                 for link = (find id (links view) :key #'mapping-id)
                 collect (list id (gx.shader:shader-uniform-glsl-name spec)
                               (cond (link (current-value view link))
                                     ((eq id :media) :media-input) (t :previous-frame))))))
    (with-open-file (out source :direction :output :if-exists :error :external-format :utf-8)
      (write-string (patch-text p) out))
    (with-open-file (out fragment :direction :output :if-exists :error :external-format :utf-8)
      (write-string glsl out))
    (with-open-file (out settings :direction :output :if-exists :error :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil))
          (write (list :time (shader-view-time view)
                       :resolution (list (shader-view-target-width view) (shader-view-target-height view))
                       :uniforms inputs) :stream out))))
    (show-file app source)
    (message-line app (format nil "Exported ~A with .frag and .sexp" (namestring source)))
    (values source fragment settings)))

(defstruct reel
  process path thread first-block
  (mutex (sb-thread:make-mutex :name "Afterimage frame queue"))
  (wake (sb-thread:make-waitqueue :name "Afterimage encoder"))
  back (pending -1) (sent -1) (frames 0)
  stopping done issue)

(defun encode-frames (job front)
  (let ((p (reel-process job)) (last -1))
    (unwind-protect
         (handler-case
             (let ((stream (sb-ext:process-input p)))
               (loop
                 (let ((index
                         (sb-thread:with-mutex ((reel-mutex job))
                           (loop while (and (minusp (reel-pending job)) (not (reel-stopping job)))
                                 do (sb-thread:condition-wait (reel-wake job) (reel-mutex job)))
                           (when (minusp (reel-pending job)) (return))
                           (rotatef front (reel-back job))
                           (prog1 (reel-pending job) (setf (reel-pending job) -1)))))
                   ;; Keep wall duration through dropped frames. Limit catch-up
                   ;; after a prolonged compositor stall.
                   (loop repeat (min 90 (- index last)) do
                     (write-sequence front stream)
                     (incf (reel-frames job)))
                   (setf last index)))
               (close stream)
               (sb-ext:process-wait p)
               (unless (and (eql 0 (sb-ext:process-exit-code p)) (probe-file (reel-path job)))
                 (error "FFmpeg stopped before finishing the video. Check disk space and libx264.")))
           (error (e) (setf (reel-issue job) (princ-to-string e))))
      (ignore-errors (close (sb-ext:process-input p) :abort t))
      (when (sb-ext:process-alive-p p)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-wait p)))
      (sb-ext:process-close p)
      (setf (reel-done job) t))))

(defun record-frame (app image)
  (let ((job (recording app)))
    (when (and job (not (or (reel-done job) (reel-stopping job))))
      (let* ((n (- (clock-blocks (audio-clock app)) (reel-first-block job)))
             (index (floor (* 30 +hop+ n) +rate+)))
        (when (> index (reel-sent job))
          (sb-thread:with-mutex ((reel-mutex job))
            (let ((bytes (reel-back job)))
              (cond ((= (length bytes) (* 4 (canvas-pixel-width image) (canvas-pixel-height image)))
                     (sb-kernel:copy-ub8-from-system-area (canvas-sap image) 0 bytes 0 (length bytes))
                     (setf (reel-sent job) index (reel-pending job) index))
                    (t (setf (reel-stopping job) t (reel-issue job) "Output resolution changed.")))
              (sb-thread:condition-notify (reel-wake job)))))))))

(defun show-record-state (app)
  (let ((button (ui-find-node (ui-app-root app) :stop-output)))
    (when button (setf (ui-visible-p button) (and (recording app) (/= 4 (ui-selected-index (deck app)))))))
  (rebuild-performance app))

(defun start-recording (app)
  (when (recording app) (error "Already recording"))
  (when (paused-p app) (error "Choose Run before starting a recording."))
  (unwind-protect
       (let* ((image (start-stage app)) (w (canvas-pixel-width image)) (h (canvas-pixel-height image))
              (path (output-file app "mp4"))
              (front (make-array (* w h 4) :element-type '(unsigned-byte 8)))
              (back (make-array (* w h 4) :element-type '(unsigned-byte 8)))
              (p (sb-ext:run-program *video-encoder*
                   (list "-hide_banner" "-loglevel" "error" "-nostdin" "-n" "-f" "rawvideo" "-pix_fmt"
                         "bgra" "-s:v" (format nil "~Dx~D" w h) "-framerate" "30" "-i" "pipe:0" "-an"
                         "-c:v" "libx264" "-threads" "2" "-preset" "veryfast" "-crf" "18" "-pix_fmt"
                         "yuv420p" "-movflags" "+faststart" (namestring path))
                   :search t :wait nil :input :stream :output nil :error nil))
              (job (make-reel :path path :process p :back back :first-block (clock-blocks (audio-clock app)))))
         (handler-case
             (setf (reel-thread job)
                   (sb-thread:make-thread (lambda () (encode-frames job front)) :name "Afterimage video"))
           (error (e)
             (close (sb-ext:process-input p) :abort t)
             (sb-ext:process-wait p)
             (sb-ext:process-close p)
             (error e)))
         (setf (recording app) job)
         (record-frame app image)
         (show-record-state app)
         (message-line app (format nil "REC | Picture only, ~Dx~D | Pause holds the recording. Stop REC to finish." w h))
         job)
    (retire-stage app)))

(defun finish-recording (app &key closing)
  (let ((job (recording app)))
    (when job
      (sb-thread:with-mutex ((reel-mutex job))
        (setf (reel-stopping job) t)
        (sb-thread:condition-notify (reel-wake job)))
      (if closing
          ;; The worker owns only its two copies, no display resources.
          (setf (recording app) nil)
          (message-line app "Finishing the video...")))))

(defun check-recording (app)
  (let ((job (recording app)))
    (when (and job (not (reel-stopping job)) (not (reel-done job))
               (not (sb-ext:process-alive-p (reel-process job))))
      (finish-recording app))
    (when (and job (reel-done job))
      (setf (recording app) nil)
      (retire-stage app)
      (show-record-state app)
      (if (reel-issue job)
          (message-line app (format nil "Recording stopped | ~A" (reel-issue job)))
          (show-file app (reel-path job))))))

(defun toggle-record (app)
  (if (recording app) (finish-recording app) (start-recording app)))
