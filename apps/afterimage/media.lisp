;;;; The patch owns a media input jack. The running window owns its source.
;;;; Loading a document can never open a file, a network stream or a camera.
(in-package #:generix.afterimage)

(defstruct plate canvas sampler texture (changed t) (label "Test card"))
(defconstant +media-bytes+ (* 640 360 4))
(defvar *video-decoder* "ffmpeg")
(declaim (ftype function invalidate-source stop-video forget-strokes))

(defun test-card (c)
  ;; A calibration picture with known edges, hue ramps and off-centre
  ;; features. It also makes Media usable before anything is connected.
  (canvas-clear c #x17142fff)
  (loop for color in '(#xf95e59ff #xffad43ff #xffdf72ff #x98d885ff
                       #x32c6beff #x2387ddff #x7e52caff #xda59b0ff)
        for x from 0 by 80
        do (canvas-fill-rect c x 0 80 270 color)
           (canvas-fill-rect c x 282 80 18 color))
  (canvas-fill-disc c 320 179 132 #xfaf4d9ff)
  (canvas-fill-disc c 320 179 117 #x17142fff)
  (dotimes (i 9)
    (let ((r (- 102 (* i 10))))
      (canvas-fill-disc c 320 179 r (if (evenp i) #xf76345ff #x17142fff))))
  (dotimes (i 32)
    (let ((v (* i 8)))
      (canvas-fill-rect c (* 20 i) 316 20 44 (logior (* v #x01010100) 255))))
  c)

(defun ensure-media (view)
  (or (media-input view)
      (let ((c (test-card (make-rgba-canvas 640 360))))
        (setf (media-input view) (make-plate :canvas c :sampler (canvas-sampler c))))))

(defun media-uniform (view)
  (let ((slot (ensure-media view)))
    (when (and (plate-changed slot) (gx.shader-hal:egl-shader-available-p))
      (let ((texture (plate-texture slot)) (image (plate-canvas slot)))
        (if texture (gx.shader-hal:egl-shader-update-canvas texture image)
            (setf (plate-texture slot) (gx.shader-hal:egl-shader-upload-canvas image)))
        (setf (plate-changed slot) nil)))
    (values (plate-sampler slot) (or (plate-texture slot) 0))))

(defun release-media (view)
  (let ((slot (media-input view)))
    (when slot
      (when (plate-texture slot) (gx.shader-hal:egl-shader-destroy-texture (plate-texture slot)))
      (destroy-rgba-canvas (plate-canvas slot))
      (setf (media-input view) nil))))

(defun media-changed (app &optional label)
  (let ((slot (ensure-media (preview app))))
    (setf (plate-changed slot) t)
    (when label (setf (plate-label slot) label)))
  (shader-view-mark-dirty (preview app))
  (invalidate-source app))

(defun use-media (app)
  (unless (uses-media-p (current-patch app))
    (add-picture (board app) :media)))

(defun copy-input-image (app image &optional cover)
  (let* ((w (generix.image:image-width image)) (h (generix.image:image-height image))
         (fit (if cover #'max #'min))
         (dw (max 1 (funcall fit 640 (round (* 360 w) h))))
         (dh (max 1 (funcall fit 360 (round (* 640 h) w))))
         (c (plate-canvas (ensure-media (preview app)))))
    (canvas-clear c #x000000ff)
    (generix.ui::vp-blit-image c image (floor (- 640 dw) 2) (floor (- 360 dh) 2)
                              dw dh 0 0 640 360)
    (media-changed app (if cover "Album cover" "Still image"))))

(defun send-image (target image)
  "Copy a GENERIX-IMAGE into TARGET's Media input on the UI thread. Pass an
Afterimage window, its app or NIL for the most recent workspace. A patch
without an input gets a new Media module. No source path is saved."
  (check-type image generix.image:generix-image)
  (let ((app (target-app target)))
    (use-media app)
    (stop-video app)
    (forget-strokes app)
    (copy-input-image app image)
    (message-line app "Media input set. Add Kaleidoscope or a blend to process the image.")
    app))

(defun local-media-path (file)
  (let ((path (truename (if (pathnamep file) file (sb-ext:parse-native-namestring file)))))
    (unless (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (sb-ext:native-namestring path))))
      (error "Choose a regular local file."))
    path))

(defun read-still (app file)
  (let* ((path (local-media-path file)) (ext (pathname-type path)))
    (unless (member ext '("png" "bmp" "ppm" "pgm" "jpg" "jpeg" "webp") :test #'string-equal)
      (error "Choose a PNG, BMP, PPM, JPEG or WebP image."))
    (send-image app (generix.image:load-image-file path))))

(defun clear-media (app)
  (stop-video app)
  (forget-strokes app)
  (test-card (plate-canvas (ensure-media (preview app))))
  (media-changed app "Test card")
  (clear-history-frames app)
  (message-line app "Input and feedback cleared. No media source is open."))

(defstruct stream-reader
  process thread source issue cancelled ready
  (lock (sb-thread:make-mutex :name "Afterimage media"))
  (packet (make-array +media-bytes+ :element-type '(unsigned-byte 8))))

(defun camera-path (path)
  (let ((prefix "/dev/video"))
    (unless (and (stringp path) (< (length prefix) (length path) 17)
                 (eql 0 (search prefix path)) (every #'digit-char-p (subseq path (length prefix)))
                 (probe-file path) (sb-posix:s-ischr (sb-posix:stat-mode (sb-posix:stat path))))
      (error "Enter a local camera device such as /dev/video0."))
    path))

(defun decoder-options (kind file)
  (append '("-nostdin" "-loglevel" "error" "-threads" "1" "-filter_threads" "1")
          (ecase kind
            (:camera (list "-f" "v4l2" "-i" (camera-path file)))
            (:movie
             (let ((path (local-media-path file)))
               (unless (member (pathname-type path) '("mp4" "m4v" "mov" "mkv" "webm" "avi" "gif")
                               :test #'string-equal)
                 (error "Choose a local MP4, MOV, MKV, WebM, AVI or GIF."))
               (list "-protocol_whitelist" "file,pipe" "-format_whitelist" "mov,matroska,webm,avi,gif"
                     "-re" "-stream_loop" "-1" "-i" (sb-ext:native-namestring path)))))
          '("-map" "0:v:0" "-an" "-sn" "-dn"
            "-vf" "fps=30,scale=640:360:force_original_aspect_ratio=decrease,pad=640:360:(ow-iw)/2:(oh-ih)/2"
            "-pix_fmt" "bgra" "-threads" "1" "-f" "rawvideo" "pipe:1")))

(defun read-frames (r)
  ;; The reader and display swap two preallocated buffers. Nothing on the
  ;; video thread can touch GL, native canvases, the graph, or any widget.
  (let ((p (stream-reader-process r)) (bytes (make-array +media-bytes+ :element-type '(unsigned-byte 8))))
    (unwind-protect
         (handler-case
             (let ((stream (sb-ext:process-output p)))
               (loop until (stream-reader-cancelled r)
                     while (= +media-bytes+ (read-sequence bytes stream))
                     do (sb-thread:with-mutex ((stream-reader-lock r))
                          (rotatef (stream-reader-packet r) bytes)
                          (setf (stream-reader-ready r) t)))
               (unless (stream-reader-cancelled r)
                 (setf (stream-reader-issue r) "Video stopped. Check the file or camera permissions.")))
           (error (condition)
             (unless (stream-reader-cancelled r)
               (setf (stream-reader-issue r) (princ-to-string condition)))))
      (ignore-errors (when (sb-ext:process-alive-p p) (sb-ext:process-kill p 9)))
      (ignore-errors (sb-ext:process-wait p))
      (ignore-errors (sb-ext:process-close p)))))

(defun stop-video (app)
  (let ((r (video-reader app)))
    (when r
      (setf (video-reader app) nil (stream-reader-cancelled r) t)
      (ignore-errors (sb-ext:process-kill (stream-reader-process r) 15))
      (let ((thread (stream-reader-thread r)))
        (when thread
          (sb-thread:join-thread thread :timeout .08 :default nil)
          (when (sb-thread:thread-alive-p thread)
            (ignore-errors (sb-ext:process-kill (stream-reader-process r) 9))
            (sb-thread:join-thread thread :timeout .1 :default nil))))
      (when (media-input (preview app)) (setf (plate-label (media-input (preview app))) "Last frame"))
      (invalidate-source app)
      (message-line app "Video input stopped. Clear media removes its last frame."))))

(defun start-video (app kind file)
  (when (paused-p app) (error "Choose Run before starting a video input."))
  (let ((args (decoder-options kind file)))
    (when (video-reader app) (error "Stop the running video input first."))
    (let ((process (handler-case
                       (sb-ext:run-program *video-decoder* args :search t :input nil :output :stream
                                           :error nil :wait nil)
                     (error () (error "Could not start FFmpeg. Install it for movie and camera inputs.")))))
      (let ((r (make-stream-reader :process process :source kind)))
        (handler-case
            (setf (stream-reader-thread r)
                  (sb-thread:make-thread (lambda () (read-frames r)) :name "Afterimage video"))
          (error (c)
            (ignore-errors (sb-ext:process-kill process 9))
            (ignore-errors (sb-ext:process-wait process))
            (ignore-errors (sb-ext:process-close process))
            (error c)))
        (setf (video-reader app) r)
        (forget-strokes app)
        (invalidate-source app)
        (message-line app (if (eq kind :camera) "Opening camera..." "Opening movie..."))
        r))))

(defun poll-video (app)
  (let ((r (video-reader app)))
    (when r
      (handler-case
          (cond
            ((stream-reader-issue r) (stop-video app) (message-line app (stream-reader-issue r)))
            ((stream-reader-ready r)
             ;; Commit the first picture only when decoding has succeeded.
             (use-media app)
             (let ((canvas (plate-canvas (ensure-media (preview app)))))
               (sb-thread:with-mutex ((stream-reader-lock r))
                 (sb-kernel:copy-ub8-to-system-area (stream-reader-packet r) 0
                                                     (canvas-sap canvas) 0 +media-bytes+)
                 (setf (stream-reader-ready r) nil))
               (media-changed app (if (eq (stream-reader-source r) :camera) "Camera" "Movie")))))
        (error (c) (stop-video app) (message-line app (princ-to-string c)))))))
