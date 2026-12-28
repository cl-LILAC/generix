;;;; External mpv JSON IPC playback backend (Option 2) and 1-key LispAmp
;;;; audio handoff (TUBE-LISPAMP-BACKEND subclassing GENERIX.LISPAMP:AUDIO-SOURCE).
;;;;
;;;; Communicates with mpv directly over AF_UNIX SOCK_STREAM via SBCL's built-in
;;;; SB-BSD-SOCKETS — zero external helper tools like socat required.

(in-package #:generix.tube)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defvar *mpv-ipc-seq* 0)

(defun %tube-runtime-dir ()
  (let ((base (or (uiop:getenvp "XDG_RUNTIME_DIR") "/tmp")))
    (ensure-directories-exist
     (merge-pathnames "generix-tube/" (uiop:ensure-directory-pathname base)))))

(defun %fresh-mpv-socket-path (tag)
  (namestring
   (merge-pathnames (format nil "mpv-~A-~D-~D.sock" tag (sb-posix:getpid) (incf *mpv-ipc-seq*))
                    (%tube-runtime-dir))))

(defun %write-ffmetadata-chapters (chapters)
  "Write an FFMETADATA1 chapter file for mpv --chapters-file, or NIL when empty."
  (when chapters
    (let ((path (merge-pathnames (format nil "chapters-~D-~D.ffmeta" (sb-posix:getpid) (incf *mpv-ipc-seq*))
                                 (%tube-runtime-dir))))
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (format out ";FFMETADATA1~%")
        (dolist (ch chapters)
          (let* ((start-ms (max 0 (round (* 1000.0 (tube-chapter-start-sec ch)))))
                 (end-ms (max (+ start-ms 1000) (round (* 1000.0 (tube-chapter-end-sec ch)))))
                 (title (substitute #\Space #\Newline (tube-chapter-title ch))))
            (format out "[CHAPTER]~%TIMEBASE=1/1000~%START=~D~%END=~D~%title=~A~%"
                    start-ms end-ms title))))
      (namestring path))))

(defun %mpv-header-append-args (headers-alist)
  "Return per-header --http-header-fields-append arguments (preserves commas inside header values)."
  (when headers-alist
    (loop for (k . v) in headers-alist
          when (and (stringp k) (stringp v)
                    (not (string-equal k "user-agent")))
            collect (format nil "--http-header-fields-append=~A: ~A" k v))))

(defun %mpv-log-path ()
  (namestring (merge-pathnames "mpv.log" (%tube-runtime-dir))))

(defun %fresh-mpv-wayland-app-id ()
  (format nil "generix-tube-mpv:~D-~D" (sb-posix:getpid) (incf *mpv-ipc-seq*)))

(defun %mpv-user-agent (headers-alist)
  (cdr (assoc "user-agent" headers-alist :test #'string-equal)))

;;; ---------------------------------------------------------------------------
;;; Pure-SBCL AF_UNIX JSON IPC client for mpv
;;; ---------------------------------------------------------------------------

(defun %mpv-ipc-command (socket-path command-args &key (timeout-sec 1.0))
  "Send one JSON IPC command array to mpv at SOCKET-PATH.
Returns (VALUES DATA-FIELD ERROR-STRING)."
  (when (or (null socket-path) (not (probe-file socket-path)))
    (return-from %mpv-ipc-command (values nil "mpv IPC socket not ready")))
  (let ((sock nil)
        (stream nil))
    (unwind-protect
         (handler-case
             (progn
               (setf sock (make-instance 'sb-bsd-sockets:local-socket :type :stream))
               (sb-bsd-sockets:socket-connect sock socket-path)
               (setf stream (sb-bsd-sockets:socket-make-stream
                             sock :input t :output t
                                  :element-type 'character
                                  :external-format :utf-8
                                  :timeout timeout-sec))
               (let ((payload (json:encode-json
                               (json:json-object "command" (json:json-array command-args)))))
                 (write-string payload stream)
                 (write-char #\Newline stream)
                 (finish-output stream))
               ;; mpv may emit asynchronous {"event": ...} lines before our command reply
               (loop repeat 12
                     for line = (read-line stream nil nil)
                     while line
                     for parsed = (ignore-errors (json:parse-json line))
                     when (and (hash-table-p parsed) (not (json:json-field parsed "event")))
                       do (let ((err (json:json-field parsed "error")))
                            (if (and (stringp err) (string-equal err "success"))
                                (return (values (json:json-field parsed "data") nil))
                                (return (values nil (or err "mpv error")))))
                     finally (return (values nil "No reply from mpv"))))
           (error (e)
             (values nil (format nil "~A" e))))
      (ignore-errors (when stream (close stream)))
      (ignore-errors (when sock (sb-bsd-sockets:socket-close sock))))))

(defun %mpv-get-property (socket-path prop)
  (%mpv-ipc-command socket-path (list "get_property" prop) :timeout-sec 0.4))

(defun %mpv-set-property (socket-path prop value)
  (%mpv-ipc-command socket-path (list "set_property" prop value) :timeout-sec 0.6))

(defun %process-alive-p (proc)
  (and proc (eq (sb-ext:process-status proc) :running)))

(defun %stop-mpv-process (proc socket-path &optional chapters-file)
  (when (and socket-path (probe-file socket-path))
    (ignore-errors (%mpv-ipc-command socket-path (list "quit") :timeout-sec 0.25)))
  (when (%process-alive-p proc)
    (ignore-errors (sb-ext:process-kill proc 15))
    (sleep 0.05)
    (when (%process-alive-p proc)
      (ignore-errors (sb-ext:process-kill proc 9)))
    (ignore-errors (sb-ext:process-wait proc)))
  (ignore-errors (when (and socket-path (probe-file socket-path)) (delete-file socket-path)))
  (ignore-errors (when (and chapters-file (probe-file chapters-file)) (delete-file chapters-file))))

;;; ---------------------------------------------------------------------------
;;; MPV-IPC-BACKEND (Option 2 Video Player)
;;; ---------------------------------------------------------------------------

(defclass mpv-ipc-backend (video-player-backend)
  ((binary :initarg :binary :initform nil :accessor mpv-binary)
   (process :initform nil :accessor mpv-process)
   (socket-path :initform nil :accessor mpv-socket-path)
   (chapters-file :initform nil :accessor mpv-chapters-file)
   (wayland-app-id :initform "" :accessor mpv-wayland-app-id)
   (surface-id :initform 0 :accessor mpv-surface-id)
   (embedded-p :initarg :embedded-p :initform t :accessor mpv-embedded-p)
   (fullscreen-p :initform nil :accessor mpv-fullscreen-p))
  (:default-initargs :name "mpv (IPC)")
  (:documentation "External mpv video player driven over AF_UNIX JSON IPC (--input-ipc-server) with Tier 1 Wayland embedding."))

(dolist (entry
         '((mpv-wayland-app-id . "Return the unique Wayland app-id tag used to claim mpv's embedded surface.")
           (mpv-surface-id . "Return the HAL foreign surface ID for the active mpv window, or 0 when unclaimed.")
           (mpv-embedded-p . "Return true when mpv is configured to render embedded inside Generix Tube (NIL when popped out).")
           (mpv-fullscreen-p . "Return true when mpv's Wayland surface is currently fullscreen.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defun %effective-mpv-binary (backend)
  (or (and (slot-boundp backend 'binary) (mpv-binary backend))
      (setting-value :generix-tube-mpv-binary)
      "mpv"))

(defmethod player-start-video ((b mpv-ipc-backend) stream &key (preset :1080p) (start-sec 0.0) title)
  (player-stop b)
  (let* ((picked (tube-stream-preset stream preset))
         (vurl (and picked (or (getf picked :video-url) (getf picked :url))))
         (aurl (and picked (getf picked :audio-url)))
         (hdrs (and picked (getf picked :http-headers)))
         (ua (%mpv-user-agent hdrs))
         (hf-args (%mpv-header-append-args hdrs))
         (bin (%effective-mpv-binary b))
         (sock (%fresh-mpv-socket-path "vid"))
         (app-id (%fresh-mpv-wayland-app-id))
         (chap (%write-ffmetadata-chapters (tube-stream-chapters stream)))
         (display-title (or title (tube-stream-title stream) (tube-stream-video-id stream) "Generix Tube")))
    (unless (and (stringp vurl) (plusp (length vurl)))
      (setf (player-status-text b) "No playable stream URL")
      (return-from player-start-video (values nil "No playable stream URL")))
    ;; Set wayland-app-id BEFORE spawning so Tier 1's claimer matches immediately when mpv maps.
    (setf (mpv-wayland-app-id b) app-id
          (mpv-surface-id b) 0
          (mpv-fullscreen-p b) nil)
    (let ((args (append
                 (list (format nil "--input-ipc-server=~A" sock)
                       (format nil "--wayland-app-id=~A" app-id)
                       "--no-terminal"
                       "--no-border"
                       "--keepaspect=yes"
                       "--force-window=yes"
                       "--hwdec=auto-safe"
                       "--keep-open=yes"
                       (format nil "--force-media-title=~A" display-title)
                       (format nil "--title=Generix Tube: ~A" display-title))
                 (when (and (numberp start-sec) (> start-sec 1.0))
                   (list (format nil "--start=~,1F" start-sec)))
                 (when (and (stringp aurl) (plusp (length aurl)))
                   (list (format nil "--audio-file=~A" aurl)))
                 (when ua
                   (list (format nil "--user-agent=~A" ua)))
                 hf-args
                 (when chap
                   (list (format nil "--chapters-file=~A" chap)))
                 (list "--" vurl))))
      (handler-case
          (let ((proc (sb-ext:run-program bin args :search t :wait nil
                                          :input nil :output nil
                                          :error (%mpv-log-path)
                                          :if-error-exists :supersede)))
            (setf (mpv-process b) proc
                  (mpv-socket-path b) sock
                  (mpv-chapters-file b) chap
                  (player-alive-p b) t
                  (player-playing-p b) t
                  (player-position-sec b) (float (max 0.0 (or start-sec 0.0)) 1.0f0)
                  (player-duration-sec b) (float (or (tube-stream-duration-sec stream) 0.0) 1.0f0)
                  (player-speed b) 1.0f0
                  (player-current-video-id b) (tube-stream-video-id stream)
                  (player-current-title b) display-title
                  (player-status-text b) (format nil "Playing (~A)" (or (getf picked :format-note) preset)))
            (values t nil))
        (error (e)
          (ignore-errors (when (and chap (probe-file chap)) (delete-file chap)))
          (let ((msg (format nil "Failed to launch ~A: ~A" bin e)))
            (setf (mpv-wayland-app-id b) ""
                  (mpv-surface-id b) 0
                  (mpv-fullscreen-p b) nil
                  (player-alive-p b) nil
                  (player-playing-p b) nil
                  (player-status-text b) msg)
            (values nil msg)))))))

(defmethod player-play-pause ((b mpv-ipc-backend))
  (when (player-alive-p b)
    (multiple-value-bind (val err) (%mpv-ipc-command (mpv-socket-path b) (list "cycle" "pause"))
      (declare (ignore val))
      (unless err
        (setf (player-playing-p b) (not (player-playing-p b))
              (player-status-text b) (if (player-playing-p b) "Playing" "Paused"))
        t))))

(defmethod player-seek ((b mpv-ipc-backend) seconds &key relative-p)
  (when (player-alive-p b)
    (let ((mode (if relative-p "relative" "absolute")))
      (multiple-value-bind (val err)
          (%mpv-ipc-command (mpv-socket-path b) (list "seek" (float seconds 1.0d0) mode))
        (declare (ignore val))
        (unless err
          (setf (player-position-sec b)
                (max 0.0f0 (if relative-p
                               (+ (player-position-sec b) (float seconds 1.0f0))
                               (float seconds 1.0f0))))
          t)))))

(defmethod player-set-speed ((b mpv-ipc-backend) speed)
  (when (player-alive-p b)
    (let ((clamped (max 0.25f0 (min 3.0f0 (float speed 1.0f0)))))
      (multiple-value-bind (val err) (%mpv-set-property (mpv-socket-path b) "speed" (float clamped 1.0d0))
        (declare (ignore val))
        (unless err
          (setf (player-speed b) clamped)
          t)))))

(defmethod player-set-volume ((b mpv-ipc-backend) percent)
  (when (player-alive-p b)
    (let ((clamped (max 0.0f0 (min 130.0f0 (float percent 1.0f0)))))
      (multiple-value-bind (val err) (%mpv-set-property (mpv-socket-path b) "volume" (float clamped 1.0d0))
        (declare (ignore val))
        (unless err
          (setf (player-volume b) clamped)
          t)))))

(defmethod player-toggle-captions ((b mpv-ipc-backend))
  (when (player-alive-p b)
    (multiple-value-bind (val err) (%mpv-ipc-command (mpv-socket-path b) (list "cycle" "sub-visibility"))
      (declare (ignore val))
      (null err))))

(defmethod player-poll-state ((b mpv-ipc-backend))
  (cond
    ((not (player-alive-p b)) nil)
    ((not (%process-alive-p (mpv-process b)))
     (player-stop b)
     nil)
    ((not (and (mpv-socket-path b) (probe-file (mpv-socket-path b))))
     ;; Still starting up; keep alive without marking dead
     t)
    (t
     (multiple-value-bind (pos pos-err) (%mpv-get-property (mpv-socket-path b) "time-pos")
       (when (and (null pos-err) (numberp pos))
         (setf (player-position-sec b) (float pos 1.0f0))))
     (multiple-value-bind (dur dur-err) (%mpv-get-property (mpv-socket-path b) "duration")
       (when (and (null dur-err) (numberp dur))
         (setf (player-duration-sec b) (float dur 1.0f0))))
     (multiple-value-bind (paused p-err) (%mpv-get-property (mpv-socket-path b) "pause")
       (when (null p-err)
         (setf (player-playing-p b) (not (json:json-truthy-p paused))
               (player-status-text b) (if (player-playing-p b) "Playing" "Paused"))))
     (multiple-value-bind (spd s-err) (%mpv-get-property (mpv-socket-path b) "speed")
       (when (and (null s-err) (numberp spd))
         (setf (player-speed b) (float spd 1.0f0))))
     t)))

(defmethod player-stop ((b mpv-ipc-backend))
  (%stop-mpv-process (mpv-process b) (mpv-socket-path b) (mpv-chapters-file b))
  (setf (mpv-process b) nil
        (mpv-socket-path b) nil
        (mpv-chapters-file b) nil
        (mpv-wayland-app-id b) ""
        (mpv-surface-id b) 0
        (mpv-fullscreen-p b) nil
        (player-alive-p b) nil
        (player-playing-p b) nil
        (player-status-text b) "Idle")
  t)

;;; ---------------------------------------------------------------------------
;;; MOCK-VIDEO-PLAYER-BACKEND (Deterministic Headless Testing)
;;; ---------------------------------------------------------------------------

(defclass mock-video-player-backend (video-player-backend)
  ((commands :initform nil :accessor mock-player-commands)
   (captions-p :initform nil :accessor mock-player-captions-p))
  (:default-initargs :name "Mock Player")
  (:documentation "Deterministic in-memory video player backend for headless tests."))

(defmethod player-start-video ((b mock-video-player-backend) stream &key (preset :1080p) (start-sec 0.0) title)
  (let ((picked (tube-stream-preset stream preset)))
    (unless picked
      (return-from player-start-video (values nil "No preset available")))
    (push (list :start (tube-stream-video-id stream) preset start-sec) (mock-player-commands b))
    (setf (player-alive-p b) t
          (player-playing-p b) t
          (player-position-sec b) (float (max 0.0 (or start-sec 0.0)) 1.0f0)
          (player-duration-sec b) (float (or (tube-stream-duration-sec stream) 300.0) 1.0f0)
          (player-speed b) 1.0f0
          (player-current-video-id b) (tube-stream-video-id stream)
          (player-current-title b) (or title (tube-stream-title stream) "")
          (player-status-text b) (format nil "Playing (~A)" preset))
    (values t nil)))

(defmethod player-play-pause ((b mock-video-player-backend))
  (when (player-alive-p b)
    (setf (player-playing-p b) (not (player-playing-p b))
          (player-status-text b) (if (player-playing-p b) "Playing" "Paused"))
    (push :play-pause (mock-player-commands b))
    t))

(defmethod player-seek ((b mock-video-player-backend) seconds &key relative-p)
  (when (player-alive-p b)
    (setf (player-position-sec b)
          (max 0.0f0 (min (max 1.0f0 (player-duration-sec b))
                          (if relative-p
                              (+ (player-position-sec b) (float seconds 1.0f0))
                              (float seconds 1.0f0)))))
    (push (list :seek seconds relative-p) (mock-player-commands b))
    t))

(defmethod player-set-speed ((b mock-video-player-backend) speed)
  (when (player-alive-p b)
    (setf (player-speed b) (max 0.25f0 (min 3.0f0 (float speed 1.0f0))))
    (push (list :speed (player-speed b)) (mock-player-commands b))
    t))

(defmethod player-set-volume ((b mock-video-player-backend) percent)
  (when (player-alive-p b)
    (setf (player-volume b) (max 0.0f0 (min 130.0f0 (float percent 1.0f0))))
    (push (list :volume (player-volume b)) (mock-player-commands b))
    t))

(defmethod player-toggle-captions ((b mock-video-player-backend))
  (when (player-alive-p b)
    (setf (mock-player-captions-p b) (not (mock-player-captions-p b)))
    (push :toggle-captions (mock-player-commands b))
    t))

(defmethod player-poll-state ((b mock-video-player-backend))
  (player-alive-p b))

(defmethod player-stop ((b mock-video-player-backend))
  (push :stop (mock-player-commands b))
  (setf (player-alive-p b) nil
        (player-playing-p b) nil
        (player-status-text b) "Idle")
  t)

;;; ---------------------------------------------------------------------------
;;; 1-Key LispAmp Audio Handoff (TUBE-LISPAMP-BACKEND)
;;; ---------------------------------------------------------------------------

(defvar *active-tube-lispamp-backend* nil)

(defclass tube-lispamp-backend (lamp:audio-source)
  ((process :initform nil :accessor tube-lamp-process)
   (socket-path :initform nil :accessor tube-lamp-socket)
   (video-id :initarg :video-id :initform "" :accessor tube-lamp-video-id)
   (title :initarg :title :initform "" :accessor tube-lamp-title)
   (channel :initarg :channel :initform "" :accessor tube-lamp-channel)
   (duration :initarg :duration :initform 0.0f0 :accessor tube-lamp-duration)
   (position :initarg :position :initform 0.0f0 :accessor tube-lamp-position)
   (art-url :initarg :art-url :initform nil :accessor tube-lamp-art-url)
   (playing-p :initarg :playing-p :initform t :accessor tube-lamp-playing-p)
   (mock-p :initarg :mock-p :initform nil :accessor tube-lamp-mock-p))
  (:default-initargs :name "Generix Tube")
  (:documentation "LispAmp AUDIO-SOURCE backend playing YouTube audio-only streams via mpv --no-video IPC."))

(defun %tube-lamp-snapshot (b)
  (let ((tr (lamp:make-audio-track
             :title (tube-lamp-title b)
             :artist (tube-lamp-channel b)
             :album "YouTube | Generix Tube"
             :duration-sec (tube-lamp-duration b)
             :position-sec (tube-lamp-position b)
             :art-url (tube-lamp-art-url b)
             :source-name "Generix Tube"
             :playing-p (tube-lamp-playing-p b))))
    (setf (lamp:deck-track b) tr
          (lamp:deck-status b) (if (tube-lamp-playing-p b)
                                   "Generix Tube audio stream"
                                   "Generix Tube paused"))
    tr))

(defmethod lamp:deck-poll-state ((b tube-lispamp-backend))
  (cond
    ((tube-lamp-mock-p b) (%tube-lamp-snapshot b))
    ((not (%process-alive-p (tube-lamp-process b)))
     (setf (tube-lamp-playing-p b) nil
           (lamp:deck-status b) "Generix Tube audio stopped")
     nil)
    ((not (and (tube-lamp-socket b) (probe-file (tube-lamp-socket b))))
     (%tube-lamp-snapshot b))
    (t
     (multiple-value-bind (pos err) (%mpv-get-property (tube-lamp-socket b) "time-pos")
       (when (and (null err) (numberp pos))
         (setf (tube-lamp-position b) (float pos 1.0f0))))
     (multiple-value-bind (dur err) (%mpv-get-property (tube-lamp-socket b) "duration")
       (when (and (null err) (numberp dur))
         (setf (tube-lamp-duration b) (float dur 1.0f0))))
     (multiple-value-bind (paused err) (%mpv-get-property (tube-lamp-socket b) "pause")
       (when (null err)
         (setf (tube-lamp-playing-p b) (not (json:json-truthy-p paused)))))
     (multiple-value-bind (vol err) (%mpv-get-property (tube-lamp-socket b) "volume")
       (when (and (null err) (numberp vol))
         (setf (lamp:deck-volume b) (max 0.0f0 (min 1.0f0 (/ (float vol 1.0f0) 100.0f0))))))
     (%tube-lamp-snapshot b))))

(defmethod lamp:deck-play-pause ((b tube-lispamp-backend))
  (if (tube-lamp-mock-p b)
      (setf (tube-lamp-playing-p b) (not (tube-lamp-playing-p b)))
      (when (tube-lamp-socket b)
        (%mpv-ipc-command (tube-lamp-socket b) (list "cycle" "pause"))
        (setf (tube-lamp-playing-p b) (not (tube-lamp-playing-p b)))))
  (%tube-lamp-snapshot b))

(defmethod lamp:deck-play ((b tube-lispamp-backend))
  (if (tube-lamp-mock-p b)
      (setf (tube-lamp-playing-p b) t)
      (when (tube-lamp-socket b)
        (%mpv-set-property (tube-lamp-socket b) "pause" (json:json-bool nil))
        (setf (tube-lamp-playing-p b) t)))
  (%tube-lamp-snapshot b))

(defmethod lamp:deck-pause ((b tube-lispamp-backend))
  (if (tube-lamp-mock-p b)
      (setf (tube-lamp-playing-p b) nil)
      (when (tube-lamp-socket b)
        (%mpv-set-property (tube-lamp-socket b) "pause" (json:json-bool t))
        (setf (tube-lamp-playing-p b) nil)))
  (%tube-lamp-snapshot b))

(defmethod lamp:deck-stop ((b tube-lispamp-backend))
  (unless (tube-lamp-mock-p b)
    (%stop-mpv-process (tube-lamp-process b) (tube-lamp-socket b))
    (setf (tube-lamp-process b) nil
          (tube-lamp-socket b) nil))
  (setf (tube-lamp-playing-p b) nil
        (lamp:deck-status b) "Generix Tube audio stopped")
  nil)

(defmethod lamp:deck-seek ((b tube-lispamp-backend) seconds)
  (let ((sec (max 0.0f0 (float seconds 1.0f0))))
    (if (tube-lamp-mock-p b)
        (setf (tube-lamp-position b) sec)
        (when (tube-lamp-socket b)
          (%mpv-ipc-command (tube-lamp-socket b) (list "seek" (float sec 1.0d0) "absolute"))
          (setf (tube-lamp-position b) sec)))
    (%tube-lamp-snapshot b)))

(defmethod lamp:deck-set-volume ((b tube-lispamp-backend) fraction)
  (let ((frac (max 0.0f0 (min 1.0f0 (float fraction 1.0f0)))))
    (setf (lamp:deck-volume b) frac)
    (unless (tube-lamp-mock-p b)
      (when (tube-lamp-socket b)
        (%mpv-set-property (tube-lamp-socket b) "volume" (float (* frac 100.0) 1.0d0))))
    frac))

(defmethod lamp:deck-next ((b tube-lispamp-backend))
  (lamp:deck-seek b (+ (tube-lamp-position b) 30.0f0)))

(defmethod lamp:deck-prev ((b tube-lispamp-backend))
  (lamp:deck-seek b (max 0.0f0 (- (tube-lamp-position b) 15.0f0))))

(defmethod lamp:deck-toggle-shuffle ((b tube-lispamp-backend))
  (setf (lamp:deck-shuffle-p b) (not (lamp:deck-shuffle-p b))))

(defmethod lamp:deck-toggle-repeat ((b tube-lispamp-backend))
  (let ((next (not (lamp:deck-repeat-p b))))
    (setf (lamp:deck-repeat-p b) next)
    (unless (tube-lamp-mock-p b)
      (when (tube-lamp-socket b)
        (%mpv-set-property (tube-lamp-socket b) "loop-file" (if next "inf" "no"))))
    next))

(defmethod lamp:deck-focus-surface ((b tube-lispamp-backend))
  (declare (ignore b))
  nil)

(defmethod lamp:deck-open-bookmark ((b tube-lispamp-backend) bookmark)
  (declare (ignore b bookmark))
  nil)

(defun tube-handoff-to-lispamp (stream &key (start-sec 0.0) art-path mock-p (open-deck-p t))
  "Hand STREAM's audio-only Opus/AAC URL to LispAmp starting at START-SEC.
Returns (VALUES TUBE-LISPAMP-BACKEND ERROR-STRING)."
  (let* ((audio (tube-stream-preset stream :audio-only))
         (aurl (and audio (or (getf audio :url) (getf audio :audio-url) (getf audio :video-url))))
         (hdrs (and audio (getf audio :http-headers))))
    (unless (and (stringp aurl) (plusp (length aurl)))
      (return-from tube-handoff-to-lispamp (values nil "No audio-only stream available for LispAmp handoff")))
    ;; Stop any previous Generix Tube LispAmp audio stream cleanly
    (when *active-tube-lispamp-backend*
      (ignore-errors (lamp:deck-stop *active-tube-lispamp-backend*))
      (setf *active-tube-lispamp-backend* nil))
    (let* ((art-uri (when (and art-path (probe-file art-path))
                      (concatenate 'string "file://" (namestring (truename art-path)))))
           (backend (make-instance 'tube-lispamp-backend
                                   :video-id (tube-stream-video-id stream)
                                   :title (tube-stream-title stream)
                                   :channel (tube-stream-channel-title stream)
                                   :duration (float (or (tube-stream-duration-sec stream) 0.0) 1.0f0)
                                   :position (float (max 0.0 (or start-sec 0.0)) 1.0f0)
                                   :art-url art-uri
                                   :playing-p t
                                   :mock-p mock-p)))
      (unless mock-p
        (let* ((bin (or (setting-value :generix-tube-mpv-binary) "mpv"))
               (sock (%fresh-mpv-socket-path "audio"))
               (ua (%mpv-user-agent hdrs))
               (hf-args (%mpv-header-append-args hdrs))
               (args (append
                      (list (format nil "--input-ipc-server=~A" sock)
                            "--no-video"
                            "--no-terminal"
                            (format nil "--force-media-title=~A" (tube-stream-title stream)))
                      (when (and (numberp start-sec) (> start-sec 1.0))
                        (list (format nil "--start=~,1F" start-sec)))
                      (when ua (list (format nil "--user-agent=~A" ua)))
                      hf-args
                      (list "--" aurl))))
          (handler-case
              (let ((proc (sb-ext:run-program bin args :search t :wait nil
                                              :input nil :output nil :error nil)))
                (setf (tube-lamp-process backend) proc
                      (tube-lamp-socket backend) sock))
            (error (e)
              (return-from tube-handoff-to-lispamp
                (values nil (format nil "Failed to launch ~A for LispAmp: ~A" bin e)))))))
      (%tube-lamp-snapshot backend)
      (setf *active-tube-lispamp-backend* backend)
      (when (and open-deck-p session:*active-session*)
        (ignore-errors (lamp:open-lispamp :backend backend)))
      (values backend nil))))
