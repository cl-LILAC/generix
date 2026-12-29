;;;; External mpv JSON IPC playback backend (Option 2) and 1-key LispAmp
;;;; audio handoff (TUBE-LISPAMP-BACKEND subclassing GENERIX.LISPAMP:AUDIO-SOURCE).
;;;;
;;;; Communicates with mpv directly over AF_UNIX SOCK_STREAM via SBCL's built-in
;;;; SB-BSD-SOCKETS — zero external helper tools like socat required.

(in-package #:generix.tube)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  ;; Allow Tier 2 precompilation & hot-load onto base generations (e.g. gen-029)
  ;; whose isolated --worker image predates LispAmp 0.5.1's video-control GFs.
  (let ((pkg (find-package :generix.lispamp)))
    (when pkg
      (dolist (spec '(("DECK-VIDEO-ACTIONS"
                       . "Return a list of extra video/player control action plists for BACKEND, or NIL.")
                      ("DECK-CAN-FOCUS-SURFACE-P"
                       . "Return true when BACKEND supports raising or focusing its backing player window.")
                      ("DECK-SUPPORTS-REPEAT-P"
                       . "Return true when BACKEND supports toggling repeat/loop playback.")))
        (let ((sym (intern (car spec) pkg)))
          (export sym pkg)
          (unless (fboundp sym)
            (ensure-generic-function sym :lambda-list '(backend))
            (setf (documentation sym 'function) (cdr spec))))))))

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
   (fullscreen-p :initform nil :accessor mpv-fullscreen-p)
   (has-sub-p :initform nil :accessor mpv-has-sub-p)
   (sub-vis-p :initform nil :accessor mpv-sub-vis-p))
  (:default-initargs :name "mpv (IPC)")
  (:documentation "External mpv video player driven over AF_UNIX JSON IPC (--input-ipc-server) with Tier 1 Wayland embedding."))

(dolist (entry
         '((mpv-wayland-app-id . "Return the unique Wayland app-id tag used to claim mpv's embedded surface.")
           (mpv-surface-id . "Return the HAL foreign surface ID for the active mpv window, or 0 when unclaimed.")
           (mpv-embedded-p . "Return true when mpv is configured to render embedded inside Generix Tube (NIL when popped out).")
           (mpv-fullscreen-p . "Return true when mpv's Wayland surface is currently fullscreen.")))
  (setf (documentation (car entry) 'function) (cdr entry)))

(defmethod player-surface-tag ((b mpv-ipc-backend))
  (let ((tag (mpv-wayland-app-id b)))
    (and (stringp tag) (plusp (length tag)) tag)))

(defmethod player-surface-id ((b mpv-ipc-backend))
  (or (mpv-surface-id b) 0))

(defmethod (setf player-surface-id) (sid (b mpv-ipc-backend))
  (setf (mpv-surface-id b) (if (integerp sid) sid 0)))

(defmethod player-embedded-p ((b mpv-ipc-backend))
  (not (null (mpv-embedded-p b))))

(defmethod (setf player-embedded-p) (flag (b mpv-ipc-backend))
  (setf (mpv-embedded-p b) (not (null flag))))

(defmethod player-fullscreen-p ((b mpv-ipc-backend))
  (not (null (mpv-fullscreen-p b))))

(defmethod (setf player-fullscreen-p) (flag (b mpv-ipc-backend))
  (setf (mpv-fullscreen-p b) (not (null flag))))

(defmethod player-render-mode ((b mpv-ipc-backend))
  (declare (ignore b))
  :wayland-ipc)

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
          (mpv-fullscreen-p b) nil
          (mpv-has-sub-p b) nil
          (mpv-sub-vis-p b) nil)
    (let* ((sub-sz (or (setting-value :generix-tube-sub-size) 44))
           (sub-col (or (setting-value :generix-tube-sub-color) "#FFFFFFFF"))
           (sub-bg (or (setting-value :generix-tube-sub-bg-color) "#B8000000"))
           (sub-bcol (or (setting-value :generix-tube-sub-border-color) "#FF000000"))
           (sub-bsz (or (setting-value :generix-tube-sub-border-size) 2.0))
           (sub-pos (or (setting-value :generix-tube-sub-pos) 95))
           (sub-font (setting-value :generix-tube-sub-font))
           (sub-bstyle (if (and (stringp sub-bg) (= (length sub-bg) 9) (string= sub-bg "#00" :end1 3))
                           "outline-and-shadow"
                           "background-box"))
           (args (append
                  (list (format nil "--input-ipc-server=~A" sock)
                        (format nil "--wayland-app-id=~A" app-id)
                        "--no-terminal"
                        "--no-border"
                        "--keepaspect=yes"
                        "--force-window=yes"
                        "--hwdec=auto-safe"
                        "--keep-open=yes"
                        "--sub-ass-override=force"
                        "--sub-visibility=no"
                        (format nil "--sub-font-size=~D" (truncate sub-sz))
                        (format nil "--sub-color=~A" sub-col)
                        (format nil "--sub-back-color=~A" sub-bg)
                        (format nil "--sub-border-color=~A" sub-bcol)
                        (format nil "--sub-border-size=~,1F" (float sub-bsz 1.0f0))
                        (format nil "--sub-border-style=~A" sub-bstyle)
                        (format nil "--sub-pos=~D" (truncate sub-pos))
                        (format nil "--force-media-title=~A" display-title)
                        (format nil "--title=Generix Tube: ~A" display-title))
                  (when (and (stringp sub-font) (plusp (length sub-font)))
                    (list (format nil "--sub-font=~A" sub-font)))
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
  (let ((clamped (max 0.0f0 (min 130.0f0 (float percent 1.0f0)))))
    (setf (player-volume b) clamped)
    (when (plusp clamped) (setf (player-muted-p b) nil))
    (when (player-alive-p b)
      (multiple-value-bind (val err) (%mpv-set-property (mpv-socket-path b) "volume" (float clamped 1.0d0))
        (declare (ignore val))
        (when (and (null err) (plusp clamped))
          (ignore-errors (%mpv-set-property (mpv-socket-path b) "mute" (json:json-bool nil))))
        (null err)))))

(defmethod player-toggle-mute ((b mpv-ipc-backend))
  (let ((next (not (player-muted-p b))))
    (setf (player-muted-p b) next)
    (when (player-alive-p b)
      (ignore-errors (%mpv-set-property (mpv-socket-path b) "mute" (json:json-bool next))))
    next))

(defmethod player-toggle-repeat ((b mpv-ipc-backend))
  (let ((next (not (player-repeat-p b))))
    (setf (player-repeat-p b) next)
    (when (player-alive-p b)
      (ignore-errors (%mpv-set-property (mpv-socket-path b) "loop-file" (if next "inf" "no"))))
    next))

(defmethod player-toggle-captions ((b mpv-ipc-backend))
  (when (player-alive-p b)
    (let ((next (not (mpv-sub-vis-p b))))
      (setf (mpv-sub-vis-p b) next)
      (ignore-errors (%mpv-set-property (mpv-socket-path b) "sub-visibility" (if next t :false)))
      next)))

(defmethod player-has-subtitle-p ((b mpv-ipc-backend))
  (not (null (mpv-has-sub-p b))))

(defmethod player-captions-visible-p ((b mpv-ipc-backend))
  (and (mpv-has-sub-p b) (not (null (mpv-sub-vis-p b)))))

(defmethod player-load-subtitle ((b mpv-ipc-backend) path &key (show-p t))
  (when (and (player-alive-p b) (stringp path) (plusp (length path)))
    (ignore-errors (%mpv-ipc-command (mpv-socket-path b) (list "sub-remove")))
    (multiple-value-bind (val err)
        (%mpv-ipc-command (mpv-socket-path b) (list "sub-add" path "select"))
      (declare (ignore val))
      (when (null err)
        (setf (mpv-has-sub-p b) t
              (mpv-sub-vis-p b) (not (null show-p)))
        (ignore-errors (%mpv-set-property (mpv-socket-path b) "sub-visibility" (if show-p t :false)))
        t))))

(defmethod player-set-subtitle-style ((b mpv-ipc-backend)
                                      &key size color bg-color border-color border-size pos font)
  (when (and (player-alive-p b) (mpv-socket-path b))
    (let ((sock (mpv-socket-path b)))
      (when (numberp size) (ignore-errors (%mpv-set-property sock "sub-font-size" (float size 1.0f0))))
      (when (stringp color) (ignore-errors (%mpv-set-property sock "sub-color" color)))
      (when (stringp bg-color)
        (ignore-errors (%mpv-set-property sock "sub-back-color" bg-color))
        (let ((bstyle (if (and (= (length bg-color) 9) (string= bg-color "#00" :end1 3))
                          "outline-and-shadow"
                          "background-box")))
          (ignore-errors (%mpv-set-property sock "sub-border-style" bstyle))))
      (when (stringp border-color) (ignore-errors (%mpv-set-property sock "sub-border-color" border-color)))
      (when (numberp border-size) (ignore-errors (%mpv-set-property sock "sub-border-size" (float border-size 1.0f0))))
      (when (integerp pos) (ignore-errors (%mpv-set-property sock "sub-pos" pos)))
      (when (and (stringp font) (plusp (length font)))
        (ignore-errors (%mpv-set-property sock "sub-font" font)))))
  (values))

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
     (multiple-value-bind (vol v-err) (%mpv-get-property (mpv-socket-path b) "volume")
       (when (and (null v-err) (numberp vol))
         (setf (player-volume b) (max 0.0f0 (min 130.0f0 (float vol 1.0f0))))))
     (multiple-value-bind (muted m-err) (%mpv-get-property (mpv-socket-path b) "mute")
       (when (null m-err)
         (setf (player-muted-p b) (not (null (json:json-truthy-p muted))))))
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
   (captions-p :initform nil :accessor mock-player-captions-p)
   (loaded-sub-path :initform nil :accessor mock-player-sub-path)
   (sub-style :initform nil :accessor mock-player-sub-style))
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
  (setf (player-volume b) (max 0.0f0 (min 130.0f0 (float percent 1.0f0))))
  (when (plusp (player-volume b)) (setf (player-muted-p b) nil))
  (push (list :volume (player-volume b)) (mock-player-commands b))
  t)

(defmethod player-toggle-mute ((b mock-video-player-backend))
  (setf (player-muted-p b) (not (player-muted-p b)))
  (push (list :mute (player-muted-p b)) (mock-player-commands b))
  (player-muted-p b))

(defmethod player-toggle-repeat ((b mock-video-player-backend))
  (setf (player-repeat-p b) (not (player-repeat-p b)))
  (push (list :repeat (player-repeat-p b)) (mock-player-commands b))
  (player-repeat-p b))

(defmethod player-toggle-captions ((b mock-video-player-backend))
  (when (player-alive-p b)
    (setf (mock-player-captions-p b) (not (mock-player-captions-p b)))
    (push :toggle-captions (mock-player-commands b))
    (mock-player-captions-p b)))

(defmethod player-has-subtitle-p ((b mock-video-player-backend))
  (not (null (mock-player-sub-path b))))

(defmethod player-captions-visible-p ((b mock-video-player-backend))
  (not (null (mock-player-captions-p b))))

(defmethod player-load-subtitle ((b mock-video-player-backend) path &key (show-p t))
  (setf (mock-player-sub-path b) path
        (mock-player-captions-p b) (not (null show-p)))
  (push (list :load-sub path show-p) (mock-player-commands b))
  t)

(defmethod player-set-subtitle-style ((b mock-video-player-backend)
                                      &key size color bg-color border-color border-size pos font)
  (let ((style (list :size size :color color :bg-color bg-color
                     :border-color border-color :border-size border-size :pos pos :font font)))
    (setf (mock-player-sub-style b) style)
    (push (cons :sub-style style) (mock-player-commands b)))
  (values))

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
  (when (fboundp 'open-generix-tube)
    (ignore-errors (invoke-command 'open-generix-tube nil)))
  t)

(defmethod lamp:deck-open-bookmark ((b tube-lispamp-backend) bookmark)
  (declare (ignore b bookmark))
  nil)

(defmethod lamp:deck-can-focus-surface-p ((b tube-lispamp-backend))
  (declare (ignore b))
  t)

(defmethod lamp:deck-supports-repeat-p ((b tube-lispamp-backend))
  (declare (ignore b))
  t)

(defmethod lamp:deck-video-actions ((b tube-lispamp-backend))
  (list
   (list :id :rew10 :label "-10s" :hint "Rewind 10 seconds"
         :fn (lambda () (lamp:deck-seek b (max 0.0f0 (- (tube-lamp-position b) 10.0f0)))))
   (list :id :fwd10 :label "+10s" :hint "Skip forward 10 seconds"
         :fn (lambda () (lamp:deck-seek b (+ (tube-lamp-position b) 10.0f0))))
   (list :id :open-video :label "Open Video" :hint "Resume this stream as video in Generix Tube"
         :fn (lambda ()
               (let ((vid (tube-lamp-video-id b))
                     (pos (tube-lamp-position b)))
                 (lamp:deck-stop b)
                 (when (and (plusp (length vid)) (fboundp '%tube-resume-video-from-lispamp))
                   (funcall '%tube-resume-video-from-lispamp vid pos)))))
   (list :id :show-tube :label "Show Tube" :hint "Focus Generix Tube window"
         :fn (lambda () (lamp:deck-focus-surface b)))))

;;; ---------------------------------------------------------------------------
;;; Unified Live Generix Tube Source for LispAmp (TUBE-DECK-SOURCE)
;;; ---------------------------------------------------------------------------

(defvar *tube-deck-source* nil
  "Singleton TUBE-DECK-SOURCE registered with LispAmp's Sources list.")

(defclass tube-deck-source (lamp:audio-source)
  ()
  (:default-initargs :name "Generix Tube")
  (:documentation "Live LispAmp AUDIO-SOURCE that controls an active Generix Tube video player or audio handoff."))

(defun tube-lispamp-source ()
  "Return the singleton TUBE-DECK-SOURCE registered with LispAmp."
  (or *tube-deck-source*
      (setf *tube-deck-source* (make-instance 'tube-deck-source))))

(defun %active-tube-app-for-deck ()
  (when (boundp '*tube-apps*)
    (or (find-if (lambda (a)
                   (and (not (tube-closed-p a))
                        (player-alive-p (tube-player a))))
                 *tube-apps*)
        (find-if (lambda (a) (not (tube-closed-p a))) *tube-apps*))))

(defun %tube-deck-video-snapshot (src app)
  (let* ((p (tube-player app))
         (st (tube-active-stream app))
         (v (tube-selected-video app))
         (channel (or (and st (equal (tube-stream-video-id st) (player-current-video-id p))
                           (tube-stream-channel-title st))
                      (and v (equal (tube-video-id v) (player-current-video-id p))
                           (tube-video-channel-title v))
                      "YouTube"))
         (art-path (tube-thumb-local-path app))
         (art-uri (when (and art-path (probe-file art-path))
                    (concatenate 'string "file://" (namestring (truename art-path)))))
         (tr (lamp:make-audio-track
              :title (or (player-current-title p) "")
              :artist channel
              :album (cond
                       ((tube-video-fullscreen-p app) "Generix Tube | Fullscreen")
                       ((tube-theater-mode-p app) "Generix Tube | Theater")
                       ((tube-video-popped-out-p app) "Generix Tube | Pop-Out")
                       (t "Generix Tube | Video"))
              :duration-sec (player-duration-sec p)
              :position-sec (player-position-sec p)
              :art-url art-uri
              :source-name "Generix Tube"
              :playing-p (player-playing-p p))))
    (setf (lamp:deck-track src) tr
          (lamp:deck-volume src) (if (player-muted-p p)
                                     0.0f0
                                     (max 0.0f0 (min 1.0f0 (/ (player-volume p) 100.0f0))))
          (lamp:deck-repeat-p src) (not (null (player-repeat-p p)))
          (lamp:deck-status src) (if (player-playing-p p)
                                     "Generix Tube video playing"
                                     "Generix Tube video paused"))
    tr))

(defmethod lamp:deck-poll-state ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (player-poll-state (tube-player app))
       (%tube-deck-video-snapshot src app))
      ((and *active-tube-lispamp-backend*
            (or (tube-lamp-mock-p *active-tube-lispamp-backend*)
                (%process-alive-p (tube-lamp-process *active-tube-lispamp-backend*))))
       (let ((tr (lamp:deck-poll-state *active-tube-lispamp-backend*)))
         (setf (lamp:deck-track src) tr
               (lamp:deck-volume src) (lamp:deck-volume *active-tube-lispamp-backend*)
               (lamp:deck-repeat-p src) (lamp:deck-repeat-p *active-tube-lispamp-backend*)
               (lamp:deck-status src) (lamp:deck-status *active-tube-lispamp-backend*))
         tr))
      (t
       (setf (lamp:deck-track src) nil
             (lamp:deck-status src) "Generix Tube idle | Open Tube to play a video")
       nil))))

(defmethod lamp:deck-play-pause ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (player-play-pause (tube-player app))
       (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))
       (%tube-deck-video-snapshot src app))
      (*active-tube-lispamp-backend*
       (lamp:deck-play-pause *active-tube-lispamp-backend*))
      (app
       (when (fboundp 'tube-play-selected) (funcall 'tube-play-selected app))
       (lamp:deck-poll-state src)))))

(defmethod lamp:deck-play ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (unless (player-playing-p (tube-player app))
         (player-play-pause (tube-player app)))
       (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))
       (%tube-deck-video-snapshot src app))
      (*active-tube-lispamp-backend*
       (lamp:deck-play *active-tube-lispamp-backend*))
      (app
       (when (fboundp 'tube-play-selected) (funcall 'tube-play-selected app))
       (lamp:deck-poll-state src)))))

(defmethod lamp:deck-pause ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (when (player-playing-p (tube-player app))
         (player-play-pause (tube-player app)))
       (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))
       (%tube-deck-video-snapshot src app))
      (*active-tube-lispamp-backend*
       (lamp:deck-pause *active-tube-lispamp-backend*)))))

(defmethod lamp:deck-stop ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (when (fboundp '%sync-current-progress-to-server) (funcall '%sync-current-progress-to-server app))
       (if (fboundp '%stop-player-cleanly)
           (funcall '%stop-player-cleanly app)
           (player-stop (tube-player app)))
       (setf (lamp:deck-track src) nil
             (lamp:deck-status src) "Generix Tube video stopped")
       nil)
      (*active-tube-lispamp-backend*
       (lamp:deck-stop *active-tube-lispamp-backend*)))))

(defmethod lamp:deck-seek ((src tube-deck-source) seconds)
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (player-seek (tube-player app) seconds :relative-p nil)
       (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))
       (%tube-deck-video-snapshot src app))
      (*active-tube-lispamp-backend*
       (lamp:deck-seek *active-tube-lispamp-backend* seconds)))))

(defmethod lamp:deck-set-volume ((src tube-deck-source) fraction)
  (let ((frac (max 0.0f0 (min 1.0f0 (float fraction 1.0f0))))
        (app (%active-tube-app-for-deck)))
    (setf (lamp:deck-volume src) frac)
    (cond
      ((and app (player-alive-p (tube-player app)))
       (player-set-volume (tube-player app) (* frac 100.0f0))
       (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))
       frac)
      (*active-tube-lispamp-backend*
       (lamp:deck-set-volume *active-tube-lispamp-backend* frac))
      (t frac))))

(defmethod lamp:deck-next ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)) (fboundp 'tube-play-next))
       (funcall 'tube-play-next app)
       (lamp:deck-poll-state src))
      (*active-tube-lispamp-backend*
       (lamp:deck-next *active-tube-lispamp-backend*)))))

(defmethod lamp:deck-prev ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)) (fboundp 'tube-play-prev))
       (funcall 'tube-play-prev app)
       (lamp:deck-poll-state src))
      (*active-tube-lispamp-backend*
       (lamp:deck-prev *active-tube-lispamp-backend*)))))

(defmethod lamp:deck-toggle-repeat ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (let ((next (player-toggle-repeat (tube-player app))))
         (setf (lamp:deck-repeat-p src) next)
         next))
      (*active-tube-lispamp-backend*
       (lamp:deck-toggle-repeat *active-tube-lispamp-backend*))
      (t nil))))

(defmethod lamp:deck-can-focus-surface-p ((src tube-deck-source))
  (declare (ignore src))
  t)

(defmethod lamp:deck-supports-repeat-p ((src tube-deck-source))
  (declare (ignore src))
  t)

(defmethod lamp:deck-focus-surface ((src tube-deck-source))
  (declare (ignore src))
  (when (fboundp 'open-generix-tube)
    (ignore-errors (invoke-command 'open-generix-tube nil)))
  t)

(defmethod lamp:deck-video-actions ((src tube-deck-source))
  (let ((app (%active-tube-app-for-deck)))
    (cond
      ((and app (player-alive-p (tube-player app)))
       (let ((p (tube-player app)))
         (list
          (list :id :rew10 :label "-10s" :hint "Rewind video 10 seconds"
                :fn (lambda ()
                      (player-seek p -10.0 :relative-p t)
                      (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))))
          (list :id :fwd10 :label "+10s" :hint "Skip video forward 10 seconds"
                :fn (lambda ()
                      (player-seek p 10.0 :relative-p t)
                      (when (fboundp '%sync-transport-bar) (funcall '%sync-transport-bar app :force t))))
          (list :id :theater :label (if (tube-theater-mode-p app) "Exit Thr" "Theater")
                :active-p (tube-theater-mode-p app)
                :hint "Toggle Theater mode in Generix Tube"
                :fn (lambda () (when (fboundp 'tube-toggle-theater) (funcall 'tube-toggle-theater app))))
          (list :id :popout :label (if (tube-video-popped-out-p app) "Dock" "Pop Out")
                :active-p (tube-video-popped-out-p app)
                :hint "Pop video out or dock back into Generix Tube"
                :fn (lambda () (when (fboundp 'tube-toggle-popout) (funcall 'tube-toggle-popout app))))
          (list :id :full :label (if (tube-video-fullscreen-p app) "ExitFull" "Full")
                :active-p (tube-video-fullscreen-p app)
                :hint "Toggle fullscreen video"
                :fn (lambda () (when (fboundp 'tube-toggle-fullscreen) (funcall 'tube-toggle-fullscreen app))))
          (list :id :cc :label "CC"
                :active-p (player-captions-visible-p p)
                :hint "Toggle video captions"
                :fn (lambda ()
                      (if (fboundp 'tube-toggle-captions)
                          (funcall 'tube-toggle-captions app)
                          (player-toggle-captions p))))
          (list :id :show-tube :label "Show Tube" :hint "Focus Generix Tube window"
                :fn (lambda () (lamp:deck-focus-surface src))))))
      ((and *active-tube-lispamp-backend*
            (or (tube-lamp-mock-p *active-tube-lispamp-backend*)
                (%process-alive-p (tube-lamp-process *active-tube-lispamp-backend*))))
       (lamp:deck-video-actions *active-tube-lispamp-backend*))
      (t
       (list
        (list :id :show-tube :label "Open Tube" :hint "Open or focus Generix Tube"
              :fn (lambda () (lamp:deck-focus-surface src))))))))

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
        (ignore-errors (lamp:open-lispamp :backend (tube-lispamp-source))))
      (values backend nil))))
