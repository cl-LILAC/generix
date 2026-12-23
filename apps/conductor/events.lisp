;;;; Desktop sources belong to one armed board. The compositor only queues
;;;; observations. The regular UI poller is the sole executor of actions.
(in-package #:generix.conductor)

(defconstant +queue-size+ 64)
(defconstant +poll-budget+ 4)

(defstruct listener
  source fd buffer interval deadline
  (queue (make-array +queue-size+ :initial-element nil))
  (head 0) (count 0) overflow)

(defun enqueue-event (listener event)
  (let ((count (listener-count listener)))
    (if (= count +queue-size+)
        (setf (listener-overflow listener) t)
        (progn
          (setf (aref (listener-queue listener)
                      (mod (+ (listener-head listener) count) +queue-size+)) event)
          (incf (listener-count listener))))))

(defun dequeue-event (listener)
  (let ((index (listener-head listener)))
    (prog1 (aref (listener-queue listener) index)
      (setf (aref (listener-queue listener) index) nil
            (listener-head listener) (mod (1+ index) +queue-size+))
      (decf (listener-count listener)))))

(defun short-name (name limit)
  ;; Preserve the extension (or device number). Runs keeps the whole name.
  (if (<= (length name) limit) name
      (concatenate 'string (subseq name 0 (- limit 10)) "..." (subseq name (- (length name) 7)))))

(defun event-summary (event &optional (limit 32))
  (let ((name (observation-name event)))
    (format nil "~A / ~A" (action-label event) (if limit (short-name name limit) name))))

(defun event-name (text)
  ;; The producer may mutate its ID after returning. Keep only displayable
  ;; text, never the window title, engine object, device or a directory path.
  (let ((name (plain-text text 0 (min (length text) 255))))
    (if (zerop (length name)) "Unknown" name)))

(defun window-event (kind subject detail)
  (case kind
    ((:window-opened :window-closed)
     (observation :window (if (eq kind :window-opened) :opened :closed)
                  (event-name subject) (if (eq detail :native) "Native" "Wayland")))
    (:activity-changed
     (observation :activity :entered (event-name (string subject))
                  (and detail (format nil "From ~A" (event-name (string detail))))))
    ((:display-connected :display-disconnected)
     (observation :display (if (eq kind :display-connected) :connected :disconnected)
                  (format nil "~Dx~D" subject detail) "Display"))))

(declaim (ftype function enqueue-resident-desktop-event))

(defmethod desktop-event :after ((engine wm:tier1-engine) kind subject detail)
  (let ((session session:*active-session*)
        (source (case kind
                  ((:window-opened :window-closed) :window)
                  (:activity-changed :activity)
                  ((:display-connected :display-disconnected) :display)))
        (event nil))
    (when (and source (sh:available-p session) (eq engine (session:session-engine session)))
      (flet ((ensure-event () (or event (setf event (window-event kind subject detail)))))
        (do-studios (app session)
          (let ((listener (event-listener app)))
            (when (and listener (eq source (listener-source listener)))
              (enqueue-event listener (ensure-event)))))
        (enqueue-resident-desktop-event session source #'ensure-event)))))

;;; Nonblocking Linux directory watches. No rescans, worker threads, file
;;; probes or port opens. A single read can supply at most 32 named events.
(sb-alien:define-alien-routine ("inotify_init1" init-watch) sb-alien:int (flags sb-alien:int))
(sb-alien:define-alien-routine ("inotify_add_watch" add-watch) sb-alien:int
  (fd sb-alien:int) (path sb-alien:c-string) (mask sb-alien:unsigned-int))

(defparameter *serial-directory* "/dev/")
(defconstant +close-write+ #x008)
(defconstant +moved-from+ #x040)
(defconstant +moved-to+ #x080)
(defconstant +create+ #x100)
(defconstant +delete+ #x200)
(defconstant +lost-watch+ #xec00) ; delete/move self, unmount, queue overflow, ignored
(defconstant +is-directory+ #x40000000)

(defun watch-path (text)
  (cond ((and (short-text-p text 4096) (char= (char text 0) #\/)) text)
        ((and (short-text-p text 4096) (uiop:string-prefix-p "~/" text))
         (concatenate 'string (uiop:native-namestring (user-homedir-pathname)) (subseq text 2)))
        (t (error "Choose a folder or enter a path starting with / or ~~/ before arming."))))

(defun close-listener (listener)
  (when (listener-fd listener)
    (ignore-errors (sb-posix:close (listener-fd listener)))
    (setf (listener-fd listener) nil))
  (fill (listener-queue listener) nil)
  (setf (listener-count listener) 0 (listener-buffer listener) nil (listener-deadline listener) nil))

(defun watch-directory (listener path)
  (let ((fd (init-watch (logior sb-posix:o-nonblock #o2000000))) ; O_CLOEXEC
        (mask (logior #x01000000 +delete+ +moved-from+ +moved-to+ #xc00 ; onlydir, self
                      (if (eq :port (listener-source listener)) +create+ +close-write+))))
    (when (minusp fd) (error "No directory watches available. Stop another watch and try again."))
    (setf (listener-fd listener) fd)
    (handler-case
        (progn
          (when (minusp (add-watch fd path mask))
            (error "Could not watch this directory. Check the path and read permission."))
          (setf (listener-buffer listener) (make-array 1024 :element-type '(unsigned-byte 8))))
      (error (e) (close-listener listener) (error e)))))

(defun serial-name-p (name)
  (and (> (length name) 6)
       (or (uiop:string-prefix-p "ttyACM" name) (uiop:string-prefix-p "ttyUSB" name))
       (loop for i from 6 below (length name) always (char<= #\0 (char name i) #\9))))

(defun file-event (source mask name)
  (when (and (plusp (length name)) (char/= #\. (char name 0)) (not (logtest mask +is-directory+)))
    (if (eq source :port)
        (when (serial-name-p name)
          (observation :port (if (logtest mask (logior +delete+ +moved-from+)) :disconnected :connected)
                       name "Serial port"))
        (let ((action (cond ((logtest mask +close-write+) :saved)
                            ((logtest mask +moved-to+) :moved-in)
                            ((logtest mask +moved-from+) :moved-out)
                            ((logtest mask +delete+) :deleted))))
          (when action (observation :folder action (event-name name)))))))

(defun read-directory-events (listener)
  (let ((fd (listener-fd listener)) (buffer (listener-buffer listener)))
    (when (sb-unix:unix-simple-poll fd :input 0)
      (sb-sys:with-pinned-objects (buffer)
        (let ((p (sb-sys:vector-sap buffer)))
          (multiple-value-bind (n errno) (sb-unix:unix-read fd p (length buffer))
            (unless n
              (if (member errno (list sb-posix:eagain sb-posix:eintr))
                  (return-from read-directory-events nil)
                  (error "Directory watch failed. Check the folder and arm again.")))
            ;; inotify_event = wd, mask, cookie, padded name length, name.
            (loop with i = 0 while (< i n)
                  for mask = (sb-sys:sap-ref-32 p (+ i 4))
                  for size = (sb-sys:sap-ref-32 p (+ i 12))
                  for start = (+ i 16) for end = (+ start size) do
              (when (or (> end n) (logtest mask +lost-watch+))
                (error "Directory watch lost. Check the folder and arm again."))
              (unless (or (zerop size) (logtest mask +is-directory+))
                (let* ((name (sb-ext:octets-to-string buffer :start start
                               :end (or (position 0 buffer :start start :end end) end)
                               :external-format '(:utf-8 :replacement #\?)))
                       (event (file-event (listener-source listener) mask name)))
                  (when event (enqueue-event listener event))))
              (setf i end))))))))

(defun start-listener (host node &optional folder-override)
  (let ((op (part-op node)))
    (when (desktop-source-p op)
      (let ((listener (make-listener :source op)))
        (case op
          (:folder (watch-directory listener
                                    (watch-path (or folder-override (ui-value (widget host :folder-path))))))
          (:port (watch-directory listener *serial-directory*))
          (:timer (setf (listener-interval listener) (* internal-time-units-per-second (part-param node)))))
        listener))))

(defun activate-listener (listener)
  ;; Loading instruments can take a full interval. Start the clock only
  ;; when all targets are ready and the board is about to go live.
  (when (and listener (listener-interval listener))
    (setf (listener-deadline listener) (+ (get-internal-real-time) (listener-interval listener))))
  listener)

(defun poll-listener (app listener now)
  (handler-case
      (progn
        (when (listener-overflow listener)
          (error "Too many events. Inspect the last runs and arm again."))
        (when (and (listener-fd listener) (zerop (listener-count listener)))
          (read-directory-events listener))
        (when (and (listener-deadline listener) (>= now (listener-deadline listener)))
          ;; Keep the original phase, skipping missed intervals after sleep.
          (let* ((period (listener-interval listener))
                 (due (listener-deadline listener)))
            (setf (listener-deadline listener) (+ due (* period (1+ (floor (- now due) period)))))
            (enqueue-event listener
              (observation :timer :tick (interval-label (truncate period internal-time-units-per-second))))))
        (loop repeat +poll-budget+
              while (and (eq listener (event-listener app)) (plusp (listener-count listener)))
              do (dispatch-host-event app (dequeue-event listener))))
    (error (e)
      (handle-host-listener-error app e))))

;; Reuse each example object across Step clicks. A test never needs to
;; open a watch, look up a surface or wait for a deadline.
(defparameter *event-options*
  (list (list :folder (list (observation :folder :saved "sunset.png") "Image")
                      (list (observation :folder :moved-in "notes.txt") "Text")
                      (list (observation :folder :deleted "sunset.png") "Deleted"))
        (list :window (list (observation :window :opened "afterimage" "Native") "Open")
                      (list (observation :window :closed "afterimage" "Native") "Close"))
        (list :activity (list (observation :activity :entered "DEV" "From WEB") "Dev")
                        (list (observation :activity :entered "WEB" "From DEV") "Web"))
        (list :display (list (observation :display :connected "1920x1080") "Plug")
                       (list (observation :display :disconnected "1920x1080") "Unplug"))
        (list :port (list (observation :port :connected "ttyACM0") "Plug")
                    (list (observation :port :disconnected "ttyACM0") "Unplug"))))

(defparameter *timer-options*
  (loop for n in (spec-choices (find :timer *operators* :key #'spec-op))
        collect (list n (list (observation :timer :tick (interval-label n)) "Tick"))))

(defun desktop-options (node)
  (if (eq :timer (part-op node))
      (cdr (assoc (part-param node) *timer-options*))
      (cdr (assoc (part-op node) *event-options*))))

(defun camera-patch (source filter)
  (let* ((nodes (list (part 1 source 0 105)
                      (part 2 filter 200 105 1)
                      (part 3 :notice 405 245 2)))
         (data (handler-case (library-instrument "@Iris")
                 (error (reason) (return-from camera-patch (values nodes reason))))))
    (unless (find "EXPOSE" (instrument-knobs data) :key #'knob-key :test #'equal)
      (return-from camera-patch (values nodes "No Expose input.")))
    (dolist (k (instrument-knobs data))
      (let ((show (string= (knob-key k) "EXPOSE")))
        (setf (knob-shown k) show (knob-from k) (when show 4))))
    (let ((parts (nconc nodes (list (part 4 :pulse 405 96 2 3000)
                                    (part 5 :instrument 610 0 nil data)))))
      (graph-order parts :complete t)
      parts)))

(defun photo-finish () (camera-patch :folder :image-ready))
(defun desk-signal () (camera-patch :window :arrives))
