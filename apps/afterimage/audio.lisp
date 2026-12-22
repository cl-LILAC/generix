;;;; Only the reader touches the audio clock. The UI takes one snapshot
;;;; of the completed signals and their scope histories per displayed frame.
(in-package #:generix.afterimage)

(defconstant +trace-length+ 192)
(defstruct (clock (:constructor make-clock (graph)))
  graph (position 0 :type fixnum) (lock (sb-thread:make-mutex :name "Afterimage signals"))
  (cursor 0 :type fixnum) (blocks 0 :type fixnum)
  (traces (make-array 64 :initial-contents
                      (loop repeat 64 collect (floats +trace-length+))) :type simple-vector))

(defstruct pulse-counter unit (pulses 0 :type fixnum) high-p)
(defstruct (performance-clock (:include clock) (:constructor make-performance-clock (graph))) counters)

(defun count-pulse (counter)
  ;; Sample every hop, even if two peaks arrive between video frames.
  (let ((value (unit-value (pulse-counter-unit counter))))
    (cond ((< value .15f0) (setf (pulse-counter-high-p counter) nil))
          ((and (> value .4f0) (not (pulse-counter-high-p counter)))
           (setf (pulse-counter-high-p counter) t)
           (incf (pulse-counter-pulses counter))))))

(defun feed (clock block)
  (sb-thread:with-mutex ((clock-lock clock))
    (let ((graph (clock-graph clock)) (i (clock-cursor clock)))
      (process-block graph block)
      (when (performance-clock-p clock)
        (dolist (counter (performance-clock-counters clock)) (count-pulse counter)))
      (loop for unit across (graph-nodes graph) for hist across (clock-traces clock)
            do (setf (aref (the samples hist) i) (unit-value unit)))
      (setf (clock-cursor clock) (mod (1+ i) +trace-length+))
      (incf (clock-blocks clock)))))

(defstruct (reader (:constructor make-reader (source clock)))
  source clock thread process cancelled issue streaming (lock (sb-thread:make-mutex :name "Afterimage reader")))

(defun firefox-target (dump)
  ;; Use object.serial, never an ephemeral graph ID or an unrelated browser.
  (let ((best nil) (rank 0))
    (loop for item across (json:parse-json dump)
          for info = (json:json-field item "info")
          for props = (json:json-field info "props")
          for serial = (json:json-field props "object.serial")
          when (and (typep serial '(integer 1))
                    (equal (json:json-field props "media.class") "Stream/Output/Audio")
                    (equal (json:json-field info "state") "running")
                    (not (equal "Notification" (json:json-field props "media.role")))
                    (some (lambda (key)
                            (search "firefox" (or (json:json-field props key) "") :test #'char-equal))
                          '("application.process.binary" "application.name" "node.name")))
            do (let ((score (if (search "youtube music" (or (json:json-field props "media.name") "")
                                         :test #'char-equal) 2 1)))
                 (when (> score rank) (setf rank score best (princ-to-string serial)))))
    best))

(defun find-firefox ()
  (multiple-value-bind (out err code truncated)
      (generix.async:run-bounded-command '("pw-dump") :timeout 1 :output-limit (* 8 1024 1024))
    (declare (ignore err))
    (or (and (eql code 0) (not truncated) (firefox-target out))
        (error "Play music in Firefox, then click Firefox again."))))

(defun capture-args (target)
  (append '("--record" "--raw" "--format" "f32" "--rate" "48000" "--channels" "2" "--properties")
          (if target
              (list "{ stream.monitor=true node.dont-fallback=true }" "--target" target)
              '("{ stream.capture.sink=true stream.monitor=true }"))
          '("-")))

(defun monitor-pipewire (reader)
  (let* ((target (when (eq (reader-source reader) :firefox) (find-firefox)))
         (bytes (make-array 4096 :element-type '(unsigned-byte 8))) (block (floats 1024))
         (p (sb-thread:with-mutex ((reader-lock reader))
              (when (reader-cancelled reader) (return-from monitor-pipewire))
              (setf (reader-process reader)
                    (sb-ext:run-program "pw-cat" (capture-args target)
                                        :search t :wait nil :input nil :output :stream :error nil)))))
    (unwind-protect
         (let ((stream (sb-ext:process-output p)))
           (loop while (= (read-sequence bytes stream) 4096)
                 until (reader-cancelled reader)
                 do (feed (reader-clock reader) (amp:unpack-f32le bytes block))
                    (setf (reader-streaming reader) t))
           (unless (reader-cancelled reader) (error "PipeWire stopped. Choose the input again.")))
      (sb-thread:with-mutex ((reader-lock reader))
        (setf (reader-process reader) nil))
      (when (sb-ext:process-alive-p p) (ignore-errors (sb-ext:process-kill p 15)))
      (sb-ext:process-wait p)
      (sb-ext:process-close p))))

;; A repeatable, silent test input. It goes through exactly the same FFT and
;; onset detector as the monitor, with no trigger metadata passed downstream.
(defun drum-sample (frame)
  (declare (type fixnum frame) (optimize (speed 3)))
  (let* ((seconds (/ (float (mod frame 80000) 1f0) 48000f0))
         (b (mod seconds (/ 5f0 9f0)))
         (off (mod (+ b (/ 5f0 18f0)) (/ 5f0 9f0))))
    (+ (* .76f0 (exp (* -19f0 b))
          (sin (* +tau+ (+ (* 56f0 b) (* 1.5f0 (- 1f0 (exp (* -60f0 b))))))))
       (* .12f0 (sin (* +tau+ 90f0 seconds)) (exp (* -9f0 off)))
       (* .105f0 (exp (* -49f0 off))
          (+ (sin (* +tau+ 6137f0 off)) (sin (* +tau+ 7471f0 off)))))))

(defun fill-loop (block start)
  (declare (type samples block) (type fixnum start))
  (dotimes (i +hop+ block)
    (let ((s (drum-sample (+ start i))))
      (setf (aref block (* i 2)) s (aref block (1+ (* i 2))) s))))

(defun run-loop (reader)
  (let ((block (floats 1024)) (origin (get-internal-real-time)))
    (loop for frame from 0 by +hop+ until (reader-cancelled reader)
          do (let ((clock (reader-clock reader)))
               (feed clock (fill-loop block (clock-position clock)))
               (setf (clock-position clock) (mod (+ (clock-position clock) +hop+) 80000)))
             (let* ((now (get-internal-real-time))
                    (due (+ origin (round (* (+ frame +hop+) internal-time-units-per-second) +rate+))))
               (cond ((< now due) (sleep (/ (float (- due now) 1f0) internal-time-units-per-second)))
                     ;; Skip wall time spent suspended instead of catching up for hours.
                     ((> (- now due) internal-time-units-per-second) (incf origin (- now due))))))))

(defun start-reader (source clock)
  (let ((reader (make-reader source clock)))
    (setf (reader-thread reader)
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (ecase source
                   (:loop (run-loop reader))
                   ((:firefox :output) (monitor-pipewire reader)))
               (error (c)
                 (unless (reader-cancelled reader)
                   (setf (reader-issue reader) (princ-to-string c))))))
           :name "Afterimage audio"))
    reader))

(defun stop-reader (reader)
  (when reader
    (sb-thread:with-mutex ((reader-lock reader))
      (setf (reader-cancelled reader) t)
      (let ((p (reader-process reader)))
        (when p (ignore-errors (sb-ext:process-kill p 15)))))
    ;; A bounded discovery command might still be finishing. It checks the
    ;; cancel flag under the lock before starting pw-cat.
    (sb-thread:join-thread (reader-thread reader) :timeout .08 :default nil)))
