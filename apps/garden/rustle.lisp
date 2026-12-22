;;;; Quiet stereo leaf friction. The same 1.42 s wind front as garden-gust.
(in-package #:generix.garden)

(defun rustle (snip seed winter &optional rain)
  "Render one finite stereo gesture in signed 16-bit little-endian PCM."
  (declare (type fixnum seed) (optimize (speed 3)))
  (let* ((rate 24000) (length (if snip 11760 (* 8 rate)))
         (samples (octets (* length 4)))
         (state (logior 1 (logand seed #x7fffffff))))
    (declare (type (unsigned-byte 31) state))
    (dotimes (ch 2 samples)
      (let ((low 0f0) (mid 0f0) (high 0f0) (gain 0f0) (drop 0f0)
            (x (if (zerop ch) .19 .80)))
        (dotimes (i length)
          (setf state (logand #x7fffffff (+ 12345 (* state 1103515245))))
          (let* ((white (- (/ (float state) 1073741824.0) 1.0))
                 (sec (/ (float i) rate))
                 (age (- sec (* x 1.42) .09)))
            (incf low (* .027 (- white low)))
            (incf mid (* .16 (- white mid)))
            (incf high (* .64 (- white high)))
            ;; Scattered drops briefly open the high band of the rustle.
            ;; Each side has its own pattern, under the same finite envelope.
            (when (and rain (not snip))
              (setf drop (if (> white .9989) .21 (* .987 drop))))
            (when (zerop (logand i 31))
              (setf gain
                    (if snip
                        (+ (* .53 (exp (* -78 sec)))
                           (if (< sec .053) 0.0 (* .73 (exp (* -61 (- sec .053)))))
                           (* .083 (sin (* 6.4 sec))))
                        (* (clamp (* .74 age) 0.0 1.0)
                           (clamp (* .27 (- 5.8 age)) 0.0 1.0)
                           (+ .76 (* .21 (sin (+ (* 4.7 age) (float (mod seed 6))))))))))
            (let* ((signal (+ (* (if snip .42 .18) (- mid low))
                              (* (cond (snip .26) (winter .008) (rain (+ .062 drop)) (t .041)) (- high mid))))
                   (v (round (* 18000 gain signal))) (j (+ (* i 4) (* ch 2))))
              (setf (aref samples j) (ldb (byte 8 0) v)
                    (aref samples (1+ j)) (ldb (byte 8 8) v)))))))))

(defstruct voice player thread stopped issue)

(defun hush (voice)
  (when voice
    (setf (voice-stopped voice) t)
    (let ((proc (voice-player voice)))
      (when (and proc (sb-ext:process-alive-p proc))
        (ignore-errors (sb-ext:process-kill proc 15))))))

(defun play-rustle (snip seed winter rain)
  ;; Synthesis, pipe writes and waits never run on the compositor thread.
  (let ((v (make-voice)))
    (setf (voice-thread v)
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (let* ((data (rustle snip seed winter rain))
                        (process (sb-ext:run-program "pw-play"
                                   '("--raw" "--rate=24000" "--channels=2" "--format=s16" "-")
                                   :search t :wait nil :input :stream :output nil :error nil)))
                   (setf (voice-player v) process)
                   (unwind-protect
                        (progn
                          (with-open-stream (in (sb-ext:process-input process))
                            (unless (voice-stopped v) (write-sequence data in)))
                          (sb-ext:process-wait process)
                          (unless (eql 0 (sb-ext:process-exit-code process))
                            (setf (voice-issue v) t)))
                     (setf (voice-player v) nil)
                     (sb-ext:process-close process)))
               (error () (setf (voice-issue v) t))))
           :name "Garden / leaves"))
    v))
