;;;; The compositor posts at most one pending cue. Device discovery, synthesis,
;;;; file I/O and waiting for the player all belong to the playback thread.
(defpackage #:generix.sound
  (:use #:cl #:generix.protocol)
  (:export #:play-ui-sound #:synthesize-ui-sound-wav #:ui-sound-enabled-p
           #:list-ui-sounds #:*sound-player-command*))
(in-package #:generix.sound)

(define-setting :ui-sounds boolean t "Enable subtle procedural retro-UNIX tactile clicks and chimes.")

(defparameter *cues*
  '((:click 22 560 :triangle) (:rocker 28 520 :switch)
    (:shade 25 700 :up) (:unshade 25 460 :triangle)
    (:open 30 640 :chime) (:close 30 380 :thud)
    (:swap 32 420 :double) (:eval 35 780 :chime) (:toast 40 680 :sine)
    (:boot 260 330 :triad)))
(defun list-ui-sounds () (mapcar #'car *cues*))
(defun ui-sound-enabled-p ()
  (and (boundp 'generix.settings:*auto-save-config-p*)
       (symbol-value 'generix.settings:*auto-save-config-p*)
       (setting-value :ui-sounds)))

(defun wav-integer (bytes offset length value)
  (dotimes (i length) (setf (aref bytes (+ offset i)) (ldb (byte 8 (* i 8)) value))))
(defun wav-tag (bytes offset text)
  (loop for ch across text for i from offset do (setf (aref bytes i) (char-code ch))))

(defun cue-sample (shape hz time duration)
  (let ((t0 time) (span duration))
    (case shape
      (:triad
       (let* ((step (/ duration 3)) (note (min 2 (floor time step))))
         (setf t0 (- time (* step note)) span step hz (aref #(330 440 660) note))))
      (:double
       (setf span (/ duration 2))
       (when (>= time span) (setf t0 (- time span) hz 580))))
    (let* ((u (/ t0 span))
           (cycles (* t0 hz (case shape (:up (+ 1d0 (* .12d0 u)))
                                       (:thud (- 1d0 (* .12d0 u))) (t 1d0))))
           (phase (* 2 pi cycles))
           (wave (case shape
                   (:triangle (- 1d0 (* 4d0 (abs (- (mod cycles 1d0) .5d0)))))
                   (:switch (+ (* .8d0 (sin phase)) (* .2d0 (sin (* 2.7d0 phase)))))
                   (:chime (+ (* .89d0 (sin phase)) (* .11d0 (sin (* 2 phase)))))
                   (t (sin phase))))
           (envelope (* (min 1d0 (/ t0 .0015d0)) (exp (* -3.8d0 u))
                        (min 1d0 (/ (- span t0) .003d0)))))
      (round (* 5800 wave envelope)))))

(defun make-wav (cue)
  (destructuring-bind (kind ms hz shape) cue
    (declare (ignore kind))
    (let* ((rate 44100) (samples (round (* ms rate) 1000)) (size (* 2 samples))
           (wav (make-array (+ 44 size) :element-type '(unsigned-byte 8))))
      (wav-tag wav 0 "RIFF") (wav-integer wav 4 4 (+ 36 size))
      (wav-tag wav 8 "WAVEfmt ") (wav-integer wav 16 4 16)
      (wav-integer wav 20 2 1) (wav-integer wav 22 2 1)
      (wav-integer wav 24 4 rate) (wav-integer wav 28 4 (* rate 2))
      (wav-integer wav 32 2 2) (wav-integer wav 34 2 16)
      (wav-tag wav 36 "data") (wav-integer wav 40 4 size)
      (dotimes (i samples wav)
        (wav-integer wav (+ 44 (* i 2)) 2
                     (cue-sample shape hz (/ i 44100d0) (/ samples 44100d0)))))))

(defvar *waves* (make-hash-table))
(defvar *wave-lock* (sb-thread:make-mutex :name "Generix WAV cache"))
(defun synthesize-ui-sound-wav (kind)
  "Return a shared read-only 16-bit PCM WAV byte vector, or NIL for an unknown cue."
  (let ((cue (assoc kind *cues*)))
    (when cue
      (sb-thread:with-mutex (*wave-lock*)
        (or (gethash kind *waves*) (setf (gethash kind *waves*) (make-wav cue)))))))

(defvar *sound-player-command* :auto
  "Executable string or argv prefix to play a WAV file. :AUTO probes PATH once. NIL mutes playback.")
(defvar *detected-player* :unprobed)
(defun playback-command (choice)
  (cond ((eq choice :auto)
         (when (eq *detected-player* :unprobed)
           (setf *detected-player*
                 (loop for player in '("pw-play" "paplay" "aplay")
                       for path = (find-executable-in-path player) when path return (list path))))
         *detected-player*)
        ((stringp choice) (list choice))
        (t choice)))

(defvar *play-lock* (sb-thread:make-mutex :name "Generix UI playback"))
(defvar *wake* (sb-thread:make-waitqueue))
(defvar *worker* nil)
(defvar *pending-kind* nil)
(defvar *pending-player* nil)
(defvar *last-request* nil)

(defun playback-loop ()
  (loop
    (multiple-value-bind (kind choice)
        (sb-thread:with-mutex (*play-lock*)
          (loop until *pending-kind* do (sb-thread:condition-wait *wake* *play-lock*))
          (values (shiftf *pending-kind* nil) *pending-player*))
      (handler-case
          (let ((cmd (playback-command choice)))
            (when cmd
              (uiop:with-temporary-file (:stream out :pathname path :type "wav"
                                         :direction :output :element-type '(unsigned-byte 8))
                (write-sequence (synthesize-ui-sound-wav kind) out)
                :close-stream
                (uiop:run-program (append cmd (list (namestring path))) :ignore-error-status t))))
        (error () nil)))))

(defun play-ui-sound (kind)
  "Post a tactile cue without waiting for an audio device or a busy playback worker."
  (when (and (ui-sound-enabled-p) *sound-player-command* (assoc kind *cues*))
    (sb-thread:with-mutex (*play-lock* :wait-p nil)
      (let ((now (get-internal-real-time)))
        (when (or (null *last-request*)
                  (>= (- now *last-request*) (ceiling (* 30 internal-time-units-per-second) 1000)))
          (unless (and *worker* (sb-thread:thread-alive-p *worker*))
            (setf *worker* (sb-thread:make-thread #'playback-loop :name "Generix UI sound")))
          (setf *pending-kind* kind *pending-player* *sound-player-command* *last-request* now)
          (sb-thread:condition-notify *wake*)
          t)))))
