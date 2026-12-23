;;;; Audio clock. One 512-frame hop, 75% overlap, one complex transform
;;;; for both channels. No coefficient or sample storage is built on a hop.
(defpackage #:generix.afterimage
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:ed #:generix.editor) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wm #:generix.tier1)
                    (#:amp #:generix.lispamp) (#:json #:generix.json))
  (:export #:afterimage #:afterimage-app #:open-afterimage #:afterimage-package-version
           #:afterimage-package-self-check #:compile-graph #:process-block #:signal-value
           #:instrument-library #:instrument-snapshot #:open-instrument-editor
           #:instrument-editor-valid-p #:instrument-editor-targets #:instrument-editor-canvas
           #:reveal-instrument-editor #:detach-instrument-editor
           #:live-targets #:live-target-valid-p #:live-target-level #:drive-live-target #:release-live-target #:reveal-live-target
           #:post-event #:send-image #:define-visual-module #:corona-graph #:running-graph #:signal-nodes #:find-signal))
(in-package #:generix.afterimage)

(defconstant +hop+ 512)
(defconstant +rate+ 48000)
(defconstant +size+ 2048)
(defconstant +dt+ (/ 512f0 48000f0))
;; The sealed package worker reads sources with *READ-EVAL* disabled.
(defconstant +onset-gain+ (- 1f0 (exp (* -3f0 +dt+))))
(defconstant +onset-decay+ (exp (* -12f0 +dt+)))
(defconstant +tau+ (float (* 2 pi) 1f0))
(deftype samples () '(simple-array single-float (*)))
(defun floats (size) (make-array size :element-type 'single-float :initial-element 0f0))

(defstruct (spectrum (:constructor %spectrum))
  (history (floats 4096) :type samples)
  (re (floats 2048) :type samples) (im (floats 2048) :type samples)
  (bins (floats 1024) :type samples)
  (hann (floats 2048) :type samples)
  (cosine (floats 1024) :type samples) (sine (floats 1024) :type samples)
  (order (make-array 2048 :element-type '(unsigned-byte 16))
         :type (simple-array (unsigned-byte 16) (*))))

(defun make-spectrum ()
  (let ((s (%spectrum)))
    (dotimes (i +size+ s)
      (let ((angle (/ (* 2 pi i) +size+)))
        (setf (aref (spectrum-order s) i)
              (loop for b below 11 sum (ash (ldb (byte 1 b) i) (- 10 b)))
              (aref (spectrum-hann s) i) (float (- .5d0 (* .5d0 (cos angle))) 1f0))
        (when (< i 1024)
          (setf (aref (spectrum-cosine s) i) (float (cos angle) 1f0)
                (aref (spectrum-sine s) i) (float (- (sin angle)) 1f0)))))))

(defun analyze (s block)
  (declare (type spectrum s) (type samples block) (optimize (speed 3) (safety 1)))
  (let ((buffer (spectrum-history s)) (re (spectrum-re s)) (im (spectrum-im s))
        (bins (spectrum-bins s)))
    (replace buffer buffer :start2 1024)
    (dotimes (i 1024)
      (setf (aref buffer (+ 3072 i)) (min 1f0 (max -1f0 (aref block i)))))
    (dotimes (i +size+)
      (let ((j (aref (spectrum-order s) i)) (w (aref (spectrum-hann s) i)))
        (setf (aref re j) (* w (aref buffer (* 2 i)))
              (aref im j) (* w (aref buffer (1+ (* 2 i)))))))
    (loop for half fixnum = 1 then (* 2 half)
          for stride fixnum = (truncate 1024 half) while (< half +size+)
          do (loop for start fixnum from 0 below +size+ by (* 2 half)
                   do (dotimes (j half)
                        (let* ((a (+ start j)) (b (+ a half)) (k (* j stride))
                               (c (aref (spectrum-cosine s) k)) (sn (aref (spectrum-sine s) k))
                               (x (- (* c (aref re b)) (* sn (aref im b))))
                               (y (+ (* sn (aref re b)) (* c (aref im b)))))
                          (setf (aref re b) (- (aref re a) x)
                                (aref im b) (- (aref im a) y))
                          (incf (aref re a) x) (incf (aref im a) y)))))
    ;; The mirror pair sums the two channels' powers, even in antiphase.
    ;; Hann window power gain = 3/8. Average over the two channels.
    (loop for i fixnum from 1 below 1024 for j fixnum = (- +size+ i)
          do (setf (aref bins i)
                   (* (/ 1f0 (* .75f0 +size+ +size+))
                      (+ (* (aref re i) (aref re i)) (* (aref im i) (aref im i))
                         (* (aref re j) (aref re j)) (* (aref im j) (aref im j))))))))

(defun corona-graph ()
  "Return a fresh patch in dependency order. Times are seconds and frequencies are Hz."
  (copy-tree '((:audio :input)
               (:fft :spectrum :input)
               (:band :bass :spectrum 35 190 3.0)
               (:band :high :spectrum 4200 10000 12.0)
               (:onset :kick :bass 0.08 4.6)
               (:envelope :punch :kick 0.004 0.36)
               (:sine :wave 0.14)
               (:scale :bend :wave 0.66 0.06))))

(defstruct (unit (:constructor unit (id op)))
  id op left right
  (lo 0 :type fixnum) (hi 0 :type fixnum)
  (a 0f0 :type single-float) (b 0f0 :type single-float)
  (memory 0f0 :type single-float) (value 0f0 :type single-float))
(defstruct (graph (:constructor %graph (nodes forms fft)))
  (nodes #() :type simple-vector) forms fft)

(defstruct (ensemble (:include graph)) (parts #() :type simple-vector))

(defun signal-nodes (graph)
  "Return the signal graph's live objects in processing order for inspection."
  (graph-nodes graph))

(defun find-signal (graph id)
  "Find a live node by its keyword ID, or return NIL."
  (find id (graph-nodes graph) :key #'unit-id))

(defun signal-value (graph id)
  "Return the current scalar value of the named node."
  (let ((node (find-signal graph id)))
    (unless (and node (not (member (unit-op node) '(:audio :fft))))
      (error "~S is not a scalar signal" id))
    (unit-value node)))

(defun number-in (value lo hi)
  (unless (and (realp value) (<= lo value hi))
    (error "Expected a number between ~A and ~A, got ~S" lo hi value))
  (float value 1f0))

(defun factor (seconds)
  (exp (/ (- +dt+) (number-in seconds .001 60))))

(defun valid-id-p (id)
  (and (keywordp id) (<= 1 (length (symbol-name id)) 24)
       (every (lambda (c) (or (alphanumericp c) (find c "-_"))) (symbol-name id))))

;;;; Ordinary units stay compact. Patched parameters are resolved to
;;;; direct unit references once, before installing a graph on the clock.
(defstruct (adjustable (:include unit)) modulation)
(defstruct (delay-line (:include adjustable))
  (ring (floats 256) :type samples)
  (cursor 0 :type fixnum))
(defstruct modulator
  (slot 0 :type fixnum) (source nil :type (or unit null))
  (base 0f0 :type single-float) (depth 0f0 :type single-float)
  (low 0f0 :type single-float) (high 1f0 :type single-float))

(defun modulated-p (value)
  (and (consp value) (eq :mod (car value))))

(defun param-base (value)
  (if (modulated-p value) (second value) value))

(defun mod-values (op slot)
  (case op
    (:sine (values 0 40))
    (:band (if (= slot 5) (values 0 1000) (values 0 24000)))
    ((:smooth :envelope) (values .001 60))
    (:onset (values 0 (if (= slot 3) 1 100)))
    (:mix (values 0 1))
    (:delay (values 0 2.7))
    (t (values -1000 1000))))

(defun unit-for-form (id op args)
  (cond ((eq op :delay) (make-delay-line :id id :op op))
        ((some #'modulated-p args) (make-adjustable :id id :op op))
        (t (unit id op))))

(defun wire-parameters (u arguments seen)
  (loop for entry in arguments for slot from 2 when (modulated-p entry) do
    (destructuring-bind (tag base source depth) entry
      (declare (ignore tag))
      (let ((src (find source seen :key #'unit-id)))
        (unless (and src (not (member (unit-op src) '(:audio :fft))))
          (error "A parameter on ~A needs an earlier scalar signal, got ~S" (unit-id u) source))
        (multiple-value-bind (lo hi) (mod-values (unit-op u) slot)
          (push (make-modulator :slot slot :base (number-in base lo hi) :source src
                                :depth (number-in depth -100000 100000)
                                :low (float lo 1f0) :high (float hi 1f0))
                (adjustable-modulation u)))))))

(defun apply-parameters (u)
  (declare (type adjustable u) (optimize (speed 3)))
  (dolist (m (adjustable-modulation u))
    (let* ((slot (modulator-slot m))
           (raw (+ (modulator-base m) (* (modulator-depth m) (unit-value (modulator-source m)))))
           (v (max (modulator-low m) (min (modulator-high m) raw))))
      (declare (single-float raw v))
      (case (unit-op u)
        (:sine (setf (unit-a u) (* +dt+ v)))
        (:band
         (case slot
           (3 (setf (unit-lo u) (max 1 (ceiling (* v +size+) +rate+))))
           (4 (setf (unit-hi u) (min 1024 (ceiling (* v +size+) +rate+))))
           (5 (setf (unit-a u) v))))
        (:smooth (setf (unit-a u) (exp (/ (- +dt+) v)) (unit-b u) (unit-a u)))
        (:envelope (if (= slot 3) (setf (unit-a u) (exp (/ (- +dt+) v)))
                       (setf (unit-b u) (exp (/ (- +dt+) v)))))
        (:offset (setf (unit-b u) v))
        ((:onset :scale :clamp) (if (= slot 3) (setf (unit-a u) v) (setf (unit-b u) v)))
        (otherwise (setf (unit-a u) v))))))

(defun read-delay (u)
  (declare (type delay-line u) (optimize (speed 3)))
  (let ((hops (max 1 (min 255 (round (unit-a u) +dt+)))))
    (setf (unit-value u) (aref (delay-line-ring u) (logand 255 (- (delay-line-cursor u) hops))))))

(defun write-delay (u)
  (declare (type delay-line u) (optimize (speed 3)))
  (setf (aref (delay-line-ring u) (delay-line-cursor u)) (unit-value (unit-left u))
        (delay-line-cursor u) (logand 255 (1+ (delay-line-cursor u)))))


(defun link-units (forms)
  ;; Validation and coefficient calculation also serve the canvas slider.
  ;; Scrubbing a parameter does not require building an FFT plan.
  (unless (and (listp forms) (<= (length forms) 64)) (error "Supply at most 64 nodes"))
  (let ((seen nil) (fft nil) (delayed nil))
    (dolist (form forms)
      (destructuring-bind (op id &rest args) form
        (unless (and (valid-id-p id) (not (find id seen :key #'unit-id)))
          (error "Invalid or repeated signal name ~S" id))
        (let ((u (unit-for-form id op args)))
          (when (adjustable-p u)
            (wire-parameters u args seen)
            (setf args (mapcar #'param-base args)))
          (labels ((take () (unless args (error "Missing input for ~S" id)) (pop args))
                   (param (&optional (low -1000) (high 1000)) (number-in (take) low high))
                   (link (&optional type)
                     (let* ((key (take)) (src (find key seen :key #'unit-id)))
                       (unless (and src (if type (eq type (unit-op src))
                                            (not (member (unit-op src) '(:audio :fft)))))
                         (error "~S needs an earlier ~A input, got ~S" id (or type "scalar") key))
                       src)))
            (case op
              ((:audio :hit :note :gate :cv))
              (:fft (setf (unit-left u) (link :audio) fft t))
              (:band
               (setf (unit-left u) (link :fft))
               (let ((lo (param 0 24000)) (hi (param 0 24000)))
                 (setf (unit-lo u) (max 1 (ceiling (* lo +size+) +rate+))
                       (unit-hi u) (ceiling (* hi +size+) +rate+)
                       (unit-a u) (param 0 1000))
                 (unless (< (unit-lo u) (unit-hi u)) (error "No FFT bins in ~S" id))))
              (:delay
               (push (cons u (take)) delayed)
               (setf (unit-a u) (param 0 2.7)))
              (:constant (setf (unit-a u) (param)))
              (:sine (setf (unit-a u) (* +dt+ (param 0 40))))
              (otherwise
               (setf (unit-left u) (link))
               (case op
                 (:onset (setf (unit-a u) (param 0 1) (unit-b u) (param 0 100)))
                 (:envelope (setf (unit-a u) (factor (take)) (unit-b u) (factor (take))))
                 (:smooth (setf (unit-a u) (factor (take)) (unit-b u) (unit-a u)))
                 (:offset (setf (unit-a u) 1f0 (unit-b u) (param)))
                 (:scale (setf (unit-a u) (param) (unit-b u) (param)))
                 (:clamp (setf (unit-a u) (param) (unit-b u) (param))
                         (when (> (unit-a u) (unit-b u)) (error "Reversed limits in ~S" id)))
                 (:mix (setf (unit-right u) (link) (unit-a u) (param 0 1)))
                 (t (error "Unknown operation ~S" op)))))
            (when args (error "Extra parameters for ~S" id))
            (push u seen)))))
    ;; The time-delayed edge is the only forward reference in the language.
    ;; Its input is sampled after all current values have been produced.
    (loop for (u . key) in delayed for src = (find key seen :key #'unit-id) do
      (unless (and src (not (member (unit-op src) '(:audio :fft))))
        (error "Delay ~A needs a scalar input" (unit-id u)))
      (setf (unit-left u) src))
    (values (coerce (nreverse seen) 'vector) fft)))

(defun compile-graph (forms)
  "Validate and link a list of (operation id inputs... parameters...) forms.
A parameter can be (:MOD base earlier-signal depth). A :DELAY reads
its scalar input at the end of each hop, permitting a feedback loop.
Other inputs must refer to earlier nodes. The result owns its DSP state."
  (multiple-value-bind (nodes fft) (link-units forms)
    (%graph nodes (copy-tree forms) (when fft (make-spectrum)))))

(defun step-unit (u fft)
  (declare (type unit u) (optimize (speed 3)))
  (let* ((op (unit-op u)) (a (unit-a u)) (b (unit-b u))
         (x (if (unit-left u) (unit-value (unit-left u)) 0f0))
         (v (unit-value u)) (state (unit-memory u)))
    (setf (unit-value u)
          (case op
            (:delay (read-delay u))
            ((:audio :fft) 0f0)
            ((:constant :note :gate :cv) a)
            (:hit
             ;; Keep a one-shot visible for a short time after its arrival.
             ;; The next event retriggers even if a previous one is decaying.
             (setf (unit-a u) 0f0)
             (cond ((plusp a) a) ((< v 1f-6) 0f0) (t (* v +onset-decay+))))
            (:band
             (let ((bins (spectrum-bins fft)) (power 0f0))
               (declare (single-float power))
               (loop for i fixnum from (unit-lo u) below (unit-hi u)
                     do (incf power (aref bins i)))
               (min 1f0 (* a (sqrt power)))))
            (:onset
             (let ((delta (- x state)))
               (setf (unit-memory u) (+ state (* +onset-gain+ delta)))
               (max (* +onset-decay+ v)
                    (if (> delta a) (min 1f0 (* b (- delta a))) 0f0))))
            ((:envelope :smooth) (+ x (* (if (> x v) a b) (- v x))))
            (:sine
             (let ((next (+ a state)))
               (setf (unit-memory u) (if (>= next 1f0) (- next 1f0) next))
               (+ .5f0 (* .5f0 (sin (* +tau+ state))))))
            ((:scale :offset) (min 1000f0 (max -1000f0 (+ b (* a x)))))
            (:clamp (min b (max a x)))
            (:mix (+ x (* a (- (unit-value (unit-right u)) x))))))))

(defun process-block (graph stereo)
  "Advance GRAPH by 512 interleaved pairs of 48 kHz single-float samples."
  (declare (type graph graph) (type samples stereo))
  (unless (= (length stereo) 1024) (error "Expected 512 stereo frames"))
  (when (graph-fft graph) (analyze (graph-fft graph) stereo))
  (loop for u across (graph-nodes graph) do
    (when (adjustable-p u) (apply-parameters u))
    (step-unit u (graph-fft graph)))
  (loop for u across (graph-nodes graph) when (delay-line-p u) do (write-delay u))
  (when (ensemble-p graph)
    (loop for part across (ensemble-parts graph) do (process-block part stereo)))
  graph)
