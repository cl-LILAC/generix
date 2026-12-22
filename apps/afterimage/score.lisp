;;;; Performance data is portable. A take stores the base faders only.
;;;; Envelopes, feedback, internal modulation and live cabling keep running.
(in-package #:generix.afterimage)

(defun scalar-p (u) (not (member (unit-op u) '(:audio :fft))))

(defstruct strip
  (label "Morph") (mode :hand) (hand 0.5f0 :type single-float)
  (pattern (make-array 8 :element-type 'single-float
                       :initial-contents '(0f0 .25f0 .5f0 .75f0 1f0 .75f0 .5f0 .25f0)) :type samples)
  targets (live 0.5f0 :type single-float))

(defstruct score
  a b
  (strips (vector (make-strip :mode :off :hand 0f0)
                  (make-strip :label "Macro 1") (make-strip :label "Macro 2")
                  (make-strip :label "Macro 3") (make-strip :label "Macro 4")))
  (bpm 108) (beats 8) trigger
  ;; Transport, routing editor and metering are deliberately not persisted.
  block (beat 0d0 :type double-float) (step 0) high-p last-tap)

(defun score-form (score)
  (when score
    (list :perform (copy-tree (score-a score)) (copy-tree (score-b score))
          (score-bpm score) (score-beats score) (score-trigger score)
          (loop for lane across (score-strips score) collect
            (list (strip-label lane) (strip-mode lane) (strip-hand lane)
                  (coerce (strip-pattern lane) 'list) (copy-tree (strip-targets lane)))))))

(defparameter *initial-score* (score-form (make-score)))

(defun written-score (score)
  (let ((data (score-form score)))
    (unless (equal data *initial-score*) data)))

(defun checked-score (data patch &optional remap)
  ;; When the canvas changes, keep matching assignments. Stale targets
  ;; have no route and are forgotten, even if a later patch reuses an ID.
  (if (null data) (make-score)
      (destructuring-bind (tag a b bpm beats trigger lanes) data
        (unless (and (eq tag :perform) (typep bpm '(integer 40 240))
                     (member beats '(1 2 4 8 16 32 64)) (= 5 (length lanes))
                     (or (null trigger) (valid-id-p trigger)))
          (error "Check the Perform clock and lanes"))
        (labels ((targets (pairs amount-p)
                   (unless (<= (length pairs) 56) (error "Too many Perform targets"))
                   (loop with used = nil for (key v) in pairs
                         for id = (or (cdr (assoc key remap)) key)
                         for m = (find id (patch-mappings patch) :key #'mapping-id)
                         do (unless (and (keywordp key) (not (member id used)))
                              (error "Check the performance assignment for ~A" key))
                            (push id used)
                         when m collect
                           (list id (if amount-p (number-in v -1 1)
                                        (float (clamp-to v (mapping-lo m) (mapping-hi m)) 1f0))))))
          (let* ((unit (and trigger (find-signal (patch-graph patch) trigger)))
                 (s (make-score :a (targets a nil) :b (targets b nil)
                                :bpm bpm :beats beats :trigger (and unit (scalar-p unit) trigger))))
            (loop for (label mode hand pattern targets) in lanes for i from 0
                  for track across (score-strips s) do
              (unless (and (stringp label) (<= 1 (length label) 14)
                           (every (lambda (c) (and (graphic-char-p c) (standard-char-p c))) label)
                           (or (member mode '(:hand :steps :sweep)) (and (zerop i) (eq mode :off)))
                           (= (length pattern) 8) (or (plusp i) (not targets)))
                (error "Check lane ~D on Perform" i))
              (setf (strip-label track) label (strip-mode track) mode
                    (strip-hand track) (number-in hand 0 1)
                    (strip-targets track) (targets targets t))
              (loop for n from 0 for v in pattern do
                (setf (aref (strip-pattern track) n) (number-in v 0 1))))
            s)))))

(defun inherit-clock (new old)
  (when (and old (eq (score-trigger old) (score-trigger new)))
    (setf (score-beat new) (score-beat old) (score-block new) (score-block old)
          (score-high-p new) (score-high-p old) (score-last-tap new) (score-last-tap old)))
  new)

(defun drive-score (score blocks signal)
  ;; The PCM clock keeps visual automation in time through a missed frame.
  ;; A selected pulse steps one beat per rising edge, with hysteresis.
  (let ((elapsed (- blocks (or (score-block score) blocks))))
    (setf (score-block score) blocks)
    (if (score-trigger score)
        (cond ((< signal .15f0) (setf (score-high-p score) nil))
              ((and (> signal .4f0) (not (score-high-p score)))
               (setf (score-high-p score) t)
               (incf (score-beat score) 1d0)))
        (incf (score-beat score) (/ (* (max 0 elapsed) +hop+ (score-bpm score)) (* 60d0 +rate+)))))
  (let* ((phase (mod (/ (score-beat score) (score-beats score)) 1d0))
         (step (min 7 (floor (* phase 8))))
         (sweep (float (* .5d0 (- 1d0 (cos (* 2 pi phase)))) 1f0)))
    (setf (score-step score) step)
    (loop for track across (score-strips score) do
      (setf (strip-live track)
            (case (strip-mode track)
              (:sweep sweep)
              (:steps (aref (strip-pattern track) step))
              (t (strip-hand track)))))))

(defun control-offset (score m)
  ;; A missing take falls back to the current knob. A signal and every
  ;; assigned macro are additive, with a single clamp at the shader input.
  (let* ((id (mapping-id m)) (strips (score-strips score)) (morph (aref strips 0))
         (base (mapping-base m))
         (delta (if (eq (strip-mode morph) :off) 0f0
                    (let ((a (or (second (assoc id (score-a score))) base))
                          (b (or (second (assoc id (score-b score))) base)))
                      (- (+ a (* (strip-live morph) (- b a))) base)))))
    (loop for i from 1 to 4 for lane = (aref strips i)
          for amount = (second (assoc id (strip-targets lane))) when amount do
            (incf delta (* amount (- (* 2f0 (strip-live lane)) 1f0) (- (mapping-hi m) (mapping-lo m)))))
    delta))

(defstruct conductor path score trigger counter (level 0f0 :type single-float) bindings)

(defun apply-score (conductor blocks)
  (let ((s (conductor-score conductor)))
    (drive-score s blocks (conductor-level conductor))
    (loop for (m . bias) in (conductor-bindings conductor) do
      (incf (cdr bias) (control-offset s m)))))
