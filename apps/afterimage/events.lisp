;;;; Triggers arrive from a Lisp producer. Resolve windows on the UI thread
;;;; first, then post directly to the target app at audio block boundaries.
(in-package #:generix.afterimage)

(defun target-app (target)
  (let ((app (cond ((typep target 'afterimage-app) target)
                   (target (win:native-window-app target))
                   (session:*active-session*
                    (loop for win in (session:session-native-windows session:*active-session*)
                          for candidate = (win:native-window-app win)
                          when (and (typep candidate 'afterimage-app) (not (closed-p candidate)))
                            return candidate)))))
    (unless (and (typep app 'afterimage-app) (not (closed-p app)))
      (error "Open an Afterimage window first."))
    app))

(defun post-event (target kind &optional (value 1f0))
  "Post a normalized VALUE from 0 to 1 to all matching modules in TARGET and its instruments.
:HIT triggers a short decay. :NOTE, :GATE and :CV hold their value until changed.
Pass a live Afterimage app from a producer thread. On the UI thread a window or
NIL (most recent workspace) is also accepted. Return the number of receivers."
  (check-type kind (member :hit :gate :note :cv))
  (let* ((clock (audio-clock (target-app target))) (v (number-in value 0 1)) (count 0))
    (labels ((post (graph)
               (loop for u across (graph-nodes graph)
                     when (eq kind (unit-op u)) do
                       (setf (unit-a u) v)
                       (incf count))
               (when (ensemble-p graph)
                 (loop for child across (ensemble-parts graph) do (post child)))))
      (sb-thread:with-mutex ((clock-lock clock))
        (post (clock-graph clock))
        (when (and (eq kind :hit) (plusp v) (performance-clock-p clock))
          (dolist (counter (performance-clock-counters clock))
            (when (eq :hit (unit-op (pulse-counter-unit counter)))
              (setf (pulse-counter-high-p counter) nil))))))
    count))
