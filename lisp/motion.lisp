;;;; The motion engine: short eased animations of one number each, for chrome
;;;; that slides, fades or springs into place.
;;;;
;;;; A caller names an animation with a key, starts it toward a target and reads
;;;; its value while painting. The host calls MOTION-STEP-ALL once per frame and
;;;; paints again for as long as it returns true.
;;;;
;;;; Every animation lives in one of sixteen slots made when this file loads, and
;;;; all the arithmetic is on single floats and fixnums. Starting, retargeting,
;;;; stepping and reading therefore allocate nothing.
;;;;
;;;; The engine belongs to the UI thread. It takes no lock.

(defpackage #:generix.motion
  (:use #:cl #:generix.protocol)
  (:export
   #:motion-start
   #:motion-value
   #:motion-target
   #:motion-active-p
   #:motion-any-active-p
   #:motion-step-all
   #:motion-cancel
   #:motion-clear-all
   #:motion-eval-curve
   #:motion-profile-duration
   #:*motion-now-fn*))

(in-package #:generix.motion)

(define-setting :ui-motion-profile (member :spring :snappy :smooth :instant) :spring
  "How chrome moves: :spring overshoots a little and settles, :snappy and :smooth ease out, :instant does not animate.")

;;; ---------------------------------------------------------------------------
;;; 1. Curves
;;; ---------------------------------------------------------------------------

;; The spring is an ease-out-back: 1 + (c+1)(u-1)^3 + c(u-1)^2. It crosses 1 once,
;; peaks at 1 + 4c^3 / 27(c+1)^2 and comes back to exactly 1 with no slope, so it
;; never rings. This tension gives a peak of 1.04. Below it is written with
;; r = 1-u as 1 + r^2 (cu - r), which is exactly 0 at u = 0 and 1 at u = 1.
(defconstant +spring-tension+ 1.04f0)

(declaim (ftype (function (t t) (values single-float &optional)) motion-eval-curve))
(defun motion-eval-curve (u profile)
  "The eased progress of PROFILE at the fraction U of its duration. U is clamped
to 0..1. The result starts at 0 and ends at exactly 1; only :SPRING exceeds 1 on
the way."
  (let* ((u (max 0f0 (min 1f0 (float u 1f0))))
         (rest (- 1f0 u)))
    (declare (type single-float u rest))
    (case profile
      (:instant 1f0)
      (:smooth (- 1f0 (* rest rest rest rest rest)))
      (:spring (+ 1f0 (* rest rest (- (* +spring-tension+ u) rest))))
      ;; :SNAPPY, and any profile this version does not know.
      (t (- 1f0 (* rest rest rest))))))

(declaim (ftype (function (t) (values fixnum &optional)) motion-profile-duration))
(defun motion-profile-duration (profile)
  "The default length of an animation with PROFILE, in milliseconds."
  (case profile (:instant 0) (:smooth 190) (:spring 220) (t 135)))

;;; ---------------------------------------------------------------------------
;;; 2. The clock and the slot pool
;;; ---------------------------------------------------------------------------

(defconstant +ticks-per-ms+ (max 1 (floor internal-time-units-per-second 1000)))

(defun motion-clock-ms ()
  "Milliseconds on the monotonic clock of the Lisp image."
  (values (truncate (get-internal-real-time) +ticks-per-ms+)))

(defvar *motion-now-fn* 'motion-clock-ms
  "A function of no arguments that returns the current time in whole
milliseconds. Bind it to a counter to step animations by hand, as the tests do.")

(declaim (inline now-ms))
(defun now-ms ()
  (let ((now (funcall *motion-now-fn*)))
    (if (typep now 'fixnum) now (values (floor now)))))

(defconstant +pool-size+ 64)

(defstruct (motion-slot (:constructor %make-motion-slot))
  (key nil)                              ; NIL marks a free slot
  (active nil :type boolean)             ; still moving; a settled slot keeps its value
  (profile :spring :type symbol)
  (from 0f0 :type single-float)
  (to 0f0 :type single-float)
  (value 0f0 :type single-float)
  (start 0 :type fixnum)                 ; milliseconds
  (duration 0 :type fixnum)
  (stamp 0 :type fixnum))                ; order of last use, for reuse

(declaim (type simple-vector *pool*))
(defvar *pool*
  (let ((pool (make-array +pool-size+)))
    (dotimes (i +pool-size+ pool) (setf (svref pool i) (%make-motion-slot)))))

(declaim (type fixnum *stamp*))
(defvar *stamp* 0)

(defun find-slot (key)
  (when key
    (let ((pool *pool*))
      (dotimes (i +pool-size+ nil)
        (let ((slot (svref pool i)))
          (when (eql key (motion-slot-key slot)) (return slot)))))))

(defun claim-slot ()
  "A slot for a new key: a free one, else the settled one used longest ago, else
the moving one nearest its end, which is cut short."
  (let ((pool *pool*) (settled nil) (moving nil))
    (dotimes (i +pool-size+)
      (let ((slot (svref pool i)))
        (cond ((null (motion-slot-key slot)) (return-from claim-slot slot))
              ((motion-slot-active slot)
               (when (or (null moving)
                         (< (+ (motion-slot-start slot) (motion-slot-duration slot))
                            (+ (motion-slot-start moving) (motion-slot-duration moving))))
                 (setf moving slot)))
              ((or (null settled) (< (motion-slot-stamp slot) (motion-slot-stamp settled)))
               (setf settled slot)))))
    (or settled moving)))

(defun advance-slot (slot now)
  "Bring a moving SLOT up to the time NOW. Returns true while it is still moving."
  (declare (type motion-slot slot) (type fixnum now))
  (let ((elapsed (- now (motion-slot-start slot))) (duration (motion-slot-duration slot)))
    (declare (type fixnum elapsed duration))
    (cond ((or (>= elapsed duration) (<= duration 0))
           (setf (motion-slot-value slot) (motion-slot-to slot)
                 (motion-slot-active slot) nil)
           nil)
          (t
           (let ((from (motion-slot-from slot)))
             (setf (motion-slot-value slot)
                   (+ from (* (- (motion-slot-to slot) from)
                              (motion-eval-curve (/ (float (max 0 elapsed) 1f0) (float duration 1f0))
                                                 (motion-slot-profile slot))))))
           t))))

;;; ---------------------------------------------------------------------------
;;; 3. The public interface
;;; ---------------------------------------------------------------------------

(defun motion-start (key from to &key profile duration-ms)
  "Animate the value named KEY from FROM to TO and return its value now.

KEY is any object but NIL, compared with EQL. When KEY is already moving, FROM is
ignored and the animation turns toward TO from wherever it has got to, so a
target that changes in mid-flight never makes the value jump.

PROFILE is :SPRING, :SNAPPY, :SMOOTH or :INSTANT and defaults to the setting
:UI-MOTION-PROFILE. DURATION-MS defaults to the profile's own length."
  (when (null key) (return-from motion-start (float to 1f0)))
  (let* ((now (now-ms))
         (profile (or profile (setting-value :ui-motion-profile)))
         (duration (if duration-ms (max 0 (values (floor duration-ms))) (motion-profile-duration profile)))
         (to (float to 1f0))
         (slot (find-slot key))
         (origin (cond ((null slot) (float from 1f0))
                       ((motion-slot-active slot) (advance-slot slot now) (motion-slot-value slot))
                       (t (float from 1f0)))))
    (declare (type fixnum now duration) (type single-float to origin))
    (unless slot
      (setf slot (claim-slot)
            (motion-slot-key slot) key))
    (setf *stamp* (if (< *stamp* most-positive-fixnum) (1+ *stamp*) 0))
    (let ((moving (and (plusp duration) (not (eq profile :instant)) (/= origin to))))
      (setf (motion-slot-profile slot) profile
            (motion-slot-from slot) origin
            (motion-slot-to slot) to
            (motion-slot-value slot) (if moving origin to)
            (motion-slot-start slot) now
            (motion-slot-duration slot) duration
            (motion-slot-stamp slot) *stamp*
            (motion-slot-active slot) moving))
    (motion-slot-value slot)))

(declaim (ftype (function (t &optional t) (values single-float &optional)) motion-value motion-target))
(defun motion-value (key &optional (default 0f0))
  "The value of KEY as of the last MOTION-STEP-ALL, or DEFAULT when KEY has
never been started or its slot has been given to another key."
  (let ((slot (find-slot key)))
    (if slot (motion-slot-value slot) (float default 1f0))))

(defun motion-target (key &optional (default 0f0))
  "The value KEY is moving to or has reached, or DEFAULT when KEY is unknown."
  (let ((slot (find-slot key)))
    (if slot (motion-slot-to slot) (float default 1f0))))

(defun motion-active-p (key)
  "True while KEY is still moving."
  (let ((slot (find-slot key)))
    (and slot (motion-slot-active slot))))

(defun motion-any-active-p ()
  "True while any animation is still moving, so another frame is wanted."
  (let ((pool *pool*))
    (dotimes (i +pool-size+ nil)
      (when (motion-slot-active (svref pool i)) (return t)))))

(defun motion-step-all (&optional now)
  "Bring every moving animation up to the time NOW, by default the present.
Returns true while any is still moving. An animation that reaches its end takes
exactly its target value and stays readable."
  (let ((pool *pool*) (now (if now (values (floor now)) (now-ms))) (moving nil))
    (declare (type fixnum now))
    (dotimes (i +pool-size+ moving)
      (let ((slot (svref pool i)))
        (when (and (motion-slot-active slot) (advance-slot slot now))
          (setf moving t))))))

(defun release-slot (slot)
  (setf (motion-slot-key slot) nil
        (motion-slot-active slot) nil))

(defun motion-cancel (key &key finish)
  "Forget the animation named KEY. With FINISH, it is first set to its target and
stays readable. Returns true when there was one."
  (let ((slot (find-slot key)))
    (when slot
      (if finish
          (setf (motion-slot-value slot) (motion-slot-to slot)
                (motion-slot-active slot) nil)
          (release-slot slot))
      t)))

(defun motion-clear-all ()
  "Forget every animation."
  (let ((pool *pool*))
    (dotimes (i +pool-size+ nil) (release-slot (svref pool i)))))
