;;;; Masked application input. The public value, change callback, selection
;;;; and presentation always see bullets. OS authorization uses its own VT.
(in-package #:generix.ui)

(defclass ui-secret-input (ui-text-input)
  ((storage :reader secret-storage)
   (capacity :initarg :capacity :initform 128 :reader secret-capacity)
   (count :initform 0 :accessor secret-count)
   (masking :initform nil :accessor secret-masking-p))
  (:documentation "Masked single-line application input. Consume or clear before dismissal.
The optional :CAPACITY sets a fixed limit of 1 to 4096 characters (default 128).
This protects normal UI presentations, not code running inside the same Lisp image."))

(defun ui-secret-length (input)
  "Return the number of entered characters without copying the secret."
  (secret-count input))

(defun update-mask (input caret)
  (let ((masked (make-string (secret-count input) :initial-element #\Bullet)))
    (setf (secret-masking-p input) masked)
    (unwind-protect (setf (ui-value input) masked)
      (setf (secret-masking-p input) nil))
    (ui-text-set-caret input caret)
    masked))

(defun ui-clear-secret (input)
  "Erase the private buffer of INPUT, including unused space. Accept NIL for cleanup."
  (when input
    (fill (secret-storage input) #\Nul)
    (setf (secret-count input) 0)
    (update-mask input 0))
  nil)

(defun ui-take-secret (input)
  "Transfer INPUT to a mutable string and clear the widget. The caller must erase the copy."
  (if input
      (prog1 (subseq (secret-storage input) 0 (secret-count input))
        (ui-clear-secret input))
      ""))

(defmethod text-replace ((input ui-secret-input) replacement)
  ;; Move the tail inside a fixed buffer so a resize never abandons old bytes.
  (let* ((buf (secret-storage input))
         (a (min (text-anchor input) (text-cursor input)))
         (b (max (text-anchor input) (text-cursor input)))
         (tail (- (secret-count input) b))
         (amount (count-if #'graphic-char-p replacement))
         (end (+ a amount tail)))
    (when (> end (length buf)) (error "Secret exceeds ~D characters." (length buf)))
    (replace buf buf :start1 (+ a amount) :start2 b :end2 (+ b tail))
    (loop with i = a for c across replacement when (graphic-char-p c)
          do (setf (char buf i) c) (incf i))
    (fill buf #\Nul :start end)
    (setf (secret-count input) end)
    (update-mask input (+ a amount))))

(defmethod (setf ui-value) :around (value (input ui-secret-input))
  (if (and value (eq value (secret-masking-p input)))
      (call-next-method)
      (progn
        (check-type value string)
        (setf (text-cursor input) (secret-count input) (text-anchor input) 0)
        (text-replace input value))))

(defmethod initialize-instance :after ((input ui-secret-input) &key)
  (let ((n (secret-capacity input)))
    (check-type n (integer 1 4096))
    (setf (slot-value input 'storage) (make-string n :initial-element #\Nul))))

(defmethod initialize-instance :around ((input ui-secret-input) &rest args &key value &allow-other-keys)
  (apply #'call-next-method input :value "" args)
  (when (plusp (length value)) (setf (ui-value input) value))
  input)

(defmethod ui-handle-key ((input ui-secret-input) kc ks mods state)
  (cond ((and (= state 1) (logbitp 2 mods) (= ks #x75))
         (ui-clear-secret input) t)
        ;; Don't import clipboard text or let keyboard overflow raise an error.
        ((and (logbitp 2 mods) (= ks #x76)) t)
        ((and (keysym-character ks) (zerop (logand mods #x4c))
              (= (text-anchor input) (text-cursor input))
              (= (secret-count input) (length (secret-storage input)))) t)
        (t (call-next-method))))
