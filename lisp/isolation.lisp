(in-package #:generix.isolation)

(defvar *fault-observer* nil
  "Optional callback (LAMBDA (HOOK CONDITION)) notified when a guarded hook trips.")

(defstruct (guarded-hook (:constructor %make-guarded-hook))
  (name nil :type symbol)
  (active-fn 'identity :type (or symbol function))
  (fallback-fn 'identity :type (or symbol function))
  (last-good-fn 'identity :type (or symbol function))
  (max-budget-ns 4000000 :type (unsigned-byte 64))
  (fault-count 0 :type fixnum)
  (tripped-p nil :type boolean)
  (last-condition nil)
  (last-condition-type nil :type symbol)
  (last-condition-message "" :type simple-string)
  (last-fault-time-ns 0 :type (unsigned-byte 64)))

(defun make-guarded-hook (name fallback-fn &key (max-budget-ns 4000000))
  "Create a guarded hook with FALLBACK-FN (symbol or function) as initial active and safe fallback.
Symbol-backed hooks automatically pick up live (DEFUN ...) redefinitions on the next frame."
  (check-type name symbol)
  (check-type fallback-fn (or symbol function))
  (%make-guarded-hook :name name
                      :active-fn fallback-fn
                      :fallback-fn fallback-fn
                      :last-good-fn fallback-fn
                      :max-budget-ns max-budget-ns))

(defun update-guarded-hook (hook new-fn)
  "Install NEW-FN (symbol or function) while preserving the current healthy active function as LAST-GOOD-FN."
  (check-type hook guarded-hook)
  (check-type new-fn (or symbol function))
  (unless (guarded-hook-tripped-p hook)
    (setf (guarded-hook-last-good-fn hook) (guarded-hook-active-fn hook)))
  (setf (guarded-hook-active-fn hook) new-fn
        (guarded-hook-tripped-p hook) nil)
  hook)

(defun reset-guarded-hook (hook)
  "Clear tripped state and restore LAST-GOOD-FN or FALLBACK-FN."
  (check-type hook guarded-hook)
  (setf (guarded-hook-tripped-p hook) nil
        (guarded-hook-last-condition hook) nil
        (guarded-hook-last-condition-type hook) nil
        (guarded-hook-last-condition-message hook) ""
        (guarded-hook-active-fn hook) (guarded-hook-last-good-fn hook))
  hook)

(declaim (inline %handle-hook-fault))
(defun %handle-hook-fault (hook condition)
  ;; Rollback & fault capture happen OUTSIDE any arena so strings/conditions
  ;; stored on the GC heap never retain dangling pointers into a rewound arena.
  (sb-vm:without-arena
    (let* ((cond-type (type-of condition))
           (cond-msg (or (ignore-errors (princ-to-string condition))
                         "<unprintable condition>"))
           (safe-cond (if (or (sb-vm:find-containing-arena
                               (sb-kernel:get-lisp-obj-address condition))
                              (sb-vm:points-to-arena condition))
                          (make-condition 'simple-error
                                          :format-control "~A: ~A"
                                          :format-arguments (list cond-type cond-msg))
                          condition)))
      (incf (guarded-hook-fault-count hook))
      (setf (guarded-hook-tripped-p hook) t
            (guarded-hook-last-condition hook) safe-cond
            (guarded-hook-last-condition-type hook) cond-type
            (guarded-hook-last-condition-message hook) cond-msg)
      (let ((recovery (if (eq (guarded-hook-active-fn hook)
                              (guarded-hook-last-good-fn hook))
                          (guarded-hook-fallback-fn hook)
                          (guarded-hook-last-good-fn hook))))
        (setf (guarded-hook-active-fn hook) recovery))
      (let ((obs *fault-observer*))
        (when (or (functionp obs) (and (symbolp obs) (fboundp obs)))
          (ignore-errors (funcall obs hook safe-cond)))))))

(declaim (inline %resolve-hook-fn))
(defun %resolve-hook-fn (fn)
  (declare (type (or symbol function) fn)
           (optimize (speed 3) (safety 1)))
  (if (symbolp fn)
      (symbol-function fn)
      fn))

(defun invoke-guarded-hook-2 (hook arg1 arg2)
  "Invoke a 2-argument guarded hook with zero heap consing on the healthy path.
Symbol-backed hooks resolve via SYMBOL-FUNCTION each call so live (DEFUN ...)
redefinitions take effect on the very next frame.
If ACTIVE-FN signals any SERIOUS-CONDITION, automatically trips the breaker,
rolls back to LAST-GOOD-FN (or FALLBACK-FN), and completes the call via fallback."
  (declare (type guarded-hook hook)
           (optimize (speed 3) (safety 1)))
  (block done
    (flet ((on-error (c)
             (%handle-hook-fault hook c)
             (return-from done
               (funcall (%resolve-hook-fn (guarded-hook-active-fn hook)) arg1 arg2))))
      (declare (dynamic-extent #'on-error))
      (handler-bind ((serious-condition #'on-error))
        (funcall (%resolve-hook-fn (guarded-hook-active-fn hook)) arg1 arg2)))))
