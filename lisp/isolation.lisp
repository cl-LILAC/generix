(in-package #:generix.isolation)

(defvar *fault-observer* nil
  "Optional callback (LAMBDA (HOOK CONDITION)) notified when a guarded hook trips.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'with-bounded-interactive-evaluation))

(defmacro with-bounded-interactive-evaluation (&body body)
  "Limit synchronous interactive work on the desktop thread, including result printing."
  `(handler-case
       (sb-ext:with-timeout 1
         (let ((*print-circle* t) (*print-level* 8) (*print-length* 64))
           ,@body))
     (sb-ext:timeout () (error "Interactive evaluation exceeded one second."))))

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
                      :fallback-fn (coerce fallback-fn 'function)
                      :last-good-fn (coerce fallback-fn 'function)
                      :max-budget-ns max-budget-ns))

(defun update-guarded-hook (hook new-fn)
  "Install NEW-FN (symbol or function) while preserving the current healthy active function as LAST-GOOD-FN."
  (check-type hook guarded-hook)
  (check-type new-fn (or symbol function))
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
      (let* ((active (guarded-hook-active-fn hook))
             (good (guarded-hook-last-good-fn hook))
             (recovery (if (eq good (if (symbolp active)
                                       (and (fboundp active) (symbol-function active))
                                       active))
                           (guarded-hook-fallback-fn hook) good))
             (name (nth-value 2 (function-lambda-expression recovery))))
        ;; Keep the live symbol for subsequent frames only if it still names
        ;; the saved implementation. Recover this frame with the object itself.
        (setf (guarded-hook-active-fn hook)
              (if (and name (symbolp name) (fboundp name) (eq (symbol-function name) recovery))
                  name recovery))
        (let ((obs *fault-observer*))
          (when (or (functionp obs) (and (symbolp obs) (fboundp obs)))
            (ignore-errors (funcall obs hook safe-cond))))
        recovery))))

(declaim (inline %resolve-hook-fn))
(defun %resolve-hook-fn (fn)
  (declare (type (or symbol function) fn)
           (optimize (speed 3) (safety 1)))
  (if (symbolp fn)
      (symbol-function fn)
      fn))

(defun invoke-guarded-hook-2 (hook arg1 arg2 &optional prepare-recovery)
  "Invoke a 2-argument guarded hook with zero heap consing on the healthy path.
Symbol-backed hooks resolve via SYMBOL-FUNCTION each call so live (DEFUN ...)
redefinitions take effect on the very next frame.
If ACTIVE-FN signals any SERIOUS-CONDITION, automatically trips the breaker,
rolls back to LAST-GOOD-FN (or FALLBACK-FN), and completes the call via fallback."
  (declare (type guarded-hook hook)
           (optimize (speed 3) (safety 1)))
  ;; Engines created before a live upgrade can still hold symbol designators.
  (when (symbolp (guarded-hook-fallback-fn hook))
    (setf (guarded-hook-fallback-fn hook) (coerce (guarded-hook-fallback-fn hook) 'function)
          (guarded-hook-last-good-fn hook) (coerce (guarded-hook-last-good-fn hook) 'function)))
  (block done
    (flet ((on-error (c)
             (let ((recovery (%handle-hook-fault hook c)))
               (when prepare-recovery (funcall prepare-recovery arg1 arg2))
               (return-from done (funcall recovery arg1 arg2)))))
      (declare (dynamic-extent #'on-error))
      (handler-bind ((serious-condition #'on-error))
        (let ((fn (%resolve-hook-fn (guarded-hook-active-fn hook))))
          (multiple-value-prog1 (funcall fn arg1 arg2)
            (setf (guarded-hook-last-good-fn hook) fn)))))))
