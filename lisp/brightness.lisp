;;;; On-demand Linux backlight controls. Loading this module performs no I/O.
(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))
(defpackage #:generix.brightness
  (:use #:cl)
  (:export #:brightness-available-p #:brightness-device-name #:brightness-get-percent
           #:brightness-set-percent #:brightness-step #:brightness-up #:brightness-down
           #:*brightness-sysfs-root* #:*brightness-command*))
(in-package #:generix.brightness)

(defvar *brightness-sysfs-root* #p"/sys/class/backlight/")
(defvar *brightness-command* "brightnessctl" "Fallback executable, or NIL to disable it.")

(defun read-level (device filename)
  (with-open-file (in (merge-pathnames filename device) :if-does-not-exist nil)
    (when in (parse-integer (read-line in nil "") :junk-allowed nil))))

(defun device ()
  ;; Keep sysfs class names when traversing symlinks: brightnessctl selects
  ;; devices by class name, not by the canonical device path.
  (loop for path in (sort (directory (merge-pathnames "*/" (uiop:ensure-directory-pathname
                                                              *brightness-sysfs-root*))
                                     :resolve-symlinks nil)
                          #'string< :key #'namestring)
        for maximum = (ignore-errors (read-level path "max_brightness"))
        for current = (ignore-errors (read-level path "brightness"))
        when (and maximum (plusp maximum) current (not (minusp current)))
          return (values path maximum current)))

(defun brightness-available-p () (not (null (device))))
(defun brightness-device-name ()
  (let ((path (device))) (when path (car (last (pathname-directory path))))))
(defun brightness-get-percent ()
  (multiple-value-bind (path maximum current) (device)
    (when path (min 100 (round (* 100 current) maximum)))))

(defun write-level (path level)
  ;; O_TRUNC also makes regular-file fixtures behave like sysfs attributes.
  (let* ((fd (sb-posix:open (namestring (merge-pathnames "brightness" path))
                            (logior sb-posix:o-wronly sb-posix:o-trunc) 0))
         (bytes (sb-ext:string-to-octets (format nil "~D~%" level))))
    (unwind-protect
         (sb-sys:with-pinned-objects (bytes)
           (unless (= (length bytes) (sb-posix:write fd (sb-sys:vector-sap bytes) (length bytes)))
             (error "Incomplete backlight write")))
      (sb-posix:close fd))))

(defun set-percent (path maximum percent)
  (let* ((percent (min 100 (max 0 percent)))
         (raw (if (zerop percent) 0 (max 1 (round (* maximum percent) 100)))))
    (handler-case (write-level path raw)
      (sb-posix:syscall-error (e)
        (unless (and *brightness-command*
                     (member (sb-posix:syscall-errno e) (list sb-posix:eacces sb-posix:eperm sb-posix:erofs)))
          (error e))
        (multiple-value-bind (out err status)
            (generix.async:run-bounded-command
             (list *brightness-command* "--class" "backlight" "--device"
                   (car (last (pathname-directory path))) "set" (format nil "~D%" percent))
             :timeout 1 :output-limit 1024 :error-limit 1024)
          (declare (ignore out))
          (unless (zerop status) (return-from set-percent (values nil err))))))
    percent))

(defun brightness-set-percent (percent)
  "Set an explicit integer percentage, including zero. Return NIL without a device."
  (check-type percent integer)
  (multiple-value-bind (path maximum) (device)
    (when path (set-percent path maximum percent))))

(defun brightness-step (delta)
  "Adjust by DELTA percentage points. Step-down stops at five percent."
  (check-type delta integer)
  (multiple-value-bind (path maximum current) (device)
    (when path
      (set-percent path maximum (max (if (minusp delta) 5 0)
                                     (+ (round (* 100 current) maximum) delta))))))
(defun brightness-up (&optional (step 5)) (brightness-step (abs step)))
(defun brightness-down (&optional (step 5)) (brightness-step (- (abs step))))
