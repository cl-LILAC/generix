;;;; On-demand Linux backlight controls. Loading this module performs no I/O.
;;;; Supports lilac-hostd (/run/lilac/hostd.sock), direct sysfs writes, and
;;;; bounded brightnessctl fallback.
(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))
(defpackage #:generix.brightness
  (:use #:cl)
  (:export #:brightness-available-p #:brightness-device-name #:brightness-get-percent
           #:brightness-set-percent #:brightness-step #:brightness-up #:brightness-down
           #:*brightness-sysfs-root* #:*brightness-command*))
(in-package #:generix.brightness)

(defparameter *default-brightness-sysfs-root* #p"/sys/class/backlight/")
(defvar *brightness-sysfs-root* *default-brightness-sysfs-root*)
(defvar *brightness-command* "brightnessctl" "Fallback executable, or NIL to disable it.")

(defun %hostd-socket ()
  "Return the active lilac-hostd socket path when appropriate for backlight I/O.
When *BRIGHTNESS-SYSFS-ROOT* is bound to a non-default test fixture directory,
only use lilac-hostd if GENERIX.HOSTD:*HOSTD-SOCKET-PATH* is explicitly set."
  (cond
    ((or (eq generix.hostd:*hostd-socket-path* :disabled)
         (equal generix.hostd:*hostd-socket-path* ""))
     nil)
    ((stringp generix.hostd:*hostd-socket-path*)
     (generix.hostd:hostd-available-p generix.hostd:*hostd-socket-path*))
    ((equal *brightness-sysfs-root* *default-brightness-sysfs-root*)
     (generix.hostd:hostd-available-p))
    (t nil)))

(defun %hostd-primary-backlight ()
  "Query lilac-hostd :POWER-STATUS for the primary backlight entry, or NIL."
  (let ((sock (%hostd-socket)))
    (when sock
      (multiple-value-bind (status ok) (generix.hostd:hostd-power-status :socket-path sock)
        (when (and ok (listp status))
          (let ((list (getf status :backlights)))
            (when (and (consp list) (listp (first list)))
              (first list))))))))

(defun read-level (device filename)
  (with-open-file (in (merge-pathnames filename device) :if-does-not-exist nil)
    (when in (parse-integer (read-line in nil "") :junk-allowed nil))))

(defun device ()
  ;; Keep sysfs class names when traversing symlinks: brightnessctl and
  ;; lilac-hostd select devices by class name, not canonical device path.
  (loop for path in (sort (directory (merge-pathnames "*/" (uiop:ensure-directory-pathname
                                                              *brightness-sysfs-root*))
                                     :resolve-symlinks nil)
                          #'string< :key #'namestring)
        for maximum = (ignore-errors (read-level path "max_brightness"))
        for current = (ignore-errors (read-level path "brightness"))
        when (and maximum (plusp maximum) current (not (minusp current)))
          return (values path maximum current)))

(defun device-class-name (path)
  (when path (car (last (pathname-directory path)))))

(defun brightness-available-p ()
  (or (not (null (device)))
      (not (null (%hostd-primary-backlight)))))

(defun brightness-device-name ()
  (let ((path (device)))
    (if path
        (device-class-name path)
        (let ((bl (%hostd-primary-backlight)))
          (when bl (getf bl :name))))))

(defun brightness-get-percent ()
  (multiple-value-bind (path maximum current) (device)
    (if path
        (min 100 (round (* 100 current) maximum))
        (let ((bl (%hostd-primary-backlight)))
          (when bl (getf bl :percent))))))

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

(defun %trim-err (s)
  (when (stringp s)
    (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
      (when (plusp (length trimmed)) trimmed))))

(defun set-percent-sysfs-or-cli (path maximum percent &optional hostd-err)
  (let* ((percent (min 100 (max 0 percent)))
         (raw (if (zerop percent) 0 (max 1 (round (* maximum percent) 100)))))
    (handler-case (write-level path raw)
      (sb-posix:syscall-error (e)
        (unless (member (sb-posix:syscall-errno e) (list sb-posix:eacces sb-posix:eperm sb-posix:erofs))
          (error e))
        (if *brightness-command*
            (multiple-value-bind (out err status)
                (generix.async:run-bounded-command
                 (list *brightness-command* "--class" "backlight" "--device"
                       (device-class-name path) "set" (format nil "~D%" percent))
                 :timeout 1 :output-limit 1024 :error-limit 1024)
              (declare (ignore out))
              (unless (zerop status)
                (return-from set-percent-sysfs-or-cli
                  (values nil (or hostd-err
                                  (%trim-err err)
                                  "Backlight write denied — start lilac-hostd or install packaging/90-generix-hardware.rules")))))
            (return-from set-percent-sysfs-or-cli
              (values nil (or hostd-err
                              "Backlight write denied — start lilac-hostd or install packaging/90-generix-hardware.rules"))))))
    percent))

(defun brightness-set-percent (percent)
  "Set an explicit integer percentage, including zero. Return (VALUES PERCENT NIL)
on success, or (VALUES NIL ERROR-MESSAGE) when unavailable or denied."
  (check-type percent integer)
  (let ((clamped (min 100 (max 0 percent)))
        (sock (%hostd-socket)))
    (multiple-value-bind (path maximum) (device)
      (let ((hostd-err nil))
        (when sock
          (multiple-value-bind (new-pct ok err)
              (generix.hostd:hostd-set-backlight clamped
                                                 :device (device-class-name path)
                                                 :socket-path sock)
            (when ok
              (return-from brightness-set-percent new-pct))
            (setf hostd-err err)))
        (if path
            (set-percent-sysfs-or-cli path maximum clamped hostd-err)
            (values nil hostd-err))))))

(defun brightness-step (delta)
  "Adjust by DELTA percentage points. Step-down stops at five percent."
  (check-type delta integer)
  (let ((current (brightness-get-percent)))
    (when current
      (brightness-set-percent (max (if (minusp delta) 5 0)
                                   (+ current delta))))))

(defun brightness-up (&optional (step 5)) (brightness-step (abs step)))
(defun brightness-down (&optional (step 5)) (brightness-step (- (abs step))))
