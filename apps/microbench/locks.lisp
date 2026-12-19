;;;; MicroBench Local Host-Level Board Locking & Cross-Process Port Yield Coordination.
;;;;
;;;; Leases are stored atomically in $XDG_STATE_HOME/generix/microbench/locks/.
;;;; GUI tabs, TUI sessions, and MCP agents share this lock directory so two
;;;; processes never collide on the same ESP32 serial port.

(in-package #:generix.microbench)

(defvar *lock-counter* 0)

(defun %locks-dir ()
  (merge-pathnames "locks/" (microbench-state-dir)))

(defun %sanitize-board-filename (board-id)
  (with-output-to-string (out)
    (loop for ch across (string board-id) do
      (write-char (if (or (alphanumericp ch) (member ch '(#\- #\_ #\.))) ch #\_) out))))

(defun %lock-file-path (board-id)
  (merge-pathnames (format nil "~A.lock" (%sanitize-board-filename board-id))
                   (%locks-dir)))

(defun %generate-lease-id ()
  (incf *lock-counter*)
  (format nil "mb-~D-~D-~D" (sb-posix:getpid) (get-universal-time) *lock-counter*))

(defun %serialize-lease (lease)
  (list :id (lease-id lease)
        :board-id (lease-board-id lease)
        :holder (lease-holder lease)
        :scope (lease-scope lease)
        :pid (lease-pid lease)
        :acquired-at (lease-acquired-at lease)
        :expires-at (lease-expires-at lease)
        :mode (lease-mode lease)))

(defun %deserialize-lease (form)
  (when (and (listp form) (getf form :id) (getf form :board-id))
    (make-board-lease :id (getf form :id)
                      :board-id (getf form :board-id)
                      :holder (or (getf form :holder) "unknown")
                      :scope (or (getf form :scope) "")
                      :pid (or (getf form :pid) 0)
                      :acquired-at (or (getf form :acquired-at) 0)
                      :expires-at (or (getf form :expires-at) 0)
                      :mode (or (getf form :mode) :exclusive))))

(defun %read-lease-file (path)
  (when (probe-file path)
    (handler-case
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let ((*read-eval* nil))
            (%deserialize-lease (read in nil nil))))
      (error () nil))))

(defun %write-lease-file-atomic (path lease)
  (ensure-directories-exist path)
  (let ((tmp (make-pathname :name (format nil ".~A.tmp.~D.~D"
                                          (pathname-name path)
                                          (sb-posix:getpid)
                                          (incf *lock-counter*))
                            :defaults path)))
    (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (let ((*print-readably* nil)
            (*print-pretty* t)
            (*package* (find-package :keyword)))
        (prin1 (%serialize-lease lease) out)
        (terpri out)))
    (rename-file tmp path)
    lease))

(defun %lease-stale-p (lease &optional (now (get-universal-time)))
  (or (null lease)
      (lease-expired-p lease now)
      (and (plusp (lease-pid lease))
           (not (pid-alive-p (lease-pid lease))))))

(defun reap-stale-board-locks ()
  "Remove expired or dead-PID lock files. Returns count removed."
  (let ((dir (%locks-dir))
        (now (get-universal-time))
        (removed 0))
    (when (probe-file dir)
      (dolist (path (directory (merge-pathnames "*.lock" dir)))
        (let ((lease (%read-lease-file path)))
          (when (%lease-stale-p lease now)
            (ignore-errors (delete-file path) (incf removed))))))
    removed))

(defun board-lock-status (board-id)
  "Return active BOARD-LEASE for BOARD-ID, or NIL if unlocked (auto-reaping stale locks)."
  (let* ((canon (resolve-board-id board-id))
         (path (%lock-file-path canon))
         (lease (%read-lease-file path)))
    (cond
      ((null lease) nil)
      ((%lease-stale-p lease)
       (ignore-errors (delete-file path))
       nil)
      (t lease))))

(defun list-board-locks ()
  "Return all currently active (non-stale) BOARD-LEASE objects."
  (reap-stale-board-locks)
  (let ((dir (%locks-dir))
        (leases nil))
    (when (probe-file dir)
      (dolist (path (directory (merge-pathnames "*.lock" dir)))
        (let ((lease (%read-lease-file path)))
          (when (and lease (not (%lease-stale-p lease)))
            (push lease leases)))))
    (sort leases #'string< :key #'lease-board-id)))

(defun acquire-board-lock (board-id &key (holder "microbench") (scope "")
                                         (ttl-seconds 300) (mode :exclusive)
                                         (pid (sb-posix:getpid)))
  "Acquire a host-local lock on BOARD-ID.
Returns (values lease nil) on success, or (values nil existing-lease) if busy."
  (let* ((canon (resolve-board-id board-id))
         (path (%lock-file-path canon))
         (now (get-universal-time))
         (existing (%read-lease-file path)))
    (when (and existing (not (%lease-stale-p existing now)))
      (return-from acquire-board-lock (values nil existing)))
    (when existing
      (ignore-errors (delete-file path)))
    (let ((lease (make-board-lease :id (%generate-lease-id)
                                   :board-id canon
                                   :holder holder
                                   :scope scope
                                   :pid pid
                                   :acquired-at now
                                   :expires-at (+ now (max 5 ttl-seconds))
                                   :mode mode)))
      (%write-lease-file-atomic path lease)
      (values lease nil))))

(defun renew-board-lock (lease-id &key (ttl-seconds 300))
  "Extend expiration of LEASE-ID. Returns updated BOARD-LEASE or NIL if not found."
  (let ((dir (%locks-dir))
        (now (get-universal-time)))
    (when (probe-file dir)
      (dolist (path (directory (merge-pathnames "*.lock" dir)))
        (let ((lease (%read-lease-file path)))
          (when (and lease (string= (lease-id lease) lease-id)
                     (not (%lease-stale-p lease now)))
            (setf (lease-expires-at lease) (+ now (max 5 ttl-seconds)))
            (%write-lease-file-atomic path lease)
            (return-from renew-board-lock lease)))))
    nil))

(defun release-board-lock (lease-id &key force board-id)
  "Release LEASE-ID (or any lock on BOARD-ID when :FORCE T). Returns T if released."
  (let ((dir (%locks-dir)))
    (when (probe-file dir)
      (when (and force board-id)
        (let ((p (%lock-file-path (resolve-board-id board-id))))
          (when (probe-file p)
            (ignore-errors (delete-file p))
            (return-from release-board-lock t))))
      (dolist (path (directory (merge-pathnames "*.lock" dir)))
        (let ((lease (%read-lease-file path)))
          (when (and lease (string= (lease-id lease) lease-id))
            (ignore-errors (delete-file path))
            (return-from release-board-lock t)))))
    nil))

(defun session-check-external-lock (session)
  "Coordinate a live GUI/TUI SERIAL-SESSION with external locks (e.g. MCP agents).
Automatically yields the serial FD when another PID holds the board lock, and
reclaims it once the external lock is released."
  (let ((lease (board-lock-status (session-board-id session)))
        (my-pid (sb-posix:getpid)))
    (cond
      ((and lease (/= (lease-pid lease) my-pid))
       (unless (eq (session-state session) :yielded)
         (setf (%session-ext-yield session) t)
         (session-yield session (format nil "locked by ~A (~A)"
                                        (lease-holder lease) (lease-scope lease))))
       :yielded)
      ((and (null lease)
            (eq (session-state session) :yielded)
            (%session-ext-yield session))
       (session-reclaim session)
       :reclaimed)
      (t (session-state session)))))

(defmacro with-board-lock ((board-id &key (holder "microbench") (scope "")
                                          (ttl-seconds 300) session)
                           &body body)
  "Acquire exclusive board lock, yield any active local SERIAL-SESSION for the board,
execute BODY, and always reclaim the session and release the lock."
  (let ((bid (gensym "BOARD-ID-"))
        (lease (gensym "LEASE-"))
        (existing (gensym "EXISTING-"))
        (sess (gensym "SESS-"))
        (was-connected (gensym "WAS-CONN-")))
    `(let* ((,bid (resolve-board-id ,board-id))
            (,sess (or ,session (find-active-session ,bid)))
            (,was-connected (and ,sess (eq (session-state ,sess) :connected))))
       (multiple-value-bind (,lease ,existing)
           (acquire-board-lock ,bid :holder ,holder :scope ,scope :ttl-seconds ,ttl-seconds)
         (unless ,lease
           (error 'board-locked-error :board-id ,bid :lease ,existing))
         (unwind-protect
              (progn
                (when ,was-connected
                  (session-yield ,sess (if (plusp (length ,scope)) ,scope ,holder)))
                ,@body)
           (release-board-lock (lease-id ,lease))
           (when ,was-connected
             (ignore-errors (session-reclaim ,sess))))))))
