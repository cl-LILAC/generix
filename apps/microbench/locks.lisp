;;;; MicroBench Local Host-Level Board Locking & Cross-Process Port Yield Coordination.
;;;;
;;;; Leases are stored atomically in $XDG_STATE_HOME/generix/microbench/locks/.
;;;; GUI tabs, TUI sessions, and MCP agents share this lock directory so two
;;;; processes never collide on the same ESP32 serial port.

(in-package #:generix.microbench)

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
  ;; An explicit lease ID authorizes MCP operations. Keep it unguessable.
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (with-output-to-string (out)
      (write-string "mb-" out)
      (loop repeat 16 do (format out "~2,'0x" (read-byte in))))))

;; Serialize the check AND replacement/removal, including across processes.
;; The guard inode must survive lease renames. Never wait behind a flash on
;; the UI thread. An in-flight operation pins its lease even past the TTL.
(sb-alien:define-alien-routine ("flock" %guard-flock) sb-alien:int
  (fd sb-alien:int) (operation sb-alien:int))

(defun %open-lease-guard (path)
  (ensure-directories-exist path)
  (sb-posix:open (concatenate 'string (namestring path) ".guard")
                 (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow)
                 #o600))

(defmacro %with-lease-guard ((path busy) &body body)
  (let ((fd (gensym "FD")))
    `(let ((,fd (%open-lease-guard ,path)))
       (unwind-protect
            (progn
              (sb-posix:fcntl ,fd sb-posix:f-setfd 1) ; FD_CLOEXEC
              (cond ((zerop (%guard-flock ,fd 6)) ; LOCK_EX | LOCK_NB
                     ,@body)
                    ((= sb-posix:eagain (sb-alien:get-errno)) ,busy)
                    (t (error "Cannot lock MicroBench guard (errno ~D)" (sb-alien:get-errno)))))
         (sb-posix:close ,fd)))))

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
  ;; mkstemp creates a private (0600) file outside the *.lock glob.
  (multiple-value-bind (fd tmp)
      (sb-posix:mkstemp (concatenate 'string (namestring path) ".XXXXXX"))
    (unwind-protect
         (progn
           (with-open-stream (out (sb-sys:make-fd-stream fd :output t :auto-close t
                                                            :external-format :utf-8))
             (with-standard-io-syntax
               (let ((*print-readably* nil) (*package* (find-package :keyword)))
                 (prin1 (%serialize-lease lease) out)
                 (terpri out))))
           (sb-posix:rename tmp path)
           lease)
      (ignore-errors (sb-posix:unlink tmp)))))

(defun %lease-stale-p (lease &optional (now (get-universal-time)))
  (or (null lease)
      (lease-expired-p lease now)
      (and (plusp (lease-pid lease))
           (not (pid-alive-p (lease-pid lease))))))

(defun %active-lease (path)
  "Read an atomic snapshot. Only reap after rechecking under the guard."
  (let ((lease (%read-lease-file path)))
    (cond ((null lease) nil)
          ((not (%lease-stale-p lease)) lease)
          (t (%with-lease-guard (path lease)
               (let ((current (%read-lease-file path)))
                 (cond ((null current) nil)
                       ((%lease-stale-p current) (delete-file path) (values nil t))
                       (t current))))))))

(defun %lease-files ()
  (let ((dir (%locks-dir)))
    (when (probe-file dir)
      (directory (merge-pathnames "*.lock" dir)))))

(defun reap-stale-board-locks ()
  "Remove expired or dead-PID lock files. Returns count removed."
  (loop for path in (%lease-files) count (nth-value 1 (%active-lease path))))

(defun board-lock-status (board-id)
  "Return active BOARD-LEASE for BOARD-ID, or NIL if unlocked (auto-reaping stale locks)."
  (values (%active-lease (%lock-file-path (resolve-board-id board-id)))))

(defun list-board-locks ()
  "Return all currently active (non-stale) BOARD-LEASE objects."
  (sort (remove nil (mapcar #'%active-lease (%lease-files))) #'string< :key #'lease-board-id))

(defun acquire-board-lock (board-id &key (holder "microbench") (scope "")
                                         (ttl-seconds 300) (mode :exclusive)
                                         (pid (sb-posix:getpid)))
  "Acquire a host-local lock on BOARD-ID.
Returns (values lease nil) on success, or (values nil existing-lease) if busy."
  (let* ((canon (resolve-board-id board-id))
         (path (%lock-file-path canon)))
    (%with-lease-guard (path (values nil (%read-lease-file path)))
      (let ((now (get-universal-time))
            (existing (%read-lease-file path)))
        (when (and existing (not (%lease-stale-p existing now)))
          (return-from acquire-board-lock (values nil existing)))
        (let ((lease (make-board-lease :id (%generate-lease-id)
                                       :board-id canon :holder holder :scope scope :pid pid
                                       :acquired-at now :expires-at (+ now (max 5 ttl-seconds))
                                       :mode mode)))
          (%write-lease-file-atomic path lease)
          (values lease nil))))))

(defun %owns-board-p (lease id token)
  (and lease (equal id (lease-board-id lease)) (equal token (lease-id lease))
       (not (%lease-stale-p lease))))

(defun %call-with-live-lease (id token fn)
  "Pin the current lease through one operation, including port cleanup."
  (let ((path (%lock-file-path id)))
    (%with-lease-guard (path (error 'board-locked-error :board-id id :lease (%read-lease-file path)))
      (let ((lease (%read-lease-file path)))
        (unless (%owns-board-p lease id token)
          (error 'board-locked-error :board-id id :lease lease))
        (funcall fn)))))

(defun %change-board-lock (lease-id fn)
  (dolist (path (%lease-files))
    (let ((snapshot (%read-lease-file path)))
      (when (and snapshot (equal lease-id (lease-id snapshot)))
        (%with-lease-guard (path nil)
          (let ((lease (%read-lease-file path)))
            (when (and lease (equal lease-id (lease-id lease)))
              (return (funcall fn path lease)))))))))

(defun renew-board-lock (lease-id &key (ttl-seconds 300))
  "Extend expiration of LEASE-ID. Returns updated BOARD-LEASE or NIL if not found."
  (%change-board-lock
   lease-id (lambda (path lease)
              (unless (%lease-stale-p lease)
                (setf (lease-expires-at lease) (+ (get-universal-time) (max 5 ttl-seconds)))
                (%write-lease-file-atomic path lease)))))

(defun release-board-lock (lease-id &key force board-id)
  "Release LEASE-ID (or any lock on BOARD-ID when :FORCE T). Returns T if released."
  (if (and force board-id)
      (let ((path (%lock-file-path (resolve-board-id board-id))))
        (%with-lease-guard (path nil)
          (when (probe-file path) (delete-file path))))
      (%change-board-lock lease-id (lambda (path lease)
                                     (declare (ignore lease))
                                     (delete-file path)))))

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
              (%call-with-live-lease
               ,bid (lease-id ,lease)
               (lambda ()
                 (unwind-protect
                      (progn
                        (when ,was-connected
                          (session-yield ,sess (if (plusp (length ,scope)) ,scope ,holder)))
                        ,@body)
                   (when ,was-connected
                     (ignore-errors (session-reclaim ,sess))))))
           (release-board-lock (lease-id ,lease)))))))
