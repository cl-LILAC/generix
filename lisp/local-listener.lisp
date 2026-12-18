;;;; File-system Unix listeners in the desktop image. A runtime directory
;;;; can be shared by several simultaneous logins of the same account.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.local-listener
  (:use #:cl)
  (:local-nicknames (#:net #:sb-bsd-sockets))
  (:export #:bind-listener #:close-listener))
(in-package #:generix.local-listener)

(defvar *bind-lock* (sb-thread:make-mutex :name "Desktop socket names"))

(defun call-with-name-lock (path fn)
  ;; A bound stream socket refuses connections until LISTEN. Serialize that
  ;; interval with stale-name recovery, including across desktop processes.
  ;; LOCKF is per process, so threads need the mutex too. Like the merge
  ;; train, leave the empty lock file in place to keep one stable inode.
  (sb-thread:with-mutex (*bind-lock*)
    (let ((fd (sb-posix:open (concatenate 'string path ".lock")
                             (logior sb-posix:o-creat sb-posix:o-rdwr
                                     sb-posix:o-nofollow sb-posix:o-nonblock)
                             #o600)))
      (unwind-protect
           (let ((st (sb-posix:fstat fd)))
             (unless (and (sb-posix:s-isreg (sb-posix:stat-mode st))
                          (= (sb-posix:stat-uid st) (sb-posix:geteuid)))
               (error "Refusing to lock a foreign or special file for ~A" path))
             (sb-posix:lockf fd sb-posix:f-tlock 0)
             (funcall fn))
        (sb-posix:close fd)))))

(defun owned-socket (path)
  (let ((st (handler-case (sb-posix:lstat path)
              (sb-posix:syscall-error (e)
                (unless (= (sb-posix:syscall-errno e) sb-posix:enoent) (error e))))))
    (when st
      (unless (and (sb-posix:s-issock (sb-posix:stat-mode st))
                   (= (sb-posix:stat-uid st) (sb-posix:geteuid)))
        (error "Refusing to replace ~A" path))
      (cons (sb-posix:stat-dev st) (sb-posix:stat-ino st)))))

(defun unlink-if-current (path identity)
  (when (and identity (equal identity (owned-socket path)))
    (sb-posix:unlink path)))

(defun clear-stale-socket (path)
  (let ((prior (owned-socket path)))
    (when prior
      (let ((probe (make-instance 'net:local-socket :type :stream)))
        (unwind-protect
             (progn
               ;; A full accept queue must not block session startup. Only
               ;; ECONNREFUSED on the same owned inode permits a retry.
               (setf (net:non-blocking-mode probe) t)
               (handler-case
                   (progn (net:socket-connect probe path) (error "Socket already in use at ~A" path))
                 (net:connection-refused-error () (unlink-if-current path prior))))
          (net:socket-close probe))))))

(defun bind-listener (socket path backlog)
  "Bind SOCKET privately and return the identity to pass to CLOSE-LISTENER.
The caller owns SOCKET even on failure. Use a trusted runtime directory."
  (ensure-directories-exist (uiop:parse-native-namestring path) :mode #o700)
  (call-with-name-lock
   path
   (lambda ()
     (clear-stale-socket path)
     (net:socket-bind socket path)
     (let ((identity (or (owned-socket path) (error "Socket disappeared at ~A" path)))
           (ready nil))
       (unwind-protect
            (progn
              (sb-posix:chmod path #o600)
              (net:socket-listen socket backlog)
              (setf ready t)
              identity)
         (unless ready (ignore-errors (unlink-if-current path identity))))))))

(defun close-listener (socket path identity)
  "Remove only our own name, then close SOCKET even if the name changed."
  (unwind-protect
       (when (and path identity)
         (ignore-errors
           (call-with-name-lock path (lambda () (unlink-if-current path identity)))))
    (when socket (ignore-errors (net:socket-close socket)))))
