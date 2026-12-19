;;;; Minimal pure-SBCL Unix domain socket client for lilac-hostd (v0 protocol).
;;;; Speaks newline-delimited pure-data s-expressions over /run/lilac/hostd.sock
;;;; with *READ-EVAL* strictly NIL and '#' reader dispatch disabled.
;;;; Loading this module performs no I/O.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defpackage #:generix.hostd
  (:use #:cl)
  (:export #:*default-hostd-socket-path*
           #:*hostd-socket-path*
           #:*hostd-timeout*
           #:resolve-hostd-socket-path
           #:hostd-available-p
           #:hostd-rpc
           #:request-approval #:cancel-approval
           #:hostd-power-status
           #:hostd-set-backlight
           #:hostd-set-power-profile))

(in-package #:generix.hostd)

(defparameter *default-hostd-socket-path* "/run/lilac/hostd.sock"
  "Default Unix domain socket path for lilac-hostd.")

(defvar *hostd-socket-path* nil
  "Explicit lilac-hostd socket path override, NIL for auto-discovery, or :DISABLED.")

(defvar *hostd-timeout* 2.0
  "Socket RPC timeout in seconds for lilac-hostd calls.")

(defvar *hostd-next-id* 0)
(defvar *hostd-id-lock* (sb-thread:make-mutex :name "generix-hostd-rpc-id"))

(defun %next-rpc-id ()
  (sb-thread:with-mutex (*hostd-id-lock*)
    (incf *hostd-next-id*)))

(defun resolve-hostd-socket-path (&optional explicit)
  "Resolve the effective lilac-hostd Unix domain socket path, or NIL if disabled.
Order: EXPLICIT (unless NIL/:AUTO), *HOSTD-SOCKET-PATH*, LILAC_HOSTD_SOCKET env,
then *DEFAULT-HOSTD-SOCKET-PATH*."
  (cond
    ((or (eq explicit :disabled) (equal explicit "")) nil)
    ((stringp explicit) explicit)
    ((or (eq *hostd-socket-path* :disabled) (equal *hostd-socket-path* "")) nil)
    ((stringp *hostd-socket-path*) *hostd-socket-path*)
    (t
     (let ((env (uiop:getenvp "LILAC_HOSTD_SOCKET")))
       (if (and (stringp env) (plusp (length env)))
           env
           *default-hostd-socket-path*)))))

(defun hostd-available-p (&optional socket-path)
  "Return the resolved socket path when the lilac-hostd socket file exists, else NIL."
  (let ((path (resolve-hostd-socket-path socket-path)))
    (when (and (stringp path) (plusp (length path))
               (ignore-errors (probe-file (sb-ext:parse-native-namestring path))))
      path)))

(defun %make-safe-hostd-readtable ()
  "Create a clean readtable forbidding '#' reader dispatch macros."
  (let ((rt (copy-readtable nil)))
    (set-macro-character #\#
                         (lambda (stream char)
                           (declare (ignore stream char))
                           (error "Disallowed reader dispatch '#' in lilac-hostd reply"))
                         nil rt)
    rt))

(defparameter *safe-hostd-readtable* (%make-safe-hostd-readtable)
  "Readtable with '#' disabled for untrusted lilac-hostd wire replies.")

(defun %safe-read-hostd-sexp (line)
  "Parse one pure-data s-expression from LINE with *READ-EVAL* strictly NIL."
  (let ((*read-eval* nil)
        (*readtable* *safe-hostd-readtable*)
        (*package* (find-package :generix.hostd)))
    (multiple-value-bind (form end) (read-from-string line)
      (unless (every (lambda (c) (member c '(#\Space #\Tab #\Return #\Newline)))
                     (subseq line end))
        (error "Trailing data after lilac-hostd s-expression"))
      form)))

(defun %read-bounded-line (stream max-bytes)
  "Read one newline-terminated line from STREAM up to MAX-BYTES characters."
  (with-output-to-string (out)
    (loop for count from 0 below max-bytes
          for ch = (read-char stream nil :eof)
          do (cond
               ((eq ch :eof)
                (if (zerop count)
                    (error "Unexpected EOF from lilac-hostd socket")
                    (return)))
               ((char= ch #\Newline)
                (return))
               (t
                (write-char ch out)))
          finally (error "lilac-hostd reply exceeded ~D byte limit" max-bytes))))

(defun %write-hostd-request (stream id op args)
  "Serialize one lilac-hostd v0 request as a single newline-delimited s-expression.
Uses package :GENERIX.HOSTD (which uses :CL) so NIL/T print unqualified while
keywords print with ':' and zero package-qualified symbols are emitted."
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*print-pretty* nil)
          (*print-circle* nil)
          (*print-gensym* nil)
          (*print-escape* t)
          (*package* (find-package :generix.hostd)))
      (write (list :id id :op op :args args) :stream stream)
      (write-char #\Newline stream)
      (finish-output stream))))

(defun %format-hostd-error (err)
  "Format a lilac-hostd :error plist (or condition) into a concise human string."
  (cond
    ((and (listp err) (or (getf err :type) (getf err :message)))
     (let ((etype (getf err :type))
           (msg (getf err :message)))
       (cond
         ((eq etype :auth-required)
          "lilac-hostd requires authentication for this operation (update /etc/lilac/policy.sexp).")
         ((eq etype :permission-denied)
          (or msg "lilac-hostd denied permission for this operation."))
         ((and (stringp msg) (plusp (length msg)))
          (format nil "lilac-hostd: ~A" msg))
         (etype
          (format nil "lilac-hostd error (~A)" etype))
         (t "lilac-hostd operation failed."))))
    ((stringp err) err)
    (t (format nil "lilac-hostd error: ~A" err))))

(defun hostd-rpc (op &key args socket-path (timeout *hostd-timeout*) (max-bytes 262144))
  "Send one synchronous lilac-hostd v0 RPC request and return
\(VALUES RESULT OK-P ERROR-MESSAGE ERROR-TYPE).
Never signals unhandled errors on transport or daemon failures."
  (let ((path (hostd-available-p socket-path)))
    (unless path
      (return-from hostd-rpc (values nil nil "lilac-hostd socket unavailable" :unavailable)))
    (let ((id (%next-rpc-id))
          (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (handler-case
          (unwind-protect
               (sb-ext:with-timeout timeout
                 (sb-bsd-sockets:socket-connect socket path)
                 (let ((io (sb-bsd-sockets:socket-make-stream
                            socket :input t :output t
                            :element-type 'character
                            :external-format '(:utf-8 :replacement #\Replacement_Character))))
                   (%write-hostd-request io id op args)
                   (let* ((line (%read-bounded-line io max-bytes))
                          (reply (%safe-read-hostd-sexp line)))
                     (unless (and (listp reply) (evenp (length reply)))
                       (return-from hostd-rpc
                         (values nil nil "Malformed lilac-hostd reply" :protocol-error)))
                     (unless (eql (getf reply :id) id)
                       (return-from hostd-rpc
                         (values nil nil "Mismatched lilac-hostd reply id" :protocol-error)))
                     (if (getf reply :ok)
                         (values (getf reply :result) t nil nil)
                         (let* ((err (getf reply :error))
                                (etype (and (listp err) (getf err :type))))
                           (values nil nil (%format-hostd-error err) (or etype :operation-failed)))))))
            (ignore-errors (sb-bsd-sockets:socket-close socket)))
        ;; SB-EXT:TIMEOUT is a SERIOUS-CONDITION outside the ERROR hierarchy.
        ;; A busy daemon must not unwind the compositor during a panel poll.
        (sb-ext:timeout ()
          (values nil nil "lilac-hostd request timed out" :transport-error))
        (error (e)
          (values nil nil (format nil "lilac-hostd transport error: ~A" e) :transport-error))))))

(defun hostd-power-status (&key socket-path)
  "Fetch live power status plist from lilac-hostd via :POWER-STATUS."
  (hostd-rpc :power-status :socket-path socket-path))

(defun hostd-set-backlight (percent &key device socket-path)
  "Set panel backlight percentage (0..100) via lilac-hostd :POWER-SET-BACKLIGHT."
  (check-type percent integer)
  (let* ((clamped (min 100 (max 0 percent)))
         (args (if (and (stringp device) (plusp (length device)))
                   (list :percent clamped :device device)
                   (list :percent clamped))))
    (multiple-value-bind (res ok err etype)
        (hostd-rpc :power-set-backlight :args args :socket-path socket-path)
      (if ok
          (values (or (and (listp res) (getf res :percent)) clamped) t nil nil)
          (values nil nil err etype)))))

(defun %normalize-profile-for-hostd (profile)
  "Map Generix / hostd power profile keywords to lilac-hostd's canonical set."
  (case profile
    ((:low-power :power-saver :quiet :cool) :power-saver)
    ((:balanced :balanced-performance) :balanced)
    (:performance :performance)
    (t nil)))

(defun hostd-set-power-profile (profile &key socket-path)
  "Set system power profile via lilac-hostd :POWER-SET-PROFILE."
  (let ((target (%normalize-profile-for-hostd profile)))
    (unless target
      (return-from hostd-set-power-profile
        (values nil nil (format nil "Unsupported power profile ~S" profile) :invalid-args)))
    (hostd-rpc :power-set-profile :args (list :profile target) :socket-path socket-path)))

;;; Worker-only. The application never accepts a password or obtains a reusable
;;; ticket. The daemon presents its own canonical description and consumes the
;;; approved request exactly once. Querying a result cannot repeat a mutation.
(defun approval-call (op args)
  ;; Reconnect only to query the existing request. A transport error on
  ;; submission cannot establish whether hostd already accepted the plan.
  (loop for attempt from 0
        do (multiple-value-bind (result ok message kind) (hostd-rpc op :args args :timeout 30)
             (cond (ok (return result))
                   ((eq kind :permission-denied)
                    (error "The host policy denies this operation for this session."))
                   ((member kind '(:unavailable :transport-error))
                    (unless (and (eq op :epoch-result) (< attempt 3))
                      (error "Lost contact with hostd. Inspect the state before retrying."))
                    (sleep (* 0.25 (ash 1 attempt))))
                   (t (error "~A" message))))))

(defun cancel-approval (request)
  "Ask hostd to cancel an outstanding approval belonging to this client process."
  (approval-call :epoch-cancel (list :request request)))

(defun request-approval (operation arguments expected session progress)
  "Submit a typed, single-operation plan from SESSION on a worker. Call PROGRESS
with the request and approval console, then return the daemon's terminal outcome."
  (let* ((info (approval-call :epoch-request
                 (list :operation operation :parameters arguments :expected expected :session session)))
         (request (getf info :request)))
    (unless (and (stringp request) (eq (getf info :state) :pending))
      (error "Unexpected authorization response."))
    (funcall progress info)
    (loop repeat 14400
          do (sleep 0.25)
             (let ((result (approval-call :epoch-result (list :request request))))
               (case (getf result :state)
                 (:pending nil)
                 (:running (unless (eq :running (getf info :state))
                             (setf info result) (funcall progress info)))
                 (:done (return (or (getf result :message) "Operation complete.")))
                 (otherwise (error "~A" (or (getf result :message) "Approval was not granted.")))))
          finally (error "No final result. Inspect the machine state before retrying."))))
