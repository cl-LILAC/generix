(in-package #:generix.side2)

;;; Only retry a stream open. Client RPC expiry and the hub's peer
;;; deadlines have already waited for several seconds before each attempt.
;;; An IO code alone can also mean a permanent file or transport error.
(defun %stream-timeout-p (condition)
  (and (typep condition 'cl-side2:side2-rpc-error)
       (let ((code (cl-side2:side2-rpc-error-code condition)))
         (or (equal code "timeout")
             (and (member code '("io" "io_error") :test #'equal)
                  (search "timed out" (cl-side2:side2-rpc-error-message condition)
                          :test #'char-equal))))))

(defun %observe-grid (ep sid grid)
  "Open one observer stream for GRID. Detaching or replacing GRID cancels recovery."
  (let ((client (cl-endpoint-client ep)))
    (labels ((open-stream (retries)
               (cl-side2:attach-terminal
                client sid :sizing-policy "observer"
                :binary-frames-p (cl-endpoint-binary-frames-p ep)
                :on-error
                (lambda (err)
                  (when (and (eq grid (gethash sid (cl-endpoint-grids ep)))
                             (eq client (cl-endpoint-client ep))
                             (cl-side2:client-connected-p client))
                    (if (and (plusp retries) (%stream-timeout-p err))
                        (open-stream (1- retries))
                        (funcall (%terminal-failure ep sid grid) err)))))))
      (remhash sid (terminal-errors ep))
      (open-stream 2))))

(defun %retry-observer (terminal)
  "Request a fresh snapshot for an existing failed grid, preserving all its views."
  (let* ((grid (%cl-terminal-grid terminal))
         (ep (side2-daemon-endpoint (side2-object-daemon terminal)))
         (client (and ep (cl-endpoint-client ep)))
         (sid (side2-object-id terminal)))
    (when (and grid client (cl-side2:client-connected-p client)
               (eql 3 (nth-value 2 (side2-terminal-geometry terminal))))
      (side2-grid-set-state grid :attaching)
      (handler-case (%observe-grid ep sid grid)
        (error (c) (funcall (%terminal-failure ep sid grid) c)))
      (%touch))))

(defun %cl-attach-terminal (terminal)
  (let* ((daemon (side2-object-daemon terminal))
         (ep (side2-daemon-endpoint daemon))
         (client (and ep (cl-endpoint-client ep)))
         (sid (side2-object-id terminal)))
    (cond
      ((not (side2-grid-cabi-available-p))
       (values nil *grid-library-problem*))
      ((not (and client (cl-side2:client-connected-p client)))
       (values nil "side2d is not connected"))
      ((side2-terminal-attached-p terminal) t)
      (t
       (let ((grid (or (gethash sid (cl-endpoint-grids ep))
                       (let ((g (side2-grid-create (max 1 (side2-terminal-cols terminal))
                                                   (max 1 (side2-terminal-rows terminal)))))
                         (when g (setf (gethash sid (cl-endpoint-grids ep)) g))
                         g))))
         (unless grid
           (return-from %cl-attach-terminal (values nil "could not allocate native terminal grid")))
         (handler-case
             (progn
               (%observe-grid ep sid grid)
               (setf (side2-terminal-attached-p terminal) t)
               (%touch)
               t)
           (error (c)
             (values nil (princ-to-string c)))))))))

;;; The per-endpoint subscription table counts readers, including those
;;; waiting for a reconnect. Keep the identity of each in-flight request
;;; separately so a late failure cannot cancel a replacement for the same ID.
(defvar *opening-transcripts* nil)

(defun %cancel-transcript-open (ep sid)
  (setf *opening-transcripts*
        (delete-if (lambda (entry) (and (eq (car entry) ep) (eql (cdr entry) sid)))
                   *opening-transcripts*)))

(defun %open-transcript (ep sid &key cursor epoch limit continuation)
  (let ((client (cl-endpoint-client ep))
        (readers (cl-endpoint-transcript-subs ep))
        (ticket (cons ep sid)))
    (%cancel-transcript-open ep sid)
    (push ticket *opening-transcripts*)
    (labels ((current-p ()
               (and (member ticket *opening-transcripts* :test #'eq)
                    (gethash sid readers) (eq client (cl-endpoint-client ep))
                    (cl-side2:client-connected-p client)))
             (finish (event)
               (let ((current (current-p)))
                 (setf *opening-transcripts* (delete ticket *opening-transcripts* :test #'eq))
                 (when current
                   (when (eq (getf event :kind) :error) (remhash sid readers))
                   (when continuation (funcall continuation event)))))
             (open-stream (retries)
               (cl-side2:subscribe-transcript
                client sid :cursor cursor :epoch epoch :limit limit
                :on-success (lambda (res)
                              (finish (list :kind :transcript-subscribed :result res)))
                :on-error
                (lambda (err)
                  (if (and (current-p) (plusp retries) (%stream-timeout-p err))
                      (open-stream (1- retries))
                      (finish (list :kind :error :message (princ-to-string err))))))))
      (handler-case (open-stream 2)
        (error (c)
          (finish (list :kind :error :message (princ-to-string c)))
          (error c))))))

(defun side2-transcript-subscribe (terminal &key cursor epoch limit continuation)
  "Subscribe to daemon-side TranscriptStream entries for TERMINAL over cl-side2."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and (typep ep 'side2-cl-endpoint) (cl-endpoint-client ep))))
    (if (and client (cl-side2:client-connected-p client))
        (handler-case
            (let ((sid (side2-object-id terminal)))
              ;; Multiple Workbench windows can watch the same chat.
              (when (> (incf (gethash sid (cl-endpoint-transcript-subs ep) 0)) 1)
                (when continuation (funcall continuation (list :kind :transcript-subscribed)))
                (return-from side2-transcript-subscribe t))
              (%open-transcript ep sid :cursor cursor :epoch epoch :limit limit
                                :continuation continuation)
              t)
          (error (c) (values nil (princ-to-string c))))
        (values nil "TranscriptStream requires a connected cl-side2 v2 endpoint"))))

(defun side2-transcript-unsubscribe (terminal)
  "Unsubscribe from daemon-side TranscriptStream entries for TERMINAL."
  (let* ((daemon (and (typep terminal 'side2-terminal) (side2-object-daemon terminal)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (client (and (typep ep 'side2-cl-endpoint) (cl-endpoint-client ep))))
    (when (and ep (typep ep 'side2-cl-endpoint))
      (let ((sid (side2-object-id terminal)))
        (when (> (gethash sid (cl-endpoint-transcript-subs ep) 0) 1)
          (decf (gethash sid (cl-endpoint-transcript-subs ep)))
          (return-from side2-transcript-unsubscribe t))
        (%cancel-transcript-open ep sid)
        (remhash sid (cl-endpoint-transcript-subs ep))
        (when (and client (cl-side2:client-connected-p client))
          (ignore-errors (cl-side2:unsubscribe-transcript client sid)))
        t))))

(defun %restore-subscriptions (ep)
  (maphash (lambda (sid grid) (%observe-grid ep sid grid)) (cl-endpoint-grids ep))
  (maphash (lambda (sid readers)
             (declare (ignore readers))
             (%open-transcript ep sid))
           (cl-endpoint-transcript-subs ep)))

(defun side2-package-version ()
  "Return the installed version of the SIDE2 Workbench stream package."
  "0.1.0")

(defun side2-package-self-check ()
  "Check stream recovery without connecting to a daemon or creating a terminal."
  (labels ((failure (code message)
             (make-condition 'cl-side2:side2-rpc-error :code code :message message
                             :method "terminal.attach" :outcome :failed :request-id "1")))
    (list :ok (and (fboundp '%observe-grid)
                   (fboundp '%open-transcript)
                   (%stream-timeout-p (failure "io_error" "remote terminal.attach timed out"))
                   (not (%stream-timeout-p (failure "permission_denied" "denied"))))
          :app :side2 :version (side2-package-version))))

(export '(side2-package-version side2-package-self-check))
