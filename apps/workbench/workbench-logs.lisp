(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Super-Workbench lilac-logd Structured Log Viewer (:logs mode, Ctrl+6)
;;;
;;; Self-contained pure-CL client for lilac-logd v0 Unix domain socket protocol
;;; (/run/lilac/logd.sock or $LILAC_LOGD_SOCKET) with strict *READ-EVAL* NIL,
;;; bounded replies, background worker queries, incremental :after-seq live
;;; tail, structured filtering, and a full-pane record reader.
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defvar *logd-socket-path* nil
  "Override for lilac-logd Unix domain socket path. When NIL, uses $LILAC_LOGD_SOCKET or /run/lilac/logd.sock.")
(defparameter *logd-timeout-seconds* 1.5
  "Per-RPC deadline in seconds when talking to lilac-logd.")
(defparameter *logd-max-response-bytes* (* 2 1024 1024)
  "Maximum allowed lilac-logd reply size in bytes.")
(defparameter *logs-tail-interval-ms* 1000
  "Polling interval in milliseconds when LIVE TAIL is enabled.")
(defparameter *logs-max-rows* 400
  "Maximum log rows retained in the Workbench Logs table.")

(defun effective-logd-socket-path ()
  (or *logd-socket-path*
      (let ((env (sb-ext:posix-getenv "LILAC_LOGD_SOCKET")))
        (when (and env (plusp (length env))) env))
      "/run/lilac/logd.sock"))

(defun %logd-monotonic ()
  (/ (get-internal-real-time)
     (float internal-time-units-per-second 1.0d0)))

(defun %logd-plist-p (x)
  (and (listp x)
       (loop for tail = x then (cddr tail)
             while tail
             always (and (consp tail) (consp (cdr tail)) (keywordp (car tail))))))

(defvar *logd-rpc-id* 0)

(defun %logd-send-all (sock octets deadline)
  (let ((total (length octets))
        (sent 0))
    (loop while (< sent total) do
      (when (>= (%logd-monotonic) deadline)
        (error "Timed out sending request to lilac-logd"))
      (let* ((slice (if (zerop sent) octets (subseq octets sent)))
             (n (sb-bsd-sockets:socket-send sock slice (length slice) :nosignal t)))
        (cond ((null n) (sleep 0.005))
              ((> n 0) (incf sent n))
              (t (error "Short write to lilac-logd")))))))

(defun %logd-read-line (sock deadline max-bytes)
  (let ((buf (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop
      (let ((nl (position 10 buf)))
        (when nl (return (subseq buf 0 nl))))
      (when (>= (%logd-monotonic) deadline)
        (error "Timed out waiting for reply from lilac-logd"))
      (multiple-value-bind (_data len)
          (sb-bsd-sockets:socket-receive sock chunk (length chunk))
        (declare (ignore _data))
        (cond ((null len) (sleep 0.005))
              ((zerop len) (error "lilac-logd closed socket before newline"))
              (t
               (when (> (+ (fill-pointer buf) len) max-bytes)
                 (error "lilac-logd reply exceeded max size (~D bytes)" max-bytes))
               (dotimes (i len)
                 (vector-push-extend (aref chunk i) buf))))))))

(defun %logd-parse-reply (expected-id octets)
  (let* ((str (sb-ext:octets-to-string octets :external-format :utf-8))
         (*read-eval* nil)
         (*package* (find-package :keyword))
         (form (multiple-value-bind (val pos) (read-from-string str)
                 (let ((tail (string-trim '(#\Space #\Tab #\Return) (subseq str pos))))
                   (when (plusp (length tail))
                     (error "Trailing data in lilac-logd reply"))
                   val))))
    (unless (and (%logd-plist-p form) (eql (getf form :id) expected-id))
      (error "Invalid lilac-logd reply envelope or mismatched :id"))
    (if (getf form :ok)
        (getf form :result)
        (let ((err (getf form :error)))
          (error "~A" (or (and (%logd-plist-p err) (stringp (getf err :message)) (getf err :message))
                          "lilac-logd rejected request"))))))

(defun logd-rpc (op &optional args &key socket-path (timeout *logd-timeout-seconds*))
  "Perform one synchronous lilac-logd v0 RPC over Unix domain socket."
  (let* ((path (or socket-path (effective-logd-socket-path)))
         (id (incf *logd-rpc-id*))
         (deadline (+ (%logd-monotonic) timeout))
         (req (list :id id :op op :args args))
         (text (let ((*print-pretty* nil)
                     (*print-circle* nil)
                     (*print-readably* nil)
                     (*package* (find-package :keyword)))
                 (format nil "~S~%" req)))
         (octets (sb-ext:string-to-octets text :external-format :utf-8))
         (sock (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:non-blocking-mode sock) t)
           (sb-bsd-sockets:socket-connect sock path)
           (%logd-send-all sock octets deadline)
           (%logd-parse-reply id (%logd-read-line sock deadline *logd-max-response-bytes*)))
      (ignore-errors (sb-bsd-sockets:socket-close sock)))))

(defun logd-ping (&key socket-path)
  (logd-rpc :ping nil :socket-path socket-path))

(defun logd-stats (&key socket-path)
  (logd-rpc :stats nil :socket-path socket-path))

(defun logd-query (&key socket-path (limit 200) source min-level subsystem
                        since until contains data-key data-value after-seq)
  (let ((args (list :limit limit
                    :source source
                    :min-level min-level
                    :subsystem subsystem
                    :since since
                    :until until
                    :contains contains
                    :data-key data-key
                    :data-value data-value
                    :after-seq after-seq)))
    (logd-rpc :query args :socket-path socket-path)))

(defun logd-append (level subsystem message &key socket-path (source :app) data)
  (logd-rpc :append
            (list :source source :level level :subsystem subsystem
                  :message (substitute #\Space #\Newline
                                       (if (stringp message) message (princ-to-string message)))
                  :data data)
            :socket-path socket-path))

;;; ---------------------------------------------------------------------------
;;; Structured Log Record Wrapper (for clean Workbench Inspector presentation)
;;; ---------------------------------------------------------------------------

(defclass logd-record ()
  ((seq       :initarg :seq       :reader logd-record-seq)
   (timestamp :initarg :timestamp :reader logd-record-timestamp)
   (source    :initarg :source    :reader logd-record-source)
   (level     :initarg :level     :reader logd-record-level)
   (subsystem :initarg :subsystem :reader logd-record-subsystem)
   (message   :initarg :message   :reader logd-record-message)
   (data      :initarg :data      :reader logd-record-data))
  (:documentation "Structured lilac-logd record inspectable in the Workbench Inspector."))

(defun plist->logd-record (plist)
  (make-instance 'logd-record
                 :seq (getf plist :seq)
                 :timestamp (getf plist :timestamp)
                 :source (getf plist :source)
                 :level (getf plist :level)
                 :subsystem (getf plist :subsystem)
                 :message (or (getf plist :message) "")
                 :data (getf plist :data)))

(defmethod present-object ((rec logd-record))
  (values 'presentation-object
          (format nil "#<LOG #~A ~A ~A: ~A>"
                  (or (logd-record-seq rec) "?")
                  (or (logd-record-level rec) :info)
                  (or (logd-record-subsystem rec) :unknown)
                  (truncate-text (logd-record-message rec) 40))))

(defun %format-log-time (ts &optional include-date)
  (if (and (integerp ts) (plusp ts))
      (handler-case
          (multiple-value-bind (sec min hr day month year) (decode-universal-time ts)
            (if include-date
                (format nil "~D-~2,'0D-~2,'0D  ~2,'0D:~2,'0D:~2,'0D" year month day hr min sec)
                (format nil "~2,'0D:~2,'0D:~2,'0D" hr min sec)))
        (error () (format nil "~D" ts)))
      "--:--:--"))

(defun %kw-label (kw &optional (fallback "-"))
  (cond ((null kw) fallback)
        ((symbolp kw) (string-downcase (symbol-name kw)))
        (t (princ-to-string kw))))

;;; ---------------------------------------------------------------------------
;;; Per-Workbench Logs State & Background Worker (0 B Idle Polling)
;;; ---------------------------------------------------------------------------

(defparameter *logd-sources* '(nil :cl-init :kernel :app :service-event :uevent :generation))
(defparameter *logd-levels*  '(nil :debug :info :warn :error))

(defstruct logs-state
  app
  lock
  waitqueue
  worker
  stop-p
  pending-req       ; (:full ...) or (:tail ...) or nil
  has-result        ; boolean checked on UI thread with 0 alloc
  result            ; (:ok rows stats tail-p) or (:err msg)
  connected-p
  live-tail-p
  next-tail-ticks   ; internal-real-time deadline for next tail poll
  last-seq          ; highest :seq seen
  source-filter     ; nil or keyword
  level-filter      ; nil or keyword
  records           ; list of logd-record (newest last, capped at *logs-max-rows*)
  total-entries
  error-message
  (hidden-columns '(:data))
  (width-preset :balanced)
  reader-rows       ; snapshot in display order, stable even when tail evicts rows
  reader-index
  ;; Retained widgets
  deck
  status-badge
  source-btn
  level-btn
  subsys-input
  search-input
  table
  detail-label)

(defvar *logs-states* (make-hash-table :test #'eq :weakness :key))

(defun %get-logs-state (app) (gethash app *logs-states*))

(defun %logs-ms->ticks (ms)
  (max 1 (round (* ms internal-time-units-per-second) 1000)))

(defun %parse-subsystem-filter (text)
  "Parse user subsystem filter without interning arbitrary symbols into :KEYWORD.
Returns an existing keyword when already interned, otherwise an uppercase string
for client-side matching (or NIL when blank)."
  (let ((trimmed (string-trim '(#\Space #\Tab #\:) (or text ""))))
    (when (plusp (length trimmed))
      (let ((upper (string-upcase trimmed)))
        (or (find-symbol upper :keyword) upper)))))

(defun %execute-logs-request (req)
  (destructuring-bind (kind &key socket-path source min-level subsystem contains after-seq limit) req
    (handler-case
        (let* ((stats (ignore-errors (logd-stats :socket-path socket-path)))
               (kw-subsystem (when (keywordp subsystem) subsystem))
               (rows (logd-query :socket-path socket-path
                                 :limit (or limit 200)
                                 :source source
                                 :min-level min-level
                                 :subsystem kw-subsystem
                                 :contains (when (and contains (plusp (length contains))) contains)
                                 :after-seq (when (eq kind :tail) after-seq)))
               (records (mapcar #'plist->logd-record rows))
               (filtered (if (stringp subsystem)
                             (remove-if-not
                              (lambda (rec)
                                (let ((s (logd-record-subsystem rec)))
                                  (and s (string-equal subsystem (if (symbolp s) (symbol-name s) (princ-to-string s))))))
                              records)
                             records)))
          (list :ok filtered stats (eq kind :tail)))
      (error (c)
        (list :err (princ-to-string c))))))

(defun %ensure-logs-worker (state)
  (unless (and (logs-state-worker state)
               (sb-thread:thread-alive-p (logs-state-worker state)))
    (setf (logs-state-stop-p state) nil
          (logs-state-worker state)
          (sb-thread:make-thread
           (lambda ()
             (loop
               (let ((req nil))
                 (sb-thread:with-mutex ((logs-state-lock state))
                   (loop while (and (null (logs-state-pending-req state))
                                    (not (logs-state-stop-p state)))
                         do (sb-thread:condition-wait (logs-state-waitqueue state)
                                                      (logs-state-lock state)))
                   (when (logs-state-stop-p state) (return))
                   (setf req (shiftf (logs-state-pending-req state) nil)))
                 (when req
                   (let ((res (%execute-logs-request req)))
                     (sb-thread:with-mutex ((logs-state-lock state))
                       (setf (logs-state-result state) res
                             (logs-state-has-result state) t)))))))
           :name "Workbench lilac-logd worker"))))

(defun %build-logs-request (state kind)
  (let* ((sub-node (logs-state-subsys-input state))
         (q-node (logs-state-search-input state))
         (sub-str (and sub-node (ui-value sub-node)))
         (q-str (and q-node (ui-value q-node))))
    (list kind
          :socket-path (effective-logd-socket-path)
          :source (logs-state-source-filter state)
          :min-level (logs-state-level-filter state)
          :subsystem (%parse-subsystem-filter sub-str)
          :contains (string-trim '(#\Space #\Tab) (or q-str ""))
          :after-seq (when (eq kind :tail) (logs-state-last-seq state))
          :limit 200)))

(defun enqueue-logs-refresh (app &key (kind :full))
  "Queue an asynchronous lilac-logd query for APP."
  (let ((state (%get-logs-state app)))
    (when state
      (%ensure-logs-worker state)
      (let ((req (%build-logs-request state kind)))
        (sb-thread:with-mutex ((logs-state-lock state))
          (setf (logs-state-pending-req state) req)
          (sb-thread:condition-notify (logs-state-waitqueue state)))))))

;;; Column order, captions and relative widths. The last column always gets
;;; the remainder of the viewport, including any rounding error.
(defparameter *log-columns*
  '((:seq "#" 7 :logs-col-seq)
    (:time "Time" 10 :logs-col-time)
    (:level "Level" 8 :logs-col-level)
    (:source "Source" 14 :logs-col-source)
    (:subsystem "Subsystem" 14 :logs-col-subsystem)
    (:data "Data" 16 :logs-col-data)
    (:message "Message")))

(defclass logs-table (ui-table)
  ((state :initarg :state :reader table-logs-state)
   (capacity :initform 0 :accessor logs-table-capacity)))

(defun %log-cell (rec key)
  (ecase key
    (:seq (princ-to-string (or (logd-record-seq rec) "-")))
    (:time (%format-log-time (logd-record-timestamp rec)))
    (:level (string-upcase (%kw-label (logd-record-level rec) "info")))
    (:source (%kw-label (logd-record-source rec)))
    (:subsystem (%kw-label (logd-record-subsystem rec)))
    (:data (let ((*print-pretty* nil) (*print-length* 8) (*print-level* 3))
             (if (logd-record-data rec)
                 (truncate-text (prin1-to-string (logd-record-data rec)) 120)
                 "")))
    (:message (truncate-text (logd-record-message rec) 512))))

(defun %visible-log-columns (state)
  (remove-if (lambda (spec) (member (first spec) (logs-state-hidden-columns state)))
             *log-columns*))

(defun %size-log-columns (state)
  ;; At narrower sizes, aim for one monospace cell per unit of metadata
  ;; before sharing the remaining space. Always reserve room for Message.
  (let* ((table (logs-state-table state))
         (fields (loop for spec in (%visible-log-columns state)
                       when (third spec) collect (third spec)))
         (message (ecase (logs-state-width-preset state)
                    (:balanced (max 32 (min 54 (- (logs-table-capacity table) (reduce #'+ fields)))))
                    (:message 88)
                    (:fields 28))))
    (setf (table-column-weights table) (nconc fields (list message)))))

(defmethod ui-layout :after ((table logs-table) x y w h)
  (declare (ignore x y h))
  (let ((capacity (floor w (font-metrics :font :mono-small))))
    (unless (= capacity (logs-table-capacity table))
      (setf (logs-table-capacity table) capacity)
      (%size-log-columns (table-logs-state table)))))

(defun %log-row-cells (rec columns)
  (cons rec (loop for (key) in columns collect (%log-cell rec key))))

(defun %rebuild-log-rows (state)
  (let ((columns (%visible-log-columns state)) (rows nil))
    (dolist (rec (logs-state-records state))
      (push (%log-row-cells rec columns) rows))
    (setf (ui-rows (logs-state-table state)) rows)))

(defun %configure-log-columns (state)
  (setf (table-headers (logs-state-table state)) (mapcar #'second (%visible-log-columns state)))
  (%size-log-columns state)
  (%rebuild-log-rows state))

(defun %log-column-toggle (state spec)
  (destructuring-bind (key label weight id) spec
    (declare (ignore weight))
    (make-instance 'ui-toggle :id id :label label :font :ui-small
                   :value (not (member key (logs-state-hidden-columns state)))
                   :hint (format nil "Show or hide the ~A column" label)
                   :action (lambda (node)
                             (if (ui-value node)
                                 (setf (logs-state-hidden-columns state)
                                       (remove key (logs-state-hidden-columns state)))
                                 (pushnew key (logs-state-hidden-columns state)))
                             (%configure-log-columns state)))))

;; Allow tool groups to stack in a narrow Workbench split.
(defclass logs-toolbar (ui-hstack) ()
  (:default-initargs :padding 0))

(defmethod ui-measure ((node logs-toolbar) w h)
  (multiple-value-bind (width height) (call-next-method)
    (values 0 (if (> width w) (+ height 4 height) height))))

(defmethod ui-layout ((node logs-toolbar) x y w h)
  (let ((height (ui-control-height)))
    (if (> h height)
        (destructuring-bind (left right) (ui-children node)
          (ui-layout left x y w height)
          (ui-layout right x (+ y height 4) w height))
        (call-next-method))))

(defun %log-column-toolbar (state)
  (let ((toggles (loop for spec in *log-columns* unless (eq :message (first spec))
                       collect (%log-column-toggle state spec))))
    (make-instance 'logs-toolbar :children
      (list
       (ui-toolbar :padding 0
         (make-instance 'ui-cycle-button :id :logs-width :prefix "Width · "
                        :options '((:balanced "Balanced") (:message "Wide message") (:fields "Wide fields"))
                        :value (logs-state-width-preset state)
                        :hint "Cycle column widths · right-click to go back"
                        :on-change (lambda (node value)
                                     (declare (ignore node))
                                     (setf (logs-state-width-preset state) value)
                                     (%size-log-columns state)))
         (ui-lbl "Columns" :font :ui-bold)
         (first toggles) (second toggles))
       (apply #'ui-toolbar :padding 0 (cddr toggles))))))

(defun %matching-log-record (state rec)
  ;; Full queries return fresh objects. Never transfer selection by row number.
  (when rec
    (let ((seq (logd-record-seq rec)))
      (if seq
          (find seq (logs-state-records state) :key #'logd-record-seq)
          (find rec (logs-state-records state))))))

(defun %apply-logs-result (state res)
  (let ((app (logs-state-app state)))
    (case (first res)
      (:ok
       (destructuring-bind (_ok new-records stats tail-p) res
         (declare (ignore _ok))
         ;; Full queries can clear the table. An empty tail can still
         ;; restore the connection, update the badge or apply a lower cap.
         (when (and tail-p (null new-records)
                    (logs-state-connected-p state)
                    (eql (getf stats :total-entries) (logs-state-total-entries state))
                    (<= (length (logs-state-records state)) *logs-max-rows*))
           (return-from %apply-logs-result nil))
         (let* ((combined (if tail-p
                              (append (logs-state-records state) new-records)
                              new-records))
                (n (length combined))
                (trimmed (if (> n *logs-max-rows*)
                             (nthcdr (- n *logs-max-rows*) combined)
                             combined))
                (max-seq (loop for r in trimmed
                               when (integerp (logd-record-seq r))
                                 maximize (logd-record-seq r) into m
                               finally (return (if (and m (plusp m)) m (logs-state-last-seq state))))))
           (setf (logs-state-connected-p state) t
                 (logs-state-error-message state) nil
                 (logs-state-records state) trimmed
                 (logs-state-last-seq state) max-seq
                 (logs-state-total-entries state) (and stats (getf stats :total-entries)))
           (when (and (logs-state-table state) (or new-records (not tail-p) (> n *logs-max-rows*)))
             (let ((table (logs-state-table state)))
               (setf (ui-value table) (%matching-log-record state (ui-value table))))
             (%rebuild-log-rows state))
           (when (logs-state-status-badge state)
             (setf (ui-badge-color-role (logs-state-status-badge state)) :ok
                   (ui-label-text (logs-state-status-badge state))
                   (format nil "lilac-logd · ~D shown~@[ / ~D total~]"
                           (length trimmed) (logs-state-total-entries state))))
           (when (logs-state-detail-label state)
             (setf (ui-label-text (logs-state-detail-label state))
                   "Newest first   ·   Click a row or press Enter to read it with nearby entries"))
           (when (and (not (eq (workbench-mode app) :logs))
                      (some (lambda (r) (eq :error (logd-record-level r))) new-records))
             (set-mode-led app :logs (theme-chrome-err-fg (active-theme))))
           (ui-invalidate (ui-app-root app) :layout t))))
      (:err
       (let ((msg (second res)))
         (setf (logs-state-connected-p state) nil
               (logs-state-error-message state) msg)
         (when (logs-state-status-badge state)
           (setf (ui-badge-color-role (logs-state-status-badge state)) :warn
                 (ui-label-text (logs-state-status-badge state))
                 (format nil "Offline · ~A" (effective-logd-socket-path))))
         (when (logs-state-detail-label state)
           (setf (ui-label-text (logs-state-detail-label state))
                 (format nil "lilac-logd unavailable at ~A (~A). Click REFRESH once lilac-logd is running."
                         (effective-logd-socket-path) msg)))
         (ui-invalidate (ui-app-root app) :layout t))))))

(defun refresh-logs-sync (app &key (kind :full))
  "Synchronously query lilac-logd and apply results into APP's Logs view."
  (let ((state (%get-logs-state app)))
    (when state
      (%apply-logs-result state (%execute-logs-request (%build-logs-request state kind)))
      (logs-state-records state))))

(defun poll-logs-state (app)
  "Drain completed background lilac-logd results. Allocates 0 B when idle."
  (let ((state (%get-logs-state app)))
    (when state
      (when (logs-state-has-result state)
        (let ((res nil))
          (sb-thread:with-mutex ((logs-state-lock state))
            (when (logs-state-has-result state)
              (setf res (shiftf (logs-state-result state) nil)
                    (logs-state-has-result state) nil)))
          (when res (%apply-logs-result state res))))
      (when (logs-state-live-tail-p state)
        (let ((now (get-internal-real-time)))
          (when (>= now (logs-state-next-tail-ticks state))
            (setf (logs-state-next-tail-ticks state) (+ now (%logs-ms->ticks *logs-tail-interval-ms*)))
            (enqueue-logs-refresh app :kind (if (logs-state-last-seq state) :tail :full))))))))

(defmethod close-logs-worker ((app workbench-app))
  (let ((state (%get-logs-state app)))
    (when state
      (sb-thread:with-mutex ((logs-state-lock state))
        (setf (logs-state-stop-p state) t)
        (sb-thread:condition-notify (logs-state-waitqueue state)))
      (let ((w (logs-state-worker state)))
        (when (and w (sb-thread:thread-alive-p w))
          (ignore-errors (sb-thread:join-thread w :timeout 0.5))))
      (setf (logs-state-worker state) nil)
      (remhash app *logs-states*))))

;;; ---------------------------------------------------------------------------
;;; Full-pane reader
;;; ---------------------------------------------------------------------------

;; UI-WRAPPED-LABEL wraps only at spaces. For log messages and data use the
;; editor's monospace wrapping, which also splits long paths, hashes and URLs.
(defclass log-paragraph (ui-label)
  ((source :initform nil :accessor log-paragraph-source)
   (columns :initform 0 :accessor log-paragraph-columns)
   (lines :initform #() :accessor log-paragraph-lines)
   (line-height :initform 1 :accessor log-paragraph-line-height))
  (:default-initargs :font :mono))

(defun %wrap-log-text (text columns)
  (coerce
   (loop for line in (uiop:split-string text :separator '(#\Newline))
         append (loop for (start end) on (ed:line-wrap-starts line columns)
                      collect (subseq line start end)))
   'vector))

(defmethod ui-measure ((node log-paragraph) w h)
  (declare (ignore h))
  (multiple-value-bind (cw ch) (font-metrics :font (label-font node))
    (let ((columns (max 1 (floor (- w 10) cw)))
          (text (ui-label-text node)))
      (unless (and (eq text (log-paragraph-source node))
                   (= columns (log-paragraph-columns node)))
        (setf (log-paragraph-lines node) (%wrap-log-text text columns)
              (log-paragraph-columns node) columns
              (log-paragraph-source node) text))
      (setf (log-paragraph-line-height node) (+ ch 4))
      (values 56 (+ 6 (* (log-paragraph-line-height node) (length (log-paragraph-lines node))))))))

(defmethod ui-render ((node log-paragraph) canvas theme root)
  (let* ((x (+ 5 (ui-draw-x node root))) (y (+ 3 (ui-draw-y node root)))
         (height (log-paragraph-line-height node))
         (lines (log-paragraph-lines node))
         (fg (theme-role-color theme (label-color-role node))))
    (loop for i from (max 0 (floor (- y) height)) below (length lines)
          for top = (+ y (* i height)) while (< top (canvas-height canvas))
          do (canvas-draw-text canvas (aref lines i) x top fg :font (label-font node)))))

(defun %log-data-text (data)
  (let ((*print-pretty* nil) (*print-circle* t) (*print-length* nil) (*print-level* nil))
    (cond ((null data) "No data")
          ((%logd-plist-p data)
           (let ((width (min 24 (1+ (loop for (key) on data by #'cddr
                                          maximize (length (symbol-name key)))))))
             (with-output-to-string (out)
               (loop for (key value) on data by #'cddr
                     do (format out "~&~vS  ~S" width key value)))))
          (t (prin1-to-string data)))))

(defun %reader-record (state)
  (when (logs-state-reader-index state)
    (first (nth (logs-state-reader-index state) (logs-state-reader-rows state)))))

(defun %show-log-record (state index)
  "Show INDEX in the filtered snapshot, keeping the same order as the table."
  (let* ((rows (logs-state-reader-rows state))
         (count (length rows))
         (page (second (ui-children (logs-state-deck state)))))
    (when (and index (<= 0 index) (< index count))
      (setf (logs-state-reader-index state) index)
      (let ((rec (%reader-record state)))
        (flet ((node (id) (ui-find-node page id)))
          (setf (ui-enabled-p (node :logs-prev)) (plusp index)
                (ui-enabled-p (node :logs-next)) (< index (1- count))
                (ui-label-text (node :logs-position)) (format nil "~D of ~D" (1+ index) count)
                (ui-label-text (node :logs-meta))
                (format nil "#~A   ·   ~A   ·   ~A   ·   ~A / ~A"
                        (%log-cell rec :seq) (%format-log-time (logd-record-timestamp rec) t)
                        (%log-cell rec :level) (%log-cell rec :source) (%log-cell rec :subsystem))
                (label-color-role (node :logs-meta))
                (case (logd-record-level rec) (:error :err) (:warn :warn) (otherwise :accent))
                (ui-label-text (node :logs-message)) (logd-record-message rec)
                (ui-label-text (node :logs-data)) (%log-data-text (logd-record-data rec))
                (ui-scroll-y (node :logs-reader-scroll)) 0
                (ui-scroll-y (ui-parent (node :logs-context))) 0
                (ui-rows (node :logs-context))
                (loop for (r) in (subseq rows (max 0 (- index 2)) (min count (+ index 3)))
                      collect (list r (%log-cell r :seq) (%log-cell r :time)
                                    (%log-cell r :level) (%log-cell r :message)))
                (ui-value (node :logs-context)) rec)
          (ui-focus (ui-app-root (logs-state-app state)) (node :logs-reader-scroll)))))))

(defun %step-log-record (state delta)
  (%show-log-record state (+ delta (logs-state-reader-index state))))

(defun %open-log-reader (state rec)
  ;; UI-ROWS is replaced, never destructively updated by the live tail.
  (let* ((rows (ui-rows (logs-state-table state)))
         (index (position rec rows :key #'first)))
    (when index
      (setf (logs-state-reader-rows state) rows
            (ui-selected-index (logs-state-deck state)) 1)
      (%show-log-record state index))))

(defun %close-log-reader (state)
  (let* ((table (logs-state-table state))
         (rec (%matching-log-record state (%reader-record state)))
         (index (position rec (ui-rows table) :key #'first))
         (scroll (ui-parent table)))
    (setf (logs-state-reader-rows state) nil
          (logs-state-reader-index state) nil
          (ui-value table) rec
          (ui-selected-index (logs-state-deck state)) 0)
    ;; Preserve scroll when possible. Stepping and tail inserts may have
    ;; moved the record outside the viewport, including virtualized rows.
    (when index
      (let* ((rh (ui-control-height))
             (top (* rh (1+ index)))
             (sy (ui-scroll-y scroll)))
        (unless (and (<= sy top) (<= (+ top rh) (+ sy (ui-h scroll) -14)))
          (setf (ui-scroll-y scroll) (max 0 (- top (floor (ui-h scroll) 2)))))))
    (ui-focus (ui-app-root (logs-state-app state)) table)))

(defun %copy-log-message (state)
  (let* ((session generix.session:*active-session*)
         (backend (and session (generix.session:session-backend session)))
         (text (logd-record-message (%reader-record state))))
    (status (logs-state-app state)
            (if (generix.hal:copy-clipboard-text backend text)
                "Log message copied" "Could not copy log message"))))

(defclass logs-reader (ui-vstack)
  ((state :initarg :state :reader reader-logs-state)))

(defmethod ui-handle-key ((node logs-reader) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop (logand mods #x4d)))
    (let ((logs (reader-logs-state node)))
      (case ks
        (#xff1b (%close-log-reader logs) t)
        (#xff51 (%step-log-record logs -1) t)
        (#xff53 (%step-log-record logs 1) t)))))

(defun %build-log-reader (state)
  (let ((context (make-instance 'ui-table :id :logs-context :fit-viewport-p t
                                :column-weights '(7 12 9 72)
                                :action (lambda (node)
                                          (%show-log-record
                                           state (position (ui-value node) (logs-state-reader-rows state)
                                                           :key #'first))))))
    (make-instance 'logs-reader :id :logs-reader :state state :padding 0 :focusable-p t :children
      (list
       (make-instance 'logs-toolbar :children
         (list (ui-toolbar :padding 0 :weight 1
                 (button "Back  Esc" (lambda () (%close-log-reader state)) :id :logs-back :primary t)
                 (button "Prev" (lambda () (%step-log-record state -1)) :id :logs-prev
                         :hint "Previous row · Left arrow")
                 (button "Next" (lambda () (%step-log-record state 1)) :id :logs-next
                         :hint "Next row · Right arrow")
                 (ui-lbl "" :id :logs-position :weight 1 :align :center))
               (ui-toolbar :padding 0
                 (button "Copy message" (lambda () (%copy-log-message state)) :id :logs-copy)
                 (button "Inspect" (lambda () (inspect-value (logs-state-app state) (%reader-record state)))
                         :id :logs-inspect :hint "Explore this record in the Inspector drawer"))))
       (make-instance 'ui-split-pane :orientation :vertical :ratio 2/3 :preserve-ratio-p t
                      :click-sash-to-reopen-p t :weight 1 :children
         (list
          (ui-scroll
           (ui-col :padding 10 :gap 5
             (make-instance 'log-paragraph :id :logs-meta :font :mono-bold)
             (ui-lbl "Message" :font :ui-bold)
             (make-instance 'log-paragraph :id :logs-message :font '(:mono . 15))
             (make-instance 'ui-divider)
             (ui-lbl "Data" :font :ui-bold)
             (make-instance 'log-paragraph :id :logs-data))
           :id :logs-reader-scroll :shrink-p t :auto-hide-p t :well-p t :min-h 80)
          ;; Keep the heading and the first three rows (including focus)
          ;; in view when the user gives most of the pane to the message.
          (ui-col :padding 0 :gap 2 :min-h (+ 18 (* 4 (ui-control-height)))
            (ui-lbl "Context   ·   Snapshot, newest first   ·   Select a row to read it"
                    :font :ui-bold :shrink-p t :weight 0)
            (ui-scroll context :shrink-p t :auto-hide-p t))))))))

;;; UI-TABLE notifies its action for both cursor movement and activation.
;;; Keep arrows, j/k and Home/End as selection only in the main list.
(defvar *moving-log-selection* nil)

(defmethod ui-handle-key ((table logs-table) kc ks mods state)
  (cond ((and (= state 1) (zerop mods) (member ks '(#xff0d #xff8d #x20)))
         (unless (ui-value table)
           (setf (ui-value table) (caar (ui-rows table))))
         (when (ui-value table) (funcall (ui-action table) table))
         t)
        (t (let ((*moving-log-selection* t))
             (call-next-method)))))

;;; ---------------------------------------------------------------------------
;;; Logs Workspace UI & Mode Registration
;;; ---------------------------------------------------------------------------

(defun %cycle-list-next (cur options)
  (let ((pos (position cur options)))
    (nth (mod (1+ (or pos -1)) (length options)) options)))

(defun cycle-logs-source (app)
  (let ((state (%get-logs-state app)))
    (when state
      (let ((next (%cycle-list-next (logs-state-source-filter state) *logd-sources*)))
        (setf (logs-state-source-filter state) next
              (ui-label-text (logs-state-source-btn state))
              (format nil "Source: ~A" (if next (%kw-label next) "All")))
        (enqueue-logs-refresh app :kind :full)))))

(defun cycle-logs-level (app)
  (let ((state (%get-logs-state app)))
    (when state
      (let ((next (%cycle-list-next (logs-state-level-filter state) *logd-levels*)))
        (setf (logs-state-level-filter state) next
              (ui-label-text (logs-state-level-btn state))
              (format nil "Level: ~A" (if next (string-upcase (%kw-label next)) "All")))
        (enqueue-logs-refresh app :kind :full)))))

(defun clear-logs-filters (app)
  (let ((state (%get-logs-state app)))
    (when state
      (setf (logs-state-source-filter state) nil
            (logs-state-level-filter state) nil
            (logs-state-last-seq state) nil
            (ui-label-text (logs-state-source-btn state)) "Source: All"
            (ui-label-text (logs-state-level-btn state)) "Level: All"
            (ui-value (logs-state-subsys-input state)) ""
            (ui-value (logs-state-search-input state)) "")
      (enqueue-logs-refresh app :kind :full))))

(defun toggle-logs-live-tail (app)
  (let ((state (%get-logs-state app)))
    (when state
      (let ((next (not (logs-state-live-tail-p state))))
        (setf (logs-state-live-tail-p state) next
              (logs-state-next-tail-ticks state)
              (+ (get-internal-real-time) (%logs-ms->ticks *logs-tail-interval-ms*)))
        (when next
          (enqueue-logs-refresh app :kind (if (logs-state-last-seq state) :tail :full)))
        (ui-invalidate (ui-app-root app))))))

(defclass logs-filter-input (ui-text-input)
  ((app :initarg :app :reader logs-input-app)))
(defmethod ui-handle-key ((node logs-filter-input) kc ks mods state)
  (cond ((and (= state 1) (= ks #xFF0D))
         (enqueue-logs-refresh (logs-input-app node) :kind :full) t)
        ((and (= state 1) (= ks #xff54) (zerop mods))
         (let* ((app (logs-input-app node))
                (table (logs-state-table (%get-logs-state app))))
           (ui-focus (ui-app-root app) table)
           (ui-handle-key table kc #xff50 mods state)))
        (t (call-next-method))))

(defun %ensure-logs-state (app)
  (or (%get-logs-state app)
      (setf (gethash app *logs-states*)
            (make-logs-state :app app
                             :lock (sb-thread:make-mutex :name "workbench-logs")
                             :waitqueue (sb-thread:make-waitqueue :name "workbench-logs-wq")
                             :next-tail-ticks 0))))

(defun build-logs-header (app)
  (let* ((state (%ensure-logs-state app))
         (badge (make-instance 'ui-badge :id :logs-status :text "lilac-logd" :min-w 180 :font :ui)))
    (setf (logs-state-status-badge state) badge)
    (make-instance 'ui-hstack :padding 0 :gap 4 :children
      (list (button "REFRESH" (lambda () (enqueue-logs-refresh app :kind :full))
                    :id :logs-refresh :primary t :hint "Query lilac-logd with current filters")
            (make-instance 'ui-button :id :logs-tail :label "LIVE TAIL"
                           :hint "Poll lilac-logd incrementally (:after-seq) every second"
                           :active-fn (lambda () (logs-state-live-tail-p state))
                           :on-click (lambda () (toggle-logs-live-tail app)))
            (button "CLEAR FILTERS" (lambda () (clear-logs-filters app))
                    :id :logs-clear-filters :hint "Reset source, level, subsystem, and text filters")
            badge))))

(defun build-logs-body (app)
  (let* ((state (%ensure-logs-state app))
         (src-btn (make-instance 'ui-button :id :logs-source :label "Source: All"
                                 :hint "Cycle log source (:cl-init, :kernel, :app, :service-event, ...)"
                                 :on-click (lambda () (cycle-logs-source app))))
         (lvl-btn (make-instance 'ui-button :id :logs-level :label "Level: All"
                                 :hint "Cycle minimum severity (:debug, :info, :warn, :error)"
                                 :on-click (lambda () (cycle-logs-level app))))
         (sub-in  (make-instance 'logs-filter-input :id :logs-subsystem :app app :value "" :min-w 100))
         (q-in    (make-instance 'logs-filter-input :id :logs-contains :app app :value "" :weight 1))
         (table   (make-instance 'logs-table :id :logs-table :state state :fit-viewport-p t :focusable-p t
                                 :action (lambda (n)
                                           (unless *moving-log-selection*
                                             (%open-log-reader state (ui-value n))))))
         (detail  (make-instance 'ui-label :id :logs-detail :font :mono-small :color-role :muted
                                 :shrink-p t :weight 1
                                 :text (format nil "Socket: ~A" (effective-logd-socket-path)))))
    (setf (logs-state-source-btn state) src-btn
          (logs-state-level-btn state) lvl-btn
          (logs-state-subsys-input state) sub-in
          (logs-state-search-input state) q-in
          (logs-state-table state) table
          (logs-state-detail-label state) detail)
    (%configure-log-columns state)
    (setf (logs-state-deck state)
          (make-instance 'ui-deck :id :logs-deck :weight 1 :children
            (list (ui-col :padding 0
                    (make-instance 'logs-toolbar :children
                      (list (ui-toolbar :padding 0 src-btn lvl-btn (label "Subsys") sub-in)
                            (ui-toolbar :padding 0 :weight 1
                              (label "Search") q-in
                              (button "APPLY" (lambda () (enqueue-logs-refresh app :kind :full))
                                      :id :logs-apply :hint "Apply subsystem and search filters"))))
                    (%log-column-toolbar state)
                    (ui-scroll table :shrink-p t :auto-hide-p t :focusable-p nil)
                    (ui-status-bar detail))
                  (%build-log-reader state))))))

(defun enter-logs-mode (app)
  (let ((state (%get-logs-state app)))
    (when state
      (enqueue-logs-refresh app :kind :full)
      (ui-focus (ui-app-root app) (focus-logs-workspace app)))))

(defmethod focus-logs-workspace ((app workbench-app))
  (let ((state (%get-logs-state app)))
    (when state
      (if (logs-state-reader-index state)
          (ui-find-node (logs-state-deck state) :logs-reader-scroll)
          (logs-state-search-input state)))))

(define-command open-workbench-logs ((target presentation-object)) ()
  "Open the lilac-logd Structured Log Viewer in Super-Workbench."
  (open-mode target :logs))

(let ((*registering-builtins* t))
  (define-workbench-mode :logs :label "Logs" :order 45 :key-chord "Ctrl+6" :icon :logs
    :description "Ctrl+6 · lilac-logd structured log viewer & live tail"
    :header-builder #'build-logs-header
    :body-builder   #'build-logs-body
    :on-enter       #'enter-logs-mode
    :poll-fn        #'poll-logs-state))
