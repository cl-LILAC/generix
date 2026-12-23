;;;; Resident rules outlive an open Conductor window. Authorization lives in
;;;; a separate local ledger keyed by canonical SHA-256 digest, never inside
;;;; portable board files.
(in-package #:generix.conductor)

(defconstant +max-resident-rules+ 16)
(defconstant +max-ledger-bytes+ 65536)

;;; Pure-SBCL FIPS 180-4 SHA-256 for verifying approved boards on login.
(defparameter *sha256-k*
  #(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
    #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
    #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
    #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
    #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
    #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
    #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
    #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))

(defun sha256-hex (octets)
  (labels ((u32 (n) (logand n #xffffffff))
           (rotr (x n) (logior (ash x (- n)) (u32 (ash x (- 32 n))))))
    (let* ((len (length octets))
           (bit-len (* len 8))
           (pad-len (let ((rem (mod (+ len 9) 64))) (if (zerop rem) (+ len 9) (+ len 9 (- 64 rem)))))
           (msg (make-array pad-len :element-type '(unsigned-byte 8) :initial-element 0))
           (w (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
           (h0 #x6a09e667) (h1 #xbb67ae85) (h2 #x3c6ef372) (h3 #xa54ff53a)
           (h4 #x510e527f) (h5 #x9b05688c) (h6 #x1f83d9ab) (h7 #x5be0cd19))
      (replace msg octets)
      (setf (aref msg len) #x80)
      (loop for i below 8 do
        (setf (aref msg (- pad-len 1 i)) (ldb (byte 8 (* i 8)) bit-len)))
      (loop for off from 0 below pad-len by 64 do
        (loop for i below 16 for j = (+ off (* i 4)) do
          (setf (aref w i) (logior (ash (aref msg j) 24) (ash (aref msg (+ j 1)) 16)
                                   (ash (aref msg (+ j 2)) 8) (aref msg (+ j 3)))))
        (loop for i from 16 below 64 do
          (let* ((x (aref w (- i 15))) (y (aref w (- i 2)))
                 (s0 (logxor (rotr x 7) (rotr x 18) (ash x -3)))
                 (s1 (logxor (rotr y 17) (rotr y 19) (ash y -10))))
            (setf (aref w i) (u32 (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1)))))
        (let ((a h0) (b h1) (c h2) (d h3) (e h4) (f h5) (g h6) (h h7))
          (loop for i below 64 do
            (let* ((s1 (logxor (rotr e 6) (rotr e 11) (rotr e 25)))
                   (ch (logxor (logand e f) (logand (u32 (lognot e)) g)))
                   (t1 (u32 (+ h s1 ch (aref *sha256-k* i) (aref w i))))
                   (s0 (logxor (rotr a 2) (rotr a 13) (rotr a 22)))
                   (maj (logxor (logand a b) (logand a c) (logand b c)))
                   (t2 (u32 (+ s0 maj))))
              (setf h g g f f e e (u32 (+ d t1)) d c c b b a a (u32 (+ t1 t2)))))
          (setf h0 (u32 (+ h0 a)) h1 (u32 (+ h1 b)) h2 (u32 (+ h2 c)) h3 (u32 (+ h3 d))
                h4 (u32 (+ h4 e)) h5 (u32 (+ h5 f)) h6 (u32 (+ h6 g)) h7 (u32 (+ h7 h)))))
      (format nil "~(~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~8,'0x~)"
              h0 h1 h2 h3 h4 h5 h6 h7))))

(defun patch-digest (parts)
  (sha256-hex (sb-ext:string-to-octets (patch-text parts) :external-format :utf-8)))

(defun valid-sha256-p (s)
  (and (stringp s) (= 64 (length s))
       (every (lambda (c) (or (char<= #\0 c #\9) (char<= #\a c #\f))) s)))

;;; Local authorization ledger: $XDG_DATA_HOME/generix/conductor/resident.json
(defstruct ledger-entry name sha256 folder auto-start approved-at)

(defun resident-ledger-path ()
  (make-pathname :name "resident" :type "json" :defaults (patch-directory)))

(defun valid-ledger-folder-p (text)
  (or (null text)
      (and (short-text-p text 4096)
           (or (char= (char text 0) #\/) (uiop:string-prefix-p "~/" text)))))

(defun ledger-text (entries)
  (json:encode-json
   (json:json-object
    :version 1
    :rules (map 'vector
                (lambda (e)
                  (json:json-object
                   :name (ledger-entry-name e)
                   :sha256 (ledger-entry-sha256 e)
                   :folder (ledger-entry-folder e)
                   :auto_start (if (ledger-entry-auto-start e) t :false)
                   :approved_at (ledger-entry-approved-at e)))
                entries))))

(defun parse-resident-ledger (text)
  (let* ((doc (json:parse-json text :reject-duplicates t))
         (ver (json:json-field doc "version"))
         (rows (json:json-records doc "rules")))
    (unless (and (eql ver 1) (= 2 (hash-table-count doc))
                 (<= (length rows) +max-resident-rules+))
      (error "Invalid resident authorization ledger."))
    (let ((seen nil))
      (loop for row across rows
            for name = (json:json-field row "name")
            for sha = (json:json-field row "sha256")
            for folder = (json:json-field row "folder")
            for auto = (json:json-field row "auto_start")
            for at = (json:json-field row "approved_at")
            unless (and (hash-table-p row) (= 5 (hash-table-count row))
                        (valid-name-p name) (not (member name seen :test #'string=))
                        (valid-sha256-p sha)
                        (valid-ledger-folder-p folder)
                        (member auto '(t :false))
                        (typep at '(integer 0 *)))
              do (error "Invalid resident ledger entry.")
            do (push name seen)
            collect (make-ledger-entry :name name :sha256 sha :folder folder
                                       :auto-start (eq auto t) :approved-at at)))))

(defun read-resident-ledger ()
  (let ((path (resident-ledger-path)))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (let ((size (file-length in)))
          (unless (<= 1 size +max-ledger-bytes+) (error "Resident ledger too large."))
          (let ((text (make-string size)))
            (parse-resident-ledger (subseq text 0 (read-sequence text in)))))))))

(defun write-resident-ledger (entries)
  (let ((path (resident-ledger-path)))
    (if (null entries)
        (when (probe-file path) (delete-file path))
        (progn
          (ensure-directories-exist path)
          (uiop:with-temporary-file (:stream out :pathname temp :directory (patch-directory)
                                     :prefix "resident-" :type "tmp" :direction :output
                                     :external-format :utf-8)
            (write-line (ledger-text entries) out)
            (finish-output out)
            (when (> (file-length out) +max-ledger-bytes+) (error "Resident ledger exceeds 64 KiB."))
            (uiop:rename-file-overwriting-target temp path))))))

(defun upsert-ledger-entry (entry)
  (let* ((existing (or (ignore-errors (read-resident-ledger)) nil))
         (without (remove (ledger-entry-name entry) existing :key #'ledger-entry-name :test #'string=)))
    (when (>= (length without) +max-resident-rules+)
      (error "Use at most ~D resident rules." +max-resident-rules+))
    (write-resident-ledger (append without (list entry)))))

(defun remove-ledger-entry (name)
  (let* ((existing (or (ignore-errors (read-resident-ledger)) nil))
         (next (remove name existing :key #'ledger-entry-name :test #'string=)))
    (unless (= (length existing) (length next))
      (write-resident-ledger next))))

;;; Session-owned resident rule runtime host.
(defclass resident-rule ()
  ((name :initarg :name :accessor rule-name)
   (digest :initarg :digest :initform nil :accessor rule-digest)
   (parts :initarg :parts :initform nil :accessor parts)
   (folder-path :initarg :folder-path :initform nil :accessor rule-folder-path)
   (auto-start-p :initarg :auto-start-p :initform nil :accessor rule-auto-start-p)
   (approved-at :initarg :approved-at :initform 0 :accessor rule-approved-at)
   (status :initarg :status :initform :stopped :accessor rule-status)
   (status-reason :initarg :status-reason :initform "" :accessor rule-status-reason)
   (armed :initform nil :accessor armed)
   (listener :initform nil :accessor event-listener)
   (editors :initform nil :accessor editors)
   (pulses :initform nil :accessor pulses)
   (run :initform nil :accessor current-run)
   (runs :initform nil :accessor recent-runs)
   (counter :initform 0 :accessor run-counter)
   (busy :initform nil :accessor dispatching-p)))

(defmethod target ((rule resident-rule)) (declare (ignore rule)) nil)
(defmethod closed-p ((rule resident-rule)) (declare (ignore rule)) nil)
(defmethod reviewing ((rule resident-rule)) (declare (ignore rule)) nil)

(defstruct resident-state
  (bootstrapped-p nil)
  (locked-p nil)
  (rules nil))

(defvar *resident-sessions* nil) ; alist of (session . resident-state)

(declaim (ftype function new-window open-conductor-resident refresh-resident-pane))

(defun find-resident-state (session)
  (when session (cdr (assoc session *resident-sessions* :test #'eq))))

(defun ensure-resident-state (session)
  (when session
    (or (find-resident-state session)
        (let ((st (make-resident-state)))
          (push (cons session st) *resident-sessions*)
          st))))

(defun resident-rules-for-session (session)
  (let ((st (find-resident-state session)))
    (when st (resident-state-rules st))))

(defun find-resident-rule (session name)
  (find name (resident-rules-for-session session) :key #'rule-name :test #'string=))

(defun attached-window-for-rule (session rule)
  (when (and session rule)
    (do-studios (app session window)
      (when (eq rule (attached-rule app))
        (return-from attached-window-for-rule (values window app))))))

;;; Dynamic Front Panel badge + top-bar segment (0 px / 0 B when 0 rules active).
(defvar *resident-chrome-key* nil)
(defvar *resident-badge-text* "RULES 0")
(defvar *resident-badge-led* :off)
(defvar *resident-top-text* nil)

(defun resident-top-segment ()
  *resident-top-text*)

(defun build-resident-badge ()
  (ui-row :gap 4 :padding 2
    (make-instance 'ui-status-led :id :resident-bar-led :state *resident-badge-led*)
    (ui-btn *resident-badge-text* (lambda () (invoke-command 'open-conductor-resident nil))
            :id :resident-bar-btn :font :mono-small
            :hint "Inspect or stop running Conductor resident rules")))

(defun sync-resident-chrome (&optional (session session:*active-session*))
  (let ((running 0) (paused 0) (errored 0))
    (dolist (rule (resident-rules-for-session session))
      (case (rule-status rule)
        (:running (incf running))
        (:paused (incf paused))
        (:error (incf errored))))
    (let* ((active (or (plusp running) (plusp paused) (plusp errored)))
           (led (cond ((plusp errored) :err) ((plusp running) :ok) ((plusp paused) :warn) (t :off)))
           (text (cond ((plusp errored) (format nil "ERR ~D" errored))
                       ((plusp running) (format nil "RULES ~D" running))
                       ((plusp paused) "PAUSED")
                       (t "RULES 0")))
           (key (list active led text)))
      (unless (equal key *resident-chrome-key*)
        (setf *resident-chrome-key* key
              *resident-badge-text* text
              *resident-badge-led* led
              *resident-top-text* (when active text))
        (when (or active (find :conductor-rules (fp:list-bar-items) :key #'fp:instrument-name))
          (fp:define-bar-widget :conductor-rules
            :bar :front-panel :slot :right :order 10 :width 88
            :enabled-p active
            :builder #'build-resident-badge
            :doc "Running Conductor resident rules"))))))

(fp:define-top-bar-segment :conductor-rules #'resident-top-segment :order 25)

(defun sync-resident-ui (&optional (session session:*active-session*) rule)
  (sync-resident-chrome session)
  (when session
    (do-studios (app session)
      (when (or (eq rule (attached-rule app)) (showing-resident-p app) (null rule))
        (refresh app)))))

(defun resident-source-summary (rule)
  (let* ((src (source-node (parts rule)))
         (op (and src (part-op src))))
    (cond ((eq op :folder) (format nil "Folder: ~A" (or (rule-folder-path rule) "(unset)")))
          (src (title src))
          (t "Incomplete"))))

(defun resident-status-text (rule)
  (ecase (rule-status rule)
    (:running "RUNNING")
    (:paused "PAUSED (Locked)")
    (:stopped "STOPPED")
    (:error (if (plusp (length (rule-status-reason rule)))
                (format nil "ERROR: ~A" (rule-status-reason rule))
                "ERROR"))))

(defun eligible-resident-p (parts)
  (let ((plan (graph-order parts :complete t)))
    (when (by-op plan :afterimage)
      (error "External Afterimage bindings need an open Conductor window. Embed an instrument or use notifications to run resident."))
    plan))

(defun resident-editor-for-control (session descriptor active-only)
  (dolist (rule (resident-rules-for-session session))
    (when (and (or (not active-only) (eq :running (rule-status rule)))
               (editor-for-control rule descriptor active-only))
      (return-from resident-editor-for-control
        (or (attached-window-for-rule session rule) rule)))))

(defun resident-accept-instrument (session ticket snapshot)
  (dolist (rule (resident-rules-for-session session))
    (let ((studio (find ticket (editors rule) :key #'studio-ticket)))
      (when (current-studio-p studio)
        (if snapshot
            (if (armed rule)
                (return-from resident-accept-instrument
                  (values t "Stop this resident rule in Conductor before applying edits."))
                (return-from resident-accept-instrument
                  (values t "Open this board in Conductor to edit and re-approve it.")))
            (progn
              (open-resident-rule-window session rule)
              (return-from resident-accept-instrument (values t t)))))))
  (values nil nil))

(defun start-resident-rule-instance (session rule &key reveal-app)
  (unless (and session (sh:available-p session))
    (error "The desktop is unavailable."))
  (let* ((plan (eligible-resident-p (parts rule)))
         (source (source-node plan))
         (listener (start-listener rule source (rule-folder-path rule))))
    (unwind-protect
         (progn
           (when (by-op plan :instrument)
             (unwind-protect (prepare-instruments rule plan)
               (when reveal-app (reveal-board reveal-app))))
           (setf (armed rule) plan
                 (event-listener rule) (activate-listener listener)
                 (rule-status rule) :running
                 (rule-status-reason rule) ""
                 listener nil))
      (when listener (close-listener listener)))
    (sync-resident-ui session rule)
    rule))

(defun stop-resident-rule (session rule &key (status :stopped) (reason "") forget-runs detach-studios)
  (when rule
    (when (event-listener rule)
      (close-listener (event-listener rule))
      (setf (event-listener rule) nil))
    (setf (armed rule) nil (pulses rule) nil)
    (release-instruments rule)
    (when detach-studios
      (detach-editors rule))
    (when forget-runs
      (mapc #'withdraw-notices (recent-runs rule))
      (setf (recent-runs rule) nil (current-run rule) nil))
    (setf (rule-status rule) status (rule-status-reason rule) reason)
    (sync-resident-ui session rule)))

(defun pause-resident-rules (session)
  (let ((st (find-resident-state session)))
    (when st
      (setf (resident-state-locked-p st) t)
      (dolist (rule (resident-state-rules st))
        (when (eq :running (rule-status rule))
          ;; Suspend watches/timers, release instrument drives, and wipe all private
          ;; runs/logs/notifications while locked. Keep editor windows for clean resume.
          (stop-resident-rule session rule :status :paused :reason "Paused while locked"
                              :forget-runs t :detach-studios nil)))
      (sync-resident-ui session))))

(defun resume-resident-rules (session)
  (let ((st (find-resident-state session)))
    (when st
      (setf (resident-state-locked-p st) nil)
      (dolist (rule (resident-state-rules st))
        (when (eq :paused (rule-status rule))
          (handler-case
              (progn
                ;; If an instrument window was closed/replaced while locked, do not
                ;; silently respawn it — stop this rule with a clear reason.
                (when (by-op (parts rule) :instrument)
                  (dolist (node (parts rule))
                    (when (instrument-node-p node)
                      (let ((studio (node-studio rule node)))
                        (unless (current-studio-p studio)
                          (error "Instrument closed or replaced while locked."))))))
                (start-resident-rule-instance session rule))
            (error (e)
              (stop-resident-rule session rule :status :error :reason (princ-to-string e)
                                  :detach-studios t)))))
      (sync-resident-ui session))))

(defun teardown-resident-session (session)
  (let ((st (find-resident-state session)))
    (when st
      (dolist (rule (resident-state-rules st))
        (stop-resident-rule session rule :status :stopped :forget-runs t :detach-studios t))
      (setf *resident-sessions* (delete session *resident-sessions* :key #'car :test #'eq))))
  (sync-resident-chrome nil))

(defun stop-all-resident-rules (&optional (session session:*active-session*))
  "Stop every running or paused resident rule in SESSION."
  (let ((st (find-resident-state session)) (count 0))
    (when st
      (setf (resident-state-locked-p st) nil)
      (dolist (rule (resident-state-rules st))
        (when (member (rule-status rule) '(:running :paused :error))
          (incf count)
          (stop-resident-rule session rule :status :stopped :reason "" :detach-studios t))))
    (when session
      (do-studios (app session)
        (when (attached-rule app)
          (detach-window-from-rule app :keep-runs t))))
    (sync-resident-ui session)
    count))

(defun bootstrap-resident-rules (session)
  ;; Run once per session when unlocked. Only auto-start explicitly opted-in
  ;; ledger entries whose on-disk board still matches its approved SHA-256.
  (when (and session (sh:available-p session))
    (let ((st (ensure-resident-state session)))
      (unless (resident-state-bootstrapped-p st)
        (setf (resident-state-bootstrapped-p st) t)
        (let ((entries (ignore-errors (read-resident-ledger))))
          (dolist (entry entries)
            (let* ((name (ledger-entry-name entry))
                   (rule (or (find-resident-rule session name)
                             (let ((r (make-instance 'resident-rule
                                                     :name name
                                                     :digest (ledger-entry-sha256 entry)
                                                     :folder-path (ledger-entry-folder entry)
                                                     :auto-start-p (ledger-entry-auto-start entry)
                                                     :approved-at (ledger-entry-approved-at entry))))
                               (push r (resident-state-rules st))
                               r))))
              (handler-case
                  (let* ((parts (read-patch name))
                         (digest (patch-digest parts)))
                    (setf (parts rule) parts)
                    (cond
                      ((not (string= digest (ledger-entry-sha256 entry)))
                       (setf (rule-status rule) (if (ledger-entry-auto-start entry) :error :stopped)
                             (rule-status-reason rule) "Board changed — review and approve again"))
                      ((ledger-entry-auto-start entry)
                       (start-resident-rule-instance session rule))
                      (t
                       (setf (rule-status rule) :stopped (rule-status-reason rule) ""))))
                (error (e)
                  (setf (rule-status rule) (if (ledger-entry-auto-start entry) :error :stopped)
                        (rule-status-reason rule) (princ-to-string e))))))
          (setf (resident-state-rules st) (nreverse (resident-state-rules st)))
          (when entries (sync-resident-ui session)))))))

(defun dispatch-resident-event (rule sample)
  (when (and (eq :running (rule-status rule)) (armed rule) (not (dispatching-p rule)))
    (let ((session session:*active-session*))
      (setf (dispatching-p rule) t)
      (unwind-protect
           (handler-case
               (let ((run (start-run (armed rule) sample)))
                 (when (build-result-p sample) (expire-pulses rule))
                 (setf (current-run rule) run (run-number run) (incf (run-counter rule))
                       (run-time run) (get-universal-time))
                 (remember-run rule run)
                 (loop for record = (step-run run) while record do (act rule record))
                 (sync-resident-ui session rule)
                 (multiple-value-bind (win app) (attached-window-for-rule session rule)
                   (declare (ignore win))
                   (when (and app (not (reviewing app)) (not (tracing-module-p app)))
                     (message-line app (trace-status run t)))))
             (error (e)
               (stop-resident-rule session rule :status :error :reason (princ-to-string e)
                                   :detach-studios t)))
        (setf (dispatching-p rule) nil)))))

(defun handle-resident-listener-error (rule err)
  (stop-resident-rule session:*active-session* rule :status :error :reason (princ-to-string err)
                      :detach-studios t))

(defun dispatch-resident-pin (session item)
  (let ((rgba nil) (computed nil))
    (dolist (rule (resident-rules-for-session session))
      (when (and (eq :running (rule-status rule)) (by-op (armed rule) :pin))
        (unless computed
          (let ((c (sh:item-color item)))
            (setf rgba (if (typep c '(unsigned-byte 32)) c :other) computed t)))
        (dispatch-resident-event rule rgba)))))

(defun dispatch-resident-build (session snapshot-fn)
  (dolist (rule (resident-rules-for-session session))
    (when (and (eq :running (rule-status rule)) (by-op (armed rule) :build))
      (dispatch-resident-event rule (funcall snapshot-fn)))))

(defun enqueue-resident-desktop-event (session source event-fn)
  (dolist (rule (resident-rules-for-session session))
    (when (eq :running (rule-status rule))
      (let ((listener (event-listener rule)))
        (when (and listener (eq source (listener-source listener)))
          (enqueue-event listener (funcall event-fn)))))))

(defun check-resident-editors (session rule now)
  (let ((attached-app (nth-value 1 (attached-window-for-rule session rule))))
    (dolist (studio (editors rule))
      (cond
        ((not (current-studio-p studio))
         (setf (editors rule) (remove studio (editors rule)))
         (stop-resident-rule session rule :status :error :reason "Instrument closed or replaced."
                             :detach-studios t)
         (return))
        (t
         (dolist (r (studio-routes studio))
           (unless (valid-target-p (route-target r))
             (stop-resident-rule session rule :status :error
                                 :reason "Instrument changed. Check its controls and start again."
                                 :detach-studios t)
             (return-from check-resident-editors))
           (let* ((v (studio-call "LIVE-TARGET-LEVEL" (getf (route-target r) :handle)))
                  (mark (when v (round (* 100 v)))))
             (unless (eql mark (route-meter r))
               (setf (route-meter r) mark)
               (when attached-app (ui-invalidate (board attached-app))))))
         (when attached-app (refresh-picture attached-app studio now)))))))

(defun check-resident-rules (session)
  (let ((st (find-resident-state session)))
    (when st
      (when (and (resident-state-locked-p st) (sh:available-p session))
        (resume-resident-rules session))
      (let ((rules (resident-state-rules st)))
        (when rules
          (let ((now (get-internal-real-time)))
            (dolist (rule rules)
              (when (eq :running (rule-status rule))
                (when (pulses rule) (expire-pulses rule now))
                (when (event-listener rule)
                  (if (sh:available-p session)
                      (poll-listener rule (event-listener rule) now)
                      (pause-resident-rules session)))
                (when (editors rule) (check-resident-editors session rule now))))))))))

;;; Window attachment, resident promotion, revocation, and toast click-through.
(defun attach-window-to-rule (app rule)
  (when (and (armed app) (null (attached-rule app)))
    (disarm app))
  (clear-gesture (board app))
  (detach-editors app)
  (setf (attached-rule app) rule
        (parts app) (copy-graph (parts rule))
        (selected app) (when (parts rule) (part-id (first (parts rule))))
        (selection app) nil
        (module-view app) nil
        (reviewing app) nil
        (showing-runs-p app) nil
        (showing-resident-p app) nil
        (current-run app) nil
        (target app) nil
        (ui-value (widget app :name)) (rule-name rule)
        (ui-value (widget app :folder-path)) (or (rule-folder-path rule) ""))
  (fit-board (board app))
  (refresh app))

(defun detach-window-from-rule (app &key keep-runs)
  (let ((rule (attached-rule app)))
    (when rule
      (setf (attached-rule app) nil)
      (when keep-runs
        (setf (recent-runs app) (copy-list (recent-runs rule))
              (current-run app) (current-run rule)
              (run-counter app) (max (run-counter app) (run-counter rule))))
      (refresh app))))

(defun open-resident-rule-window (session rule &optional run)
  ;; Single-owner attachment: reuse an already-attached window for RULE if open.
  (multiple-value-bind (existing existing-app) (attached-window-for-rule session rule)
    (let ((win (or existing (new-window))))
      (when win
        (let ((app (or existing-app (win:native-window-app win))))
          (unless existing (attach-window-to-rule app rule))
          (session:reveal-window win)
          (if run
              (review-run app run)
              (progn
                (setf (showing-resident-p app) nil (showing-runs-p app) nil)
                (refresh app)
                (ui-focus (ui-app-root app) (board app))))
          win)))))

(defun resident-log-action (rule number)
  (let ((pointer (sb-ext:make-weak-pointer rule)))
    (lambda ()
      (let* ((r (sb-ext:weak-pointer-value pointer))
             (s session:*active-session*)
             (run (and r (sh:available-p s)
                       (member r (resident-rules-for-session s) :test #'eq)
                       (find number (recent-runs r) :key #'run-number))))
        (when run (open-resident-rule-window s r run))))))

(defun start-resident-from-app (app)
  "Save, approve, and start the current board as a session-owned resident rule."
  (require-not-editing-module app)
  (let* ((session session:*active-session*)
         (name (string-trim " " (ui-value (widget app :name))))
         (parts (copy-graph (parts app)))
         (folder (when (by-op parts :folder)
                   (let ((txt (string-trim " " (ui-value (widget app :folder-path)))))
                     (watch-path txt)
                     txt))))
    (unless (valid-name-p name)
      (error "Give this board a valid name (1-40 letters, numbers, spaces, - or _) first."))
    (eligible-resident-p parts)
    (when (attached-rule app)
      (when (eq :running (rule-status (attached-rule app)))
        (message-line app "This board is already running as a resident rule.")
        (return-from start-resident-from-app (attached-rule app)))
      (detach-window-from-rule app))
    ;; If another resident rule with this name is already running, attach instead of duplicating.
    (let ((existing (find-resident-rule session name)))
      (when (and existing (member (rule-status existing) '(:running :paused)))
        (open-resident-rule-window session existing)
        (message-line app (format nil "Attached to running resident rule ~A." name))
        (return-from start-resident-from-app existing)))
    ;; If armed locally, hand off open instrument studios to the resident rule
    ;; instead of detaching them and spawning duplicate Afterimage windows.
    (let ((handed-studios nil))
      (when (armed app)
        (release-instruments app)
        (setf handed-studios (editors app) (editors app) nil)
        (disarm app))
      ;; Save canonical board so resident.json always binds to an approved file + SHA-256.
      (write-patch name parts)
      (let* ((digest (patch-digest parts))
             (st (ensure-resident-state session))
             (rule (or (find-resident-rule session name)
                       (let ((r (make-instance 'resident-rule :name name)))
                         (when (>= (length (resident-state-rules st)) +max-resident-rules+)
                           (error "Use at most ~D resident rules." +max-resident-rules+))
                         (setf (resident-state-rules st) (append (resident-state-rules st) (list r)))
                         r)))
             (keep-auto (and (string= digest (or (rule-digest rule) "")) (rule-auto-start-p rule))))
        (setf (parts rule) parts (rule-digest rule) digest (rule-folder-path rule) folder
              (rule-auto-start-p rule) keep-auto (rule-approved-at rule) (get-universal-time))
        (when handed-studios
          (detach-editors rule)
          (setf (editors rule) handed-studios))
        (start-resident-rule-instance session rule :reveal-app app)
        (upsert-ledger-entry
         (make-ledger-entry :name name :sha256 digest :folder folder
                            :auto-start keep-auto :approved-at (rule-approved-at rule)))
        (attach-window-to-rule app rule)
        (message-line app
          (format nil "~A is now resident. Closing this window leaves it running." name))
        rule))))

(defun start-or-stop-resident (session rule)
  (cond ((member (rule-status rule) '(:running :paused))
         (stop-resident-rule session rule :status :stopped :reason "" :detach-studios t))
        (t
         (let* ((parts (read-patch (rule-name rule)))
                (digest (patch-digest parts)))
           (setf (parts rule) parts (rule-digest rule) digest
                 (rule-approved-at rule) (get-universal-time))
           (start-resident-rule-instance session rule)
           (upsert-ledger-entry
            (make-ledger-entry :name (rule-name rule) :sha256 digest
                               :folder (rule-folder-path rule)
                               :auto-start (rule-auto-start-p rule)
                               :approved-at (rule-approved-at rule)))))))

(defun toggle-resident-auto-start (session rule)
  (let* ((parts (read-patch (rule-name rule)))
         (digest (patch-digest parts))
         (next (not (rule-auto-start-p rule))))
    (when next
      (eligible-resident-p parts)
      (when (by-op parts :folder)
        (unless (valid-ledger-folder-p (rule-folder-path rule))
          (error "Open this rule and select a folder before enabling Start at login."))))
    (setf (parts rule) parts (rule-digest rule) digest (rule-auto-start-p rule) next
          (rule-approved-at rule) (get-universal-time))
    (when (and next (eq :error (rule-status rule)))
      (setf (rule-status rule) :stopped (rule-status-reason rule) ""))
    (upsert-ledger-entry
     (make-ledger-entry :name (rule-name rule) :sha256 digest
                        :folder (rule-folder-path rule) :auto-start next
                        :approved-at (rule-approved-at rule)))
    (sync-resident-ui session rule)
    next))

(defun revoke-resident-rule (session rule)
  (when rule
    (stop-resident-rule session rule :status :stopped :forget-runs t :detach-studios t)
    (let ((st (find-resident-state session)))
      (when st (setf (resident-state-rules st) (remove rule (resident-state-rules st) :test #'eq))))
    (remove-ledger-entry (rule-name rule))
    (do-studios (app session)
      (when (eq rule (attached-rule app))
        (detach-window-from-rule app :keep-runs nil)))
    (sync-resident-ui session)))
