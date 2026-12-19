;;;; MicroBench terminal. Only the event loop owns the terminal and serial FDs.
;;;; Rendering reads cached state, including project data and lock badges.

(defpackage #:generix.microbench.tui
  (:use #:cl #:generix.microbench)
  (:export #:make-tui-state #:handle-tui-key #:render-tui-frame #:run-tui #:main))
(in-package #:generix.microbench.tui)

(defstruct editor
  mode (text "") (point 0) history (index -1) (draft ""))

(defstruct tab
  board session project-override project backend envs env partitions files (file-index 0) preview
  live-p loaded-p local-files-p (part-index 0)
  lease paused-p worker job-kind job-lease progress (message "")
  (level :all) (filter "") (monitor (make-editor)) (repl (make-editor :mode :repl))
  reply)

(defstruct (tui (:constructor %make-tui))
  tabs (index 0) (view :monitor) quit-p background-p
  (escape "") (deadline 0))

(defun make-tui-state (&key boards project background-p)
  "Create disconnected board tabs. With BACKGROUND-P, run toolchain jobs off the UI thread."
  (%make-tui
   :background-p background-p
   :tabs (loop for board in boards unless (board-ignored-p board)
               collect (make-tab
                        :board board :project-override project
                        :session (make-serial-session
                                  (board-id board) :auto-reconnect-p nil
                                  :device-path (or (board-by-id-path board)
                                                   (board-device-path board)))))))

(defun current-tab (ui)
  (nth (tui-index ui) (tui-tabs ui)))

(defun message (tab control &rest args)
  (setf (tab-message tab) (apply #'format nil control args)))

(defun next-value (value choices)
  (or (second (member value choices :test #'equal)) (first choices)))

;;; The shim uses VMIN=0. On Linux even a nonblocking read can then return
;;; zero on an idle tty, which SESSION-POLL correctly treats as EOF on other
;;; FDs. VMIN=1 + O_NONBLOCK gives EAGAIN on idle and zero only on hangup.
(defun prepare-serial (session)
  (let* ((fd (session-fd session))
         (tty (sb-posix:tcgetattr fd)))
    (setf (aref (sb-posix:termios-cc tty) sb-posix:vmin) 1)
    (sb-posix:tcsetattr fd sb-posix:tcsanow tty)))

(defun sync-tab (tab lease)
  "Reconcile manual pause, exclusive use and hotplug without reopening a paused port."
  (let* ((session (tab-session tab))
         (before (session-state session))
         (old (tab-lease tab)))
    (setf (tab-lease tab) lease)
    (cond ((or lease (tab-paused-p tab))
           (unless (eq before :yielded)
             (session-yield session (if lease (lease-holder lease) "paused"))))
          ((not (eq before :connected))
           ;; Keep the by-id link through unplug/replug, even if a different
           ;; board has since been assigned the previous ttyUSB number.
           (let ((path (board-by-id-path (tab-board tab))))
             (when path (setf (session-device-path session) path))
             (when (and (or (null path) (probe-file path)) (session-reclaim session))
               (handler-case (prepare-serial session)
                 (sb-posix:syscall-error (e)
                   (session-disconnect session)
                   (message tab "~A" e)))))))
    (or (not (eq before (session-state session)))
        (not (equal (and old (lease-id old)) (and lease (lease-id lease)))))))

(defun sync-ports (ui)
  ;; Scan the lock directory once for all boards, outside the render path.
  (when (tui-tabs ui)
    (let ((locks (list-board-locks)) (changed nil))
      (dolist (tab (tui-tabs ui) changed)
        (let ((lease (or (tab-job-lease tab)
                         (find (board-id (tab-board tab)) locks
                               :key #'lease-board-id :test #'string=))))
          (when (and (tab-job-lease tab) (< (- (lease-expires-at lease) (get-universal-time)) 60))
            (let ((renewed (renew-board-lock (lease-id lease) :ttl-seconds 1800)))
              (when renewed (setf (tab-job-lease tab) renewed))))
          (when (sync-tab tab lease) (setf changed t)))))))

(defun require-port (tab)
  (let ((lease (or (tab-job-lease tab) (board-lock-status (board-id (tab-board tab))))))
    (when lease
      (sync-tab tab lease)
      (error "Locked by ~A" (lease-holder lease)))
    (unless (eq :connected (session-state (tab-session tab)))
      (error "Port is ~A" (session-state (tab-session tab))))
    (tab-session tab)))

;;; Project metadata, partitions and file snapshots. No toolchain is needed
;;; for an ordinary partitions.csv and a project's local data/ tree.

(defun local-files (dir)
  (let ((root (uiop:directory-exists-p (merge-pathnames "data/" dir))))
    (when root
      (labels ((walk (path)
                 (append
                  (loop for file in (uiop:directory-files path)
                        for stat = (sb-posix:lstat (namestring file))
                        when (sb-posix:s-isreg (sb-posix:stat-mode stat))
                          collect (make-fs-entry :path (enough-namestring file root)
                                                 :size (sb-posix:stat-size stat)
                                                 :fs-type :data))
                  (loop for sub in (uiop:subdirectories path)
                        when (equal sub (truename sub)) append (walk sub)))))
        (sort (walk root) #'string< :key #'fs-entry-path)))))

(defun file-preview (bytes)
  (let ((end (min 2048 (length bytes))))
    (if (position 0 bytes :end end)
        (loop for start from 0 below end by 16 collect
          (with-output-to-string (out)
            (loop for i from start below (min (+ 16 start) end)
                  do (format out "~2,'0X " (aref bytes i)))))
        (uiop:split-string (sb-ext:octets-to-string bytes :end end :external-format :latin-1)
                           :separator '(#\Newline)))))

(defun read-prefix (dir path)
  (with-open-file (in (merge-pathnames path (merge-pathnames "data/" dir))
                      :element-type '(unsigned-byte 8))
    (let ((buf (make-array 2048 :element-type '(unsigned-byte 8))))
      (subseq buf 0 (read-sequence buf in)))))

(defun preview-file (tab &optional port)
  (let ((file (nth (tab-file-index tab) (tab-files tab))))
    (setf (tab-preview tab) nil)
    (when (and file (eq :file (fs-entry-kind file)))
      (let ((path (fs-entry-path file)))
        (setf (tab-preview tab)
              (file-preview
               (if (tab-local-files-p tab)
                   (read-prefix (tab-project tab) path)
                   (backend-fs-read (tab-backend tab) path :partition (fs-entry-partition file)
                                    :project-dir (tab-project tab) :env (tab-env tab)
                                    :board (tab-board tab) :port port))))))))

(defun project-snapshot (tab port)
  (let* ((dir (tab-project tab))
         (backend (tab-backend tab))
         (csv (merge-pathnames "partitions.csv" dir))
         (args (list :project-dir dir :env (tab-env tab) :board (tab-board tab) :port port)))
    (setf (tab-partitions tab)
          (sort (or (and backend (copy-list (apply #'backend-partitions backend args)))
                    (and (not port) (probe-file csv)
                         (parse-partitions-csv (uiop:read-file-string csv))))
                #'< :key #'partition-offset)
          (tab-files tab) (and backend (apply #'backend-fs-list backend args))
          (tab-local-files-p tab) (not (or port (tab-files tab))))
    (when (tab-local-files-p tab) (setf (tab-files tab) (local-files dir)))
    (preview-file tab port)))

(defun read-project (tab &key cycle-env preview)
  (when (tab-job-kind tab) (error "Wait for ~A" (tab-job-kind tab)))
  (unless preview
    (setf (tab-loaded-p tab) t
          (tab-file-index tab) 0 (tab-part-index tab) 0
          (tab-files tab) nil (tab-partitions tab) nil (tab-preview tab) nil
          (tab-project tab)
          (namestring (uiop:ensure-directory-pathname
                       (or (tab-project-override tab) (board-project-dir (board-id (tab-board tab)))
                           (uiop:getcwd))))
          (tab-backend tab) (detect-project-backend (tab-project tab))
          (tab-envs tab) (when (tab-backend tab)
                           (backend-environments (tab-backend tab) (tab-project tab)))
          (tab-env tab) (if cycle-env (next-value (tab-env tab) (tab-envs tab))
                            (or (find (tab-env tab) (tab-envs tab) :test #'equal)
                                (first (tab-envs tab))))))
  (let* ((session (tab-session tab))
         (reader (if preview #'preview-file #'project-snapshot)))
    (if (tab-live-p tab)
        (progn
          (unless (and (tab-backend tab) (session-device-path session))
            (error "Device access requires a project backend and port"))
          (unwind-protect
               (with-board-lock ((session-board-id session) :session session
                                 :holder "microbench-tui" :scope "filesystem")
                 (funcall reader tab (session-device-path session)))
            (when (eq (session-state session) :connected) (prepare-serial session))))
        (funcall reader tab nil))))

;;; Jobs. The UI thread owns the lease from before dispatch until after JOIN,
;;; including errors and shutdown. A single pending line bounds progress
;;; buffering when a compiler emits output faster than the terminal draws.
(defun release-job (tab &key closing)
  (let ((lease (tab-job-lease tab)))
    (setf (tab-job-kind tab) nil (tab-job-lease tab) nil
          (tab-worker tab) nil (tab-progress tab) nil)
    (when lease
      (release-board-lock (lease-id lease))
      (unless closing (sync-tab tab (board-lock-status (board-id (tab-board tab))))))))

(defun collect-job (tab &key wait closing)
  (let ((thread (tab-worker tab)))
    (when thread
      (cond ((or wait (not (sb-thread:thread-alive-p thread)))
             (unwind-protect
                  (setf (tab-message tab) (sb-thread:join-thread thread :default "Job interrupted"))
               (release-job tab :closing closing))
             t)
            ((tab-progress tab)
             (setf (tab-message tab) (sb-ext:atomic-pop (tab-progress tab))))))))

(defun start-job (ui tab kind)
  (when (tab-job-kind tab) (error "Job already running"))
  (let* ((backend (tab-backend tab))
         (dir (tab-project tab)) (env (tab-env tab)) (board (tab-board tab))
         (port (session-device-path (tab-session tab))))
    (unless (and backend (backend-available-p backend))
      (error "No available toolchain for ~A" dir))
    (when (eq kind :flash)
      (unless (and port (probe-file port)) (error "Board port unavailable"))
      (multiple-value-bind (lease busy)
          (acquire-board-lock (board-id board) :holder "microbench-tui" :scope "flash"
                                               :ttl-seconds 1800)
        (unless lease
          (sync-tab tab busy)
          (error "Locked by ~A" (lease-holder busy)))
        (setf (tab-job-lease tab) lease)))
    (labels ((progress (line)
               (sb-ext:atomic-update (tab-progress tab) (constantly (list (strip-ansi line)))))
             (work ()
               (handler-case
                   (let ((job (ecase kind
                                (:build (backend-build backend dir :env env :board board
                                                       :on-line #'progress))
                                (:flash (backend-flash backend dir :env env :board board
                                                       :port port :on-line #'progress)))))
                     (format nil "~A ~A ~A" kind (job-status job)
                             (if (plusp (length (job-summary job))) (job-summary job)
                                 (or (car (last (job-output-lines job))) ""))))
                 (error (e) (format nil "~A failed: ~A" kind e)))))
      (unwind-protect
           (progn
             (when (tab-job-lease tab) (sync-tab tab (tab-job-lease tab)))
             (setf (tab-job-kind tab) kind)
             #+sb-thread
             (when (tui-background-p ui)
               (setf (tab-worker tab) (sb-thread:make-thread #'work :name "MicroBench toolchain")))
             (unless (tab-worker tab) (setf (tab-message tab) (work))))
        (unless (tab-worker tab) (release-job tab))))))

;;; Line editing. Keep each board's drafts and history separate. Never READ or
;;; EVAL incoming data (or uLisp forms) in the host Lisp.
(defun edit-text (editor text &optional (point (length text)))
  (setf (editor-text editor) text (editor-point editor) point))

(defun history-step (editor delta)
  (when (minusp (editor-index editor))
    (setf (editor-draft editor) (editor-text editor)))
  (let ((index (max -1 (min (+ delta (editor-index editor))
                            (1- (length (editor-history editor)))))))
    (setf (editor-index editor) index)
    (edit-text editor (if (minusp index) (editor-draft editor)
                          (nth index (editor-history editor))))))

(defun send-line (tab text repl-p)
  (let* ((session (require-port tab))
         (backend (and repl-p (find-if #'backend-ulisp-p (list-backends)))))
    (cond (backend
           (multiple-value-bind (output ok) (backend-ulisp-eval backend session text)
             (setf (tab-reply tab) (uiop:split-string output :separator '(#\Newline)))
             (message tab "~A ~A" (if ok "Evaluated" "Failed") text)))
          (t
           (let ((n (session-send-string session text :line-ending :lf)))
             (unless (= n (1+ (length (sb-ext:string-to-octets text :external-format :utf-8))))
               (error "Incomplete serial write (~D bytes)" n)))
           (message tab "Sent ~A" text)))
    (when repl-p
      (let ((editor (tab-repl tab)))
        (unless (equal text (first (editor-history editor)))
          (push text (editor-history editor))
          (let ((tail (nthcdr 99 (editor-history editor))))
            (when tail (setf (cdr tail) nil))))
        (setf (editor-index editor) -1)))))

(defun edit-key (tab editor key)
  (let ((point (editor-point editor)) (text (editor-text editor))
        (mode (editor-mode editor)))
    (case key
      ((:enter :escape)
       (when (eq key :enter)
         (case mode
           (:filter (setf (tab-filter tab) text))
           (:send (send-line tab text nil))
           (:repl (when (plusp (length text)) (send-line tab text t)))))
       (unless (eq mode :repl) (setf (editor-mode editor) nil))
       (setf (editor-index editor) -1)
       (edit-text editor ""))
      (:up (history-step editor 1))
      (:down (history-step editor -1))
      (:left (when (plusp point) (decf (editor-point editor))))
      (:right (when (< point (length text)) (incf (editor-point editor))))
      (:home (setf (editor-point editor) 0))
      (:end (setf (editor-point editor) (length text)))
      (:clear (edit-text editor ""))
      ((:backspace :delete)
       (let ((at (if (eq key :backspace) (1- point) point)))
         (when (<= 0 at (1- (length text)))
           (edit-text editor (concatenate 'string (subseq text 0 at) (subseq text (1+ at))) at))))
      (otherwise
       (when (and (characterp key) (graphic-char-p key) (< (length text) 4096))
         (edit-text editor (concatenate 'string (subseq text 0 point) (string key)
                                        (subseq text point)) (1+ point)))))))

(defun monitor-key (tab key)
  (let ((session (tab-session tab)) (editor (tab-monitor tab)))
    (case key
      (#\/ (setf (editor-mode editor) :filter) (edit-text editor (tab-filter tab)))
      (:escape (setf (tab-filter tab) ""))
      ((:enter #\i) (setf (editor-mode editor) :send))
      (#\l (setf (tab-level tab)
                 (next-value (tab-level tab) '(:all :error :warn :info :debug :verbose :raw))))
      (#\p
       (let ((lease (board-lock-status (session-board-id session))))
         (unless lease (setf (tab-paused-p tab) (not (tab-paused-p tab))))
         (sync-tab tab lease)
         (when lease (message tab "Locked by ~A" (lease-holder lease)))))
      (#\b
       (require-port tab)
       (unless (session-set-baud session (next-value (session-baud session)
                                                    '(9600 19200 38400 57600 115200 230400 460800 921600)))
         (error "Could not set baud"))
       (prepare-serial session))
      (#\r (message tab (if (session-reset (require-port tab)) "Reset sent" "Reset failed")))
      (#\B (message tab (if (session-enter-bootloader (require-port tab))
                            "Bootloader requested" "Bootloader failed"))))))

(defun flash-key (ui tab key)
  (when (tab-job-kind tab) (return-from flash-key))
  (case key
    ((:build :flash) (start-job ui tab key))
    (#\e (read-project tab :cycle-env t))
    (#\r (read-project tab))
    (#\d (unless (or (tab-live-p tab) (tab-backend tab))
           (error "Device access requires a project backend"))
         (setf (tab-live-p tab) (not (tab-live-p tab)))
         (read-project tab))
    ((:left :right)
     (setf (tab-part-index tab)
           (max 0 (min (1- (length (tab-partitions tab)))
                       (+ (tab-part-index tab) (if (eq key :left) -1 1))))))
    ((:up :down)
     (when (tab-files tab)
       (setf (tab-file-index tab)
             (mod (+ (tab-file-index tab) (if (eq key :up) -1 1)) (length (tab-files tab))))
       (read-project tab :preview t)))))

(defun active-editor (ui tab)
  (case (tui-view ui)
    (:ulisp (tab-repl tab))
    (:monitor (when (editor-mode (tab-monitor tab)) (tab-monitor tab)))))

(defun handle-tui-key (ui key)
  "Apply a decoded character or key keyword to UI. Return UI for headless replay."
  (let* ((tab (current-tab ui))
         (editor (and tab (active-editor ui tab)))
         (typing (and editor (or (not (eq (editor-mode editor) :repl))
                                 (plusp (length (editor-text editor))))))
         (digit (and (characterp key) (digit-char-p key))))
    (handler-case
        (cond
          ((or (eq key :quit) (and (not typing) (eql key #\q))) (setf (tui-quit-p ui) t))
          ((member key '(:f1 :f2 :f3))
           (setf (tui-view ui) (ecase key (:f1 :monitor) (:f2 :flash) (:f3 :ulisp))))
          ((null tab) nil)
          ((eq key :tab) (setf (tui-index ui) (mod (1+ (tui-index ui)) (length (tui-tabs ui)))))
          ((and (not typing) digit (<= 1 digit (length (tui-tabs ui))))
           (setf (tui-index ui) (1- digit)))
          (t
           (setf (tab-message tab) "")
           (cond ((and (eq (tui-view ui) :ulisp) (member key '(:room :globals :save-image)))
                  (send-line tab (ecase key (:room "(room)") (:globals "(globals)")
                                       (:save-image "(save-image)")) t))
                 (editor (edit-key tab editor key))
                 ((eq (tui-view ui) :monitor) (monitor-key tab key))
                 (t (flash-key ui tab key)))))
      (error (e) (when tab (message tab "~A" e))))
    (let ((selected (current-tab ui)))
      (when (and selected (eq (tui-view ui) :flash) (not (tab-loaded-p selected)))
        (handler-case (read-project selected)
          (error (e) (message selected "~A" e))))))
  ui)

;;; Terminal key decoding. SSH may split an SS3/CSI sequence at any byte.
(defparameter *sequences*
  '(("1" . :f1) ("2" . :f2) ("3" . :f3)
    ("OP" . :f1) ("OQ" . :f2) ("OR" . :f3)
    ("[P" . :f1) ("[Q" . :f2) ("[R" . :f3)
    ("[[A" . :f1) ("[[B" . :f2) ("[[C" . :f3)
    ("[11~" . :f1) ("[12~" . :f2) ("[13~" . :f3)
    ("[A" . :up) ("[B" . :down) ("[C" . :right) ("[D" . :left)
    ("OA" . :up) ("OB" . :down) ("OC" . :right) ("OD" . :left)
    ("[H" . :home) ("[F" . :end) ("[3~" . :delete)))

(defun input-char (ui ch now)
  (let ((key
          (cond
            ((= (char-code ch) 3) :quit)
            ((char= ch #\Escape)
             (setf (tui-escape ui) "" (tui-deadline ui) (+ now 100)) nil)
            ((plusp (tui-deadline ui))
             (let* ((seq (concatenate 'string (tui-escape ui) (string ch)))
                    (match (cdr (assoc seq *sequences* :test #'equal))))
               (cond ((or match (>= (length seq) 16)
                          (and (not (member seq '("[" "[[" "O") :test #'equal))
                               (<= 64 (char-code ch) 126)))
                      (setf (tui-deadline ui) 0)
                      match)
                     (t (setf (tui-escape ui) seq (tui-deadline ui) (+ now 100)) nil))))
            (t (case (char-code ch)
                 (2 :build) (6 :flash) (7 :globals)
                 ((8 127) :backspace) (9 :tab) ((10 13) :enter)
                 (18 :room) (19 :save-image) (21 :clear)
                 (otherwise (when (graphic-char-p ch) ch)))))))
    (when key (handle-tui-key ui key))))

(defun expire-escape (ui now)
  (when (and (plusp (tui-deadline ui)) (>= now (tui-deadline ui)))
    (setf (tui-deadline ui) 0)
    (when (zerop (length (tui-escape ui))) (handle-tui-key ui :escape))))

;;; Rendering. Every row has exactly COLS single-cell glyphs. Keep terminal
;;; controls out of all untrusted sources (serial, paths, backend output).
(defparameter *palette*
  '((:base . "14;21;32") (:panel . "26;39;56") (:active . "35;60;82")
    (:fg . "216;228;241") (:muted . "151;172;195") (:accent . "98;220;229")
    (:ok . "126;225;161") (:warn . "255;202;112") (:error . "255;126;134")
    (:debug . "192;162;255") (:info . "117;194;255") (:verbose . "151;172;195")))

(defstruct canvas rows cols color)

(defun span (text &optional (fg :fg) (bg :base) width)
  (list text fg bg width))

(defun row (canvas y &rest spans)
  (when (< -1 y (length (canvas-rows canvas)))
    (let ((remaining (canvas-cols canvas)) (color (canvas-color canvas)))
      (setf (aref (canvas-rows canvas) y)
            (with-output-to-string (out)
              (loop for (text fg bg width) in (or spans (list (span "")))
                    while (plusp remaining)
                    for size = (min remaining (or width (length text)))
                    do (when color
                         (format out "~C[38;2;~A;48;2;~Am" #\Escape
                                 (cdr (assoc fg *palette*)) (cdr (assoc bg *palette*))))
                       (loop for i below size
                             for ch = (if (< i (length text)) (char text i) #\Space)
                             do (write-char (cond ((<= 32 (char-code ch) 126) ch)
                                                  ((char= ch #\Tab) #\Space)
                                                  (t #\.)) out))
                       (decf remaining size))
              (loop repeat remaining do (write-char #\Space out))
              (when color (format out "~C[0m" #\Escape)))))))

(defun badge (tab)
  (if (tab-lease tab) :locked (session-state (tab-session tab))))

(defun board-strip (canvas ui)
  (let* ((tabs (tui-tabs ui)) (cols (canvas-cols canvas))
         (count (min (length tabs) (max 1 (floor cols 26))))
         (start (max 0 (- (1+ (tui-index ui)) count)))
         (width (floor cols (max count 1))))
    (if (null tabs)
        (row canvas 0 (span " MicroBench  /  No boards" :warn :active))
        (apply #'row canvas 0
               (loop for tab in (nthcdr start tabs) repeat count
                     for index from start
                     for board = (tab-board tab)
                     for selected = (= index (tui-index ui))
                     for bg = (if selected :active :panel)
                     for state = (badge tab)
                     for tag = (format nil " [~A] " state)
                     for dev = (or (board-device-path board) (board-id board))
                     for label = (format nil "~C~D ~A~@[ ~A~] ~A"
                                         (if selected #\> #\Space) (1+ index)
                                         (or (board-alias board) (file-namestring dev))
                                         (when (board-alias board) (file-namestring dev))
                                         (board-chip-family board))
                     append (list (span label (if selected :accent :fg) bg
                                        (max 4 (- width (length tag))))
                                  (span tag (case state (:connected :ok) (:locked :error)
                                              (otherwise :warn)) bg)))))))

(defun header (canvas ui tab)
  (board-strip canvas ui)
  (let ((cols (canvas-cols canvas)) (view (tui-view ui)))
    (flet ((nav (id text)
             (if (eq id view) (span text :base :accent) (span text :fg :panel))))
      (row canvas 1 (nav :monitor " F1 MONITOR ") (nav :flash " F2 FLASH & FS ")
           (nav :ulisp " F3 ULISP ") (span "   1-9/Tab boards   Alt+1-3 views   ^C quit" :muted :panel)))
    (when tab
      (let* ((board (tab-board tab)) (session (tab-session tab))
             (status (cond ((tab-lease tab) (format nil " LOCKED by ~A " (lease-holder (tab-lease tab))))
                           ((eq view :monitor)
                            (format nil " ~D baud  ~A  /~A " (session-baud session)
                                    (tab-level tab) (tab-filter tab)))
                           ((eq view :ulisp)
                            (if (session-ulisp-detected-p session) " uLisp detected " " uLisp serial "))
                           (t (if (tab-live-p tab) " DEVICE " " PROJECT ")))))
        (row canvas 2
             (span (format nil " ~A  /  ~A" (or (board-device-path board) (board-id board))
                           (board-chip-family board))
                   :muted :panel (max 0 (- cols (length status))))
             (span status (if (tab-lease tab) :warn :accent) :panel))))))

(defun prompt (canvas y editor)
  (let* ((label (case (editor-mode editor)
                  (:send " SEND > ") (:filter " FILTER / ") (:repl " uLisp > ")))
         (text (editor-text editor)) (point (editor-point editor))
         (start (max 0 (- (+ point (length label) 1) (canvas-cols canvas)))))
    (row canvas y (span label :base :accent)
         (span (subseq text (min start point) point) :fg :active)
         (span (if (< point (length text)) (string (char text point)) " ") :base :fg)
         (span (subseq text (min (1+ point) (length text))) :fg :active))))

(defun render-stream (canvas ui tab)
  (let* ((rows (length (canvas-rows canvas))) (end (- rows 3))
         (session (tab-session tab)) (editor (active-editor ui tab))
         (repl (eq (tui-view ui) :ulisp))
         (filter (unless repl (if (and editor (eq (editor-mode editor) :filter))
                                  (editor-text editor) (tab-filter tab))))
         (level (unless repl (tab-level tab)))
         (partial (strip-ansi (mb::%session-partial session)))
         (tail (append (when (and (plusp (length partial))
                                  (or repl (member level '(:all :raw)))
                                  (or (null filter) (search filter partial :test #'char-equal)))
                         (list partial))
                       (when repl (tab-reply tab))))
         (lines (session-lines session :level level :filter filter
                               :limit (max 0 (- end 3 (length tail))))))
    (loop for line in lines for y from 3
          for color = (case (serial-line-level line) (:raw :fg) (t (serial-line-level line)))
          do (row canvas y (span " " :muted) (span (serial-line-text line) color)))
    (loop for text in (last tail (max 0 (- end 3))) for y from (+ 3 (length lines))
          do (row canvas y (span " ") (span text :ok)))
    (unless (or lines tail)
      (row canvas 4 (span (cond (repl " Type an S-expression and press Enter.")
                                ((or (plusp (length filter)) (not (eq level :all)))
                                 " No matching lines. Esc clears the filter.")
                                (t " Waiting for serial data...")) :muted)))
    (row canvas end (span (format nil " RX ~D  TX ~D   " (session-rx-bytes session)
                                  (session-tx-bytes session)) :muted)
         (span (tab-message tab) :warn))
    (if editor (prompt canvas (- rows 2) editor)
        (row canvas (- rows 2) (span " SEND " :accent :active)
             (span " Enter to compose" :muted :panel)))
    (row canvas (1- rows)
         (span (cond (repl " ^R (room)  ^G (globals)  ^S (save-image)  Up/Down history  Esc clear")
                     (editor " Enter accept   Esc cancel   Left/Right move   ^U clear")
                     (t " / filter  l level  b baud  r reset  B bootloader  p pause/resume  q quit"))
               :fg :panel))))

(defun partition-mark (index)
  (char "123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" (mod index 35)))

(defun partition-map (partitions width)
  ;; Reserve one cell per partition before scaling, so small NVS and OTA
  ;; metadata partitions don't disappear next to a multi-megabyte app.
  (let ((size (loop for part in partitions maximize (+ (partition-offset part) (partition-size part))))
        (scale (max 0 (- width (length partitions))))
        (bar (make-string width :initial-element #\.)))
    (when (and size (plusp size))
      (loop for part in partitions for i below width
            for offset = (partition-offset part)
            for start = (max 0 (+ i (floor (* scale offset) size)))
            for end = (+ i 1 (floor (* scale (+ offset (partition-size part))) size))
            when (< start end) do (fill bar (partition-mark i) :start start :end end)))
    (format nil "[~A]" bar)))

(defun render-flash (canvas tab)
  (let* ((rows (length (canvas-rows canvas))) (cols (canvas-cols canvas))
         (parts (tab-partitions tab)) (files (tab-files tab))
         (n (min (length parts) (max 1 (floor (- rows 8) 2))))
         (start (max 0 (- (1+ (tab-part-index tab)) n)))
         (divider (+ 6 n)) (height (max 0 (- rows divider 3)))
         (first-file (max 0 (- (1+ (tab-file-index tab)) height)))
         (left (floor cols 2)))
    (row canvas 3 (span " Project  " :muted) (span (or (tab-project tab) "-")))
    (row canvas 4 (span " Backend  " :muted)
         (span (if (tab-backend tab) (string (backend-name (tab-backend tab))) "local files") :accent)
         (span "    Env  " :muted) (span (or (tab-env tab) "default") :ok))
    (row canvas 5 (span (if parts (partition-map parts (max 0 (- cols 2)))
                            " No partition table") :accent))
    (loop for part in (nthcdr start parts) repeat n for i from start
          do (row canvas (+ 6 (- i start))
                  (span (format nil (if (< cols 55) " ~C ~12A 0x~6,'0X +0x~6,'0X ~A"
                                        " ~C ~15A  offset 0x~6,'0X  size 0x~6,'0X  ~A")
                                (partition-mark i) (partition-name part)
                                (partition-offset part) (partition-size part)
                                (partition-subtype part))
                        (if (= i (tab-part-index tab)) :warn :fg))))
    (row canvas divider (span " SPIFFS / LittleFS" :accent :panel left)
         (span " Preview" :accent :panel))
    (loop for i below height for index from first-file
          for file = (nth index files) for selected = (and file (= index (tab-file-index tab)))
          do (row canvas (+ 1 divider i)
                  (span (cond (file (format nil "~C ~A  ~D B  ~A" (if selected #\> #\Space)
                                            (fs-entry-path file) (fs-entry-size file)
                                            (fs-entry-fs-type file)))
                              ((zerop i) " No files") (t ""))
                        (if selected :accent :fg) (if selected :active :base) left)
                  (span " | " :muted) (span (or (nth i (tab-preview tab)) ""))))
    (row canvas (- rows 2)
         (span (cond ((tab-job-kind tab)
                      (format nil " ~A in progress... ~A" (tab-job-kind tab) (tab-message tab)))
                     ((plusp (length (tab-message tab))) (tab-message tab))
                     (t " Left/Right partitions   Up/Down files")) :warn))
    (row canvas (1- rows)
         (span " ^B build  ^F flash  e env  d device/project  r refresh  q quit" :fg :panel))))

(defun frame-lines (ui rows cols color)
  (let* ((canvas (make-canvas :rows (make-array rows :initial-element nil) :cols cols :color color))
         (tab (current-tab ui)))
    (header canvas ui tab)
    (cond ((or (< rows 8) (< cols 38))
           (row canvas (1- rows) (span " Resize terminal (38x8 minimum)" :warn)))
          ((null tab) (row canvas 4 (span " Connect a board and restart MicroBench.  q quit" :muted)))
          ((eq (tui-view ui) :flash) (render-flash canvas tab))
          (t (render-stream canvas ui tab)))
    (let ((blank (position nil (canvas-rows canvas))))
      (when blank
        (row canvas blank)
        (nsubstitute (aref (canvas-rows canvas) blank) nil (canvas-rows canvas))))
    (canvas-rows canvas)))

(defun render-tui-frame (ui &key (rows 24) (cols 80) (color t))
  "Return a deterministic, newline-separated frame without I/O. COLOR NIL gives plain cells."
  (format nil "~{~A~^~%~}" (coerce (frame-lines ui rows cols color) 'list)))

;;; Terminal driver. Absolute positioning avoids scrolling at the lower-right
;;; cell. Only send changed rows, and cap serial-driven redraws at 30 fps.
(defun paint-changes (output lines previous)
  (loop for text across lines for i from 0
        unless (and previous (equal text (aref previous i)))
          do (format output "~C[~D;1H~A" #\Escape (1+ i) text))
  (finish-output output))

(defun read-keys (ui fd buffer now)
  (let ((count (sb-sys:with-pinned-objects (buffer)
                 (mb::%ensure-writable-octets buffer (length buffer))
                 (mb::%mb-serial-read fd (sb-sys:vector-sap buffer) (length buffer)))))
    (cond ((plusp count)
           (loop for i below count until (tui-quit-p ui)
                 do (input-char ui (code-char (aref buffer i)) now)))
          ((/= -2 count) (setf (tui-quit-p ui) t)))))

(defun event-loop (ui fd output)
  (let ((buffer (make-array 512 :element-type '(unsigned-byte 8)))
        (rows 0) (cols 0) previous (dirty t) (frame-at 0) (sync-at 0))
    (loop until (tui-quit-p ui)
          for now = (monotonic-ms) do
      ;; TIOCGWINSZ after bounded poll also catches SIGWINCH when ignored
      ;; or coalesced by the host, with no process-global handler to restore.
      (multiple-value-bind (height width) (tty-size fd)
        (unless (and (= height rows) (= width cols))
          (setf rows height cols width previous nil dirty t frame-at 0)))
      (when (expire-escape ui now) (setf dirty t))
      (dolist (tab (tui-tabs ui))
        (when (collect-job tab) (setf dirty t)))
      (when (>= now sync-at)
        (when (sync-ports ui) (setf dirty t))
        (setf sync-at (+ now 500)))
      (when (and dirty (>= now frame-at))
        (let ((frame (frame-lines ui rows cols t)))
          (paint-changes output frame previous)
          (setf previous frame dirty nil frame-at (+ now 33))))
      (let* ((tabs (tui-tabs ui))
             (fds (cons fd (loop for tab in tabs collect (session-fd (tab-session tab)))))
             (timeout (min 125 (if dirty (- frame-at now) 125)
                           (if (plusp (tui-deadline ui)) (- (tui-deadline ui) now) 125)))
             (events (poll-fds fds (max 0 timeout))))
        ;; Drain before dispatching keys: a key can yield or reopen an FD.
        (loop for tab in tabs for i from 1
              when (or (>= i (length events)) (plusp (aref events i)))
                do (session-poll (tab-session tab))
                   (setf dirty t))
        (when (logtest +poll-in+ (aref events 0))
          (read-keys ui fd buffer (monotonic-ms))
          (setf dirty t frame-at 0))
        (when (logtest (logior +poll-err+ +poll-hup+) (aref events 0))
          (setf (tui-quit-p ui) t))))))

(defun close-tabs (ui)
  (dolist (tab (tui-tabs ui))
    (unwind-protect (collect-job tab :wait t :closing t)
      (session-disconnect (tab-session tab))
      (unregister-active-session (tab-session tab)))))

(defun run-tui (ui &key (input-fd 0) (output *standard-output*))
  "Run UI on a tty until quit or hangup. Restore terminal settings even on a nonlocal exit."
  (unless (tty-enter-raw input-fd) (error "MicroBench needs an interactive terminal"))
  (unwind-protect
       (unwind-protect
            (progn
              (format output "~C[?1049h~C[?25l~C[2J" #\Escape #\Escape #\Escape)
              (finish-output output)
              (event-loop ui input-fd output))
         (unwind-protect
              (ignore-errors
                (format output "~C[0m~C[?25h~C[?1049l" #\Escape #\Escape #\Escape)
                (finish-output output))
           (tty-leave-raw input-fd)))
    (close-tabs ui)))

(defun main (args)
  "Standalone launcher entry point. Load only headless MicroBench backends."
  (let (project ids extra)
    (loop while args for option = (pop args) for value = (pop args)
          do (unless value (error "Missing value for ~A" option))
             (cond ((string= option "--project")
                    (setf project (or (uiop:directory-exists-p value)
                                      (error "No project directory ~A" value))))
                   ((string= option "--board") (push value ids))
                   ((string= option "--backend") (push value extra))
                   (t (error "Unknown option ~A" option))))
    (dolist (name '("generix/microbench-backends" "generix/microbench-platformio"
                    "generix/microbench-pio" "generix/microbench-esp-idf" "generix/microbench-espidf"
                    "generix/microbench-esptool" "generix/microbench-ulisp"))
      (when (asdf:find-system name nil)
        (handler-case (asdf:load-system name)
          (error (e) (warn "Skipping ~A (~A)" name e)))))
    (dolist (name (reverse extra)) (asdf:load-system name))
    (let* ((all (discover-boards))
           (boards (if ids
                       (remove-duplicates
                        (loop for id in (reverse ids)
                              collect (or (find-board id :boards all) (error "No board ~A" id))))
                       all))
           (ui (make-tui-state :boards boards :project project :background-p t)))
      (dolist (signal (list sb-posix:sigint sb-posix:sigterm sb-posix:sighup))
        (sb-sys:enable-interrupt signal
                                 (lambda (sig info ctx)
                                   (declare (ignore sig info ctx))
                                   (setf (tui-quit-p ui) t))))
      (run-tui ui))))
