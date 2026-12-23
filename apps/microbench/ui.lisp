;;;; MicroBench desktop. Keep the headless package and its clients GUI-free.
(in-package #:generix.microbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(microbench microbench-app open-microbench poll-microbench
            microbench-send-form-to-ulisp)))

(defpackage #:generix.microbench.ui
  (:use #:cl #:generix.microbench #:generix.ui #:generix.protocol
        #:generix.canvas #:generix.theme)
  (:local-nicknames (#:async #:generix.async) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wb #:generix.workbench)
                    (#:ed #:generix.editor))
  (:export #:microbench #:microbench-app #:open-microbench #:poll-microbench
           #:microbench-send-form-to-ulisp))

(in-package #:generix.microbench.ui)

(defclass microbench-app (ui-window-app)
  ((tabs :initform nil :accessor tabs)
   (current :initform nil :accessor current)
   (watch :initform nil :accessor watch)
   (next-check :initform 0 :accessor next-check))
  (:default-initargs :title "MicroBench")
  (:documentation "A retained serial monitor, firmware workspace and uLisp console per board."))

(defvar *microbench-window* nil)

(defstruct tab
  info serial borrowed-p page button badge
  lease reclaim-p paused-p (rx 0) (tx 0) state
  project backend env (buffers (make-hash-table :test #'equal))
  (events (async:make-async-channel)) hook busy finish
  (decodes (async:make-async-channel)) decoding pending
  (mutex (sb-thread:make-mutex)) evaluating-p closed-p
  history (position -1) (draft ""))

(defun id-of (tab) (board-id (tab-info tab)))
(defun widget (tab id) (ui-find-node (tab-page tab) id))
(defun field (tab id) (ui-value (widget tab id)))

(defun edit (input text)
  (setf (ui-value input) text)
  (ui-text-set-caret input (length text)))

(defun report-status (tab text &optional (role :fg))
  (let ((label (widget tab :status)))
    (setf (ui-label-text label) text (label-color-role label) role))
  text)

(defmacro guarded (tab &body body)
  ;; Conditions from optional backends and unavailable ports belong in the tab.
  (let ((condition (gensym)))
    `(handler-case (progn ,@body)
       (error (,condition)
         (values nil (report-status ,tab (princ-to-string ,condition) :err))))))

(defun action (tab id label fn &rest args)
  (apply #'ui-btn label (lambda () (guarded tab (funcall fn))) :id id args))

(defun prompt (tab message fn &key initial (confirm "Apply"))
  (banner-open (widget tab :prompt) message :input-p (not (null initial))
               :initial-text initial :confirm-label confirm
               :on-confirm (lambda (value) (guarded tab (funcall fn value)))))

(defun editor ()
  ;; The base system provides the Editor API. Its Notes and workspace
  ;; implementations are loaded by the desktop, but not by a standalone bench.
  (unless (asdf:component-loaded-p "generix/workbench")
    (asdf:load-system "generix/workbench"))
  (let ((window (invoke-command 'open-workbench nil)))
    (unless window (error "Workbench Editor unavailable"))
    (win:native-window-app window)))

;;; One bounded, virtualized transcript for monitor, tool output and REPL.
;;; Cache the visible row index and text widths on append/filter changes.

(defstruct row text (role :fg) (level :raw) frame children)

(defclass transcript (ui-node)
  ((tab :initarg :tab :reader owner)
   (empty :initarg :empty :reader empty-label)
   (lines :initform (make-array 128 :adjustable t :fill-pointer 0) :reader lines)
   (visible :initform (make-array 128 :adjustable t :fill-pointer 0) :reader visible)
   (extent :initform 0 :accessor extent)
   (height :initform 18 :accessor row-height)
   (level :initform :all :accessor severity)
   (filter :initform "" :accessor query)
   (follow :initform t :accessor follow-p)))

(defun log-view (tab id empty)
  (ui-scroll (make-instance 'transcript :tab tab :id id :empty empty)
             :well-p t :shrink-p t :auto-hide-p t))

(defun index-row (log row)
  (when (and (or (eq (severity log) :all) (eq (severity log) (row-level row)))
             (or (zerop (length (query log)))
                 (search (query log) (row-text row) :test #'char-equal)
                 (some (lambda (child) (search (query log) (row-text child) :test #'char-equal))
                       (row-children row))))
    (flet ((add (r)
             (vector-push-extend r (visible log))
             (setf (extent log) (max (extent log) (measure-text (row-text r) :font :mono)))))
      (add row)
      (mapc #'add (row-children row)))))

(defun scroll-log (log)
  (ui-invalidate log :layout t)
  (when (follow-p log) (setf (ui-scroll-y (ui-parent log)) most-positive-fixnum)))

(defun reindex (log)
  (setf (fill-pointer (visible log)) 0 (extent log) 0)
  (loop for row across (lines log) do (index-row log row))
  (scroll-log log))

(defun append-row (log row)
  (let ((data (lines log)))
    (when (>= (length data) 4000)
      (replace data data :start2 400)
      (decf (fill-pointer data) 400)
      (reindex log))
    (vector-push-extend row data)
    (index-row log row)
    (scroll-log log)
    row))

(defun log-text (log text &optional (role :fg))
  (with-input-from-string (in text)
    (loop for line = (read-line in nil) while line do
      (append-row log (make-row :text (strip-ansi (string-right-trim '(#\Return) line))
                                :role role)))))

(defmethod ui-measure ((log transcript) w h)
  (declare (ignore h))
  (setf (row-height log) (+ 5 (nth-value 1 (font-metrics :font :mono))))
  (values (max w (+ 26 (extent log))) (+ 12 (* (row-height log) (length (visible log))))))

(defmethod ui-render ((log transcript) c theme root)
  (let* ((x (ui-draw-x log root)) (y (+ 6 (ui-draw-y log root)))
         (view (ui-parent log)) (top (ui-draw-y view root))
         (bottom (+ top (ui-h view))) (lh (row-height log)) (rows (visible log)))
    (if (zerop (length rows))
        (canvas-draw-text c (if (plusp (length (lines log))) "No matching lines" (empty-label log))
                          (+ 14 x) (+ 8 y) (theme-semantic-fg theme :muted) :font :mono)
        (loop for i from (max 0 (floor (- top y) lh)) below (length rows)
              for yy = (+ y (* i lh)) while (< yy bottom)
              for row = (aref rows i)
              for ink = (theme-semantic-fg theme (row-role row)) do
                (when (member (row-level row) '(:warn :error))
                  (canvas-fill-rect c (+ x 3) yy 3 (- lh 2) ink))
                (canvas-draw-text c (row-text row) (+ x 12) yy ink :font :mono)
                (when (row-frame row)
                  (canvas-fill-rect c (+ x 12) (+ yy lh -3)
                                    (measure-text (row-text row) :font :mono) 1 ink))))))

(defmethod ui-pointer-action ((log transcript) (button (eql 272)))
  (values :open "Open a decoded frame in Workbench Editor"))

(defmethod ui-handle-pointer ((log transcript) phase x y button mods)
  (declare (ignore x mods))
  (when (and (= button 272) (eq phase :press))
    (let* ((i (floor (- y (ui-y log) 6) (row-height log)))
           (frame (and (<= 0 i) (< i (length (visible log)))
                       (row-frame (aref (visible log) i)))))
      (when frame
        (guarded (owner log)
          (wb:open-file-at-line (editor) (backtrace-frame-file frame) (backtrace-frame-line frame)))
        t))))

(defun frame-row (frame dir)
  (let ((file (backtrace-frame-file frame)) (line (backtrace-frame-line frame)))
    (when (and file (plusp (length file)) (not (equal file "??")))
      (let ((path (if dir (merge-pathnames file (uiop:ensure-directory-pathname dir)) file)))
        (make-row :role :accent
                  :text (format nil "    > ~A   ~A~@[:~D~]"
                                (or (backtrace-frame-function frame) (backtrace-frame-pc frame))
                                file line)
                  :frame (make-backtrace-frame :file (namestring path) :line line))))))

(defun decode-pending (tab)
  ;; Batch backtraces. At most one symbolizer per tab, even during a reset loop.
  (when (and (tab-pending tab) (not (tab-decoding tab)))
    (let ((pending (nreverse (tab-pending tab))) (backend (tab-backend tab))
          (dir (tab-project tab)) (env (tab-env tab)))
      (setf (tab-pending tab) nil
            (tab-decoding tab)
            (async:submit-async-job
             (lambda ()
               (let ((elf (and dir (backend-elf-path backend dir :env env))))
                 (loop for (row . addresses) in pending
                       for frames = (backend-decode-backtrace backend addresses :project-dir dir
                                                              :env env :elf-path elf)
                       collect (cons row (loop for f in frames for child = (frame-row f dir)
                                               when child collect child)))))
             :channel (tab-decodes tab) :name "MicroBench backtrace")))))

(defun receive (tab line)
  (let* ((level (serial-line-level line)) (text (serial-line-text line))
         (role (case level (:error :err) (:warn :warn) (:info :ok)
                     (:debug :accent) (:verbose :muted) (t :fg)))
         (row (make-row :text text :level level :role role))
         (addresses (and (tab-backend tab) (extract-backtrace-addresses text))))
    (append-row (widget tab :monitor) row)
    (when addresses (push (cons row addresses) (tab-pending tab)))
    (when (or (= 2 (ui-selected-index (widget tab :views)))
              (session-ulisp-detected-p (tab-serial tab)))
      (append-row (widget tab :repl) row))))

;;; Port ownership. Only an already connected monitor may auto-reclaim.
;;; Watch the lock directory so an idle frame doesn't stat, parse or discover.

(sb-alien:define-alien-routine ("inotify_init1" init-watch) sb-alien:int (flags sb-alien:int))
(sb-alien:define-alien-routine ("inotify_add_watch" add-watch) sb-alien:int
  (fd sb-alien:int) (path sb-alien:c-string) (mask sb-alien:unsigned-int))

(defun watch-locks ()
  (let ((dir (merge-pathnames "locks/" (microbench-state-dir))))
    (ensure-directories-exist dir)
    (let ((fd (init-watch (logior sb-posix:o-nonblock #o2000000)))) ; O_CLOEXEC
      (when (>= fd 0)
        ;; close-write, moved from/to, create, delete
        (if (minusp (add-watch fd (namestring dir) #x3c8))
            (progn (sb-posix:close fd) nil)
            fd)))))

(defun lock-event-p (fd)
  (when (and fd (sb-unix:unix-simple-poll fd :input 0))
    (sb-alien:with-alien ((buffer (sb-alien:array sb-alien:char 4096)))
      (sb-unix:unix-read fd (sb-alien:alien-sap buffer) 4096))
    t))

(defun update-controls (tab)
  (let* ((s (tab-serial tab)) (state (session-state s)) (lease (tab-lease tab))
         (busy (tab-busy tab)) (ignored (board-ignored-p (tab-info tab)))
         (free (not (or ignored lease (eq state :yielded) (eq busy :eval))))
         (connected (eq state :connected))
         (enabled (and free connected))
         (banner (widget tab :lock)))
    (setf (tab-state tab) state
          (ui-visible-p (tab-badge tab)) (not (null (or lease (eq state :yielded))))
          (ui-visible-p banner) (or (ui-visible-p (tab-badge tab)) ignored)
          (ui-label-text banner)
          (cond (ignored "Ignored board   /   Restore to enable the port")
                (lease (format nil "~A   /   ~A   /   ~A"
                               (if (eq state :yielded) "Monitor yielded" "Port locked")
                               (lease-holder lease) (lease-scope lease)))
                (t (or (session-yield-reason s) "Monitor yielded")))
          (ui-label-text (widget tab :connection)) (string-upcase (symbol-name state))
          (ui-badge-led-role (widget tab :connection)) (cond (connected :ok) (lease :warn) (t :muted))
          (ui-label-text (widget tab :connect)) (if (eq state :disconnected) "Connect" "Disconnect")
          (ui-enabled-p (widget tab :connect)) free
          (ui-enabled-p (widget tab :baud)) free
          (ui-label-text (widget tab :pause)) (if (tab-paused-p tab) "Resume" "Pause")
          (ui-enabled-p (widget tab :pause)) (not (eq busy :eval)))
    (dolist (id '(:send :reset :bootloader :macro-run))
      (setf (ui-enabled-p (widget tab id)) enabled))
    (dolist (id '(:flash :erase :reload :fs-open :upload :sync))
      (setf (ui-enabled-p (widget tab id)) (and free (not busy) (not (null (tab-backend tab))))))
    (dolist (id '(:apply-project :backend :env :build))
      (setf (ui-enabled-p (widget tab id)) (not busy)))
    (dolist (id '(:eval :room :globals :save-image))
      (setf (ui-enabled-p (widget tab id)) (and free (not busy))))))

(defun observe-lock (tab lease)
  (let* ((s (tab-serial tab)) (old (tab-lease tab)))
    (setf (tab-lease tab) lease)
    (unless (eq (tab-busy tab) :eval)
      (cond
        ((and lease (member (session-state s) '(:connected :reconnecting)))
         (session-yield s (lease-scope lease))
         (setf (tab-reclaim-p tab) t))
        ((and (null lease) (tab-reclaim-p tab))
         (setf (tab-reclaim-p tab) nil)
         (when (eq (session-state s) :yielded) (session-reclaim s)))))
    (when (or (not (equal (and old (lease-id old)) (and lease (lease-id lease))))
              (not (eq (tab-state tab) (session-state s))))
      (update-controls tab))))

(defun check-port (tab)
  (when (board-ignored-p (tab-info tab)) (error "Restore this board first"))
  (when (eq (tab-busy tab) :eval) (error "Evaluation in progress"))
  (observe-lock tab (board-lock-status (id-of tab)))
  (when (or (tab-lease tab) (eq :yielded (session-state (tab-serial tab))))
    (error "Port in use")))

(defun disconnect (tab)
  (setf (tab-reclaim-p tab) nil)
  (session-disconnect (tab-serial tab))
  (unregister-active-session (tab-serial tab)))

(defun toggle-port (tab)
  (check-port tab)
  (let ((s (tab-serial tab)))
    (cond ((eq (session-state s) :disconnected)
           (unless (session-connect s)
             (report-status tab "Port unavailable. Waiting to reconnect." :warn)))
          (t (disconnect tab)))
    (update-controls tab)))

(defun transmit (tab text ending)
  (check-port tab)
  (let* ((n (session-send-string (tab-serial tab) text :line-ending ending))
         (expected (+ (length (sb-ext:string-to-octets text :external-format :utf-8))
                      (case ending (:none 0) (:crlf 2) (t 1)))))
    (unless (= n expected) (error "Serial write incomplete (~D of ~D bytes)" n expected))
    (report-status tab (format nil "Sent ~D bytes" n) :ok)))

;;; Job callbacks and serial hooks post to the same FIFO. Workers never mutate
;;; widgets. A flash can outlive its window, so its worker owns lease cleanup.

(defun job-log (tab text &optional (role :fg))
  (log-text (widget tab :output) text role))

(defun report-build (project job output header)
  ;; This runs in the UI channel drain, never on the toolchain thread.
  ;; Build is a distinct action. Flash, Erase and cancelled jobs stay local.
  (when (and (generix.shelf:available-p session:*active-session*)
             (member (job-status job) '(:success :failed :error)))
    (let* ((exit (job-exit-code job))
           (ok (and (eq (job-status job) :success) (zerop (or exit 0)))))
      (build-finished session:*active-session* :microbench (if ok :success :failed)
                      :project (or (job-project-dir job) project) :exit-code exit
                      :elapsed-ms (max 0 (- (job-finished-ms job) (job-started-ms job)))
                      ;; Stream-only tools leave no output on the job. Take
                      ;; just this invocation's rows from the bounded log.
                      ;; If the header rolled off, so did all earlier jobs.
                      :output-lines (or (job-output-lines job)
                                        (loop for i from (1+ (or (position header output :from-end t) -1))
                                              below (length output) collect (row-text (aref output i))))))))

(defun finish-work (tab reply)
  (let ((finish (tab-finish tab)) (kind (tab-busy tab)))
    (setf (tab-busy tab) nil (tab-finish tab) nil)
    (observe-lock tab (board-lock-status (id-of tab)))
    (update-controls tab)
    (cond ((not (eq (car reply) :error)) (apply finish (cdr reply)))
          ((eq kind :build)
           (funcall finish (make-bench-job :status :error :summary (princ-to-string (second reply))) t))
          (t
           (let ((text (princ-to-string (second reply))))
             (report-status tab text :err)
             (if (eq kind :eval)
                 (log-text (widget tab :repl) text :err)
                 (job-log tab text :err)))))))

(defun run-work (tab kind work finish &key (port t))
  (when (tab-busy tab) (error "~A already running" (tab-busy tab)))
  (let* ((scope (string-capitalize (symbol-name kind)))
         (eval-p (eq kind :eval))
         (lease (when port
                  (check-port tab)
                  (multiple-value-bind (new existing)
                      (acquire-board-lock (id-of tab) :holder "MicroBench" :scope scope
                                                      :ttl-seconds 3600)
                    (unless new
                      (observe-lock tab existing)
                      (error "Port in use by ~A" (lease-holder existing)))
                    new)))
         (state *state-dir-override*) (config *config-path-override*)
         (by-id *serial-by-id-dir*) (sys *sys-tty-dir*)
         (started nil))
    (unwind-protect
         (progn
           (setf (tab-busy tab) kind (tab-finish tab) finish (tab-evaluating-p tab) eval-p)
           (when lease (observe-lock tab lease))
           (update-controls tab)
           (report-status tab (format nil "~A in progress" scope) :accent)
           (async:submit-async-job
            (lambda ()
              (let ((*state-dir-override* state) (*config-path-override* config)
                    (*serial-by-id-dir* by-id) (*sys-tty-dir* sys))
                (unwind-protect (funcall work)
                  (when eval-p
                    (sb-thread:with-mutex ((tab-mutex tab))
                      (setf (tab-evaluating-p tab) nil)
                      (when (and (tab-closed-p tab) (not (tab-borrowed-p tab)))
                        (session-disconnect (tab-serial tab)))))
                  (when lease (release-board-lock (lease-id lease))))))
            :name (format nil "MicroBench ~A" scope) :channel (tab-events tab))
           (setf started t))
      (unless started
        (when lease (release-board-lock (lease-id lease)))
        (setf (tab-busy tab) nil (tab-evaluating-p tab) nil (tab-finish tab) nil)
        (observe-lock tab (board-lock-status (id-of tab)))
        (update-controls tab)))))

;;; Partition geometry uses actual offsets, including gaps. All captions are
;;; prepared when the project or environment changes.

(defclass partition-map (ui-node)
  ((regions :initform nil :accessor regions)
   (capacity :initform 1 :accessor capacity))
  (:default-initargs :min-h 34))

(defun set-map (tab partitions)
  (let ((map (widget tab :map)))
    (setf (capacity map) (loop for p in partitions
                               maximize (+ (partition-offset p) (partition-size p)) into end
                               finally (return (max 1 (or end 1))))
          (regions map)
          (loop for p in partitions for i from 0
                collect (list p (nth (mod i 5) '(:accent :ok :warn :kw :def))
                              (format nil "~A   ~:D KiB" (partition-name p)
                                      (round (partition-size p) 1024))))
          (ui-node-tooltip map)
          (when partitions
            (format nil "~{~A~^~%~}"
                    (loop for p in partitions
                          collect (format nil "0x~6,'0X  ~A  ~A  ~:D bytes"
                                          (partition-offset p) (partition-name p)
                                          (partition-subtype p) (partition-size p)))))
          (ui-label-text (widget tab :layout))
          (if partitions
              (format nil "~D regions   /   ~:D KiB mapped" (length partitions)
                      (ceiling (capacity map) 1024))
              "No partition table"))
    (ui-invalidate map)))

(defmethod ui-render ((map partition-map) c theme root)
  (let ((x (ui-draw-x map root)) (y (ui-draw-y map root))
        (w (ui-w map)) (h (ui-h map)) (size (capacity map)))
    (canvas-fill-rect c x y w h (theme-well-base theme))
    (canvas-stroke-rect c x y w h 1 (theme-hairline theme))
    (with-widget-clip (c x y w h)
      (loop for (p role caption) in (regions map)
            for left = (+ x (floor (* w (partition-offset p)) size))
            for width = (max 1 (1- (floor (* w (partition-size p)) size)))
            for bg = (theme-semantic-fg theme role)
            do (canvas-fill-rect c left (+ y 2) width (max 0 (- h 4)) bg)
               (when (> width 36)
                 (with-widget-clip (c left y width h)
                   (canvas-draw-text c caption (+ left 7) (+ y 9) (auto-contrast-fg bg)
                                     :font :mono-small)))))))

(defun project-partitions (backend args dir)
  (let ((result (and backend (apply #'backend-partitions backend args)))
        (path (and dir (merge-pathnames "partitions.csv" (uiop:ensure-directory-pathname dir)))))
    (cond ((stringp result) (parse-partitions-csv result))
          (result result)
          ((and path (probe-file path)) (parse-partitions-csv (uiop:read-file-string path))))))

(defun port-path (tab)
  (let ((board (tab-info tab)))
    (or (board-by-id-path board) (board-device-path board))))

(defun backend-args (tab)
  (list :project-dir (tab-project tab) :env (tab-env tab)
        :board (tab-info tab) :port (port-path tab)))

(defun fs-key (entry)
  (list (fs-entry-partition entry) (fs-entry-path entry)))

(defun reload-project (tab)
  (let ((backend (tab-backend tab)) (args (backend-args tab))
        (dir (tab-project tab)) (table (widget tab :files)))
    (run-work
     tab :scan
     (lambda ()
       (let ((parts (project-partitions backend args dir)))
         (multiple-value-bind (files issue)
             (ignore-errors (and backend (apply #'backend-fs-list backend args)))
           (values parts files issue))))
     (lambda (parts files issue)
       (set-map tab parts)
       (let ((selection (ui-value table)))
         (setf (ui-rows table)
               (loop for f in files when (eq (fs-entry-kind f) :file)
                     collect (list f (fs-entry-path f) (string (fs-entry-fs-type f))
                                   (format nil "~:D" (fs-entry-size f))))
               (ui-value table) (or (and selection (find (fs-key selection) files
                                                        :test #'equal :key #'fs-key))
                                    (caar (ui-rows table)))))
       (cond (issue (report-status tab (princ-to-string issue) :warn))
             (backend (report-status tab (format nil "~D files" (length (ui-rows table))) :ok))
             (t (report-status tab "No toolchain registered. Serial tools available." :warn))))
     :port (not (null backend)))))

(defun replace-picker (tab id prefix options selected on-change)
  (ui-rebuild-children
   (widget tab id)
   (list (make-instance 'ui-cycle-button :options options :prefix prefix
                        :value (or selected "Default") :weight 1
                        :on-change (lambda (node value)
                                     (declare (ignore node))
                                     (guarded tab (funcall on-change value)))))))

(defun baud-picker (tab baud)
  (let ((s (tab-serial tab)))
    (unless (= baud (session-baud s)) (session-set-baud s baud))
    (replace-picker tab :baud "Baud  "
                    (sort (adjoin baud (list 9600 19200 38400 57600 115200 230400 460800 921600))
                          #'<)
                    baud (lambda (value)
                           (check-port tab)
                           (unless (or (session-set-baud s value) (minusp (session-fd s)))
                             (error "Unsupported baud rate"))))))

(defun choose-env (tab env &key scan)
  (setf (tab-env tab) env)
  (clrhash (tab-buffers tab))
  (setf (ui-rows (widget tab :files)) nil (ui-value (widget tab :files)) nil)
  (set-map tab nil)
  (when (and (tab-backend tab) (tab-project tab)
             (eq (session-state (tab-serial tab)) :disconnected))
    (let ((baud (ignore-errors (backend-monitor-baud (tab-backend tab) (tab-project tab) :env env))))
      (when (typep baud '(integer 1)) (baud-picker tab baud))))
  (when scan (reload-project tab)))

(defun choose-backend (tab backend &key scan)
  (let ((envs (and backend (tab-project tab)
                   (ignore-errors (backend-environments backend (tab-project tab))))))
    (setf (tab-backend tab) backend)
    (replace-picker tab :env "Env  " envs (first envs)
                    (lambda (env) (choose-env tab env :scan t)))
    (update-controls tab)
    (choose-env tab (first envs) :scan scan)))

(defun set-project (tab dir &key scan)
  (setf (tab-project tab) dir)
  (let* ((backends (list-backends))
         (backend (or (detect-project-backend dir)
                      (find-if (lambda (b) (ignore-errors (backend-available-p b))) backends)
                      (first backends))))
    (replace-picker tab :backend "Tool  "
                    (loop for b in backends collect (cons b (string (backend-name b))))
                    (or backend "None") (lambda (b) (choose-backend tab b :scan t)))
    (choose-backend tab backend :scan scan)))

(defun apply-project (tab)
  (when (tab-busy tab) (error "Wait for the running job"))
  (let* ((text (string-trim '(#\Space #\Tab) (field tab :project)))
         (dir (when (plusp (length text))
                (or (uiop:directory-exists-p text) (error "Project directory not found")))))
    (setf (ui-visible-p (widget tab :directories)) nil)
    (set-board-project (id-of tab) dir)
    (set-project tab (when dir (namestring dir)) :scan t)))

(defun browse (tab &optional path)
  (let* ((view (widget tab :directories))
         (dir (or path (uiop:directory-exists-p (field tab :project))
                  (user-homedir-pathname))))
    (cond ((and (null path) (ui-visible-p view)) (setf (ui-visible-p view) nil))
          (t
           (edit (widget tab :project) (namestring dir))
           (setf (ui-rows (widget tab :folders))
                 (cons (list (uiop:pathname-parent-directory-pathname dir) "..")
                       (loop for child in (uiop:subdirectories dir)
                             collect (list child (namestring child))))
                 (ui-visible-p view) t
                 (ui-scroll-y view) 0)))))

(defun firmware (tab kind)
  (when (tab-busy tab) (error "~A already running" (tab-busy tab)))
  (let* ((backend (tab-backend tab)) (env (tab-env tab))
         (dir (tab-project tab)) (board (tab-info tab)) (port (port-path tab))
         (output (lines (widget tab :output))) (header nil) (streamed nil)
         (emit (lambda (line)
                 (setf streamed t)
                 (async:channel-post (tab-events tab) (cons :output (copy-seq line))))))
    (setf (ui-selected-index (widget tab :views)) 1)
    (unless backend (error "No toolchain registered. Apply a project after registering a backend."))
    (unless (or dir (eq kind :erase)) (error "Apply a project directory first"))
    (job-log tab (format nil "~A   /   ~A   /   ~A" kind (backend-name backend) (or env "default"))
             :accent)
    (setf header (aref output (1- (length output))))
    (run-work
     tab kind
     (lambda ()
       (values
        (ecase kind
          (:build (backend-build backend dir :env env :board board :on-line emit))
          (:flash (backend-flash backend dir :env env :board board :port port :on-line emit))
          (:erase (backend-erase backend :board board :port port :on-line emit)))
        streamed))
     (lambda (job streamed-p)
       (unless streamed-p (dolist (line (job-output-lines job)) (job-log tab line)))
       (let ((role (if (or (member (job-status job) '(:failed :error :cancelled))
                           (not (zerop (or (job-exit-code job) 0)))) :err :ok)))
         (job-log tab (report-status tab (format nil "~A   ~A" (job-status job) (job-summary job))
                                     role) role))
       (when (eq kind :build) (report-build dir job output header)))
     :port (not (eq kind :build)))))

(defun selected-file (tab)
  (or (field tab :files) (error "Select a filesystem entry first")))

(defun open-file (tab)
  (let* ((entry (selected-file tab)) (path (fs-entry-path entry))
         (key (fs-key entry)) (buffer (gethash key (tab-buffers tab)))
         (backend (tab-backend tab)) (args (backend-args tab)))
    (if buffer
        (wb::select-buffer (editor) buffer)
        (run-work
         tab :read
         (lambda () (apply #'backend-fs-read backend path :partition (fs-entry-partition entry) args))
         (lambda (bytes)
           (when (find 0 bytes) (error "Binary file. Open a UTF-8 text file to edit."))
           ;; A remote name never becomes a local write path.
           (let ((buf (ed:make-editor-buffer
                       :name (format nil "~A ~A" (id-of tab) path)
                       :text (sb-ext:octets-to-string bytes :external-format :utf-8))))
             (wb::select-buffer (editor) buf)
             (setf (gethash key (tab-buffers tab)) buf)
             (report-status tab "Edit in Workbench, then Sync to write the buffer" :ok)))))))

(defun read-upload (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (unless (= (length bytes) (read-sequence bytes in)) (error "Incomplete read"))
      bytes)))

(defun write-file (tab path partition source)
  (let ((backend (tab-backend tab)) (args (backend-args tab)))
    (run-work
     tab :upload
     (lambda ()
       (let ((bytes (if (stringp source) (read-upload source) source)))
         (apply #'backend-fs-write backend path bytes :partition partition args)
         (length bytes)))
     (lambda (count)
       (job-log tab (format nil "Wrote ~:D bytes   ~A" count path) :ok)
       (reload-project tab)))))

(defun sync-file (tab)
  (let* ((entry (selected-file tab))
         (buf (or (gethash (fs-key entry) (tab-buffers tab))
                  (error "Open this file in Workbench first"))))
    (write-file tab (fs-entry-path entry) (fs-entry-partition entry)
                (sb-ext:string-to-octets (ed:buffer-text buf) :external-format :utf-8))))

(defun upload-file (tab)
  (prompt tab "Local file" (lambda (file)
                            (unless (uiop:file-exists-p file) (error "File not found"))
                            (let ((path (concatenate 'string "/" (file-namestring file)))
                                  (selected (field tab :files)))
                              (prompt tab (format nil "Write ~A to board?" path)
                                      (lambda (_)
                                        (declare (ignore _))
                                        (write-file tab path (and selected (fs-entry-partition selected))
                                                    file))
                                      :confirm "Upload")))
          :initial (or (tab-project tab) "") :confirm "Next"))

;;; uLisp. The source is opaque text throughout. Direct sends share the
;;; monitor's line hook, while a backend evaluator temporarily owns the FD.

(defun send-form (tab form)
  (when (or (not (stringp form)) (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) form))))
    (error "Enter a uLisp form"))
  (let* ((s (tab-serial tab))
         (backend (or (and (tab-backend tab) (backend-ulisp-p (tab-backend tab)) (tab-backend tab))
                      (find-if #'backend-ulisp-p (list-backends))))
         (log (widget tab :repl)))
    (if backend
        (run-work tab :eval
                  (lambda () (backend-ulisp-eval backend s form :timeout-ms 5000))
                  (lambda (output ok)
                    (log-text log (or output "") (if ok :ok :err))
                    (report-status tab (if ok "Evaluation complete" "Evaluation failed")
                                   (if ok :ok :err))))
        (transmit tab form :lf))
    (setf (ui-selected-index (widget tab :views)) 2)
    (log-text log (concatenate 'string "> " form) :accent)
    (push form (tab-history tab))
    (let ((last (nthcdr 99 (tab-history tab)))) (when last (setf (cdr last) nil)))
    (setf (tab-position tab) -1)
    t))

(defun workbench-form ()
  (let* ((win (and session:*active-session* (session:session-workbench-win session:*active-session*)))
         (view (and (win:native-window-live-p win) (wb:workbench-code (win:native-window-app win))))
         (buf (and view (wb:code-buffer view))))
    (when buf (or (ed:buffer-selection-text buf) (ed:buffer-form-at-point buf)))))

(define-command microbench-send-form-to-ulisp ((form presentation-object)) ()
  "Send source text, or the Workbench selection/form at point for NIL, to the active MicroBench tab.
Return true when sent or queued, or NIL and an explanation. Never evaluate source on the host."
  (let ((tab (and (win:native-window-live-p *microbench-window*)
                  (current (win:native-window-app *microbench-window*)))))
    (if tab
        (guarded tab (send-form tab (or form (workbench-form))))
        (values nil "Open MicroBench and select a board first"))))

(defun history-step (tab delta)
  (let* ((input (widget tab :form))
         (next (max -1 (min (1- (length (tab-history tab))) (+ (tab-position tab) delta)))))
    (when (= -1 (tab-position tab)) (setf (tab-draft tab) (ui-value input)))
    (setf (tab-position tab) next)
    (edit input (if (minusp next) (tab-draft tab) (nth next (tab-history tab))))
    (ui-focus (ui-root-of input) input)))

(defmethod win:app-handle-key ((app microbench-app) window engine kc ks mods state)
  (let ((tab (current app)))
    (if (and tab (= state 1) (zerop mods) (member ks '(#xff52 #xff54))
             (eq (ui-focused-node (ui-app-root app)) (widget tab :form)))
        (progn (history-step tab (if (= ks #xff52) 1 -1)) t)
        (call-next-method))))

(defun submit (tab id)
  (let ((input (widget tab id)))
    (guarded tab
      (ecase id
        (:form (send-form tab (ui-value input)))
        (:command (transmit tab (ui-value input) (field tab :ending))))
      (edit input "")
      (ui-focus (ui-root-of input) input))))

(defun macro-picker (tab)
  (let ((macros (board-macros (id-of tab))))
    (replace-picker tab :macros "Quick  " (mapcar #'car macros) (or (caar macros) "None")
                    (lambda (name)
                      (edit (widget tab :command) (cdr (assoc name macros :test #'equal)))))))

(defun macro-name (tab)
  (ui-value (first (ui-children (widget tab :macros)))))

(defun save-macro (tab)
  (let ((cmd (field tab :command)))
    (when (zerop (length cmd)) (error "Enter a command to save"))
    (prompt tab "Quick command name"
            (lambda (name)
              (when (zerop (length name)) (error "Enter a name"))
              (set-board-macros (id-of tab)
                                (acons name cmd (remove name (board-macros (id-of tab))
                                                        :key #'car :test #'equal)))
              (macro-picker tab)
              (report-status tab "Quick command saved" :ok))
            :initial "" :confirm "Save")))

(defun run-macro (tab)
  (let ((cmd (cdr (assoc (macro-name tab) (board-macros (id-of tab)) :test #'equal))))
    (unless cmd (error "Save a quick command first"))
    (transmit tab cmd (field tab :ending))))

;;; Retained pages. A tab owns all its controls, including filters and drafts.

(defun caption (text)
  (ui-lbl text :font :mono-small :color-role :accent))

(defun input (tab id &optional hint)
  (make-instance 'ui-text-input :id id :weight 1 :font :mono :tooltip hint
                 :action (lambda (n) (declare (ignore n)) (submit tab id))))

(defun monitor-page (tab)
  (ui-col :padding 6 :gap 5
    (ui-row :padding 0 :gap 6
      (make-instance 'ui-segmented-bar :id :severity :value :all :min-w 206
                     :options '((:all "All") (:error "E") (:warn "W") (:info "I")
                                (:debug "D") (:verbose "V") (:raw "Raw"))
                     :on-change (lambda (n val)
                                  (declare (ignore n))
                                  (let ((log (widget tab :monitor)))
                                    (setf (severity log) val) (reindex log))))
      (caption "FILTER")
      (make-instance 'ui-text-input :id :filter :weight 1 :font :mono
                     :on-change (lambda (n text)
                                  (declare (ignore n))
                                  (let ((log (widget tab :monitor)))
                                    (setf (query log) text) (reindex log))))
      (make-instance 'ui-toggle :label "Follow" :value t :id :follow
                     :action (lambda (n)
                               (let ((log (widget tab :monitor)))
                                 (setf (follow-p log) (ui-value n)) (scroll-log log)))))
    (log-view tab :monitor "Connect to start monitoring serial output.")
    (ui-row :padding 0
      (caption "TX")
      (input tab :command "Enter sends the command with the selected line ending")
      (make-instance 'ui-cycle-button :id :ending :value :crlf
                     :options '((:crlf "CR+LF") (:lf "LF") (:cr "CR") (:none "None")))
      (action tab :send "Send" (lambda () (submit tab :command)) :primary t))
    (ui-row :padding 0
      (ui-row :id :macros :padding 0 :weight 1)
      (action tab :macro-run "Run" (lambda () (run-macro tab)))
      (action tab :macro-save "Save command" (lambda () (save-macro tab)))
      (action tab :macro-delete "Remove"
              (lambda ()
                (set-board-macros (id-of tab)
                                  (remove (macro-name tab) (board-macros (id-of tab))
                                          :test #'equal :key #'car))
                (macro-picker tab))))))

(defun build-page (tab)
  (ui-col :padding 6 :gap 5
    (ui-row :padding 0
      (caption "PROJECT")
      (make-instance 'ui-text-input :id :project :weight 1 :font :mono
                     :tooltip "Project directory. Enter applies this path to the current board."
                     :action (lambda (n) (declare (ignore n)) (guarded tab (apply-project tab))))
      (action tab :browse "Browse" (lambda () (browse tab)))
      (action tab :apply-project "Apply" (lambda () (apply-project tab)) :primary t))
    (ui-scroll (make-instance 'ui-table :id :folders :fit-viewport-p t
                              :action (lambda (n) (guarded tab (browse tab (ui-value n)))))
               :id :directories :visible-p nil :shrink-p t :weight 0 :min-h 90 :well-p t)
    (ui-row :padding 0
      (ui-row :id :backend :padding 0)
      (ui-row :id :env :padding 0)
      (ui-lbl "" :weight 1 :shrink-p t)
      (action tab :reload "Reload map + files" (lambda () (reload-project tab))))
    (ui-well :padding 5 :gap 2
      (ui-row :padding 0
        (caption "FLASH PARTITIONS")
        (ui-lbl "" :id :layout :weight 1 :align :right :shrink-p t :font :mono-small))
      (make-instance 'partition-map :id :map))
    (make-instance 'ui-split-pane :weight 1 :ratio 0.48f0 :preserve-ratio-p t
      :children
      (list
       (ui-col :padding 0 :gap 3 :min-w 218
         (caption "SPIFFS / LITTLEFS")
         (ui-scroll (make-instance 'ui-table :id :files :headers '("File" "Type" "Bytes")
                                   :column-weights '(5 3 2) :fit-viewport-p t)
                    :shrink-p t :auto-hide-p t :well-p t)
         (ui-row :padding 0 :gap 3
           (action tab :fs-open "Open in Editor" (lambda () (open-file tab)) :weight 1
                   :tooltip "Open the selected file as a Workbench Editor buffer")
           (action tab :upload "Upload" (lambda () (upload-file tab)))
           (action tab :sync "Sync" (lambda () (sync-file tab))
                   :tooltip "Write the selected file's Workbench buffer back to this board")))
       (ui-col :padding 0 :gap 3 :min-w 144
         (caption "JOB OUTPUT")
         (log-view tab :output "Build and flash output appears here."))))))

(defun repl-page (tab)
  (flet ((quick (id form) (action tab id form (lambda () (send-form tab form)) :font :mono)))
    (ui-col :padding 6 :gap 5
      (ui-row :padding 0
        (caption "ULISP")
        (quick :room "(room)") (quick :globals "(globals)") (quick :save-image "(save-image)"))
      (log-view tab :repl "Enter a form or send the selection from Workbench Editor.")
      (ui-row :padding 0
        (caption ">")
        (input tab :form "Enter evaluates on the board. Up and Down recall previous forms.")
        (action tab :eval "Eval" (lambda () (submit tab :form)) :primary t)
        (action tab :older "Older" (lambda () (history-step tab 1)))
        (action tab :newer "Newer" (lambda () (history-step tab -1)))))))

(defun pulse (tab fn)
  (check-port tab)
  (unless (funcall fn (tab-serial tab)) (error "Serial control lines unavailable"))
  (report-status tab "Control pulse sent" :ok))

(defun board-page (tab)
  (ui-col :padding 0 :gap 4
    (ui-toolbar :raised-p t
      (ui-row :id :baud :padding 0)
      (action tab :connect "Connect" (lambda () (toggle-port tab)) :primary t)
      (action tab :reset "Reset" (lambda () (pulse tab #'session-reset)) :tooltip "Pulse DTR / RTS")
      (action tab :bootloader "Bootloader" (lambda () (pulse tab #'session-enter-bootloader)))
      (ui-lbl "" :weight 1 :shrink-p t)
      (action tab :build "Build" (lambda () (firmware tab :build)))
      (action tab :flash "Flash" (lambda () (firmware tab :flash)))
      (action tab :erase "Erase"
              (lambda ()
                (prompt tab "Erase all flash on this board?"
                        (lambda (_) (declare (ignore _)) (firmware tab :erase)) :confirm "Erase")))
      (action tab :pause "Pause"
              (lambda () (setf (tab-paused-p tab) (not (tab-paused-p tab))) (update-controls tab))
              :hint "Pause or resume serial monitoring"))
    (make-instance 'ui-confirm-banner :id :prompt)
    (make-instance 'ui-badge :id :lock :surface :pill :color-role :warn :visible-p nil)
    (make-instance 'ui-tab-view :id :views :weight 1
                   :titles '("Monitor" "Build / Flash & Partitions / FS" "uLisp REPL")
                   :children (list (monitor-page tab) (build-page tab) (repl-page tab)))
    (ui-status-bar
      (make-instance 'ui-badge :id :connection)
      (ui-lbl "Ready" :id :status :weight 1 :shrink-p t :font :mono-small)
      (make-instance 'ui-badge :id :tx :text "TX  0 B" :led-role :off :color-role :accent)
      (make-instance 'ui-badge :id :rx :text "RX  0 B" :led-role :off :color-role :ok))))

;;; Discovery is explicit. Track a board by stable ID across refreshes, keeping
;;; open sessions even when the device disappears during a reboot.

(defun new-tab (info)
  (let* ((id (board-id info))
         (existing (find-active-session id))
         (serial (or existing (make-serial-session id :device-path (or (board-by-id-path info)
                                                                       (board-device-path info)))))
         (tab (make-tab :info info :serial serial :borrowed-p (not (null existing))))
         (dir (board-project-dir id)))
    (setf (tab-page tab) (board-page tab)
          (tab-badge tab) (make-instance 'ui-badge :surface :pill :color-role :warn :text "LOCK"))
    (baud-picker tab (session-baud serial))
    (macro-picker tab)
    (edit (widget tab :project) (or dir ""))
    (set-project tab dir)
    (setf (tab-hook tab)
          (session-add-line-hook serial (lambda (s line)
                                          (declare (ignore s))
                                          (async:channel-post (tab-events tab) line))))
    (dolist (line (session-lines serial)) (receive tab line))
    tab))

(defun close-tab (tab)
  (let ((s (tab-serial tab)))
    (session-remove-line-hook s (tab-hook tab))
    (sb-thread:with-mutex ((tab-mutex tab))
      (setf (tab-closed-p tab) t)
      (unless (tab-borrowed-p tab)
        (unregister-active-session s)
        (unless (tab-evaluating-p tab) (session-disconnect s))))))

(defun select-tab (app tab)
  (let ((old (current app)))
    (when old (setf (ui-button-latched-p (tab-button old)) nil))
    (setf (current app) tab
          (ui-enabled-p (ui-widget app :alias)) (not (null tab))
          (ui-enabled-p (ui-widget app :ignore)) (not (null tab))
          (ui-label-text (ui-widget app :ignore))
          (if (and tab (board-ignored-p (tab-info tab))) "Restore" "Ignore")
          (ui-selected-index (ui-widget app :boards)) (or (position tab (tabs app)) 0))
    (when tab (setf (ui-button-latched-p (tab-button tab)) t))))

(defun tab-header (app tab)
  (let ((label (board-display-label (tab-info tab))))
    (setf (tab-button tab)
          (ui-btn label (lambda () (select-tab app tab)) :weight 1
                  :font :mono :tooltip (id-of tab) :align :center))
    (ui-row :padding 0 :gap 2 :weight 1 (tab-button tab) (tab-badge tab))))

(defun refresh-locks (app)
  (let ((leases (list-board-locks)))
    (dolist (tab (tabs app))
      (observe-lock tab (find (id-of tab) leases :key #'lease-board-id :test #'equal)))))

(defun refresh (app)
  (let* ((boards (discover-boards :include-ignored (ui-value (ui-widget app :ignored))))
         (old (tabs app))
         (found (loop for board in boards
                      for tab = (find (board-id board) old :key #'id-of :test #'equal)
                      collect (if tab (progn (setf (tab-info tab) board) tab) (new-tab board)))))
    (dolist (s (list-active-sessions))
      (unless (find (session-board-id s) found :key #'id-of :test #'equal)
        (let ((tab (find s old :key #'tab-serial)))
          (push (or tab (new-tab (make-board-info :id (session-board-id s)
                                                  :device-path (session-device-path s))))
                found))))
    (dolist (tab old)
      (unless (member tab found)
        (if (or (tab-busy tab) (not (eq (session-state (tab-serial tab)) :disconnected)))
            (push tab found)
            (close-tab tab))))
    (setf (tabs app) found)
    (ui-rebuild-children (ui-widget app :headers)
                         (loop for tab in found collect (tab-header app tab)))
    (ui-rebuild-children
     (ui-widget app :boards)
     (or (mapcar #'tab-page found)
         (list (ui-well :padding 20 :gap 6
                 (caption "SERIAL MONITOR   /   FIRMWARE   /   ULISP")
                 (ui-lbl "No boards found" :font :ui-bold)
                 (make-instance 'ui-wrapped-label :color-role :muted
                                :text "Connect a USB serial board and click Refresh, or show ignored boards to restore one.")))))
    (refresh-locks app)
    (dolist (tab found) (update-controls tab))
    (select-tab app (if (member (current app) found) (current app) (first found)))))

(defun alias-board (app)
  (let ((tab (current app)))
    (prompt tab "Board alias"
            (lambda (value)
              (let ((name (string-trim '(#\Space #\Tab) value)))
                (if (zerop (length name)) (remove-board-alias (id-of tab))
                    (set-board-alias (id-of tab) name)))
              (refresh app))
            :initial (or (board-alias (tab-info tab)) "") :confirm "Save")))

(defun toggle-ignore (app)
  (let ((tab (current app)))
    (guarded tab
      (when (tab-busy tab) (error "Wait for the running job"))
      (let ((ignore (not (board-ignored-p (tab-info tab)))))
        (set-board-ignored (id-of tab) ignore)
        (when ignore (disconnect tab))
        (refresh app)))))

(defun update-counters (tab)
  (let ((s (tab-serial tab)))
    (unless (= (session-rx-bytes s) (tab-rx tab))
      (setf (tab-rx tab) (session-rx-bytes s)
            (ui-label-text (widget tab :rx)) (format nil "RX  ~:D B" (tab-rx tab))
            (ui-badge-led-role (widget tab :rx)) :ok))
    (unless (= (session-tx-bytes s) (tab-tx tab))
      (setf (tab-tx tab) (session-tx-bytes s)
            (ui-label-text (widget tab :tx)) (format nil "TX  ~:D B" (tab-tx tab))
            (ui-badge-led-role (widget tab :tx)) :accent))))

(defun poll-tab (tab)
  (let ((s (tab-serial tab)))
    (unless (or (tab-paused-p tab) (eq (tab-busy tab) :eval)
                (tab-lease tab) (board-ignored-p (tab-info tab)))
      ;; The SBCL foreign read boxes a pointer even on EAGAIN. Only enter
      ;; the drain loop on readiness (including HUP), or to retry a lost port.
      (when (or (eq (session-state s) :reconnecting)
                (and (>= (session-fd s) 0)
                     (sb-unix:unix-simple-poll (session-fd s) :input 0)))
        (session-poll s)))
    (dolist (event (async:channel-drain (tab-events tab)))
      (cond ((serial-line-p event) (receive tab event))
            ((eq (car event) :output) (job-log tab (cdr event)))
            (t (guarded tab (finish-work tab event)))))
    (dolist (reply (async:channel-drain (tab-decodes tab)))
      (setf (tab-decoding tab) nil)
      (if (eq (car reply) :ok)
          (progn
            (loop for (row . children) in (second reply) do (setf (row-children row) children))
            (reindex (widget tab :monitor)))
          (report-status tab (princ-to-string (second reply)) :warn)))
    (when (tab-pending tab) (decode-pending tab))
    (unless (eq (tab-busy tab) :eval)
      (unless (eq (tab-state tab) (session-state s)) (update-controls tab))
      (update-counters tab))))

(defun stale-lock-p (tab)
  (let ((lease (tab-lease tab)))
    (and lease (or (lease-expired-p lease)
                   (and (plusp (lease-pid lease)) (not (pid-alive-p (lease-pid lease))))))))

(defun poll-microbench (session)
  "Drain serial data and workers on the compositor thread. Idle polling allocates nothing."
  (dolist (window (session:session-native-windows session))
    (let ((app (win:native-window-app window)))
      (when (and (typep app 'microbench-app) (win:native-window-live-p window))
        (let ((now (get-internal-real-time)))
          (when (or (lock-event-p (watch app))
                    (and (>= now (next-check app))
                         (progn (setf (next-check app) (+ now internal-time-units-per-second))
                                (or (not (watch app)) (some #'stale-lock-p (tabs app))))))
            (refresh-locks app)))
        (dolist (tab (tabs app)) (guarded tab (poll-tab tab)))))))

(defun bench-page (app)
  (ui-col :padding 6 :gap 5
    (ui-row :gap 5 :padding 0
      (ui-scroll (ui-row :id :headers :padding 0 :gap 4)
                 :min-h (+ 14 (ui-control-height)) :auto-hide-p t :shrink-p t)
      (ui-btn "Refresh" (lambda () (refresh app)) :id :refresh)
      (ui-btn "Alias" (lambda () (alias-board app)) :id :alias)
      (ui-btn "Ignore" (lambda () (toggle-ignore app)) :id :ignore)
      (make-instance 'ui-toggle :id :ignored :label "Show ignored"
                     :action (lambda (n) (declare (ignore n)) (refresh app))))
    (make-instance 'ui-deck :id :boards :weight 1)))

(defmethod initialize-instance :after ((app microbench-app) &key)
  ;; Tiling next to the Editor can leave less than the toolbar's natural
  ;; width. Keep the controls reachable, with no gutter at normal sizes.
  (ui-attach (ui-app-root app)
             (ui-scroll (bench-page app) :id :viewport :auto-hide-p t :shrink-p t))
  (setf (watch app) (ignore-errors (watch-locks)))
  (refresh app)
  (session:register-session-poller :microbench 'poll-microbench))

(defmethod win:app-window-closing :after ((app microbench-app) window)
  (dolist (tab (tabs app)) (close-tab tab))
  (when (watch app) (sb-posix:close (watch app)) (setf (watch app) nil))
  (when (eq window *microbench-window*) (setf *microbench-window* nil))
  (unless (and session:*active-session*
               (loop for other in (session:session-native-windows session:*active-session*)
                     thereis (and (not (eq other window)) (win:native-window-live-p other)
                                  (typep (win:native-window-app other) 'microbench-app))))
    (session:unregister-session-poller :microbench)))

(define-application microbench (:title "MicroBench" :default-activity :dev)
  "Monitor USB serial boards, build firmware, edit device files and send uLisp forms."
  (make-instance 'microbench-app))

(define-command open-microbench ((object presentation-object)) ()
  "Open or raise MicroBench. Ports stay closed until explicitly connected."
  (declare (ignore object))
  (let ((window (session:open-session-tool 'microbench :existing *microbench-window*)))
    (when (win:native-window-live-p window) (setf *microbench-window* window))))
