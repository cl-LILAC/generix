;;;; Desktop views of the sanitized schema_version=1 collector snapshot.
(in-package #:generix.ai-quota)

(defun parse-json (text)
  (generix.json:parse-json text))

(defun json-field (object key &optional default)
  (generix.json:json-field object key default))

(defvar *ai-quota-state-dir*
  (uiop:ensure-directory-pathname
   (or (uiop:getenvp "AI_QUOTA_STATE_DIR")
       (merge-pathnames "ai-quota/"
                        (uiop:ensure-directory-pathname
                         (or (uiop:getenvp "XDG_STATE_HOME")
                             (merge-pathnames ".local/state/" (user-homedir-pathname))))))))
(defvar *default-ai-quota-state-dir* *ai-quota-state-dir*)
(defvar *stale-seconds* 7200)
(defun unix-now () (- (get-universal-time) 2208988800))

(defclass quota-entry ()
  ((id :initarg :id :reader quota-id)
   (name :initarg :name :accessor quota-name)
   (state :initform :unseen :accessor quota-state)
   (remaining :initform nil :accessor remaining-percent)
   (tenths :initform 0 :accessor meter-tenths)))
(defmethod (setf remaining-percent) :after (value (entry quota-entry))
  (setf (meter-tenths entry) (if value (round (* 10 value)) 0)))
(defclass ai-quota-provider (quota-entry)
  ((captured :initform nil :accessor captured)
   (subtitle :initform "" :accessor subtitle)
   (interned :initform (make-hash-table :test 'equal :weakness :value) :reader bucket-cache)
   (buckets :initform nil :accessor provider-buckets)))
(defclass ai-quota-bucket (quota-entry)
  ((record :accessor bucket-record)
   (provider :initarg :provider :reader bucket-provider)
   (countdown :initform "" :accessor countdown)))

(define-presentation-type ai-quota-provider (presentation-object) "Cached provider quota.")
(define-presentation-type ai-quota-bucket (presentation-object) "A model window or credit balance.")
(defmethod present-object ((p ai-quota-provider)) (values 'ai-quota-provider (quota-name p)))
(defmethod present-object ((b ai-quota-bucket)) (values 'ai-quota-bucket (quota-name b)))
(defun bucket-value (b)
  (if (remaining-percent b) (format nil "~D%" (round (remaining-percent b)))
      (or (json-field (bucket-record b) "display_value") "—")))
(defmethod inspect-object ((b ai-quota-bucket) (body generix.apps::item-list))
  (generix.apps::show-rows body (list (quota-name (bucket-provider b)) (quota-name b) (bucket-value b)
                                     (countdown b) (or (json-field (bucket-record b) "note") ""))))
(defmethod inspect-object ((p ai-quota-provider) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (cons (or (subtitle p) (quota-name p))
          (loop for b in (provider-buckets p) collect
            (generix.apps::item (format nil "~A   ~A" (quota-name b) (bucket-value b))
                                b 'ai-quota-bucket 'inspect-anything)))))

(defvar *providers*
  (loop for name in '("Claude" "Codex" "Agy") collect
    (make-instance 'ai-quota-provider :id (string-downcase name) :name name)))
(defun quota-providers () *providers*)
(defvar *snapshot-stamp* nil)
(defvar *snapshot-path* nil)
(defvar *snapshot-ino* -1)
(defvar *snapshot-mtime* -1)
(defvar *snapshot-size* -1)
(defvar *cached-status-dir* nil)
(defvar *cached-status-path* nil)
(defvar *cached-status-native* nil)
(defvar *headless-default-absent-p* nil)
(defvar *async-parse-lock* (sb-thread:make-mutex :name "AI Quota async parse"))
(defvar *async-parse-in-flight* nil)
(defvar *async-parse-result* nil)
(defparameter *async-parse-threshold-bytes* 65536
  "JSON snapshots larger than this are parsed off the compositor thread during background polling.")
(defvar *snapshot-message* "Waiting for status.json")
(defvar *next-check* 0)
(defvar *quota-windows* nil)
(defvar *blink-needed* nil)
(defvar *blink-lit* nil)
(defvar *next-blink* 0)

(defun validate-provider (p)
  (unless (stringp (json-field p "id")) (error "Provider has no ID"))
  (dolist (k '("quota_captured_at" "captured_at"))
    (let ((v (json-field p k))) (unless (or (null v) (realp v)) (error "Invalid ~A" k))))
  (loop for b across (generix.json:json-records p "items") do
    (unless (and (stringp (json-field b "key")) (stringp (json-field b "label"))
                 (or (null (json-field b "display_value")) (stringp (json-field b "display_value")))
                 (member (json-field b "kind") '("percent" "credits") :test #'equal))
      (error "Invalid quota item"))
    (dolist (k '("raw_remaining_pct" "remaining_pct" "resets_at"))
      (let ((v (json-field b k))) (unless (or (null v) (realp v)) (error "Invalid ~A" k))))))

(defun install-snapshot (snapshot)
  (unless (eql 1 (json-field snapshot "schema_version")) (error "Unsupported quota schema"))
  (let ((entries (generix.json:json-records snapshot "providers")))
    (map nil #'validate-provider entries)
    (dolist (p *providers*)
      (let ((data (find (quota-id p) entries :test #'equal :key (lambda (e) (json-field e "id")))))
        (setf (captured p) (or (json-field data "quota_captured_at") (json-field data "captured_at"))
              (subtitle p) (format nil "~{~A~^  /  ~}"
                                   (remove nil (list (json-field data "model") (json-field data "plan")
                                                     (json-field data "source_host"))))
              (provider-buckets p)
              (loop for record across (if data (generix.json:json-records data "items") #())
                    for id = (json-field record "key")
                    for bucket = (or (gethash id (bucket-cache p))
                                     (setf (gethash id (bucket-cache p))
                                           (make-instance 'ai-quota-bucket :id id :provider p)))
                    do (setf (bucket-record bucket) record (quota-name bucket) (json-field record "label"))
                    collect bucket))))))

(defun %status-path-cached ()
  "Resolve status.json path & native namestring once per *AI-QUOTA-STATE-DIR* value."
  (unless (equal *ai-quota-state-dir* *cached-status-dir*)
    (let* ((dir (uiop:ensure-directory-pathname *ai-quota-state-dir*))
           (path (merge-pathnames "status.json" dir)))
      (setf *cached-status-dir* *ai-quota-state-dir*
            *cached-status-path* path
            *cached-status-native* (sb-ext:native-namestring path)
            *headless-default-absent-p* nil)))
  (values *cached-status-path* *cached-status-native*))

(defun %stamp-matches-p (path ino mtime size)
  (and *snapshot-stamp*
       (equal path *snapshot-path*)
       (eql ino *snapshot-ino*)
       (eql mtime *snapshot-mtime*)
       (eql size *snapshot-size*)))

(defun %record-stamp (path ino mtime size)
  (setf *snapshot-path* path
        *snapshot-ino* ino
        *snapshot-mtime* mtime
        *snapshot-size* size
        *snapshot-stamp* (list path ino mtime size)))

(defun %start-async-snapshot-parse (path ino mtime size)
  (let ((spawn nil))
    (sb-thread:with-mutex (*async-parse-lock*)
      (unless *async-parse-in-flight*
        (setf *async-parse-in-flight* t
              spawn t)))
    (when spawn
      (sb-thread:make-thread
       (lambda ()
         (let ((res (handler-case
                        (with-open-file (in path :if-does-not-exist nil :external-format :utf-8)
                          (unless in (error "Awaiting status.json"))
                          (list :ok (parse-json (uiop:slurp-stream-string in)) path ino mtime size))
                      (error (e) (list :err (princ-to-string e))))))
           (sb-thread:with-mutex (*async-parse-lock*)
             (setf *async-parse-result* res
                   *async-parse-in-flight* nil))))
       :name "AI Quota JSON parse"))))

(defun %drain-async-snapshot ()
  (let ((res nil))
    (when *async-parse-result*
      (sb-thread:with-mutex (*async-parse-lock*)
        (setf res (shiftf *async-parse-result* nil))))
    (when res
      (cond ((eq :ok (first res))
             (destructuring-bind (nil snap path ino mtime size) res
               (handler-case
                   (progn
                     (install-snapshot snap)
                     (%record-stamp path ino mtime size)
                     (setf *snapshot-message* "Collector snapshot")
                     t)
                 (error (e)
                   (let ((msg (princ-to-string e)))
                     (unless (equal msg *snapshot-message*)
                       (setf *snapshot-message* msg *snapshot-stamp* nil)
                       t))))))
            (t
             (let ((msg (second res)))
               (unless (equal msg *snapshot-message*)
                 (setf *snapshot-message* msg *snapshot-stamp* nil)
                 t)))))))

(defun read-snapshot (&key allow-async)
  ;; Check stat metadata before opening or parsing so unchanged files do minimal work.
  (multiple-value-bind (path native) (%status-path-cached)
    (let ((stat (handler-case (sb-posix:stat native)
                  (sb-posix:syscall-error () nil))))
      (unless stat
        (when (and (null *quota-windows*)
                   (equal *ai-quota-state-dir* *default-ai-quota-state-dir*)
                   (equal (sb-ext:posix-getenv "WLR_BACKENDS") "headless"))
          (setf *headless-default-absent-p* t))
        (unless (equal "Awaiting status.json" *snapshot-message*)
          (setf *snapshot-message* "Awaiting status.json"
                *snapshot-stamp* nil)
          (return-from read-snapshot t))
        (return-from read-snapshot nil))
      (let ((ino (sb-posix:stat-ino stat))
            (mtime (sb-posix:stat-mtime stat))
            (size (sb-posix:stat-size stat)))
        (when (%stamp-matches-p path ino mtime size)
          (return-from read-snapshot nil))
        (when (> size (* 8 1024 1024))
          (unless (equal "Quota snapshot too large" *snapshot-message*)
            (setf *snapshot-message* "Quota snapshot too large" *snapshot-stamp* nil)
            (return-from read-snapshot t))
          (return-from read-snapshot nil))
        (when (and allow-async (> size *async-parse-threshold-bytes*))
          (%start-async-snapshot-parse path ino mtime size)
          (return-from read-snapshot nil))
        (handler-case
            (with-open-file (in path :if-does-not-exist nil :external-format :utf-8)
              (unless in (error "Awaiting status.json"))
              (let* ((fstat (sb-posix:fstat (sb-sys:fd-stream-fd in)))
                     (fino (sb-posix:stat-ino fstat))
                     (fmtime (sb-posix:stat-mtime fstat))
                     (fsize (sb-posix:stat-size fstat)))
                (when (> fsize (* 8 1024 1024)) (error "Quota snapshot too large"))
                (unless (%stamp-matches-p path fino fmtime fsize)
                  (install-snapshot (parse-json (uiop:slurp-stream-string in)))
                  (%record-stamp path fino fmtime fsize)
                  (setf *snapshot-message* "Collector snapshot")
                  t)))
          (error (e)
            (let ((message (princ-to-string e)))
              (unless (equal message *snapshot-message*)
                (setf *snapshot-message* message *snapshot-stamp* nil)
                t))))))))

(defun raw-percent (record)
  (when (and (equal "percent" (json-field record "kind")) (eq t (json-field record "available")))
    (let ((n (or (json-field record "raw_remaining_pct") (json-field record "remaining_pct"))))
      (when n (max 0 (min n 100))))))

(defun update-provider (p now)
  (let ((stale (and (captured p) (plusp *stale-seconds*) (>= (- now (captured p)) *stale-seconds*)))
        minimum raw-min timed pending changed
        (primary (some (lambda (b) (let ((r (bucket-record b)))
                                     (and (eq t (json-field r "primary" t)) (raw-percent r))))
                       (provider-buckets p))))
    (dolist (b (provider-buckets p))
      (let* ((r (bucket-record b)) (reset (json-field r "resets_at"))
             (past (and reset (plusp reset) (>= now reset)))
             (raw (raw-percent r)) (pct (and raw (if past 100 raw)))
             (state (cond ((and past stale) :stale-reset) (stale :stale) (past :reset)
                          ((eq t (json-field r "available")) :current) (t :unseen)))
             (minutes (and reset (plusp reset) (max 0 (ceiling (- reset now) 60))))
             (label (cond (past "Reset passed") (minutes (format nil "Resets in ~Dh ~2,'0Dm" (floor minutes 60) (mod minutes 60)))
                          (t ""))))
        (when (and pct (or (not primary) (eq t (json-field r "primary" t))))
          (setf minimum (min (or minimum pct) pct) raw-min (min (or raw-min raw) raw))
          (when (and reset (plusp reset)) (setf timed t) (unless past (setf pending t))))
        (unless (and (eql (remaining-percent b) pct) (eq (quota-state b) state)
                     (equal label (countdown b)))
          (setf (remaining-percent b) pct (quota-state b) state (countdown b) label changed t))))
    (let ((state (cond ((not (captured p)) :unseen)
                       ((and stale timed (or (> minimum raw-min) (not pending))) :stale-reset)
                       (stale :stale) (t :current))))
      (unless (and (eq state (quota-state p)) (eql minimum (remaining-percent p)))
        (setf (quota-state p) state (remaining-percent p) minimum changed t)))
    changed))

(defun cue (entry)
  (case (quota-state entry) (:stale-reset "Stale · reset passed") (:stale "Stale")
        (:unseen "Awaiting data") (:reset "Reset passed") (t "Current")))
(defun ink (entry theme)
  (case (quota-state entry)
    ((:stale :unseen) (theme-muted-fg theme)) (:stale-reset (if *blink-lit* (theme-warn-fg theme) (theme-muted-fg theme)))
    (otherwise (if (< (or (remaining-percent entry) 100) 15) (theme-err-fg theme) (theme-ok-fg theme)))))
(defun paint-meter (canvas entry x y width height theme)
  (canvas-fill-rect canvas x y width height (theme-well-base theme))
  (when (remaining-percent entry)
    (canvas-fill-rect canvas (1+ x) (1+ y) (floor (* (- width 2) (meter-tenths entry)) 1000)
                      (- height 2) (ink entry theme))))
(defclass quota-meter (ui-node) ((entry :initarg :entry :reader meter-entry)))
(defmethod ui-measure ((m quota-meter) w h) (values 90 18))
(defmethod ui-render ((m quota-meter) c theme root)
  (paint-meter c (meter-entry m) (ui-draw-x m root) (+ (ui-draw-y m root) 5) (ui-w m) 10 theme))

(defclass ai-quota-app (ui-window-app)
  ((body :initform (make-instance 'ui-vstack :gap 4 :padding 12) :reader body))
  (:default-initargs :title "AI Quota"))
(defun label (text) (make-instance 'ui-label :text text))
(defun chip (entry &key (min-w 0) primary)
  (make-instance 'ui-presentation-chip :object entry :label (quota-name entry) :min-w min-w :primary primary
                 :action (lambda (n) (invoke-command 'inspect-anything (ui-object n)))))
(defun quota-details (p)
  (make-instance 'ui-vstack :gap 3 :children
    (cons (make-instance 'ui-hstack :gap 6 :children
            (list (chip p :min-w 126 :primary t) (make-instance 'quota-meter :entry p)
                  (label (if (remaining-percent p) (format nil "~D%" (round (remaining-percent p))) "—"))
                  (label (subtitle p)) (label (cue p))))
          (loop for b in (provider-buckets p) collect
            (make-instance 'ui-hstack :gap 8 :children
              (append (list (chip b :min-w 126))
                      (when (remaining-percent b) (list (make-instance 'quota-meter :entry b :weight 1)))
                      (list (make-instance 'ui-label :text (bucket-value b) :min-w 64)
                            (make-instance 'ui-label :text (countdown b) :min-w 150))))))))
(defun update-quota-view (app)
  (ui-rebuild-children (body app)
    (cons (label *snapshot-message*)
          (loop for p in *providers* append (list (make-instance 'ui-divider) (quota-details p))))))
(defun refresh-quota (&optional (now (unix-now)) &key allow-async)
  "Reload changed sanitized data and advance cached windows to Unix time NOW."
  (let ((changed (or (%drain-async-snapshot) (read-snapshot :allow-async allow-async))))
    (dolist (p *providers*) (when (update-provider p now) (setf changed t)))
    (when changed
      (setf *blink-needed* (some (lambda (p) (find :stale-reset (provider-buckets p) :key #'quota-state)) *providers*))
      (mapc #'update-quota-view *quota-windows*))
    changed))
(defun poll-quota (fp ticks)
  (when *async-parse-result*
    (when (refresh-quota (unix-now) :allow-async t)
      (setf (fp:front-panel-dirty-p fp) t)))
  (when (>= ticks *next-check*)
    (setf *next-check* (+ ticks (* 5 internal-time-units-per-second)))
    ;; In headless tests with no quota window open and no default status.json, avoid
    ;; allocating on the 5s timer.
    (unless (and *headless-default-absent-p*
                 (null *quota-windows*)
                 (eq *ai-quota-state-dir* *default-ai-quota-state-dir*))
      (when (refresh-quota (unix-now) :allow-async t)
        (setf (fp:front-panel-dirty-p fp) t))))
  (when (and *blink-needed* (>= ticks *next-blink*))
    (setf *next-blink* (+ ticks internal-time-units-per-second)
          *blink-lit* (not *blink-lit*) (fp:front-panel-dirty-p fp) t)
    (dolist (app *quota-windows*) (ui-invalidate (ui-app-root app)))))
(pushnew 'poll-quota *panel-pollers*)

(defmethod initialize-instance :after ((app ai-quota-app) &key)
  (ui-attach (ui-app-root app) (make-instance 'ui-scroll-view :children (list (body app))))
  (push app *quota-windows*)
  (update-quota-view app))
(defmethod generix.windows:app-window-closing :after ((app ai-quota-app) win)
  (setf *quota-windows* (delete app *quota-windows*)))

(define-application ai-quota (:title "AI Quota" :default-activity :dev)
  "Inspect local quota windows and credit balances." (make-instance 'ai-quota-app))
(define-command open-ai-quota ((object presentation-object)) ()
  "Open the quota monitor." (declare (ignore object)) (generix.session:open-session-tool 'ai-quota))

(fp:define-panel-instrument :ai-quota :after :side2-agents :width 105
  :documentation "Claude, Codex and Antigravity remaining quota. Open the snapshot."
  :render-fn (lambda (inst c x y w h engine fp th)
               (declare (ignore inst h engine fp))
               (loop for p in *providers* for top from (+ y 3) by 17 do
                 (generix.session:draw-panel-text c (quota-name p) (+ x 3) (+ top 3) (bevel-ramp-fg (theme-chrome-ramp th)))
                 (paint-meter c p (+ x 54) (+ top 3) (- w 57) 8 th)))
  :click-fn (lambda (inst engine fp) (declare (ignore inst engine fp)) (open-ai-quota nil)))
