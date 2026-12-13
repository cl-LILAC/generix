;;;; Native Nyxt desk. Only the transport thread touches sockets. The desktop
;;;; publishes complete snapshots and owns every presentation and UI node.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets)
  (require :sb-posix))

(defpackage #:generix.nyxt-bridge
  (:use #:cl #:generix.protocol #:generix.ui #:generix.theme #:generix.canvas)
  (:local-nicknames (#:sock #:sb-bsd-sockets) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wm #:generix.tier1)
                    (#:wb #:generix.workbench) (#:fp #:generix.front-panel))
  (:export #:*nyxt-socket-path* #:*nyxt-endpoint* #:*nyxt-transport* #:*nyxt-timeout*
           #:nyxt-connected-p #:refresh-nyxt #:poll-nyxt #:nyxt-busy-p
           #:nyxt-buffer #:nyxt-bookmark #:nyxt-history-entry #:nyxt-resource
           #:nyxt-id #:nyxt-title #:nyxt-url #:nyxt-mode #:nyxt-excerpt
           #:nyxt-buffers #:nyxt-bookmarks #:nyxt-history #:active-nyxt-buffer
           #:nyxt-palette-candidates #:on-generix-theme-switched #:nyxt-theme-form
           #:nyxt-bridge-app #:open-nyxt-bridge #:nyxt-open-url #:nyxt-focus-buffer
           #:nyxt-sync-theme #:nyxt-splice-buffer-to-workbench #:nyxt-generate-generix-config))

(in-package #:generix.nyxt-bridge)

(defvar *nyxt-socket-path* nil "Override the dedicated Generix bridge socket.")
(defvar *nyxt-endpoint* nil
  "Override the local Nyxt socket path, or use (:tcp PORT) for a loopback
raw Lisp evaluator returning one printed result line (not a Swank port).")
(defvar *nyxt-timeout* 2)
(defconstant +reply-limit+ 524288)
(define-condition oversized-reply (error) ()
  (:report "Nyxt reply exceeds the 512 KiB limit."))

(defun endpoint ()
  (or *nyxt-endpoint* *nyxt-socket-path*
      (uiop:getenvp "GENERIX_NYXT_SOCKET")
      (format nil "~A/generix/nyxt-bridge.sock"
              (or (uiop:getenvp "XDG_RUNTIME_DIR")
                  (format nil "/run/user/~D" (sb-posix:getuid))))))

(defun send-source (socket source)
  (let ((bytes (sb-ext:string-to-octets source :external-format :utf-8)))
    (unless (<= 1 (length bytes) 65536) (error "Invalid Nyxt request length"))
    (loop with offset = 0 while (< offset (length bytes))
          for count = (sock:socket-send socket (if (zerop offset) bytes (subseq bytes offset))
                                        nil :nosignal t)
          do (unless (and count (plusp count)) (error "Nyxt write failed"))
             (incf offset count))
    (sock:socket-shutdown socket :direction :output)))

(defun receive-line (socket)
  (let ((bytes (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8))))
    (loop
      (multiple-value-bind (data size) (sock:socket-receive socket chunk nil)
        (unless (and size (plusp size)) (error "Truncated Nyxt reply"))
        (dotimes (i size)
          (when (= (aref data i) 10)
            (return-from receive-line (sb-ext:octets-to-string bytes :external-format :utf-8)))
          (when (>= (length bytes) +reply-limit+) (error 'oversized-reply))
          (vector-push-extend (aref data i) bytes))))))

(defun exchange (socket source)
  (send-source socket (format nil "~A~%" (substitute #\Space #\Newline source)))
  (receive-line socket))

(defun bridge-socket-p (path)
  ;; Accept only a socket inode. In particular, never send forms to Nyxt's
  ;; URL-opening endpoint, even if an old configuration still names it.
  (and (not (uiop:string-suffix-p (namestring path) "/nyxt/nyxt.socket"))
       (handler-case (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat (namestring path))))
         (sb-posix:syscall-error () nil))))

(defun unix-eval (path source)
  (unless (bridge-socket-p path) (error "Dedicated Nyxt bridge socket unavailable"))
  (let ((socket (make-instance 'sock:local-socket :type :stream)))
    (unwind-protect
         (progn
           (sock:socket-connect socket (namestring path))
           (exchange socket source))
      (sock:socket-close socket))))

(defun socket-transport (endpoint operation source)
  (declare (ignore operation))
  (if (consp endpoint)
      (destructuring-bind (kind port) endpoint
        (unless (and (eq kind :tcp) (typep port '(integer 1 65535)))
          (error "Expected (:tcp PORT)"))
        (let ((s (make-instance 'sock:inet-socket :type :stream :protocol :tcp)))
          (unwind-protect
               (progn
                 (sock:socket-connect s #(127 0 0 1) port)
                 (exchange s source))
            (sock:socket-close s))))
      (unix-eval endpoint source)))

(defvar *nyxt-transport* 'socket-transport
  "Function of (endpoint operation Lisp-source) called on a worker.
Return one UTF-8 Lisp data string. Actions return (\"ok\"). A snapshot is
(\"snapshot\" active-id buffers bookmarks history). Each row contains five
strings (id title url mode excerpt). A splice returns (\"splice\" row).")

(defun parse-reply (text)
  ;; Only the string reader is needed. Never intern symbols from the wire,
  ;; dispatch reader macros, accept dotted/cyclic data, or read a second form.
  (check-type text string)
  ;; The injectable transport returns characters. Apply the same byte budget.
  (when (or (> (length text) +reply-limit+)
            (and (> (length text) (floor +reply-limit+ 4))
                 (> (length (sb-ext:string-to-octets text :external-format :utf-8)) +reply-limit+)))
    (error 'oversized-reply))
  (with-standard-io-syntax
    (let ((*read-eval* nil) (pos 0) (nodes 0))
      (labels ((peek ()
                 (loop while (and (< pos (length text))
                                  (member (char text pos) '(#\Space #\Tab #\Return #\Newline)))
                       do (incf pos))
                 (when (< pos (length text)) (char text pos)))
               (item (depth)
                 (when (or (> depth 4) (> (incf nodes) 4096)) (error "Complex Nyxt reply"))
                 (case (peek)
                   (#\( (incf pos)
                        (loop until (eql (peek) #\)) collect (item (1+ depth)) finally (incf pos)))
                   (#\" (multiple-value-bind (s end) (read-from-string text t nil :start pos)
                          (setf pos end) s))
                   (#\N (unless (and (<= (+ pos 3) (length text))
                                     (string= "NIL" text :start2 pos :end2 (+ pos 3)))
                          (error "Invalid atom"))
                        (incf pos) nil)
                   (otherwise (error "Expected string or list")))))
        (prog1 (item 0) (when (peek) (error "Trailing Nyxt data")))))))

(defun valid-row-p (row)
  (and (listp row) (= 5 (length row)) (every #'stringp row)
       (plusp (length (first row)))
       (loop for s in row for limit in '(4096 512 4096 256 512)
             always (and (<= (length s) limit)
                         (every (lambda (ch) (>= (char-code ch) 32)) s)))))

(defun decode-reply (operation text)
  (let ((data (parse-reply text)))
    (unless (and (listp data)
                 (case operation
                   (:snapshot
                    (and (= 5 (length data)) (equal "snapshot" (first data)) (stringp (second data))
                         (loop for rows in (cddr data)
                               always (and (listp rows) (<= (length rows) 200)
                                           (every #'valid-row-p rows)
                                           (= (length rows) (length (remove-duplicates rows :key #'car
                                                                                           :test #'equal)))))))
                   (:splice (and (= 2 (length data)) (equal "splice" (first data))
                                 (valid-row-p (second data))))
                   (otherwise (equal data '("ok")))))
      (error "Invalid Nyxt result"))
    data))

;;; Source is read only by Nyxt. Keep package names out of the Generix reader.
;;; Bookmark and distinct history URLs are their stable IDs. For Nyxt 3 use
;;; history-initial-suggestions when the newer history API isn't available.
(defun browser-source (body)
  (format nil
  "(let ((current (nyxt::current-buffer)))
     (labels ((clean (s n)
                (let ((s (if (stringp s) s \"\")))
                  (substitute-if #\\Space (subseq s 0 (min n (length s)))
                                 (lambda (c) (< (char-code c) 32)))))
              (key (b) (princ-to-string (nyxt::id b)))
              (row (item bufferp)
                (let ((url (nyxt::render-url (nyxt::url item))))
                  (when (and (<= (length url) 4096) (or bufferp (plusp (length url))))
                    (list (if bufferp (key item) url) (clean (nyxt::title item) 512) url
                      (if bufferp (clean (format nil \"~~{~~(~~A~~)~~^, ~~}\"
                        (mapcar (lambda (m) (class-name (class-of m))) (nyxt::modes item))) 256) \"\")
                      (if (and bufferp (or (eq bufferp :splice) (eq item current)))
                          (clean (ignore-errors (nyxt::ps-eval :buffer item
                                   (ps:chain document body inner-text (slice 0 480)))) 480) \"\")))))
              (rows (items &optional buffers)
                (remove-duplicates
                  (loop for item in items repeat 150 for r = (row item buffers) when r collect r)
                  :key #'car :test #'equal :from-end t)))
       ~A))" body))

(defun snapshot-source ()
  ;; Do not intern a version-specific missing symbol in Nyxt's locked package.
  (browser-source
   "(let ((recent (find-symbol \"RECENT-HISTORY-ENTRIES\" :nyxt)))
      (list \"snapshot\" (if current (key current) \"\")
            (rows (nyxt::buffer-list) t)
            (rows (when current (nfiles:content (nyxt/mode/bookmark::bookmarks-file current))))
            (rows (if (and recent (fboundp recent))
                      (funcall recent 150 nyxt::*browser*)
                      (funcall (find-symbol \"HISTORY-INITIAL-SUGGESTIONS\" :nyxt))))))"))

;;; Presentation identity is scoped by endpoint, kind and persistent key.
(defclass nyxt-resource ()
  ((id :initarg :id :reader nyxt-id)
   (title :accessor nyxt-title) (url :accessor nyxt-url)
   (mode :accessor nyxt-mode) (excerpt :accessor nyxt-excerpt)))
(defclass nyxt-buffer (nyxt-resource) ())
(defclass nyxt-bookmark (nyxt-resource) ())
(defclass nyxt-history-entry (nyxt-resource) ())
(define-presentation-type nyxt-resource (presentation-object) "Nyxt location.")
(define-presentation-type nyxt-buffer (nyxt-resource) "Open Nyxt web buffer.")
(define-presentation-type nyxt-bookmark (nyxt-resource) "Nyxt bookmark.")
(define-presentation-type nyxt-history-entry (nyxt-resource) "Recent Nyxt location.")

(defun display-title (item)
  (if (plusp (length (nyxt-title item))) (nyxt-title item) (nyxt-url item)))
(defmethod present-object ((item nyxt-resource))
  (values (class-name (class-of item)) (display-title item)))
(defmethod inspect-object ((item nyxt-resource) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (display-title item) (nyxt-url item) (format nil "ID  ~A" (nyxt-id item))
          (nyxt-mode item) (nyxt-excerpt item))))

(defvar *resources* (make-hash-table :test 'equal :weakness :value))
(defvar *buffers* nil)
(defvar *bookmarks* nil)
(defvar *history* nil)
(defvar *active* nil)
(defvar *status* :initial)
(defvar *message* "Connect to a local Nyxt session")
(defvar *desks* nil)
(defparameter *offline-message*
  "Nyxt bridge not running — press [G] to install ~/.config/nyxt/generix.lisp and restart Nyxt")
(defun nyxt-buffers () *buffers*)
(defun nyxt-bookmarks () *bookmarks*)
(defun nyxt-history () *history*)
(defun active-nyxt-buffer () *active*)
(defun nyxt-connected-p () (eq *status* :connected))

(defun intern-row (endpoint type row)
  (destructuring-bind (id title url mode excerpt) row
    (let* ((key (list endpoint type id))
           (item (or (gethash key *resources*)
                     (setf (gethash key *resources*) (make-instance type :id id)))))
      (setf (nyxt-title item) title (nyxt-url item) url
            (nyxt-mode item) mode (nyxt-excerpt item) excerpt)
      item)))

(defun publish-snapshot (endpoint data)
  (destructuring-bind (tag current buffers bookmarks history) data
    (declare (ignore tag))
    (flet ((rows (type values)
             (loop for row in values collect (intern-row endpoint type row))))
      (setf *buffers* (rows 'nyxt-buffer buffers)
            *active* (find current *buffers* :key #'nyxt-id :test #'equal)
            *bookmarks* (rows 'nyxt-bookmark bookmarks)
            *history* (rows 'nyxt-history-entry history)
            *message* (format nil "~D buffers    ~D bookmarks    ~D recent"
                               (length buffers) (length bookmarks) (length history))))))

(defun focus-nyxt-window ()
  (when session:*active-session*
    (let* ((engine (session:session-engine session:*active-session*))
           (entry (find-if (lambda (s)
                             (and (not (eq :native (wm:surface-entry-kind s)))
                                  (member (wm:surface-entry-app-id s)
                                          '("nyxt" "engineer.atlas.Nyxt" "org.nyxt.Nyxt")
                                          :test #'string-equal)))
                           (wm:engine-list-all-active-surfaces engine))))
      (when entry
        (unless (eq (wm:surface-entry-activity entry) (wm:engine-active-activity engine))
          (invoke-command 'switch-activity (wm:surface-entry-activity entry)))
        (invoke-command 'raise-window entry)
        (invoke-command 'focus-window entry)))))

(defun workbench-note (row)
  ;; Always quote the data. Never evaluate web content or replace an edited document.
  (destructuring-bind (id title url mode excerpt) row
    (declare (ignore mode))
    (let ((note (with-standard-io-syntax
                  (let ((*print-readably* nil))
                    (format nil "'(:title ~S~%  :url ~S~%  :excerpt ~S)~%" title url excerpt))))
          (window (invoke-command 'open-workbench nil)))
      (when window
        (let ((app (win:native-window-app window)))
          (wb::select-buffer app (generix.editor:make-editor-buffer
                                  :name (format nil "Nyxt ~A" id) :text note))
          (ui-focus (ui-app-root app) (wb:workbench-code app))))
      (setf *message* (if window "Note added to Workbench" "Workbench unavailable"))
      note)))

;;; One bounded FIFO. UI polling does no work while idle, and never waits for
;;; the transport. Capture dynamic overrides before leaving the caller thread.
(defstruct request endpoint transport timeout operation source result)
(defvar *job* nil)
(defvar *queue* nil)
(defun nyxt-busy-p () (not (null *job*)))

(defun run-request (job)
  (let* ((*nyxt-timeout* (request-timeout job))
         (op (request-operation job))
         (result
           (handler-case
               (sb-ext:with-timeout *nyxt-timeout*
                 (decode-reply op (funcall (request-transport job)
                                          (request-endpoint job) op (request-source job))))
             (oversized-reply () :oversized)
             (sb-ext:timeout () :timeout)
             (error () :failed))))
    (sb-ext:compare-and-swap (request-result job) nil result)))

(defun start-request (job)
  (setf *job* job)
  (handler-case
      (sb-thread:make-thread (lambda () (run-request job)) :name "Nyxt remote evaluation")
    (error () (setf (request-result job) :failed))))

(defgeneric update-desk (app))

(defun submit (operation source)
  (let ((endpoint (endpoint)))
    (when (and (eq *nyxt-transport* 'socket-transport) (not (consp endpoint))
               (not (bridge-socket-p endpoint)))
      (setf *status* :offline *message* *offline-message*)
      (mapc #'update-desk *desks*)
      (return-from submit nil)))
  (when (member operation '(:snapshot :theme))
    (setf *queue* (delete operation *queue* :key #'request-operation)))
  (when (< (length *queue*) 12)
    (let ((job (make-request :endpoint (endpoint) :transport *nyxt-transport*
                             :timeout *nyxt-timeout* :operation operation :source source)))
      (if *job* (setf *queue* (nconc *queue* (list job))) (start-request job))
      t)))

(defun refresh-nyxt ()
  "Schedule a snapshot. An absent browser leaves the last good rows intact."
  (unless (and *job* (eq :snapshot (request-operation *job*)))
    (submit :snapshot (snapshot-source))))

(defun poll-nyxt ()
  "Publish one finished job on the compositor thread. Never wait for it."
  (when (and *job* (request-result *job*))
    (sb-thread:barrier (:read))
    (let* ((job *job*) (result (request-result job)) (op (request-operation job)))
      (setf *job* nil)
      (when *queue* (start-request (pop *queue*)))
      (cond
        ((eq result :oversized)
         (setf *status* :connected
               *message* "Nyxt reply exceeds 512 KiB. Kept the previous view."))
        ((keywordp result)
         (setf *status* :offline
               *message* (if (eq result :timeout) "Timed out. Check the Nyxt bridge."
                             *offline-message*)))
        (t
         (setf *status* :connected)
         (ecase op
           (:snapshot (publish-snapshot (request-endpoint job) result))
           (:focus (focus-nyxt-window) (refresh-nyxt))
           (:open (refresh-nyxt))
           (:theme (setf *message* "Theme applied in Nyxt"))
           (:splice (workbench-note (second result))))))
      (mapc #'update-desk *desks*)
      t)))

;; The retained front panel already checks its dirty bit every desktop cycle.
(defmethod fp:front-panel-dirty-p :after ((panel fp:front-panel-state))
  (when *job* (poll-nyxt)))

(defun css-color (rgba)
  (format nil "#~6,'0X" (ash rgba -8)))

(defun theme-colors (theme)
  (list :background-color (theme-well-base theme) :on-background-color (theme-well-fg theme)
        :primary-color (theme-active-base theme)
        :on-primary-color (bevel-ramp-fg (theme-active-ramp theme))
        :secondary-color (theme-chrome-base theme)
        :on-secondary-color (bevel-ramp-fg (theme-chrome-ramp theme))
        :action-color (theme-syn-kw theme) :highlight-color (theme-search-border theme)
        :success-color (theme-ok-fg theme) :warning-color (theme-warn-fg theme)))

(defun theme-constructor (theme indent)
  ;; The config initializes a browser slot before there is a live *browser*.
  (with-output-to-string (out)
    (write-string "(make-instance 'theme:theme" out)
    (loop for (key rgba) on (theme-colors theme) by #'cddr
          do (format out "~%~A:~(~A~) ~S" indent key (css-color rgba)))
    (write-char #\) out)))

(defun nyxt-theme-form (&optional name)
  "Return readable Nyxt source without needing Nyxt packages in Generix."
  (let ((theme (if name (find-theme name) (active-theme))))
    (when theme
      (format nil "(setf (nyxt::theme nyxt::*browser*) ~A)" (theme-constructor theme "  ")))))

(define-command nyxt-generate-generix-config ((option presentation-object)) ()
  "Return the dedicated Nyxt bridge configuration without touching disk or contacting Nyxt.
NIL includes the active Generix colors. Pass :NO-THEME to keep Nyxt's theme."
  (with-output-to-string (out)
    (write-string "(in-package #:nyxt-user)

(define-configuration (buffer web-buffer prompt-buffer)
  ((default-modes (adjoin 'nyxt/mode/emacs:emacs-mode %slot-value%))))

" out)
    (unless (eq option :no-theme)
      (format out "(define-configuration browser~%  ((theme ~A)))~%~%"
              (theme-constructor (active-theme) "            ")))
    (write-string "(require :sb-bsd-sockets)
(require :sb-posix)

(defvar *generix-listener-thread* nil)

(defun generix-bridge-call (form)
  (let ((done (sb-thread:make-semaphore)) (result '(\"error\"))
        (package (find-package :nyxt-user)))
    (flet ((run ()
             (unwind-protect
                  (let ((*package* package) (*read-eval* nil))
                    (setf result (handler-case (eval form) (error () '(\"error\")))))
               (sb-thread:signal-semaphore done))))
      ;; Nyxt 3 dispatches on BROWSER; Nyxt 4+ dispatches on the renderer.
      (let ((dispatch (symbol-function 'nyxt::ffi-within-renderer-thread)))
        (if (= 2 (length (sb-mop:generic-function-lambda-list dispatch)))
            (funcall dispatch nyxt::*browser* #'run)
            (funcall dispatch #'run)))
      (if (sb-thread:wait-on-semaphore done :timeout 3) result '(\"error\")))))

(defun generix-serve-peer (socket)
  (with-open-stream (io (sb-bsd-sockets:socket-make-stream socket :input t :output t
                          :buffering :full :external-format :utf-8 :timeout 4))
    (let* ((*package* (find-package :nyxt-user)) (*read-eval* nil)
           (source (with-output-to-string (out)
                     (loop for n from 0 for ch = (read-char io nil nil)
                           until (or (null ch) (char= ch #\\Newline))
                           when (= n 65536) do (error \"Request too long\")
                           do (write-char ch out))))
           (reply (generix-bridge-call (read-from-string source))))
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*print-pretty* nil)) (write reply :stream io)))
      (terpri io)
      (finish-output io))))

(defun generix-listen ()
  (let* ((custom (uiop:getenvp \"GENERIX_NYXT_SOCKET\"))
         (path (or custom (format nil \"~A/generix/nyxt-bridge.sock\"
                            (or (uiop:getenvp \"XDG_RUNTIME_DIR\")
                                (format nil \"/run/user/~D\" (sb-posix:getuid))))))
         (parent (uiop:pathname-directory-pathname path))
         (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (unless (and (uiop:absolute-pathname-p path)
                 (not (uiop:string-suffix-p path \"/nyxt/nyxt.socket\")))
      (error \"Choose a dedicated absolute Generix socket path\"))
    (ensure-directories-exist path)
    (let ((stat (sb-posix:lstat (string-right-trim \"/\" (namestring parent)))))
      (unless (and (= (sb-posix:stat-uid stat) (sb-posix:getuid))
                   (sb-posix:s-isdir (sb-posix:stat-mode stat)))
        (error \"Unsafe Generix bridge directory\"))
      (unless custom (sb-posix:chmod (namestring parent) #o700))
      (unless (zerop (logand #o077 (sb-posix:stat-mode (sb-posix:stat (namestring parent)))))
        (error \"Use a private directory for GENERIX_NYXT_SOCKET\")))
    ;; Keep the lock for the lifetime of the listener. A crashed Nyxt leaves
    ;; a socket inode but releases the lock, so the next launch can recover.
    (let ((lock (sb-posix:open (concatenate 'string path \".lock\")
                               (logior sb-posix:o-creat sb-posix:o-rdwr) #o600)))
      (unwind-protect
           (progn
             (sb-posix:lockf lock sb-posix:f-tlock 0)
             (when (probe-file path)
               (unless (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat path)))
                 (error \"Bridge path already contains a file\"))
               (sb-posix:unlink path))
             (sb-bsd-sockets:socket-bind socket path)
             (unwind-protect
                  (progn
                    (sb-posix:chmod path #o600)
                    (sb-bsd-sockets:socket-listen socket 4)
                    (loop for peer = (sb-bsd-sockets:socket-accept socket)
                          do (unwind-protect (ignore-errors (generix-serve-peer peer))
                               (ignore-errors (sb-bsd-sockets:socket-close peer)))))
               (ignore-errors (sb-posix:unlink path))))
        (sb-bsd-sockets:socket-close socket)
        (sb-posix:close lock)))))

(unless (and *generix-listener-thread* (sb-thread:thread-alive-p *generix-listener-thread*))
  (setf *generix-listener-thread*
        (sb-thread:make-thread (lambda () (handler-case (generix-listen)
                                            (error (e) (warn \"Generix bridge: ~A\" e))))
                               :name \"Generix Nyxt bridge\")))
" out)))

(defun literal (text)
  (with-standard-io-syntax (let ((*print-readably* nil)) (write-to-string text))))

(defun buffer-key (item)
  (typecase item
    (nyxt-buffer (nyxt-id item))
    (integer (write-to-string item :base 10 :radix nil))
    (string (when (and (< 0 (length item) 128)
                       (every (lambda (c) (>= (char-code c) 32)) item)) item))))

(defun find-source (id)
  (format nil "(find ~A (nyxt::buffer-list) :test #'equal
                :key (lambda (b) (princ-to-string (nyxt::id b))))" (literal id)))

(define-command nyxt-focus-buffer ((item nyxt-buffer)) ()
  "Focus a Nyxt buffer by presentation or ID and raise its mapped window."
  (let ((id (buffer-key (or item *active*))))
    (when id
      (submit :focus (format nil "(progn (nyxt::set-current-buffer (or ~A (error \"Closed\")))
                                    (list \"ok\"))" (find-source id))))))

(define-command nyxt-open-url ((target nyxt-resource)) ()
  "Open an HTTP(S) URL or a presented browser location in Nyxt."
  (let ((url (if (typep target 'nyxt-resource) (nyxt-url target) target)))
    (when (and (stringp url) (<= (length url) 4096)
               (or (uiop:string-prefix-p "https://" url) (uiop:string-prefix-p "http://" url))
               (every (lambda (c) (> (char-code c) 32)) url))
      (submit :open (format nil "(progn (nyxt::make-buffer-focus :url ~A) (list \"ok\"))"
                            (literal url))))))

(define-command nyxt-sync-theme ((theme-name presentation-object)) ()
  "Push a Generix theme to Nyxt. NIL uses the active theme."
  (let ((form (nyxt-theme-form theme-name)))
    (when form (submit :theme (format nil "(progn ~A (list \"ok\"))" form)))))

(defun on-generix-theme-switched (theme-name)
  "Called by the theme switcher. A disconnected browser stays disconnected."
  (dolist (app *desks*) (ui-invalidate (ui-app-root app) :layout t))
  (when (nyxt-connected-p) (nyxt-sync-theme theme-name)))

(define-command nyxt-splice-buffer-to-workbench ((item nyxt-buffer)) ()
  "Fetch a fresh excerpt and open a quoted Workbench note. NIL uses the live active buffer."
  (let ((id (buffer-key item)))
    (when (or id (null item))
      (submit :splice (browser-source
                       (format nil "(list \"splice\" (row ~A :splice))"
                               (if id (find-source id) "current")))))))

(defun nyxt-palette-candidates ()
  "Return native fuzzy candidates immediately, even during a refresh."
  (loop for resource in (append *buffers* *bookmarks*)
        collect
        (let* ((item resource) (bufferp (typep item 'nyxt-buffer))
               (command (if bufferp 'nyxt-focus-buffer 'nyxt-open-url)))
          (make-instance 'generix.palette:palette-item :kind (if bufferp :buf :bookmark)
            :label (format nil "Nyxt ~A  ~A" (if bufferp "buffer" "bookmark") (display-title item))
            :detail (nyxt-url item) :object item
            :action-fn (lambda () (invoke-command command item))))))

;;; Retained browser desk. Rows keep their presentation objects, so the
;;; generic Inspector and middle-click behavior work without special cases.
(defclass nyxt-bridge-app (ui-window-app)
  ((filter :accessor desk-filter) (tabs :accessor desk-tabs)
   (tables :accessor desk-tables) (preview :accessor desk-preview)
   (message :initform (make-instance 'ui-label) :reader desk-message)
   (focus :accessor desk-focus) (splice :accessor desk-splice) (open :accessor desk-open))
  (:default-initargs :title "Nyxt  /  Browser Desk"))

(defclass desk-field (ui-text-input) ((app :initarg :app :reader field-app)))
(defclass desk-tabs (ui-tab-view) ((app :initarg :app :reader tabs-app)))
(defclass desk-table (ui-table) ())
(defclass desk-split (ui-split-pane) ())
(defclass connection-badge (ui-node) () (:default-initargs :min-w 128 :min-h 24))
(defclass preview (ui-node) ((item :accessor preview-item :initform nil)))

;; The scroll viewport, not the entire history, determines the desk height.
(defmethod ui-measure ((node desk-split) w h) (values 300 80))
(defmethod ui-measure ((node desk-table) w h)
  (values 200 (* 24 (1+ (length (ui-children node))))))

(defmethod ui-render ((badge connection-badge) canvas theme root)
  (let ((x (ui-draw-x badge root)) (y (ui-draw-y badge root)))
    (canvas-fill-rect canvas x y (ui-w badge) (ui-h badge) (theme-well-base theme))
    (canvas-fill-rect canvas (+ x 9) (+ y 8) 8 8
                      (cond (*job* (theme-warn-fg theme)) ((nyxt-connected-p) (theme-ok-fg theme))
                            (t (theme-err-fg theme))))
    (canvas-draw-text canvas (cond (*job* "WORKING") ((nyxt-connected-p) "CONNECTED") (t "OFFLINE"))
                      (+ x 25) (+ y 4) (theme-well-fg theme) :font :mono)))

(defun wrap-lines (text width limit)
  (loop with start = 0 repeat limit while (< start (length text))
        for end = (min (length text) (+ start width))
        for split = (if (= end (length text)) end
                        (or (position #\Space text :start (1+ start) :end end :from-end t) end))
        collect (subseq text start split)
        do (setf start (if (and (< split (length text)) (char= (char text split) #\Space))
                            (1+ split) split))))

(defmethod ui-render ((node preview) c theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (width (ui-w node)) (height (ui-h node))
         (col (+ x 16)) (line (+ y 13)) (room (max 4 (floor (- width 32) 9)))
         (item (preview-item node)) (fg (theme-well-fg theme)) (accent (theme-syn-kw theme)))
    (canvas-fill-rect c x y width height (theme-well-base theme))
    (labels ((line (text color &optional (step 21))
               (canvas-draw-text c (truncate-text text room) col line color :font :mono)
               (incf line step))
             (rule ()
               (canvas-fill-rect c col line (max 0 (- width 32)) 1 (theme-muted-fg theme))
               (incf line 14)))
      (if item
          (progn
            (line (typecase item
                    (nyxt-buffer (format nil "BUFFER ~A~A" (nyxt-id item)
                                         (if (eq item *active*) "   /   ACTIVE" "")))
                    (nyxt-bookmark "BOOKMARK") (t "HISTORY")) accent 26)
            (line (display-title item) fg)
            (dolist (s (wrap-lines (nyxt-url item) room 2)) (line s (theme-syn-str theme)))
            (when (typep item 'nyxt-buffer)
              (incf line 8)
              (line (format nil "Mode   ~A" (nyxt-mode item)) fg)
              (incf line 8)
              (dolist (s (wrap-lines (nyxt-excerpt item) room 4)) (line s fg 18))))
          (line "Select a location to preview it" fg))
      (incf line 14)
      (rule)
      (line (format nil "NYXT THEME   /   ~A" (theme-name theme)) accent 28)
      (line "(make-instance 'theme:theme" fg)
      (loop for (key color) on (theme-colors theme) by #'cddr
            while (< line (- (+ y height) 24))
            do (canvas-fill-rect c col (+ line 2) 29 14 color)
               (canvas-stroke-rect c col (+ line 2) 29 14 1 (theme-muted-fg theme))
               (line (format nil "     :~(~A~)  ~S" key (css-color color)) fg 23))
      (line ")" fg))))

(defun selected-item (app)
  (ui-value (nth (ui-selected-index (desk-tabs app)) (desk-tables app))))

(defun address (app)
  (let ((query (ui-value (desk-filter app))))
    (if (or (uiop:string-prefix-p "https://" query) (uiop:string-prefix-p "http://" query))
        query (selected-item app))))

(defun update-selection (app)
  (let* ((item (selected-item app)) (bufferp (typep item 'nyxt-buffer))
         (preview (desk-preview app)))
    (setf (preview-item preview) item
          (ui-enabled-p (desk-focus app)) bufferp
          (ui-enabled-p (desk-splice app)) bufferp
          (ui-enabled-p (desk-open app)) (not (null (address app))))
    (ui-invalidate preview)))

(defmethod (setf ui-selected-index) :after (value (tabs desk-tabs))
  (when (slot-boundp (tabs-app tabs) 'tables) (update-selection (tabs-app tabs))))
(defmethod (setf ui-value) :after (value (field desk-field))
  (when (slot-boundp (field-app field) 'tables) (update-desk (field-app field))))

(defun site (url)
  (let* ((marker (search "://" url)) (start (if marker (+ marker 3) 0)))
    (subseq url start (position #\/ url :start start))))

(defmethod update-desk ((app nyxt-bridge-app))
  (let ((query (ui-value (desk-filter app))))
    (loop for table in (desk-tables app) for items in (list *buffers* *bookmarks* *history*)
          for rows = (loop for item in items
                           when (or (search query (nyxt-title item) :test #'char-equal)
                                    (search query (nyxt-url item) :test #'char-equal))
                             collect (list item (display-title item) (site (nyxt-url item))))
          do (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows))
             (unless (assoc (ui-value table) rows)
               (setf (ui-value table) (if (assoc *active* rows) *active* (caar rows)))))
    (setf (ui-label-text (desk-message app)) *message*)
    (update-selection app)
    (ui-invalidate (ui-app-root app))))

(defun copy-config (app)
  (let* ((session session:*active-session*)
         (text (nyxt-generate-generix-config nil))
         (result (when session
                   (generix.hal:backend-clipboard-set (session:session-backend session) text))))
    (setf (ui-label-text (desk-message app))
          (if (or (equal result text) (eql result (length text)))
              "Config copied (bridge)."
              "Could not copy Nyxt config."))))

(defun install-config (app)
  (handler-case
      (let* ((dir (merge-pathnames "nyxt/" (uiop:xdg-config-home)))
             (bridge (merge-pathnames "generix.lisp" dir))
             (init (merge-pathnames "config.lisp" dir))
             (loader "(load (merge-pathnames \"generix.lisp\" *load-truename*))"))
        (ensure-directories-exist bridge)
        (uiop:with-temporary-file (:stream out :pathname tmp :directory dir
                                   :direction :output :prefix ".generix-" :external-format :utf-8)
          (write-string (nyxt-generate-generix-config nil) out)
          (close out)
          (uiop:rename-file-overwriting-target tmp bridge))
        (unless (and (probe-file init) (search loader (uiop:read-file-string init)))
          (with-open-file (out init :direction :output :if-exists :append :if-does-not-exist :create)
            (format out "~%~A~%" loader)))
        (setf *message* "Bridge installed. Restart Nyxt and click Refresh."))
    (error (e) (setf *message* (format nil "Installation failed: ~A" e))))
  (update-desk app))

(defmethod win:app-handle-key :around ((app nyxt-bridge-app) win eng kc ks mods state)
  (if (and (eq *status* :offline) (= state 1) (zerop (logand mods #xfc)) (member ks '(#x67 #x47))
           (not (eq (ui-focused-node (ui-app-root app)) (desk-filter app))))
      (progn (install-config app) t)
      (call-next-method)))

(defmethod initialize-instance :after ((app nyxt-bridge-app) &key)
  (labels ((button (id label action &optional primary)
             (make-instance 'ui-button :id id :label label :primary primary
               :action (lambda (node) (declare (ignore node)) (funcall action)
                         (ui-invalidate (ui-app-root app)))))
           (open-address () (nyxt-open-url (address app)))
           (select (table) (declare (ignore table)) (update-selection app)))
    (let* ((tables (loop for name in '(:buffers :bookmarks :history)
                         collect (make-instance 'desk-table :id name :headers '("Title" "Site")
                                                :action #'select)))
           (tabs (make-instance 'desk-tabs :app app :id :tabs :min-w 190
                   :titles '("Buffers" "Bookmarks" "History")
                   :children (loop for table in tables
                                   collect (make-instance 'ui-scroll-view :children (list table)))))
           (filter (make-instance 'desk-field :app app :id :filter :value "" :weight 1
                                   :action (lambda (node) (declare (ignore node)) (open-address))))
           (preview (make-instance 'preview :id :preview :min-w 180))
           (focus (button :focus "Focus" (lambda () (nyxt-focus-buffer (selected-item app))) t))
           (install (button :install "[G] Install" (lambda () (install-config app))))
           (open (button :open "Open URL" #'open-address))
           (sync (button :sync "Sync theme" (lambda () (nyxt-sync-theme nil))))
           (splice (button :splice "Splice to Workbench"
                           (lambda () (nyxt-splice-buffer-to-workbench (selected-item app))))))
      (setf (desk-filter app) filter (desk-tabs app) tabs (desk-tables app) tables
            (desk-preview app) preview (desk-focus app) focus (desk-splice app) splice
            (desk-open app) open)
      (ui-attach (ui-app-root app)
        (make-instance 'ui-vstack :padding 10 :gap 8 :children
          (list (make-instance 'ui-hstack :padding 0 :gap 8 :children
                  (list (make-instance 'connection-badge) (make-instance 'ui-label :text "Filter or URL")
                        filter (button :refresh "Refresh" #'refresh-nyxt)))
                (make-instance 'desk-split :weight 1 :children (list tabs preview))
                (make-instance 'ui-hstack :padding 0 :gap 6 :children
                  (list focus open sync splice
                        install
                        (button :copy-config "Copy config" (lambda () (copy-config app)))))
                (desk-message app))))
      (push app *desks*)
      (refresh-nyxt)
      (update-desk app)
      (ui-focus (ui-app-root app) (if (eq *status* :offline) install filter)))))

(defmethod win:app-window-closing :after ((app nyxt-bridge-app) window)
  (setf *desks* (delete app *desks*)))

(define-application nyxt-bridge (:title "Nyxt Browser Desk" :default-activity :dev)
  "Browse live Nyxt buffers, bookmarks and history." (make-instance 'nyxt-bridge-app))

(define-command open-nyxt-bridge ((object presentation-object)) ()
  "Open the native Nyxt Browser Desk."
  (declare (ignore object))
  (let ((s session:*active-session*))
    (when s
      (let ((win (win:launch-application 'nyxt-bridge (session:session-engine s))))
        (push win (session:session-native-windows s))
        (invoke-command 'focus-window (win:window-entry win))
        win))))
