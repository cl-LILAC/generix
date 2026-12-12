(in-package #:generix.shell)

;;; ---------------------------------------------------------------------------
;;; 1. Thin C11 POSIX PTY FFI (build/libgenerix_pty.so)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("generix_pty_spawn" %pty-spawn)
    sb-alien:int
  (cmd sb-alien:c-string)
  (cwd sb-alien:c-string)
  (cols sb-alien:int)
  (rows sb-alien:int)
  (out-pid (* sb-alien:int)))

(sb-alien:define-alien-routine ("generix_pty_read" %pty-read)
    sb-alien:int
  (master-fd sb-alien:int)
  (buf sb-sys:system-area-pointer)
  (cap sb-alien:int))

(sb-alien:define-alien-routine ("generix_pty_write" %pty-write)
    sb-alien:int
  (master-fd sb-alien:int)
  (buf sb-sys:system-area-pointer)
  (len sb-alien:int))

(sb-alien:define-alien-routine ("generix_pty_wait" %pty-wait)
    sb-alien:int
  (pid sb-alien:int)
  (out-code (* sb-alien:int)))

(sb-alien:define-alien-routine ("generix_pty_signal" %pty-signal)
    sb-alien:void
  (pid sb-alien:int)
  (sig sb-alien:int))

(sb-alien:define-alien-routine ("generix_pty_close" %pty-close)
    sb-alien:void
  (master-fd sb-alien:int))

(defvar *pty-lib-loaded* nil)

(defun load-pty-library (&optional (path "build/libgenerix_pty.so"))
  (handler-case
      (let ((truename (namestring (truename path))))
        (unless *pty-lib-loaded*
          (sb-alien:load-shared-object truename :dont-save t)
          (setf *pty-lib-loaded* t))
        t)
    (error () nil)))

;;; ---------------------------------------------------------------------------
;;; 2. Live Presentation Objects: SOURCE-REFERENCE & SHELL-JOB
;;; ---------------------------------------------------------------------------

(defclass source-reference ()
  ((path  :initarg :path  :reader source-reference-path)
   (line  :initarg :line  :initform nil :reader source-reference-line)
   (label :initarg :label :reader source-reference-label))
  (:documentation "A live clickable file[:line] presentation extracted from shell/compiler output."))

(defun make-source-reference (path &key line label)
  (make-instance 'source-reference
                 :path (pathname path)
                 :line line
                 :label (or label
                            (if line
                                (format nil "~A:~D" (file-namestring (pathname path)) line)
                                (file-namestring (pathname path))))))

(defmethod present-object ((ref source-reference))
  (values 'presentation-object
          (format nil "#<SRC ~A>" (source-reference-label ref))))

(defmethod inspect-object ((ref source-reference) pane)
  (pane-text-line pane (format nil "SOURCE REF: ~A" (source-reference-label ref)) :color #x7DCFFFFF)
  (pane-text-line pane (format nil "PATH:       ~A" (source-reference-path ref)) :color #x9ECE6AFF)
  (when (source-reference-line ref)
    (pane-text-line pane (format nil "LINE:       ~D" (source-reference-line ref))))
  (pane-divider pane)
  (pane-pill pane "[OPEN IN EDITOR]" ref 'presentation-object
             :border-rgba #xBB9AF7FF
             :action-fn (lambda (h e) (declare (ignore h e)) (invoke-command 'edit-source ref))))

(defclass shell-job ()
  ((command    :initarg :command    :reader shell-job-command)
   (pid        :initarg :pid        :initform 0 :accessor shell-job-pid)
   (master-fd  :initarg :master-fd  :initform -1 :accessor %shell-job-fd)
   (cwd        :initarg :cwd        :initform "" :reader shell-job-cwd)
   (status     :initarg :status     :initform :running :accessor shell-job-status)
   (exit-code  :initarg :exit-code  :initform nil :accessor shell-job-exit-code)
   (start-time :initform (get-internal-real-time) :reader %shell-job-start-time)
   (elapsed-ms :initform 0 :accessor %shell-job-elapsed-ms))
  (:documentation "Live OS subprocess running inside a PTY under Lisp Shell."))

(defmethod present-object ((job shell-job))
  (values 'presentation-object
          (format nil "#<JOB pid=~D ~A ~S>"
                  (shell-job-pid job) (shell-job-status job) (shell-job-command job))))

(defmethod inspect-object ((job shell-job) pane)
  (pane-text-line pane (format nil "SHELL JOB: ~S" (shell-job-command job)) :color #xE0AF68FF)
  (pane-text-line pane (format nil "PID:       ~D   STATUS: ~S   EXIT: ~S (~Dms)"
                               (shell-job-pid job) (shell-job-status job)
                               (shell-job-exit-code job) (%shell-job-elapsed-ms job))
                  :color #x7DCFFFFF)
  (pane-text-line pane (format nil "CWD:       ~A" (shell-job-cwd job)) :color #x9AA5CEFF)
  (when (eq (shell-job-status job) :running)
    (pane-divider pane)
    (pane-pill pane "[KILL JOB]" job 'presentation-object
               :border-rgba #xF7768EFF
               :action-fn (lambda (h e)
                            (declare (ignore h e))
                            (%pty-signal (shell-job-pid job) 9)
                            (setf (shell-job-status job) :killed)))))

;;; ---------------------------------------------------------------------------
;;; 3. SGR ANSI Color Parser (No VT-100 cursor esoterica!) & Link Extractor
;;; ---------------------------------------------------------------------------

(defclass shell-line ()
  ((raw           :initarg :raw           :initform ""  :accessor shell-line-raw)
   (spans         :initarg :spans         :initform nil :accessor shell-line-spans)
   (presentations :initarg :presentations :initform nil :accessor shell-line-presentations))
  (:documentation "CLOS parsed PTY output line with SGR spans & presentation links."))

(defun make-shell-line (&key (raw "") spans presentations)
  (make-instance 'shell-line :raw raw :spans spans :presentations presentations))

(defun %sgr-code->rgba (code bold-p current-col)
  (case code
    (0  (values #xE0E8FFFF nil))
    (1  (values current-col t))
    (30 (values (if bold-p #x565F89FF #x414868FF) bold-p))
    (31 (values #xF7768EFF bold-p))
    (32 (values #x9ECE6AFF bold-p))
    (33 (values #xE0AF68FF bold-p))
    (34 (values #x7AA2F7FF bold-p))
    (35 (values #xBB9AF7FF bold-p))
    (36 (values #x7DCFFFFF bold-p))
    (37 (values #xE0E8FFFF bold-p))
    (39 (values #xE0E8FFFF bold-p))
    (90 (values #x7A849EFF bold-p))
    (91 (values #xFF899DFF bold-p))
    (92 (values #xB9F27CFF bold-p))
    (93 (values #xFFCE7BFF bold-p))
    (94 (values #x89B4FAFF bold-p))
    (95 (values #xD2B4FFFF bold-p))
    (96 (values #xA4E8FFFF bold-p))
    (97 (values #xFFFFFFFF bold-p))
    (otherwise (values current-col bold-p))))

(defun %parse-sgr-line (raw)
  "Parse SGR ANSI color escapes into a list of (TEXT . RGBA) spans and clean plain text."
  (let ((len (length raw))
        (i 0)
        (col #xE0E8FFFF)
        (bold nil)
        (spans '())
        (plain (make-string-output-stream))
        (cur (make-string-output-stream)))
    (flet ((flush ()
             (let ((s (get-output-stream-string cur)))
               (when (> (length s) 0)
                 (push (cons s col) spans)))))
      (loop while (< i len) do
        (let ((ch (char raw i)))
          (cond
            ((and (char= ch #\Escape) (< (1+ i) len) (char= (char raw (1+ i)) #\[))
             ;; CSI sequence: ESC [ <params> <final byte 0x40..0x7E>
             (flush)
             (let ((pstart (+ i 2))
                   (j (+ i 2)))
               (loop while (and (< j len)
                                (let ((cc (char-code (char raw j))))
                                  (not (and (>= cc #x40) (<= cc #x7E)))))
                     do (incf j))
               (when (< j len)
                 (let ((final (char raw j))
                       (params (subseq raw pstart j)))
                   (when (char= final #\m)
                     (if (zerop (length params))
                         (setf col #xE0E8FFFF bold nil)
                         (let ((pos 0) (plen (length params)))
                           (loop while (<= pos plen) do
                             (let* ((semi (or (position #\; params :start pos) plen))
                                    (part (subseq params pos semi))
                                    (num (or (ignore-errors (parse-integer part)) 0)))
                               (multiple-value-bind (nc nb) (%sgr-code->rgba num bold col)
                                 (setf col nc bold nb))
                               (setf pos (1+ semi))))))))
                 (setf i (1+ j)))
               (when (>= j len) (setf i len))))
            ((and (char= ch #\Escape) (< (1+ i) len) (char= (char raw (1+ i)) #\]))
             ;; OSC sequence: skip until BEL or ST
             (incf i 2)
             (loop while (and (< i len)
                              (not (char= (char raw i) (code-char 7)))
                              (not (char= (char raw i) #\Escape)))
                   do (incf i))
             (when (< i len) (incf i)))
            ((or (char= ch #\Tab) (and (>= (char-code ch) #x20) (<= (char-code ch) #x7E)))
             (let ((out-ch (if (char= ch #\Tab) #\Space ch)))
               (write-char out-ch cur)
               (write-char out-ch plain))
             (incf i))
            (t (incf i)))))
      (flush))
    (values (nreverse spans) (get-output-stream-string plain))))

(defun %resolve-existing-file (token cwd)
  "If TOKEN refers to an existing file (relative to CWD or absolute), return its truename."
  (when (and (> (length token) 1)
             (not (char= (char token 0) #\-)))
    (let* ((trimmed (string-trim '(#\" #\' #\, #\; #\( #\) #\[ #\] #\{ #\} #\:) token))
           (cand (if (and (> (length trimmed) 0) (char= (char trimmed 0) #\/))
                     (pathname trimmed)
                     (merge-pathnames trimmed (uiop:ensure-directory-pathname cwd)))))
      (let ((p (ignore-errors (probe-file cand))))
        (when (and p (not (uiop:directory-pathname-p p)))
          p)))))

(defun %extract-line-presentations (plain cwd)
  "Scan PLAIN shell output line for clickable file:line and file path presentations."
  (let ((pres '())
        (seen (make-hash-table :test #'equal))
        (len (length plain))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len) (member (char plain i) '(#\Space #\Tab))) do (incf i))
      (let ((start i))
        (loop while (and (< i len) (not (member (char plain i) '(#\Space #\Tab)))) do (incf i))
        (when (> i start)
          (let* ((tok (string-trim '(#\" #\' #\, #\; #\( #\) #\[ #\] #\< #\>) (subseq plain start i)))
                 (colon (position #\: tok)))
            (cond
              ;; Pattern 1: path:line[:col] (compiler errors, rg -n, grep -n)
              ((and colon (> colon 1) (< (1+ colon) (length tok)))
               (let* ((path-part (subseq tok 0 colon))
                      (rest (subseq tok (1+ colon)))
                      (colon2 (position #\: rest))
                      (line-str (if colon2 (subseq rest 0 colon2) rest))
                      (line-num (and (> (length line-str) 0)
                                     (every #'digit-char-p line-str)
                                     (parse-integer line-str)))
                      (real-path (and line-num (%resolve-existing-file path-part cwd))))
                 (when real-path
                   (let ((lbl (format nil "~A:~D" path-part line-num)))
                     (unless (gethash lbl seen)
                       (setf (gethash lbl seen) t)
                       (push (list (make-source-reference real-path :line line-num :label lbl)
                                   'presentation-object lbl #xE0AF68FF)
                             pres))))))
              ;; Pattern 2: standalone existing source/project file path (git status, ls)
              ((or (position #\/ tok) (position #\. tok) (string= tok "Makefile"))
               (let ((real-path (%resolve-existing-file tok cwd)))
                 (when real-path
                   (unless (gethash tok seen)
                     (setf (gethash tok seen) t)
                     (push (list (make-source-reference real-path :label tok)
                                 'presentation-object tok #x7DCFFFFF)
                           pres))))))))))
    (nreverse pres)))

;;; ---------------------------------------------------------------------------
;;; 4. Genera Presentation Shell Application (LISP-SHELL-APP)
;;; ---------------------------------------------------------------------------

(defparameter *visual-commands*
  '("htop" "btop" "top" "vim" "nvim" "less" "tmux" "man" "alsamixer" "mc")
  "Full-screen TUI commands automatically handed off to a real Wayland Alacritty window.")

(defclass lisp-shell-app ()
  ((cwd          :initarg :cwd :accessor shell-app-cwd)
   (input-buffer :initform ""  :accessor shell-app-input-buffer)
   (lines        :initform (make-array 32 :adjustable t :fill-pointer 0) :accessor shell-app-lines)
   (partial-line :initform ""  :accessor %shell-partial-line)
   (jobs         :initform nil :accessor shell-app-jobs)
   (active-job   :initform nil :accessor shell-app-active-job)
   (history      :initform nil :accessor shell-app-history)
   (history-idx  :initform -1  :accessor %shell-history-idx)
   (scroll-from-bottom :initform 0 :accessor %shell-scroll-from-bottom)
   (read-buf     :initform nil :accessor %shell-read-buf))
  (:documentation "Genera-style Presentation Shell with real PTY streaming, SGR colors, and clickable file:line links."))

(defmethod initialize-instance :after ((app lisp-shell-app) &key)
  (load-pty-library)
  (unless (slot-boundp app 'cwd)
    (setf (shell-app-cwd app)
          (namestring (or (ignore-errors (asdf:system-source-directory :generix))
                          (truename ".")))))
  (setf (%shell-read-buf app) (sb-alien:make-alien (sb-alien:unsigned 8) 4096))
  (%shell-append-line app "Genera Presentation Shell :: PTY + SGR colors + clickable file:line & Lisp eval"
                      :color #x7DCFFFFF))

(defmethod app-title ((app lisp-shell-app))
  (let* ((cwd (shell-app-cwd app))
         (short (if (> (length cwd) 36)
                    (concatenate 'string "..." (subseq cwd (- (length cwd) 33)))
                    cwd)))
    (format nil "Lisp Shell :: ~A" short)))

(defun %shell-append-line (app raw-text &key color presentations)
  (multiple-value-bind (spans plain)
      (if color
          (values (list (cons raw-text color)) raw-text)
          (%parse-sgr-line raw-text))
    (let* ((auto-pres (or presentations (%extract-line-presentations plain (shell-app-cwd app))))
           (entry (make-shell-line :raw plain
                                   :spans spans
                                   :presentations auto-pres))
           (vec (shell-app-lines app)))
      (vector-push-extend entry vec)
      ;; Bound scrollback to 400 lines so memory stays compact
      (when (> (length vec) 400)
        (let ((new-vec (make-array 400 :adjustable t :fill-pointer 0)))
          (loop for i from 100 below (length vec) do
            (vector-push-extend (aref vec i) new-vec))
          (setf (shell-app-lines app) new-vec)))
      (setf (%shell-scroll-from-bottom app) 0)
      entry)))

(defun %first-word (str)
  (let* ((s (string-trim '(#\Space #\Tab) str))
         (sp (position-if (lambda (c) (member c '(#\Space #\Tab))) s)))
    (if sp (subseq s 0 sp) s)))

(defun shell-interrupt-job (app)
  "Send SIGINT (or SIGKILL if already interrupted) to the running PTY process group."
  (let ((job (shell-app-active-job app)))
    (when (and job (eq (shell-job-status job) :running))
      (%pty-signal (shell-job-pid job) 2)
      (%shell-append-line app "^C [SIGINT sent to job]" :color #xF7768EFF)
      t)))

(defun shell-run-command (app cmd-str)
  "Execute CMD-STR: Lisp S-expr if starting with '(', built-in cd/clear, visual TUI handoff,
or real non-blocking PTY subprocess."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) cmd-str)))
    (when (zerop (length trimmed))
      (return-from shell-run-command nil))
    (push trimmed (shell-app-history app))
    (setf (%shell-history-idx app) -1
          (shell-app-input-buffer app) "")
    (%shell-append-line app (format nil "$ ~A" trimmed) :color #x7DCFFFFF)
    (let ((head (%first-word trimmed)))
      (cond
        ;; 1) Built-in clear
        ((string= head "clear")
         (setf (fill-pointer (shell-app-lines app)) 0
               (%shell-partial-line app) "")
         :cleared)

        ;; 2) Built-in cd
        ((string= head "cd")
         (let* ((arg (string-trim '(#\Space #\Tab) (subseq trimmed (min (length trimmed) 2))))
                (target (cond ((or (zerop (length arg)) (string= arg "~"))
                               (user-homedir-pathname))
                              ((and (>= (length arg) 2) (string= "~/" (subseq arg 0 2)))
                               (merge-pathnames (subseq arg 2) (user-homedir-pathname)))
                              (t (merge-pathnames (uiop:ensure-directory-pathname arg)
                                                  (uiop:ensure-directory-pathname (shell-app-cwd app))))))
                (real (ignore-errors (truename target))))
           (if (and real (uiop:directory-pathname-p real))
               (progn
                 (setf (shell-app-cwd app) (namestring real))
                 (%shell-append-line app (format nil "cwd -> ~A" (shell-app-cwd app)) :color #x9ECE6AFF))
               (%shell-append-line app (format nil "cd: no such directory: ~A" arg) :color #xF7768EFF)))
         :cd)

        ;; 3) Inline Common Lisp S-expression (Emacs eshell / Genera Listener style!)
        ((char= (char trimmed 0) #\()
         (handler-case
             (let* ((*package* (or (find-package :generix.session) (find-package :cl-user)))
                    (form (read-from-string trimmed))
                    (val (eval form))
                    (pres '()))
               (flet ((try-add (item)
                        (multiple-value-bind (pt lbl) (present-object item)
                          (when (and pt lbl)
                            (push (list item pt lbl #xBB9AF7FF) pres)))))
                 (try-add val)
                 (when (and (null pres) (listp val))
                   (dolist (x (subseq val 0 (min 6 (length val)))) (try-add x))))
               (%shell-append-line app (format nil "=> ~S" val)
                                   :color #x9ECE6AFF
                                   :presentations (nreverse pres))
               val)
           (error (c)
             (%shell-append-line app (format nil "LISP ERROR: ~A" c) :color #xF7768EFF)
             nil)))

        ;; 4) Visual full-screen TUI handoff -> spawn configured/detected external terminal!
        ((member head *visual-commands* :test #'string=)
         (%shell-append-line app (format nil "[VISUAL TUI] Launching ~S in ~A..."
                                         trimmed (or (resolve-terminal-command) "terminal"))
                             :color #xE0AF68FF)
         (ignore-errors (invoke-command 'spawn-terminal trimmed))
         :visual-handoff)

        ;; 5) Real non-blocking POSIX PTY subprocess!
        (t
         (unless *pty-lib-loaded*
           (load-pty-library))
         (when (and (shell-app-active-job app)
                    (eq (shell-job-status (shell-app-active-job app)) :running))
           (%shell-append-line app "A job is already running (press Ctrl-C to interrupt)." :color #xE0AF68FF)
           (return-from shell-run-command nil))
         (sb-alien:with-alien ((pid-box sb-alien:int 0))
           (let ((fd (%pty-spawn trimmed (shell-app-cwd app) 100 30 (sb-alien:addr pid-box))))
             (if (< fd 0)
                 (progn
                   (%shell-append-line app "PTY spawn failed." :color #xF7768EFF)
                   nil)
                 (let ((job (make-instance 'shell-job
                                           :command trimmed
                                           :pid pid-box
                                           :master-fd fd
                                           :cwd (shell-app-cwd app)
                                           :status :running)))
                   (push job (shell-app-jobs app))
                   (setf (shell-app-active-job app) job
                         (%shell-partial-line app) "")
                   job)))))))))

(defun %ingest-pty-bytes (app bytes-str)
  "Process raw PTY bytes handling \\r overwrites and \\n line completions."
  (let ((buf (%shell-partial-line app))
        (len (length bytes-str))
        (i 0))
    (loop while (< i len) do
      (let ((ch (char bytes-str i)))
        (cond
          ((char= ch #\Newline)
           (%shell-append-line app buf)
           (setf buf ""))
          ((char= ch #\Return)
           ;; If followed by \n, ignore \r; otherwise reset current line (progress bar behavior)
           (unless (and (< (1+ i) len) (char= (char bytes-str (1+ i)) #\Newline))
             (setf buf "")))
          (t
           (setf buf (concatenate 'string buf (string ch))))))
      (incf i))
    (setf (%shell-partial-line app) buf)))

(defun shell-poll-output (app)
  "Non-blocking drain of active PTY job output & exit status. Returns T if anything changed."
  (let ((job (shell-app-active-job app))
        (changed nil))
    (when (and job (eq (shell-job-status job) :running))
      (let* ((fd (%shell-job-fd job))
             (rbuf (%shell-read-buf app))
             (rsap (sb-alien:alien-sap rbuf))
             (eof-p nil))
        ;; Drain up to 8 chunks per tick (never block main loop!)
        (dotimes (iter 8)
          (let ((n (%pty-read fd rsap 4096)))
            (cond
              ((> n 0)
               (let ((s (make-string n)))
                 (dotimes (k n)
                   (setf (char s k) (code-char (sb-sys:sap-ref-8 rsap k))))
                 (%ingest-pty-bytes app s)
                 (setf changed t)))
              ((< n 0)
               (setf eof-p t)
               (return))
              (t (return)))))
        ;; Check process exit
        (sb-alien:with-alien ((code-box sb-alien:int 0))
          (let ((wrc (%pty-wait (shell-job-pid job) (sb-alien:addr code-box))))
            (when (or (= wrc 1) eof-p)
              ;; Flush any remaining partial line
              (when (> (length (%shell-partial-line app)) 0)
                (%shell-append-line app (%shell-partial-line app))
                (setf (%shell-partial-line app) ""))
              (when (>= fd 0)
                (%pty-close fd)
                (setf (%shell-job-fd job) -1))
              (let ((ms (truncate (* 1000 (- (get-internal-real-time) (%shell-job-start-time job)))
                                  internal-time-units-per-second)))
                (setf (%shell-job-elapsed-ms job) ms
                      (shell-job-exit-code job) (if (= wrc 1) code-box 0)
                      (shell-job-status job) (if (zerop (shell-job-exit-code job)) :done :error)
                      (shell-app-active-job app) nil
                      changed t)
                (%shell-append-line
                 app
                 (format nil "[exit ~D in ~Dms]" (shell-job-exit-code job) ms)
                 :color (if (zerop (shell-job-exit-code job)) #x6B7394FF #xF7768EFF)
                 :presentations (list (list job 'presentation-object
                                            (format nil "#<JOB ~A exit=~D>"
                                                    (%first-word (shell-job-command job))
                                                    (shell-job-exit-code job))
                                            (if (zerop (shell-job-exit-code job)) #x9ECE6AFF #xF7768EFF))))))))))
    changed))

;;; ---------------------------------------------------------------------------
;;; 5. APPLICATION-PROTOCOL Methods (Render, Key, Click, Scroll)
;;; ---------------------------------------------------------------------------

(defmethod app-handle-scroll ((app lisp-shell-app) win eng dx dy discrete)
  (declare (ignore eng dx))
  (let ((delta (* (normalize-scroll-steps dy discrete) 3)))
    (when (/= delta 0)
      ;; Scroll up increases scroll-from-bottom; scroll down returns toward live bottom
      (setf (%shell-scroll-from-bottom app)
            (max 0 (min (max 0 (1- (length (shell-app-lines app))))
                        (- (%shell-scroll-from-bottom app) delta)))
            (native-window-dirty-p win) t)
      t)))

(defmethod app-handle-click ((app lisp-shell-app) win eng box)
  (declare (ignore app win eng))
  (let ((obj (presentation-box-object box)))
    (cond
      ((typep obj 'source-reference)
       (invoke-command 'edit-source obj))
      (obj
       (invoke-command 'inspect-anything obj)))))

(defun %common-prefix (strings)
  (when strings
    (let ((pref (first strings)))
      (dolist (s (rest strings))
        (let ((mm (or (mismatch pref s) (min (length pref) (length s)))))
          (setf pref (subseq pref 0 mm))))
      pref)))

(defun shell-tab-complete (app)
  "Complete the current token in SHELL-APP-INPUT-BUFFER against files/dirs in CWD or common commands."
  (let* ((buf (shell-app-input-buffer app))
         (sp (position #\Space buf :from-end t))
         (head (if sp (subseq buf 0 (1+ sp)) ""))
         (tok (if sp (subseq buf (1+ sp)) buf))
         (slash (position #\/ tok :from-end t))
         (dir-prefix (if slash (subseq tok 0 (1+ slash)) ""))
         (name-prefix (if slash (subseq tok (1+ slash)) tok))
         (search-dir (if (> (length dir-prefix) 0)
                         (merge-pathnames dir-prefix (uiop:ensure-directory-pathname (shell-app-cwd app)))
                         (uiop:ensure-directory-pathname (shell-app-cwd app))))
         (matches '()))
    ;; 1) Directory & file matches in CWD/dir-prefix
    (dolist (p (ignore-errors (directory (merge-pathnames (make-pathname :name :wild :type :wild) search-dir))))
      (let* ((dir-p (uiop:directory-pathname-p p))
             (base (if dir-p
                       (concatenate 'string (car (last (pathname-directory p))) "/")
                       (file-namestring p))))
        (when (and base
                   (>= (length base) (length name-prefix))
                   (string= name-prefix (subseq base 0 (length name-prefix))))
          (push (concatenate 'string dir-prefix base) matches))))
    ;; 2) If completing first token with no slash, also match built-in / common commands
    (when (and (null sp) (null slash))
      (dolist (cmd '("cd" "clear" "ls" "git" "make" "rg" "grep" "cat" "sbcl" "alacritty" "firefox"))
        (when (and (>= (length cmd) (length tok))
                   (string= tok (subseq cmd 0 (length tok))))
          (pushnew cmd matches :test #'string=))))
    (setf matches (sort (remove-duplicates matches :test #'string=) #'string<))
    (cond
      ((null matches) nil)
      ((= (length matches) 1)
       (setf (shell-app-input-buffer app) (concatenate 'string head (first matches)))
       (first matches))
      (t
       (let ((cp (%common-prefix matches)))
         (when (> (length cp) (length tok))
           (setf (shell-app-input-buffer app) (concatenate 'string head cp)))
         (%shell-append-line app
                             (format nil "completions: ~{~A~^  ~}"
                                     (subseq matches 0 (min 8 (length matches))))
                             :color #x9AA5CEFF)
         cp)))))

(defmethod app-handle-key ((app lisp-shell-app) win eng kc ks mods st)
  (declare (ignore win kc))
  (when (= st +hal-key-pressed+)
    (let ((ctrl-p (logtest mods #x04)))
      (cond
        ((and ctrl-p (= ks #x63)) ;; Ctrl+C -> interrupt running job or clear prompt
         (if (shell-app-active-job app)
             (shell-interrupt-job app)
             (setf (shell-app-input-buffer app) ""))
         t)
        ((and ctrl-p (= ks #x6C)) ;; Ctrl+L -> clear scrollback
         (setf (fill-pointer (shell-app-lines app)) 0)
         t)
        ((and ctrl-p (= ks #x76)) ;; Ctrl+V -> paste first line from Wayland clipboard
         (let ((clip (and eng (engine-backend eng)
                          (backend-clipboard-get (engine-backend eng)))))
           (when (and clip (> (length clip) 0))
             (let* ((nl (position-if (lambda (c) (or (char= c #\Newline) (char= c #\Return))) clip))
                    (seg (if nl (subseq clip 0 nl) clip)))
               (setf (shell-app-input-buffer app)
                     (concatenate 'string (shell-app-input-buffer app) seg)))))
         t)
        ((= ks #xFF09) ;; Tab -> path/command completion
         (shell-tab-complete app)
         t)
        ((= ks #xFF55) ;; Page Up -> scrollback older
         (setf (%shell-scroll-from-bottom app)
               (min (max 0 (1- (length (shell-app-lines app))))
                    (+ (%shell-scroll-from-bottom app) 8)))
         t)
        ((= ks #xFF56) ;; Page Down -> scrollback newer
         (setf (%shell-scroll-from-bottom app)
               (max 0 (- (%shell-scroll-from-bottom app) 8)))
         t)
        ((= ks #xFF0D) ;; Return -> run command
         (shell-run-command app (shell-app-input-buffer app))
         t)
        ((= ks #xFF08) ;; BackSpace
         (let ((buf (shell-app-input-buffer app)))
           (when (> (length buf) 0)
             (setf (shell-app-input-buffer app) (subseq buf 0 (1- (length buf))))))
         t)
        ((= ks #xFF52) ;; Up -> history older
         (let* ((hist (shell-app-history app))
                (next (min (1- (length hist)) (1+ (%shell-history-idx app)))))
           (when (>= next 0)
             (setf (%shell-history-idx app) next
                   (shell-app-input-buffer app) (nth next hist))))
         t)
        ((= ks #xFF54) ;; Down -> history newer
         (let* ((hist (shell-app-history app))
                (next (1- (%shell-history-idx app))))
           (if (< next 0)
               (setf (%shell-history-idx app) -1 (shell-app-input-buffer app) "")
               (setf (%shell-history-idx app) next (shell-app-input-buffer app) (nth next hist))))
         t)
        ((and (>= ks #x20) (<= ks #x7E) (not ctrl-p))
         (setf (shell-app-input-buffer app)
               (concatenate 'string (shell-app-input-buffer app) (string (code-char ks))))
         t)
        (t nil)))))

(defmethod app-render ((app lisp-shell-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (running-p (and (shell-app-active-job app)
                         (eq (shell-job-status (shell-app-active-job app)) :running)))
         (lines (shell-app-lines app))
         (n (length lines)))
    (pane-header pane (app-title app)
                 :badge (if running-p "RUNNING" "IDLE"))
    (let* ((cx (pane-ctx-content-x pane))
           (cw (pane-ctx-content-w pane))
           (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
           (prompt-h 36)
           (sb-w 15)
           (well-x (+ cx 4))
           (well-y (pane-ctx-cursor-y pane))
           (well-w (max 80 (- cw sb-w 11)))
           (well-h (max 36 (- cy-end well-y prompt-h 6)))
           (body-y (+ well-y 4))
           (body-limit (+ well-y well-h -4)))
      ;; Sunken Motif terminal well + recessed scrollbar
      (canvas-fill-bevel-rect c well-x well-y well-w well-h
                              (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      ;; Compute visible tail of lines (accounting for scroll-from-bottom & pill rows)
      (let* ((end-idx (max 0 (- n (%shell-scroll-from-bottom app))))
             (start-idx end-idx)
             (used-h 0)
             (avail-h (max 24 (- body-limit body-y))))
        (loop while (> start-idx 0) do
          (let* ((entry (aref lines (1- start-idx)))
                 (eh (+ 17 (if (shell-line-presentations entry) 26 0))))
            (when (> (+ used-h eh) avail-h) (return))
            (incf used-h eh)
            (decf start-idx)))
        (canvas-draw-scrollbar c (+ well-x well-w 3) well-y sb-w well-h
                               (max 1 n) (max 1 (- end-idx start-idx)) start-idx
                               (bevel-ramp-base cr) (bevel-ramp-hi cr)
                               (bevel-ramp-lo cr) (bevel-ramp-sel cr)
                               (bevel-ramp-fg cr))
        ;; Render visible scrollback lines with SGR colors + clickable presentation buttons
        (setf (pane-ctx-cursor-y pane) body-y)
        (loop for idx from start-idx below end-idx do
          (let* ((entry (aref lines idx))
                 (ry (pane-ctx-cursor-y pane)))
            (when (< ry (- body-limit 14))
              (let ((x (+ well-x 6))
                    (rx (+ well-x well-w -6)))
                (dolist (sp (shell-line-spans entry))
                  (let* ((txt (car sp))
                         (raw-col (cdr sp))
                         (col (if (and (theme-well-light-p th) (= raw-col #xE0E8FFFF))
                                  (theme-well-fg th)
                                  raw-col))
                         (avail-ch (max 0 (truncate (- rx x) 7))))
                    (when (> avail-ch 0)
                      (let ((shown (truncate-text txt avail-ch)))
                        (canvas-draw-text c shown x ry col :font :mono)
                        (incf x (measure-text shown :font :mono)))))))
              (incf (pane-ctx-cursor-y pane) 17)
              (when (and (shell-line-presentations entry)
                         (< (pane-ctx-cursor-y pane) (- body-limit 22)))
                (pane-pill-row pane
                               (mapcar (lambda (p)
                                         (destructuring-bind (obj ptype lbl border) p
                                           (list lbl obj ptype border)))
                                       (shell-line-presentations entry))
                               :indent 4 :font :mono-small))))))

      ;; Bottom etched groove + sunken interactive prompt well
      (let ((py (- cy-end prompt-h)))
        (canvas-draw-groove c (+ cx 2) py (- cw 4) :orientation :horizontal
                            :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
        (setf (pane-ctx-cursor-y pane) (+ py 5))
        (pane-input-box pane "$ " (shell-app-input-buffer app)
                        :focused-p t
                        :action-fn (lambda (hh e)
                                     (declare (ignore hh))
                                     (backend-set-input-grab (engine-backend e) +hal-grab-keyboard+)))))))

(define-application lisp-shell
    (:title "Lisp Shell" :default-activity :dev)
  "Genera-style Presentation Shell with real PTY streaming, SGR colors, Lisp eval, and clickable file:line editor jumps."
  (make-instance 'lisp-shell-app))
