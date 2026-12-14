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

(sb-alien:define-alien-routine ("generix_pty_spawn_with_shell" %pty-spawn-with-shell)
    sb-alien:int
  (shell-path sb-alien:c-string)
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

(defun inspect-shell-details (context lines object label action)
  "Draw widget details in the desktop Object Inspector and publish its action to that host."
  (with-slots ((canvas generix.windows::canvas) (x generix.windows::content-x)
               (y generix.windows::content-y) (width generix.windows::content-w)
               (height generix.windows::content-h) (screen-x generix.windows::screen-x)
               (screen-y generix.windows::screen-y) (boxes generix.windows::boxes)) context
    (let* ((button (when action (make-instance 'ui-button :text label)))
           (stack (make-instance 'ui-vstack :align :start :children
                    (append (loop for text in lines collect (make-instance 'ui-label :text text))
                            (when button (list button)))))
           (root (make-instance 'ui-root :children (list stack))))
      (ui-layout root x y width height)
      (ui-render root canvas (active-theme) root)
      ;; The desktop Inspector dispatches through screen-space presentation boxes.
      (when (and button (plusp (ui-h button)))
        (push (make-presentation-box :x (+ screen-x (ui-x button))
                                     :y (+ screen-y (ui-y button))
                                     :w (ui-w button) :h (ui-h button) :label label
                                     :object object :ptype 'presentation-object :action-fn action)
              boxes)))))

(defmethod inspect-object ((ref source-reference) context)
  (inspect-shell-details context
    (list (source-reference-label ref) (namestring (source-reference-path ref))
          (format nil "~@[Line ~D~]" (source-reference-line ref)))
    ref "Open in editor" (lambda (hit engine)
                           (declare (ignore hit engine))
                           (invoke-command 'edit-source ref))))

(defmethod inspect-object ((job shell-job) context)
  (inspect-shell-details context
    (list (shell-job-command job) (shell-job-cwd job)
          (format nil "PID ~D   ~A   Exit ~A   ~D ms" (shell-job-pid job) (shell-job-status job)
                  (shell-job-exit-code job) (%shell-job-elapsed-ms job)))
    job "Kill job" (when (eq (shell-job-status job) :running)
                     (lambda (hit engine)
                       (declare (ignore hit engine))
                       (when (eq (shell-job-status job) :running)
                         (%pty-signal (shell-job-pid job) 9)
                         (setf (shell-job-status job) :killed))))))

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
            ((or (char= ch #\Tab) (graphic-char-p ch))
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

(defvar *shell-program* nil
  "Explicit shell executable for Lisp Shell PTY commands, or NIL to auto-detect glish with /bin/sh fallback.")

(defun %executable-file-p (path)
  (when (and path (stringp path) (> (length path) 0))
    (handler-case
        (let ((st (sb-posix:stat path)))
          (and (sb-posix:s-isreg (sb-posix:stat-mode st))
               (not (zerop (logand (sb-posix:stat-mode st) #o111)))))
      (error () nil))))

(defun %find-in-path (name)
  (let ((path-env (or (sb-ext:posix-getenv "PATH") "/usr/local/bin:/usr/bin:/bin")))
    (loop with start = 0
          with len = (length path-env)
          while (<= start len)
          do (let* ((colon (position #\: path-env :start start))
                    (dir (subseq path-env start (or colon len)))
                    (cand (concatenate 'string (if (zerop (length dir)) "." dir) "/" name)))
               (when (%executable-file-p cand)
                 (return cand))
               (if colon (setf start (1+ colon)) (return nil))))))

(defun resolve-shell-program (&optional (preferred *shell-program*))
  "Resolve the shell executable for Lisp Shell PTY commands.
Prefers explicit PREFERRED / *SHELL-PROGRAM*, then $GENERIX_SHELL, then glish
(on $PATH, ~/.local/bin/glish, /usr/local/bin/glish, or sibling ../glish/build/glish),
falling back cleanly to /bin/sh."
  (when (%executable-file-p preferred)
    (return-from resolve-shell-program preferred))
  (let ((env-shell (sb-ext:posix-getenv "GENERIX_SHELL")))
    (when (%executable-file-p env-shell)
      (return-from resolve-shell-program env-shell)))
  (let ((on-path (%find-in-path "glish")))
    (when on-path
      (return-from resolve-shell-program on-path)))
  (let* ((home (or (sb-ext:posix-getenv "HOME") ""))
         (sys-dir (ignore-errors (asdf:system-source-directory :generix)))
         (sibling (when sys-dir
                    (namestring (merge-pathnames "../glish/build/glish" sys-dir))))
         (candidates (remove nil
                             (list (when (> (length home) 0)
                                     (concatenate 'string (string-right-trim "/" home) "/.local/bin/glish"))
                                   "/usr/local/bin/glish"
                                   sibling))))
    (dolist (cand candidates)
      (when (%executable-file-p cand)
        (return-from resolve-shell-program cand))))
  "/bin/sh")

(defvar *visual-commands*
  '("htop" "btop" "top" "vim" "nvim" "less" "tmux" "man" "alsamixer" "mc")
  "Full-screen TUI commands automatically handed off to a real Wayland Alacritty window.")

(defclass shell-transcript (ui-scroll-view) ())

(defmethod ui-measure ((view shell-transcript) width height)
  (values 42 42))

(defmethod ui-render :before ((view shell-transcript) canvas theme root)
  (canvas-fill-rect canvas (ui-draw-x view root) (ui-draw-y view root) (ui-w view) (ui-h view)
                    (theme-well-base theme)))

(defun scroll-transcript-lines (view delta)
  ;; Count transcript entries, including their variable-height presentation rows.
  (let* ((stack (first (ui-children view))) (rows (ui-children stack))
         (height (generix.ui::viewport-height view))
         (padding (generix.ui::stack-padding stack))
         (bottom (+ (ui-scroll-y view) height)))
    (when rows
      (flet ((row-end (row) (+ (- (ui-y row) (ui-y stack)) (ui-h row) padding)))
        (let* ((index (or (position-if (lambda (row) (<= (row-end row) bottom)) rows :from-end t) 0))
               (next (max 0 (min (1- (length rows)) (+ index delta)))))
          (generix.ui::scroll-to view :y (- (row-end (nth next rows)) height)))))))

(defmethod ui-handle-scroll ((view shell-transcript) dx dy discrete)
  (if (zerop discrete) (call-next-method)
      (scroll-transcript-lines view (* 3 (normalize-scroll-steps dy discrete)))))

(defmethod ui-handle-key ((view shell-transcript) kc ks mods state)
  (when (= state +hal-key-pressed+)
    (case ks
      (#xff55 (scroll-transcript-lines view -8))
      (#xff56 (scroll-transcript-lines view 8)))))

(defvar *shell-font-size* 13
  "Pixel size for Genera Presentation Shell / Workbench REPL transcript lines (9..28 px).")

(defun shell-set-font-size (px)
  "Set the REPL / Presentation Shell transcript font pixel size (clamped 9..28)."
  (setf *shell-font-size* (max 9 (min 28 (round px)))))

(defun %shell-font-spec ()
  (if (= *shell-font-size* 13) :mono (cons :mono *shell-font-size*)))

(defclass shell-output-label (ui-label)
  ((spans :initarg :spans :reader output-spans)))

(defmethod ui-measure ((label shell-output-label) width height)
  (let* ((font (%shell-font-spec))
         (row-h (max 19 (+ 6 *shell-font-size*))))
    (values (+ 8 (measure-text (ui-label-text label) :font font)) row-h)))

(defmethod ui-render ((label shell-output-label) canvas theme root)
  (let ((x (+ 4 (ui-draw-x label root)))
        (y (+ 2 (ui-draw-y label root)))
        (font (%shell-font-spec)))
    (dolist (span (output-spans label))
      (let ((color (cdr span)))
        (canvas-draw-text canvas (car span) x y
          (if (and (theme-well-light-p theme) (= color #xE0E8FFFF)) (theme-well-fg theme) color)
          :font font)
        (incf x (measure-text (car span) :font font))))))

(eval-when (:load-toplevel :execute)
  ;; Drop the old primary renderer once when upgrading an open desktop.
  (let ((class (find-class 'lisp-shell-app nil)))
    (when (and class (not (subtypep 'lisp-shell-app 'ui-window-app)))
      (let ((method (find-method #'app-render nil (list class (find-class t)) nil)))
        (when method (remove-method #'app-render method))))))

(defclass lisp-shell-app (ui-window-app)
  ((cwd          :initarg :cwd :accessor shell-app-cwd)
   (input-buffer :initform ""  :accessor shell-app-input-buffer)
   (lines        :initform (make-array 32 :adjustable t :fill-pointer 0) :accessor shell-app-lines)
   (partial-line :initform ""  :accessor %shell-partial-line)
   (jobs         :initform nil :accessor shell-app-jobs)
   (active-job   :initform nil :accessor shell-app-active-job)
   (history      :initform nil :accessor shell-app-history)
   (history-idx  :initform -1  :accessor %shell-history-idx)
   (field :initform (make-instance 'ui-text-input :weight 1) :reader shell-field)
   (rows :initform (make-instance 'ui-vstack :gap 0 :padding 3) :reader shell-rows)
   (view :initform (make-instance 'shell-transcript :weight 1) :reader shell-view)
   (submit :initform (make-instance 'ui-button :text "Run") :reader shell-submit)
   (pending-return :initform nil :accessor shell-pending-return-p)
   (utf8-tail :initform #() :accessor shell-utf8-tail)
   (read-buf     :initform nil :accessor %shell-read-buf))
  (:documentation "Genera-style Presentation Shell with real PTY streaming, SGR colors, and clickable file:line links."))

(defmethod initialize-instance :after ((app lisp-shell-app) &key)
  (load-pty-library)
  (unless (slot-boundp app 'cwd)
    (setf (shell-app-cwd app)
          (namestring (or (ignore-errors (asdf:system-source-directory :generix))
                          (truename ".")))))
  (setf (%shell-read-buf app) (sb-alien:make-alien (sb-alien:unsigned 8) 4096))
  (let* ((shell-path (resolve-shell-program))
         (shell-name (or (file-namestring (pathname shell-path)) "sh")))
    (%shell-append-line app
                        (format nil "Genera Presentation Shell [~A] :: PTY + SGR + file:line + Lisp eval (Alt+L inserts λ()"
                                shell-name)
                        :color #x7DCFFFFF)))

(defmethod app-title ((app lisp-shell-app))
  (let* ((cwd (shell-app-cwd app))
         (short (if (> (length cwd) 36)
                    (concatenate 'string "..." (subseq cwd (- (length cwd) 33)))
                    cwd)))
    (format nil "Lisp Shell :: ~A" short)))

(defmethod (setf shell-app-input-buffer) :after (value (app lisp-shell-app))
  (let ((field (shell-field app)))
    (unless (eq value (ui-value field))
      (setf (ui-value field) value)
      (generix.ui::text-move field (length value) nil))))

(defmethod (setf shell-app-active-job) :after (job (app lisp-shell-app))
  (setf (ui-label-text (shell-submit app)) (if job "Interrupt" "Run")))

(defun source-jump (chip)
  (invoke-command 'edit-source (ui-object chip)))

(defun shell-line-widget (line)
  (let ((label (make-instance 'shell-output-label :text (shell-line-raw line)
                              :spans (shell-line-spans line))))
    (if (null (shell-line-presentations line)) label
        (make-instance 'ui-vstack :gap 0 :padding 0 :children
          (list label
                (make-instance 'ui-hstack :padding 1 :children
                  (loop for (object type text) in (shell-line-presentations line)
                        collect (make-instance 'ui-presentation-chip :object object :ptype type
                                  :label text :action (when (typep object 'source-reference)
                                                        #'source-jump)))))))))

(defun initialize-shell-view (app)
  (let ((field (shell-field app)) (submit (shell-submit app)) (root (ui-app-root app)))
    (setf (ui-action submit)
          (lambda (node)
            (declare (ignore node))
            (if (shell-app-active-job app) (shell-interrupt-job app)
                (shell-run-command app (shell-app-input-buffer app)))
            (ui-focus root field)))
    (ui-attach (shell-view app) (shell-rows app))
    (ui-attach root
      (make-instance 'ui-vstack :gap 4 :padding 6 :children
        (list (shell-view app)
              (make-instance 'ui-hstack :padding 0 :children
                (list (make-instance 'ui-label :text "$") field submit)))))
    (ui-rebuild-children (shell-rows app)
                         (map 'list #'shell-line-widget (shell-app-lines app)))
    (setf (ui-value field) (shell-app-input-buffer app)
          (ui-label-text submit) (if (shell-app-active-job app) "Interrupt" "Run")
          (ui-scroll-y (shell-view app)) most-positive-fixnum)
    (generix.ui::text-move field (length (ui-value field)) nil)
    (ui-focus root field)))

(defmethod shared-initialize :after ((app lisp-shell-app) slots &key)
  (when (or (eq slots t) (member 'field slots))
    (initialize-shell-view app)))

(defmethod (setf shell-app-lines) :after (lines (app lisp-shell-app))
  (ui-rebuild-children (shell-rows app) (map 'list #'shell-line-widget lines))
  (setf (ui-scroll-y (shell-view app)) most-positive-fixnum))

(defun clear-shell-lines (app)
  (setf (fill-pointer (shell-app-lines app)) 0)
  (ui-rebuild-children (shell-rows app) nil)
  (setf (ui-scroll-y (shell-view app)) 0))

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
      ;; Bound both the model and its widgets to the same scrollback.
      (if (> (length vec) 400)
          (setf (shell-app-lines app)
                (make-array (- (length vec) 100) :initial-contents (subseq vec 100)
                                                 :adjustable t :fill-pointer t))
          (ui-attach (shell-rows app) (shell-line-widget entry)))
      (setf (ui-scroll-y (shell-view app)) most-positive-fixnum)
      entry)))

(defun %first-word (str)
  (let* ((s (string-trim '(#\Space #\Tab) str))
         (sp (position-if (lambda (c) (member c '(#\Space #\Tab))) s)))
    (if sp (subseq s 0 sp) s)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'shell-dispose))

(defun shell-dispose (app)
  "Release the app's PTY and native buffer. Reap a running child off the desktop thread."
  (let ((job (shiftf (shell-app-active-job app) nil))
        (buffer (shiftf (%shell-read-buf app) nil)))
    (when buffer (sb-alien:free-alien buffer))
    (when job
      (let ((pid (shell-job-pid job)) (fd (shiftf (%shell-job-fd job) -1)))
        (%pty-signal pid 9)
        (when (>= fd 0) (%pty-close fd))
        (setf (shell-job-status job) :killed)
        (sb-thread:make-thread (lambda () (ignore-errors (sb-posix:waitpid pid 0)))
                               :name "Reap Shell PTY"))))
  nil)

(defmethod app-window-closing :before ((app lisp-shell-app) win)
  (declare (ignore win))
  (shell-dispose app))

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
  (unless (%shell-read-buf app) (return-from shell-run-command nil))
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
         (clear-shell-lines app)
         (setf (%shell-partial-line app) "")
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
             (with-bounded-interactive-evaluation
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
                 (unless pres
                   (push (list val 'presentation-object (prin1-to-string val) #xBB9AF7FF) pres))
                 (%shell-append-line app (format nil "=> ~S" val)
                                     :color #x9ECE6AFF
                                     :presentations (nreverse pres))
                 val))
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
         (when (shell-app-active-job app)
           (%shell-append-line app "A job is already running (press Ctrl-C to interrupt)." :color #xE0AF68FF)
           (return-from shell-run-command nil))
         (sb-alien:with-alien ((pid-box sb-alien:int 0))
           (let* ((shell-path (resolve-shell-program))
                  (fd (%pty-spawn-with-shell shell-path trimmed (shell-app-cwd app) 100 30
                                             (sb-alien:addr pid-box))))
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

(defun %ingest-pty-bytes (app text)
  "Append decoded PTY text, preserving CR/LF pairs split across reads."
  (let ((line (%shell-partial-line app))
        (pending-return (shell-pending-return-p app)))
    (loop for ch across text do
      (when (and pending-return (char/= ch #\Newline)) (setf line ""))
      (setf pending-return (char= ch #\Return))
      (cond ((char= ch #\Newline)
             (%shell-append-line app line)
             (setf line ""))
            ((not pending-return) (setf line (concatenate 'string line (string ch))))))
    (setf (%shell-partial-line app) line (shell-pending-return-p app) pending-return)))

(defun ingest-pty-octets (app sap count &key eof)
  "Decode complete UTF-8 sequences and retain a split final character until the next read."
  (let* ((tail (shell-utf8-tail app))
         (size (+ (length tail) count))
         (bytes (make-array size :element-type '(unsigned-byte 8)))
         (end size))
    (replace bytes tail)
    (dotimes (i count)
      (setf (aref bytes (+ i (length tail))) (sb-sys:sap-ref-8 sap i)))
    (unless eof
      (loop for i downfrom (1- size) to (max 0 (- size 3))
            for b = (aref bytes i)
            unless (<= #x80 b #xbf) do
              (let ((width (cond ((<= #xc2 b #xdf) 2) ((<= #xe0 b #xef) 3)
                                 ((<= #xf0 b #xf4) 4) (t 1))))
                (when (< (- size i) width) (setf end i)))
              (return)))
    (setf (shell-utf8-tail app) (if (< end size) (subseq bytes end) #()))
    (when (plusp end)
      (%ingest-pty-bytes app (sb-ext:octets-to-string bytes :end end
                              :external-format '(:utf-8 :replacement #\Replacement_Character))))))

(defun shell-poll-output (app)
  "Non-blocking drain of active PTY job output & exit status. Returns T if anything changed."
  (let ((job (shell-app-active-job app))
        (changed nil))
    (when (and job (member (shell-job-status job) '(:running :killed)))
      (let* ((fd (%shell-job-fd job))
             (rbuf (%shell-read-buf app))
             (rsap (sb-alien:alien-sap rbuf))
             (eof-p nil) (more-output-p nil))
        ;; Drain up to 8 chunks per tick (never block main loop!)
        (dotimes (iter 8)
          (let ((n (%pty-read fd rsap 4096)))
            (cond
              ((> n 0)
               (ingest-pty-octets app rsap n)
               (setf changed t more-output-p (= iter 7)))
              ((< n 0)
               (setf eof-p t)
               (return))
              (t (return)))))
        ;; An exited child may still have unread bytes after our per-tick quota.
        (when more-output-p (return-from shell-poll-output changed))
        ;; Check process exit
        (sb-alien:with-alien ((code-box sb-alien:int 0))
          (let ((wrc (%pty-wait (shell-job-pid job) (sb-alien:addr code-box))))
            (when (or (= wrc 1) (and eof-p (minusp wrc)))
              (when (plusp (length (shell-utf8-tail app)))
                (ingest-pty-octets app rsap 0 :eof t))
              (setf (shell-pending-return-p app) nil)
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
                      (shell-job-status job) (cond ((eq (shell-job-status job) :killed) :killed)
                                                   ((zerop (shell-job-exit-code job)) :done)
                                                   (t :error))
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
  (ui-handle-scroll (shell-view app) dx dy discrete))

(defmethod app-handle-click ((app lisp-shell-app) win eng box)
  (let ((object (presentation-box-object box)))
    (invoke-command (if (typep object 'source-reference) 'edit-source 'inspect-anything) object)))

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
  (when (= st +hal-key-pressed+)
    (let ((ctrl-p (logtest mods #x04))
          (alt-p  (logtest mods #x08)))
      (cond
        ((and alt-p (member ks '(#x6C #x4C))) ;; Alt+L -> insert λ( for glish quasiquote Lisp
         (let ((field (shell-field app)))
           (generix.ui::text-replace field (format nil "~C(" (code-char #x03BB)))
           (ui-focus (ui-app-root app) field)
           (setf (shell-app-input-buffer app) (ui-value field)))
         t)
        ((and ctrl-p (= ks #x63)) ;; Ctrl+C -> interrupt running job or clear prompt
         (if (shell-app-active-job app)
             (shell-interrupt-job app)
             (setf (shell-app-input-buffer app) ""))
         t)
        ((and ctrl-p (= ks #x6C)) ;; Ctrl+L -> clear scrollback
         (clear-shell-lines app)
         t)
        ((= ks #xFF09) ;; Tab -> path/command completion
         (shell-tab-complete app)
         t)
        ((member ks '(#xff55 #xff56))
         (ui-handle-key (shell-view app) kc ks mods st)
         t)
        ((= ks #xFF0D) ;; Return -> run command
         (shell-run-command app (shell-app-input-buffer app))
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
        (t
         (let* ((field (shell-field app)) (generix.ui::*input-engine* eng)
                (handled (ui-handle-key field kc ks mods st)))
           (when handled
             (ui-focus (ui-app-root app) field)
             (setf (shell-app-input-buffer app) (ui-value field)))
           handled))))))

(defmethod app-repeatable-key-p ((app lisp-shell-app) ks mods)
  (or (and (zerop mods) (member ks '(#xff52 #xff54))) (call-next-method)))

(define-application lisp-shell
    (:title "Lisp Shell" :default-activity :dev)
  "Genera-style Presentation Shell with real PTY streaming, SGR colors, Lisp eval, and clickable file:line editor jumps."
  (make-instance 'lisp-shell-app))
