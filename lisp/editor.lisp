(in-package #:generix.editor)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

;;; ---------------------------------------------------------------------------
;;; 1. Editor Buffer (CLOS class: Adjustable Line Vector + Undo + Sandbox Mode)
;;; ---------------------------------------------------------------------------

(defclass editor-buffer ()
  ((name         :initarg :name         :initform "*scratch*" :accessor buffer-name)
   (pathname     :initarg :pathname     :initform nil         :accessor buffer-pathname)
   (lines        :initarg :lines                              :accessor buffer-lines)
   (cursor-line  :initarg :cursor-line  :initform 0           :accessor buffer-cursor-line)
   (cursor-col   :initarg :cursor-col   :initform 0           :accessor buffer-cursor-col)
   (scroll-line  :initarg :scroll-line  :initform 0           :accessor buffer-scroll-line)
   (scroll-col   :initarg :scroll-col   :initform 0           :accessor buffer-scroll-col)
   (modified-p   :initarg :modified-p   :initform nil         :accessor buffer-modified-p)
   (revision           :initform 0 :accessor buffer-revision)
   (undo-stack         :initform nil                                :accessor %buffer-undo-stack)
   (visual-anchor-line :initform 0                                  :accessor %buffer-visual-anchor-line)
   (visual-anchor-col  :initform 0                                  :accessor %buffer-visual-anchor-col)
   (package-name       :initarg :package-name :initform "CL-USER"   :accessor buffer-package-name)
   (sandbox-mode :initarg :sandbox-mode :initform :bare       :accessor buffer-sandbox-mode))
  (:documentation "Editable text buffer backed by an adjustable line vector with per-buffer sandbox mode."))

(defun %string->lines-vector (text)
  (let ((vec (make-array 16 :adjustable t :fill-pointer 0)))
    (if (or (null text) (zerop (length text)))
        (vector-push-extend "" vec)
        (let ((start 0)
              (len (length text)))
          (loop for i from 0 below len do
            (when (char= (char text i) #\Newline)
              (vector-push-extend (subseq text start i) vec)
              (setf start (1+ i))))
          (when (<= start len)
            (vector-push-extend (subseq text start len) vec))))
    (when (zerop (length vec))
      (vector-push-extend "" vec))
    vec))

(defun %detect-buffer-package (lines)
  "Scan top of LINES for (in-package ...) and return uppercase package name, or CL-USER."
  (loop for i from 0 below (min 30 (length lines))
        for line = (string-trim '(#\Space #\Tab) (aref lines i))
        when (and (>= (length line) 12)
                  (string-equal "(in-package " (subseq line 0 12)))
          do (let* ((rest (string-trim '(#\Space #\Tab #\) #\# #\: #\' #\")
                                       (subseq line 12)))
                    (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\) #\"))) rest)
                             (length rest))))
               (when (> end 0)
                 (return-from %detect-buffer-package (string-upcase (subseq rest 0 end))))))
  "CL-USER")

(defun %repo-file-p (path)
  (when path
    (let* ((pstr (namestring path))
           (asd (ignore-errors (asdf:system-source-directory :generix))))
      (and asd (search (namestring asd) pstr)))))

(defun make-editor-buffer (&key (name "*scratch*") pathname (text "") sandbox-mode)
  (let* ((lines (%string->lines-vector text))
         (pkg (%detect-buffer-package lines))
         (smode (or sandbox-mode
                    (if (or (%repo-file-p pathname)
                            (and (>= (length pkg) 7) (string-equal "GENERIX" (subseq pkg 0 7))))
                        :generix
                        :bare))))
    (make-instance 'editor-buffer
                   :name name
                   :pathname pathname
                   :lines lines
                   :package-name pkg
                   :sandbox-mode smode)))

(defun buffer-text (buf)
  (with-output-to-string (out)
    (let ((lines (buffer-lines buf)))
      (dotimes (i (length lines))
        (when (> i 0) (write-char #\Newline out))
        (write-string (aref lines i) out)))))

(defun buffer-save (buf &optional new-path)
  (let ((path (or new-path (buffer-pathname buf))))
    (unless path
      (error "Buffer ~A has no file path; use :w <path>" (buffer-name buf)))
    (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create
                              :external-format :utf-8)
      (write-string (buffer-text buf) out))
    (setf (buffer-pathname buf) (pathname path)
          (buffer-name buf) (file-namestring (pathname path))
          (buffer-modified-p buf) nil)
    path))

(defun %buffer-snapshot (buf)
  (let* ((lines (buffer-lines buf))
         (copy (make-array (length lines) :adjustable t :fill-pointer (length lines))))
    (dotimes (i (length lines))
      (setf (aref copy i) (copy-seq (aref lines i))))
    (list copy (buffer-cursor-line buf) (buffer-cursor-col buf))))

(defun %buffer-push-undo (buf)
  (incf (buffer-revision buf))
  (push (%buffer-snapshot buf) (%buffer-undo-stack buf))
  (when (> (length (%buffer-undo-stack buf)) 64)
    (setf (%buffer-undo-stack buf) (subseq (%buffer-undo-stack buf) 0 64))))

(defun buffer-undo (buf)
  (when (%buffer-undo-stack buf)
    (incf (buffer-revision buf))
    (destructuring-bind (old-lines old-l old-c) (pop (%buffer-undo-stack buf))
      (setf (buffer-lines buf) old-lines
            (buffer-cursor-line buf) old-l
            (buffer-cursor-col buf) old-c
            (buffer-modified-p buf) t
            (buffer-package-name buf) (%detect-buffer-package old-lines))
      t)))

(defun %clamp-cursor (buf &optional (insert-p nil))
  (let* ((lines (buffer-lines buf))
         (max-l (max 0 (1- (length lines))))
         (cl (max 0 (min max-l (buffer-cursor-line buf))))
         (llen (length (aref lines cl)))
         (max-c (if insert-p llen (max 0 (1- llen)))))
    (setf (buffer-cursor-line buf) cl
          (buffer-cursor-col buf) (max 0 (min max-c (buffer-cursor-col buf))))))

(defmethod present-object ((buf editor-buffer))
  (values 'presentation-object
          (format nil "#<BUFFER ~S L~D:~D ~S>"
                  (buffer-name buf) (1+ (buffer-cursor-line buf))
                  (buffer-cursor-col buf) (buffer-sandbox-mode buf))))

(defmethod inspect-object ((buf editor-buffer) pane)
  (pane-text-line pane (format nil "BUFFER:   ~S~A" (buffer-name buf)
                               (if (buffer-modified-p buf) " [modified]" ""))
                  :color #xBB9AF7FF)
  (pane-text-line pane (format nil "PATH:     ~A" (or (buffer-pathname buf) "<scratch>")))
  (pane-text-line pane (format nil "PACKAGE:  ~A   LINES: ~D   CURSOR: L~D:~D"
                               (buffer-package-name buf)
                               (length (buffer-lines buf))
                               (1+ (buffer-cursor-line buf))
                               (buffer-cursor-col buf))
                  :color #x7DCFFFFF)
  (pane-text-line pane (format nil "SANDBOX:  ~S (Layer 2 worker)" (buffer-sandbox-mode buf))
                  :color #x9ECE6AFF)
  (pane-divider pane)
  (pane-pill-row
   pane
   (list (list "[TOGGLE SANDBOX]" buf 'presentation-object #xE0AF68FF
               (lambda (h e)
                 (declare (ignore h e))
                 (setf (buffer-sandbox-mode buf)
                       (if (eq (buffer-sandbox-mode buf) :generix) :bare :generix))))
         (list "[SAVE]" buf 'presentation-object #x9ECE6AFF
               (lambda (h e)
                 (declare (ignore h e))
                 (when (buffer-pathname buf) (buffer-save buf)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Lightweight Lisp Scanner (Syntax Coloring, Paren Match, Top-Level Form, Indent)
;;; ---------------------------------------------------------------------------

(defparameter *lisp-definers*
  '("defun" "defmethod" "defgeneric" "defclass" "defstruct" "defmacro"
    "defvar" "defparameter" "defconstant" "defpackage" "in-package"
    "define-protocol" "define-command" "define-presentation-type"
    "define-setting" "define-application" "define-keymap"))

(defparameter *lisp-specials*
  '("let" "let*" "if" "when" "unless" "cond" "case" "ecase" "typecase"
    "loop" "dolist" "dotimes" "lambda" "flet" "labels" "progn" "block"
    "return" "return-from" "unwind-protect" "handler-case" "handler-bind"
    "setf" "setq" "values" "multiple-value-bind" "destructuring-bind"
    "declare" "and" "or" "not" "t" "nil" "eval-when"))

(defun %sym-char-p (ch)
  (and (not (member ch '(#\Space #\Tab #\( #\) #\" #\; #\' #\` #\, #\@)))
       (graphic-char-p ch)))

(defun %number-token-p (tok)
  (and (> (length tok) 0)
       (or (digit-char-p (char tok 0))
           (and (> (length tok) 1)
                (member (char tok 0) '(#\- #\+ #\#))
                (or (digit-char-p (char tok 1))
                    (member (char tok 1) '(#\x #\X #\b #\B)))))))

(defun %scan-lisp-line (line &optional (theme (active-theme)))
  "Tokenize LINE into a list of (START END RGBA) spans using THEME's live syntax palette."
  (let ((len (length line))
        (i 0)
        (spans '())
        (c-com (theme-syn-com theme))
        (c-str (theme-syn-str theme))
        (c-def (theme-syn-def theme))
        (c-kw  (theme-syn-kw theme))
        (c-num (theme-syn-num theme))
        (c-fg  (theme-well-fg theme)))
    (loop while (< i len) do
      (let ((ch (char line i)))
        (cond
          ((member ch '(#\Space #\Tab))
           (incf i))
          ((char= ch #\;)
           (push (list i len c-com) spans)
           (setf i len))
          ((char= ch #\")
           (let ((start i))
             (incf i)
             (loop while (< i len) do
               (let ((c (char line i)))
                 (incf i)
                 (cond ((char= c #\\) (when (< i len) (incf i)))
                       ((char= c #\") (return)))))
             (push (list start i c-str) spans)))
          ((member ch '(#\( #\)))
           (push (list i (1+ i) c-kw) spans)
           (incf i))
          ((member ch '(#\' #\` #\, #\@))
           (push (list i (1+ i) c-num) spans)
           (incf i))
          (t
           (let ((start i))
             (loop while (and (< i len) (%sym-char-p (char line i))) do (incf i))
             (when (= i start) (incf i)) ; control character outside a token
             (let* ((tok (subseq line start i))
                    (col (cond
                           ((and (> (length tok) 0) (char= (char tok 0) #\:)) c-kw)
                           ((member tok *lisp-definers* :test #'string-equal) c-def)
                           ((member tok *lisp-specials* :test #'string-equal) c-kw)
                           ((%number-token-p tok) c-num)
                           (t c-fg))))
               (push (list start i col) spans)))))))
    (nreverse spans)))

(defun %find-matching-paren (lines cur-line cur-col)
  "If cursor sits on (or just after) '(' or ')', return (VALUES MATCH-LINE MATCH-COL)."
  (let* ((nlines (length lines))
         (line (aref lines cur-line))
         (llen (length line))
         (col (cond ((and (< cur-col llen) (member (char line cur-col) '(#\( #\)))) cur-col)
                    ((and (> cur-col 0) (<= cur-col llen)
                          (member (char line (1- cur-col)) '(#\( #\))))
                     (1- cur-col))
                    (t nil))))
    (when col
      (let ((ch (char line col)))
        (if (char= ch #\()
            ;; Scan forward
            (let ((depth 0) (in-str nil))
              (loop for l from cur-line below (min nlines (+ cur-line 120)) do
                (let* ((s (aref lines l))
                       (sl (length s))
                       (c0 (if (= l cur-line) col 0)))
                  (loop for c from c0 below sl do
                    (let ((cc (char s c)))
                      (cond
                        (in-str
                         (cond ((char= cc #\\) (incf c))
                               ((char= cc #\") (setf in-str nil))))
                        ((char= cc #\;) (return))
                        ((char= cc #\") (setf in-str t))
                        ((char= cc #\() (incf depth))
                        ((char= cc #\))
                         (decf depth)
                         (when (zerop depth)
                           (return-from %find-matching-paren (values l c))))))))))
            ;; Scan backward
            (let ((depth 0))
              (loop for l from cur-line downto (max 0 (- cur-line 120)) do
                (let* ((s (aref lines l))
                       (c-end (if (= l cur-line) col (1- (length s))))
                       (in-str nil)
                       (limit (length s)))
                  ;; Strip comment tail cleanly by finding first unquoted ;
                  (loop for k from 0 below (length s) do
                    (let ((kc (char s k)))
                      (cond (in-str (cond ((char= kc #\\) (incf k))
                                          ((char= kc #\") (setf in-str nil))))
                            ((char= kc #\") (setf in-str t))
                            ((char= kc #\;) (setf limit k) (return)))))
                  (setf in-str nil)
                  (loop for c from (min c-end (1- limit)) downto 0 do
                    (let ((cc (char s c)))
                      (cond
                        ((char= cc #\") (setf in-str (not in-str)))
                        (in-str nil)
                        ((char= cc #\)) (incf depth))
                        ((char= cc #\()
                         (decf depth)
                         (when (zerop depth)
                           (return-from %find-matching-paren (values l c))))))))))))))
  (values nil nil))

(defun %compute-lisp-indent (lines prev-line-idx)
  "Compute Lisp-aware indentation in spaces for a new line inserted after PREV-LINE-IDX."
  (let ((stack '())
        (in-str nil)
        (start (max 0 (- prev-line-idx 24))))
    (loop for l from start to prev-line-idx do
      (let* ((s (aref lines l))
             (sl (length s)))
        (loop for c from 0 below sl do
          (let ((cc (char s c)))
            (cond
              (in-str
               (cond ((char= cc #\\) (incf c))
                     ((char= cc #\") (setf in-str nil))))
              ((char= cc #\;) (return))
              ((char= cc #\") (setf in-str t))
              ((char= cc #\()
               (push c stack))
              ((char= cc #\))
               (when stack (pop stack))))))))
    (if stack (+ (car stack) 2) 0)))

(defun %symbol-name-at-point (lines cur-line cur-col)
  (let* ((s (aref lines cur-line))
         (len (length s)))
    (when (> len 0)
      (let ((c (min cur-col (1- len))))
        (when (%sym-char-p (char s c))
          (let ((a c) (b c))
            (loop while (and (> a 0) (%sym-char-p (char s (1- a)))) do (decf a))
            (loop while (and (< (1+ b) len) (%sym-char-p (char s (1+ b)))) do (incf b))
            (subseq s a (1+ b))))))))

(defun %resolve-symbol-for-jump (sym-str buf-pkg-name)
  (when (and sym-str (> (length sym-str) 0))
    (let* ((clean (string-trim '(#\' #\# #\:) sym-str))
           (colon (position #\: clean :from-end t))
           (pkg-part (when colon (string-trim '(#\:) (subseq clean 0 colon))))
           (name-part (string-upcase (if colon (subseq clean (1+ colon)) clean))))
      (or (and pkg-part (> (length pkg-part) 0)
               (let ((p (find-package (string-upcase pkg-part))))
                 (and p (find-symbol name-part p))))
          (loop for pname in (list buf-pkg-name "GENERIX.SESSION" "GENERIX.PROTOCOL"
                                   "GENERIX.TIER1" "GENERIX.THEME" "GENERIX.FRONT-PANEL"
                                   "GENERIX.WINDOWS" "GENERIX.APPS"
                                   "GENERIX.EDITOR" "GENERIX.SHELL" "GENERIX.PALETTE"
                                   "GENERIX.SETTINGS" "GENERIX.WORKER" "GENERIX.ISOLATION"
                                   "GENERIX.HAL" "GENERIX.CANVAS" "CL-USER")
                for p = (and pname (find-package (string-upcase pname)))
                for sym = (and p (find-symbol name-part p))
                when (and sym (or (fboundp sym) (find-class sym nil)
                                  (find-protocol sym) (find-command sym)
                                  (find-application sym)))
                  return sym)))))

(defun %find-symbol-source-location (sym)
  "Return (VALUES PATHNAME DEFINITION-NAME) for SYM via SB-INTROSPECT."
  (when (symbolp sym)
    (let* ((sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :function)))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :macro))))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :generic-function))))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :class))))
           (src (first sources))
           (path (and src (sb-introspect:definition-source-pathname src))))
      (when (and path (probe-file path))
        (values path (symbol-name sym))))))

;;; ---------------------------------------------------------------------------
;;; 3. Live Introspectable Evil-Mode + Emacs-Chord Prefix Keymaps
;;; ---------------------------------------------------------------------------

(defparameter *editor-ctrl-c-keymap*
  (define-keymap :editor-ctrl-c
    "Editor C-c prefix keymap (sandbox eval, promote to live, whole-buffer check)."
    (#x04 #x63 :sandbox-eval-form nil)
    (0    #x63 :sandbox-eval-form nil)
    (#x04 #x70 :promote-pending nil)
    (0    #x70 :promote-pending nil)
    (#x04 #x6B :sandbox-eval-buffer nil)
    (0    #x6B :sandbox-eval-buffer nil)
    (#x04 #x73 :toggle-sandbox-mode nil)
    (0    #x73 :toggle-sandbox-mode nil)
    (#x04 #x67 :prompt-project-grep nil)
    (0    #x67 :prompt-project-grep nil)))

(defparameter *editor-ctrl-x-keymap*
  (define-keymap :editor-ctrl-x
    "Editor C-x prefix keymap (save, open file, switch buffer)."
    (#x04 #x73 :save-buffer nil)
    (0    #x73 :save-buffer nil)
    (#x04 #x66 :prompt-open-file nil)
    (0    #x66 :prompt-open-file nil)
    (0    #x62 :next-buffer nil)
    (#x04 #x62 :next-buffer nil)))

(defparameter *editor-g-keymap*
  (define-keymap :editor-g
    "Evil Normal-mode 'g' prefix keymap (gg top, gd jump-to-definition)."
    (0 #x67 :goto-top nil)
    (0 #x64 :jump-to-definition nil)))

(defparameter *editor-d-keymap*
  (define-keymap :editor-d
    "Evil Normal-mode 'd' prefix keymap (dd delete line)."
    (0 #x64 :delete-line nil)))

(defparameter *editor-y-keymap*
  (define-keymap :editor-y
    "Evil Normal-mode 'y' prefix keymap (yy yank line to Wayland clipboard)."
    (0 #x79 :yank-line nil)))

(defparameter *editor-normal-keymap*
  (define-keymap :editor-normal
    "Evil Normal-mode keymap + live Emacs/SLIME chords."
    ;; Motions
    (0    #x68   :move-left nil)
    (0    #x6A   :move-down nil)
    (0    #x6B   :move-up nil)
    (0    #x6C   :move-right nil)
    (0    #xFF51 :move-left nil)
    (0    #xFF54 :move-down nil)
    (0    #xFF52 :move-up nil)
    (0    #xFF53 :move-right nil)
    (0    #x77   :word-forward nil)
    (0    #x62   :word-backward nil)
    (0    #x30   :line-start nil)
    (:any #x24   :line-end nil)
    (0    #xFF50 :line-start nil)
    (0    #xFF57 :line-end nil)
    (0    #xFF55 :page-up nil)
    (0    #xFF56 :page-down nil)
    (:any #x47   :goto-bottom nil)
    ;; Editing, Visual, Yank/Paste, Search & mode transitions
    (0    #x69   :enter-insert nil)
    (0    #x61   :append-insert nil)
    (0    #x6F   :open-below nil)
    (:any #x4F   :open-above nil)
    (0    #x76   :enter-visual nil)
    (:any #x56   :enter-visual-line nil)
    (0    #x70   :paste-after nil)
    (:any #x50   :paste-before nil)
    (0    #x78   :delete-char nil)
    (0    #x75   :undo nil)
    (:any #x3A   :open-ex-prompt nil)
    (:any #x2F   :open-search-prompt nil)
    (0    #x6E   :search-next nil)
    (:any #x4E   :search-prev nil)
    ;; Prefix maps & chords
    (0    #xFF0D :follow-line-ref nil)
    (#x04 #x73   :save-buffer nil)
    (0    #x67   :prefix :editor-g)
    (0    #x64   :prefix :editor-d)
    (0    #x79   :prefix :editor-y)
    (#x04 #x63   :prefix :editor-ctrl-c)
    (#x04 #x78   :prefix :editor-ctrl-x)
    (#x08 #x2E   :jump-to-definition nil)))

(defparameter *editor-insert-keymap*
  (define-keymap :editor-insert
    "Evil Insert-mode keymap + live Emacs/SLIME chords."
    (0    #xFF1B :enter-normal nil)
    (0    #xFF0D :newline-and-indent nil)
    (0    #xFF08 :backspace nil)
    (0    #xFF09 :insert-tab nil)
    (0    #xFF51 :move-left nil)
    (0    #xFF54 :move-down nil)
    (0    #xFF52 :move-up nil)
    (0    #xFF53 :move-right nil)
    (0    #xFF50 :line-start nil)
    (0    #xFF57 :line-end nil)
    (0    #xFF55 :page-up nil)
    (0    #xFF56 :page-down nil)
    ;; Emacs Insert-mode line & clipboard chords
    (#x04 #x61   :line-start nil)
    (#x04 #x65   :line-end nil)
    (#x04 #x6B   :kill-to-eol nil)
    (#x04 #x73   :save-buffer nil)
    (#x04 #x76   :paste-insert nil)
    ;; Prefix chords active in Insert mode too!
    (#x04 #x63   :prefix :editor-ctrl-c)
    (#x04 #x78   :prefix :editor-ctrl-x)
    (#x08 #x2E   :jump-to-definition nil)))

;;; ---------------------------------------------------------------------------
;;; 4. Native Lisp Code Editor Application (LISP-EDITOR-APP)
;;; ---------------------------------------------------------------------------

(defclass lisp-editor-app ()
  ((buffers              :initform nil :accessor editor-buffers)
   (current-buffer       :initform nil :accessor editor-current-buffer)
   (mode                 :initform :normal :accessor editor-mode) ;; :normal | :insert | :visual | :visual-line
   (pending-prefix       :initform nil :accessor %editor-pending-prefix)
   (minibuffer-active-p  :initform nil :accessor editor-minibuffer-active-p)
   (minibuffer-prompt    :initform ":" :accessor %editor-minibuffer-prompt)
   (minibuffer-text      :initform ""  :accessor editor-minibuffer-text)
   (search-pattern       :initform ""  :accessor editor-search-pattern)
   (yank-register        :initform ""  :accessor editor-yank-register)
   (viewport-code-x      :initform 50  :accessor %editor-viewport-code-x)
   (viewport-code-y      :initform 62  :accessor %editor-viewport-code-y)
   (viewport-row-h       :initform 17  :accessor %editor-viewport-row-h)
   (status-message       :initform "Evil+Chords: i insert | v visual | / search | y/p clip | C-c C-c sandbox | :w save"
                         :accessor editor-status-message)
   ;; Sandbox-first Layer 2 worker state
   (bare-worker          :initform nil :accessor %editor-bare-worker)
   (generix-worker       :initform nil :accessor %editor-generix-worker)
   (active-worker        :initform nil :accessor editor-sandbox-worker)
   (sandbox-state        :initform :idle :accessor %editor-sandbox-state) ;; :idle :running :ok :error :promoted
   (pending-job-id       :initform nil :accessor %editor-pending-job-id)
   (pending-form         :initform nil :accessor editor-pending-form)
   (pending-package      :initform nil :accessor %editor-pending-package)
   (last-eval-result     :initform nil :accessor editor-last-eval-result)
   (last-promoted-object :initform nil :accessor editor-last-promoted-object)))

(defmethod initialize-instance :after ((app lisp-editor-app) &key)
  (editor-open-scratch app))

(defmethod app-title ((app lisp-editor-app))
  (let ((buf (editor-current-buffer app)))
    (if buf
        (format nil "Lisp Editor :: ~A~A" (buffer-name buf) (if (buffer-modified-p buf) "*" ""))
        "Lisp Editor")))

(defun editor-open-scratch (app)
  (let ((existing (find "*scratch*" (editor-buffers app) :key #'buffer-name :test #'string=)))
    (if existing
        (setf (editor-current-buffer app) existing)
        (let ((buf (make-editor-buffer
                    :name "*scratch*"
                    :sandbox-mode :bare
                    :text (format nil ";; *scratch* - Evil Normal/Insert/Visual + SLIME Chords~%;; C-c C-c: sandbox eval in Layer 2 worker | C-c C-p: promote to live desktop~%~%(+ 20 22)~%"))))
          (push buf (editor-buffers app))
          (setf (editor-current-buffer app) buf)))))

(defun editor-open-file (app path &key line symbol-name)
  "Open PATH in APP (reusing existing buffer if open) and optionally jump to LINE or SYMBOL-NAME."
  (let* ((pn (pathname path))
         (tn (or (ignore-errors (truename pn)) pn))
         (existing (find tn (editor-buffers app)
                         :key (lambda (b)
                                (and (buffer-pathname b)
                                     (or (ignore-errors (truename (buffer-pathname b)))
                                         (buffer-pathname b))))
                         :test #'equal)))
    (let ((buf (or existing
                   (let* ((content (if (probe-file tn)
                                       (uiop:read-file-string tn :external-format :utf-8)
                                       ""))
                          (b (make-editor-buffer :name (file-namestring tn)
                                                 :pathname tn
                                                 :text content)))
                     (push b (editor-buffers app))
                     b))))
      (setf (editor-current-buffer app) buf
            (editor-status-message app) (format nil "Opened ~A [pkg ~A, sandbox ~S]"
                                                (buffer-name buf)
                                                (buffer-package-name buf)
                                                (buffer-sandbox-mode buf)))
      (cond
        ((and line (integerp line))
         (editor-jump-to-line app line))
        (symbol-name
         (let ((found-l (buffer-definition-line buf symbol-name)))
           (when found-l (editor-jump-to-line app found-l)))))
      buf)))

(defun buffer-definition-line (buf sym-name)
  "Return the one-based line defining SYM-NAME in BUF."
  (let* ((lines (buffer-lines buf))
         (target (string-downcase (princ-to-string sym-name)))
         (prefixes (list (format nil "(defun ~A" target)
                         (format nil "(defmethod ~A" target)
                         (format nil "(defgeneric ~A" target)
                         (format nil "(defclass ~A" target)
                         (format nil "(defstruct ~A" target)
                         (format nil "(defstruct (~A" target)
                         (format nil "(defmacro ~A" target)
                         (format nil "(define-protocol ~A" target)
                         (format nil "(define-command ~A" target)
                         (format nil "(define-application ~A" target)
                         (format nil "(define-setting :~A" target)
                         (format nil "(define-setting ~A" target)
                         (format nil "(define-keymap ~A" target)
                         (format nil "(define-keymap :~A" target))))
    (dotimes (i (length lines))
      (let ((low (string-downcase (string-trim '(#\Space #\Tab) (aref lines i)))))
        (when (some (lambda (p)
                      (and (>= (length low) (length p))
                           (string= p (subseq low 0 (length p)))))
                    prefixes)
          (return-from buffer-definition-line (1+ i)))))
    nil))

(defun editor-switch-buffer (app &optional target-name)
  (let ((bufs (editor-buffers app)))
    (when bufs
      (let ((chosen (if target-name
                        (find target-name bufs :key #'buffer-name :test #'string-equal)
                        (let ((pos (or (position (editor-current-buffer app) bufs) 0)))
                          (nth (mod (1+ pos) (length bufs)) bufs)))))
        (when chosen
          (setf (editor-current-buffer app) chosen
                (editor-status-message app) (format nil "Switched to buffer ~A" (buffer-name chosen))))
        chosen))))

(defun editor-jump-to-line (app line-1based)
  (let* ((buf (editor-current-buffer app))
         (idx (max 0 (min (1- (length (buffer-lines buf))) (1- line-1based)))))
    (setf (buffer-cursor-line buf) idx
          (buffer-cursor-col buf) 0
          (buffer-scroll-line buf) (max 0 (- idx 4)))
    idx))

(defun buffer-syntax-spans (buf line &optional (theme (active-theme)))
  (%scan-lisp-line (aref (buffer-lines buf) line) theme))

(defun buffer-matching-paren (buf)
  (%find-matching-paren (buffer-lines buf) (buffer-cursor-line buf) (buffer-cursor-col buf)))

(defun next-form-start (source pos)
  "Skip inter-form whitespace and comments, including nested block comments."
  (let ((end (length source)))
    (loop while (< pos end) for ch = (char source pos)
          do (cond ((member ch '(#\Space #\Tab #\Newline #\Return #\Page)) (incf pos))
                   ((char= ch #\;) (setf pos (or (position #\Newline source :start pos) end)))
                   ((and (char= ch #\#) (< (1+ pos) end) (char= (char source (1+ pos)) #\|))
                    (incf pos 2)
                    (loop with depth = 1 while (and (plusp depth) (< pos end))
                          for a = (char source pos) for b = (when (< (1+ pos) end) (char source (1+ pos)))
                          do (cond ((and (char= a #\#) (eql b #\|)) (incf depth) (incf pos 2))
                                   ((and (char= a #\|) (eql b #\#)) (decf depth) (incf pos 2))
                                   (t (incf pos)))))
                   (t (return))))
    pos))

(defun buffer-form-at-point (buf)
  "Return a top-level form's exact source and inclusive zero-based lines.
Use the standard suppressed reader to measure boundaries without constructing
objects, interning symbols or executing reader evaluation on the UI thread."
  (let* ((source (buffer-text buf)) (lines (buffer-lines buf)) (line (buffer-cursor-line buf))
         (point (+ (loop for i below line sum (1+ (length (aref lines i)))) (buffer-cursor-col buf)))
         (size (length source)) (previous nil) (*read-eval* nil) (*read-suppress* t)
         (*readtable* (copy-readtable nil)))
    (labels ((emit (start end)
               (values (subseq source start end) (count #\Newline source :end start)
                       (count #\Newline source :end end))))
      (loop for start = (next-form-start source 0) then (next-form-start source end)
            while (< start size)
            for end = (handler-case
                          (nth-value 1 (read-from-string source t nil :start start :preserve-whitespace t))
                        ;; Let the evaluator diagnose an incomplete form with its original text.
                        (reader-error () size) (end-of-file () size))
            when (or (<= start point (1- end))
                     (and (< point start) (not (find #\Newline source :start point :end start))))
              return (emit start end)
            when (> start point) return (when previous (emit (car previous) (cdr previous)))
            do (setf previous (cons start end))
            finally (when previous (return (emit (car previous) (cdr previous))))))))

(defun buffer-source-location (buf &optional (name (%symbol-name-at-point
                                                    (buffer-lines buf) (buffer-cursor-line buf)
                                                    (buffer-cursor-col buf))))
  "Return a definition pathname and symbol name suitable for BUFFER-DEFINITION-LINE."
  (when name
    (%find-symbol-source-location
     (if (symbolp name) name (%resolve-symbol-for-jump name (buffer-package-name buf))))))

(defun buffer-replace-text (buf text)
  "Replace the document as one undoable edit, retaining its identity."
  (%buffer-push-undo buf)
  (let ((lines (%string->lines-vector text)))
    (setf (buffer-lines buf) lines
          (buffer-package-name buf) (%detect-buffer-package lines)
          (buffer-cursor-line buf) 0 (buffer-cursor-col buf) 0
          (buffer-scroll-line buf) 0 (buffer-scroll-col buf) 0
          (buffer-modified-p buf) t))
  buf)

(defun editor-jump-to-symbol (app sym-or-name)
  (let* ((buf (editor-current-buffer app))
         (sym (if (symbolp sym-or-name)
                  sym-or-name
                  (%resolve-symbol-for-jump sym-or-name (buffer-package-name buf)))))
    (multiple-value-bind (path sname) (buffer-source-location buf sym)
      (if path
          (progn
            (editor-open-file app path :symbol-name sname)
            (setf (editor-status-message app)
                  (format nil "Jumped to ~S in ~A" sym (file-namestring path)))
            t)
          (progn
            (setf (editor-status-message app)
                  (format nil "No source location found for ~A" sym-or-name))
            nil)))))

;;; ---------------------------------------------------------------------------
;;; 5. Layer 2 Sandbox-First Eval & Explicit Promote to Live Desktop
;;; ---------------------------------------------------------------------------

(defun %ensure-sandbox-worker (app mode)
  (let ((wk (if (eq mode :generix) (%editor-generix-worker app) (%editor-bare-worker app))))
    (when (and wk (not (member (worker-status wk) '(:starting :ready :busy))))
      (ignore-errors (destroy-worker wk))
      (setf wk nil))
    (unless wk
      (setf wk (spawn-worker (if (eq mode :generix) "editor-sandbox-generix" "editor-sandbox-bare")
                             :mode mode :wait-p nil
                             :memory-mb (if (eq mode :generix) 256 128)))
      (if (eq mode :generix)
          (setf (%editor-generix-worker app) wk)
          (setf (%editor-bare-worker app) wk)))
    (setf (editor-sandbox-worker app) wk)
    wk))

(defun %respawn-sandbox-worker (app)
  (let* ((buf (editor-current-buffer app))
         (mode (buffer-sandbox-mode buf))
         (old (if (eq mode :generix) (%editor-generix-worker app) (%editor-bare-worker app))))
    (when old (ignore-errors (destroy-worker old)))
    (if (eq mode :generix)
        (setf (%editor-generix-worker app) nil)
        (setf (%editor-bare-worker app) nil))
    (%ensure-sandbox-worker app mode)
    (setf (%editor-sandbox-state app) :idle
          (editor-status-message app) (format nil "Respawned clean ~S Layer 2 sandbox worker" mode))))

(defun editor-toggle-sandbox-mode (app)
  (let* ((buf (editor-current-buffer app))
         (next (if (eq (buffer-sandbox-mode buf) :generix) :bare :generix)))
    (setf (buffer-sandbox-mode buf) next
          (%editor-sandbox-state app) :idle
          (editor-status-message app) (format nil "Buffer ~A sandbox mode -> ~S" (buffer-name buf) next))
    next))

(defun %apply-sandbox-result (app res)
  (when (and res (eq (%editor-sandbox-state app) :running)
             (eql (%editor-pending-job-id app) (generix.worker::worker-eval-result-job-id res))
             (equal (editor-pending-form app) (worker-eval-result-expr res)))
    (setf (editor-last-eval-result app) res)
    (if (worker-eval-result-ok-p res)
        (setf (%editor-sandbox-state app) :ok
              (editor-status-message app)
              (format nil "SANDBOX OK (~Dms) => ~A | C-c C-p to promote live"
                      (worker-eval-result-elapsed-ms res)
                      (worker-eval-result-value-str res)))
        (setf (%editor-sandbox-state app) :error
              (editor-status-message app)
              (format nil "SANDBOX ERR (~Dms): ~A"
                      (worker-eval-result-elapsed-ms res)
                      (worker-eval-result-value-str res))))
    res))

(defun editor-poll-sandbox (app)
  "Non-blocking poll of APP's active Layer 2 sandbox worker. Returns result if completed."
  (let ((wk (editor-sandbox-worker app)))
    (when wk
      (let ((res (worker-poll-result wk)))
        (when res
          (%apply-sandbox-result app res))))))

(defun %submit-sandbox (app source sync)
  ;; Both entry points use the ID returned by the actual submission. A busy
  ;; worker must never acquire a different source while its reply is pending.
  (let* ((buf (editor-current-buffer app))
         (mode (buffer-sandbox-mode buf))
         (pkg (%detect-buffer-package (buffer-lines buf))))
    (when (and (editor-sandbox-worker app) (eq (worker-status (editor-sandbox-worker app)) :busy))
      (setf (editor-status-message app) "Sandbox worker busy — wait or respawn.")
      (return-from %submit-sandbox nil))
    (let* ((wk (%ensure-sandbox-worker app mode))
           (id (handler-case (worker-eval-in-package-async wk source pkg)
                 (error (e)
                   (setf (%editor-sandbox-state app) :error
                         (editor-status-message app) (format nil "Sandbox submission failed: ~A" e))
                   (return-from %submit-sandbox nil)))))
      (setf (buffer-package-name buf) pkg
            (%editor-pending-job-id app) id
            (editor-pending-form app) source
            (%editor-pending-package app) pkg
            (editor-last-eval-result app) nil
            (%editor-sandbox-state app) :running
            (editor-status-message app) (format nil "Evaluating in Layer 2 (~S) sandbox..." mode))
      (if sync
          (loop with deadline = (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
                for result = (editor-poll-sandbox app)
                when result return result
                when (>= (get-internal-real-time) deadline)
                  do (kill-worker wk)
                     (setf (%editor-sandbox-state app) :error
                           (editor-status-message app) "Sandbox timed out")
                     (return nil)
                do (sleep 0.005))
          :submitted))))

(defun editor-sandbox-eval-form (app &key sync)
  "Evaluate the enclosing top-level form in the buffer's Layer 2 sandbox worker first."
  (let ((source (buffer-form-at-point (editor-current-buffer app))))
    (if source (%submit-sandbox app source sync)
        (progn (setf (editor-status-message app) "No top-level (...) form found at cursor.") nil))))

(defun editor-sandbox-eval-buffer (app &key sync)
  "Evaluate the entire current buffer in its Layer 2 sandbox worker first."
  (%submit-sandbox app (buffer-text (editor-current-buffer app)) sync))

(defun editor-promote-pending (app)
  "Promote the last sandbox-validated form into the LIVE desktop SBCL image!"
  (unless (editor-pending-form app)
    (setf (editor-status-message app) "Nothing to promote — run C-c C-c (sandbox eval) first.")
    (return-from editor-promote-pending nil))
  (let ((result (editor-last-eval-result app)))
    (unless (and (eq (%editor-sandbox-state app) :ok) result (worker-eval-result-ok-p result)
                 (eql (%editor-pending-job-id app) (generix.worker::worker-eval-result-job-id result))
                 (equal (editor-pending-form app) (worker-eval-result-expr result)))
      (setf (editor-status-message app) "Promotion requires a successful matching sandbox result.")
      (return-from editor-promote-pending nil)))
  (let* ((code (editor-pending-form app))
         (pkg-name (or (%editor-pending-package app) "CL-USER"))
         (*package* (or (find-package (string-upcase pkg-name)) (find-package :cl-user))))
    (handler-case
        (let ((pos 0)
              (len (length code))
              (last-val nil))
          (loop
            (multiple-value-bind (form next-pos)
                (read-from-string code nil :%eof% :start pos)
              (when (eq form :%eof%) (return))
              (setf last-val (eval form)
                    pos next-pos)
              (when (>= pos len) (return))))
          (setf (editor-last-promoted-object app) last-val
                (%editor-sandbox-state app) :promoted
                (editor-status-message app) (format nil "PROMOTED LIVE [~A] => ~S"
                                                    (package-name *package*) last-val))
          (values last-val t))
      (error (c)
        (setf (%editor-sandbox-state app) :error
              (editor-status-message app) (format nil "PROMOTE ERR: ~A" c))
        (values nil nil)))))

;;; ---------------------------------------------------------------------------
;;; 6. Buffer Editing Primitives & Ex-Minibuffer Commands
;;; ---------------------------------------------------------------------------

(defun buffer-insert-char (buf ch)
  (%buffer-push-undo buf)
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l)))
    (setf (aref lines l)
          (concatenate 'string (subseq s 0 c) (string ch) (subseq s c))
          (buffer-cursor-col buf) (1+ c)
          (buffer-modified-p buf) t)))

(defun buffer-newline (buf)
  (%buffer-push-undo buf)
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l))
         (head (subseq s 0 c))
         (tail (string-left-trim '(#\Space #\Tab) (subseq s c)))
         (n (length lines)))
    (setf (aref lines l) head)
    (let* ((indent (%compute-lisp-indent lines l))
           (new-line (concatenate 'string (make-string indent :initial-element #\Space) tail)))
      (vector-push-extend "" lines)
      (loop for k from n downto (+ l 2) do
        (setf (aref lines k) (aref lines (1- k))))
      (setf (aref lines (1+ l)) new-line
            (buffer-cursor-line buf) (1+ l)
            (buffer-cursor-col buf) indent
            (buffer-modified-p buf) t))))

(defun buffer-backspace (buf)
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf)))
    (cond
      ((> c 0)
       (%buffer-push-undo buf)
       (let ((s (aref lines l)))
         (setf (aref lines l) (concatenate 'string (subseq s 0 (1- c)) (subseq s c))
               (buffer-cursor-col buf) (1- c)
               (buffer-modified-p buf) t)))
      ((> l 0)
       (%buffer-push-undo buf)
       (let* ((prev (aref lines (1- l)))
              (cur (aref lines l))
              (new-col (length prev)))
         (setf (aref lines (1- l)) (concatenate 'string prev cur))
         (loop for k from l below (1- (length lines)) do
           (setf (aref lines k) (aref lines (1+ k))))
         (decf (fill-pointer lines))
         (setf (buffer-cursor-line buf) (1- l)
               (buffer-cursor-col buf) new-col
               (buffer-modified-p buf) t))))))

(defun buffer-delete-char (buf)
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l)))
    (when (< c (length s))
      (%buffer-push-undo buf)
      (setf (aref lines l) (concatenate 'string (subseq s 0 c) (subseq s (1+ c)))
            (buffer-modified-p buf) t)
      (%clamp-cursor buf nil))))

(defun buffer-delete-line (buf)
  (%buffer-push-undo buf)
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (n (length lines)))
    (if (= n 1)
        (setf (aref lines 0) "" (buffer-cursor-col buf) 0)
        (progn
          (loop for k from l below (1- n) do
            (setf (aref lines k) (aref lines (1+ k))))
          (decf (fill-pointer lines))))
    (setf (buffer-modified-p buf) t)
    (%clamp-cursor buf nil)))

;;; ---------------------------------------------------------------------------
;;; 6b. Visual Selection, Yank/Paste (Wayland Clipboard) & /Search Helpers
;;; ---------------------------------------------------------------------------

(defun %visual-bounds (buf mode)
  "Return ordered (VALUES START-LINE START-COL END-LINE END-COL) for active visual selection."
  (let* ((lines (buffer-lines buf))
         (max-l (max 0 (1- (length lines))))
         (al (max 0 (min max-l (%buffer-visual-anchor-line buf))))
         (ac (max 0 (%buffer-visual-anchor-col buf)))
         (cl (max 0 (min max-l (buffer-cursor-line buf))))
         (cc (max 0 (buffer-cursor-col buf))))
    (if (eq mode :visual-line)
        (let ((sl (min al cl))
              (el (max al cl)))
          (values sl 0 el (length (aref lines el))))
        (if (or (< al cl) (and (= al cl) (<= ac cc)))
            (values al ac cl cc)
            (values cl cc al ac)))))

(defun %extract-range-text (buf sl sc el ec linewise-p)
  (let ((lines (buffer-lines buf)))
    (with-output-to-string (out)
      (cond
        (linewise-p
         (loop for li from sl to el do
           (write-string (aref lines li) out)
           (write-char #\Newline out)))
        ((= sl el)
         (let* ((s (aref lines sl))
                (a (min sc (length s)))
                (b (min (1+ ec) (length s))))
           (when (< a b)
             (write-string (subseq s a b) out))))
        (t
         (let* ((first-s (aref lines sl))
                (last-s (aref lines el)))
           (write-string (subseq first-s (min sc (length first-s))) out)
           (write-char #\Newline out)
           (loop for li from (1+ sl) below el do
             (write-string (aref lines li) out)
             (write-char #\Newline out))
           (write-string (subseq last-s 0 (min (1+ ec) (length last-s))) out)))))))

(defun %delete-range (buf sl sc el ec linewise-p)
  (%buffer-push-undo buf)
  (let* ((lines (buffer-lines buf))
         (n (length lines)))
    (cond
      (linewise-p
       (let ((count (1+ (- el sl))))
         (if (>= count n)
             (progn
               (setf (fill-pointer lines) 1
                     (aref lines 0) ""
                     (buffer-cursor-line buf) 0
                     (buffer-cursor-col buf) 0))
             (progn
               (loop for k from sl below (- n count) do
                 (setf (aref lines k) (aref lines (+ k count))))
               (decf (fill-pointer lines) count)
               (setf (buffer-cursor-line buf) (min sl (1- (length lines)))
                     (buffer-cursor-col buf) 0)))))
      ((= sl el)
       (let* ((s (aref lines sl))
              (a (min sc (length s)))
              (b (min (1+ ec) (length s))))
         (setf (aref lines sl) (concatenate 'string (subseq s 0 a) (subseq s b))
               (buffer-cursor-line buf) sl
               (buffer-cursor-col buf) a)))
      (t
       (let* ((first-s (aref lines sl))
              (last-s (aref lines el))
              (head (subseq first-s 0 (min sc (length first-s))))
              (tail (subseq last-s (min (1+ ec) (length last-s))))
              (drop (- el sl)))
         (setf (aref lines sl) (concatenate 'string head tail))
         (loop for k from (1+ sl) below (- n drop) do
           (setf (aref lines k) (aref lines (+ k drop))))
         (decf (fill-pointer lines) drop)
         (setf (buffer-cursor-line buf) sl
               (buffer-cursor-col buf) (length head)))))
    (setf (buffer-modified-p buf) t)
    (%clamp-cursor buf nil)))

(defun %yank-text (app eng text &optional (label "selection"))
  (setf (editor-yank-register app) text)
  (when (and eng (engine-backend eng))
    (backend-clipboard-set (engine-backend eng) text))
  (setf (editor-status-message app)
        (format nil "Yanked ~D chars (~A) -> Wayland clipboard" (length text) label))
  text)

(defun %paste-text (app eng &key before-p insert-p)
  (let* ((clip (and eng (engine-backend eng)
                    (backend-clipboard-get (engine-backend eng))))
         (text (if (and clip (> (length clip) 0))
                   clip
                   (editor-yank-register app)))
         (buf (editor-current-buffer app)))
    (when (or (null text) (zerop (length text)))
      (setf (editor-status-message app) "Clipboard and yank register are empty.")
      (return-from %paste-text nil))
    (buffer-insert-text buf text :before-p before-p :insert-p insert-p)
    (setf (editor-status-message app) (format nil "Pasted ~D chars." (length text)))
    t))

(defun buffer-insert-text (buf text &key before-p (insert-p t))
  "Insert literal (possibly multiline) TEXT with one undo record. In normal
mode a trailing newline uses linewise paste semantics."
  (when (plusp (length text))
    (%buffer-push-undo buf)
    (let* ((lines (buffer-lines buf))
           (l (buffer-cursor-line buf))
           (n (length lines))
           (linewise-p (and (not insert-p)
                            (char= (char text (1- (length text))) #\Newline))))
      (if linewise-p
          (let* ((trimmed (subseq text 0 (1- (length text))))
                 (plines (%string->lines-vector trimmed))
                 (k (length plines))
                 (ins-at (if before-p l (1+ l))))
            (loop repeat k do
              (vector-push-extend "" lines))
            (loop for idx from (+ n k -1) downto (+ ins-at k) do
              (setf (aref lines idx) (aref lines (- idx k))))
            (dotimes (i k)
              (setf (aref lines (+ ins-at i)) (aref plines i)))
            (setf (buffer-cursor-line buf) ins-at
                  (buffer-cursor-col buf) 0))
          (let* ((cur (aref lines l))
                 (col (cond
                        ((or insert-p before-p) (min (buffer-cursor-col buf) (length cur)))
                        ((zerop (length cur)) 0)
                        (t (min (length cur) (1+ (buffer-cursor-col buf))))))
                 (plines (%string->lines-vector text))
                 (k (length plines)))
            (if (= k 1)
                (let ((p0 (aref plines 0)))
                  (setf (aref lines l)
                        (concatenate 'string (subseq cur 0 col) p0 (subseq cur col))
                        (buffer-cursor-col buf)
                        (if insert-p
                            (+ col (length p0))
                            (max 0 (+ col (length p0) -1)))))
                (let ((head (subseq cur 0 col))
                      (tail (subseq cur col))
                      (extra (1- k)))
                  (loop repeat extra do
                    (vector-push-extend "" lines))
                  (loop for idx from (+ n extra -1) downto (+ l k) do
                    (setf (aref lines idx) (aref lines (- idx extra))))
                  (setf (aref lines l) (concatenate 'string head (aref plines 0)))
                  (loop for i from 1 below (1- k) do
                    (setf (aref lines (+ l i)) (aref plines i)))
                  (setf (aref lines (+ l extra)) (concatenate 'string (aref plines (1- k)) tail)
                        (buffer-cursor-line buf) (+ l extra)
                        (buffer-cursor-col buf) (length (aref plines (1- k)))))))))
    (setf (buffer-modified-p buf) t)
    (%clamp-cursor buf insert-p)
    t))

(defun %count-search-matches (lines pattern)
  (if (or (null pattern) (zerop (length pattern)))
      0
      (let ((total 0)
            (plen (length pattern)))
        (dotimes (li (length lines))
          (let ((line (aref lines li))
                (pos 0))
            (loop for hit = (search pattern line :start2 pos :test #'char-equal)
                  while hit do
                    (incf total)
                    (setf pos (+ hit (max 1 plen))))))
        total)))

(defun %search-in-buffer (app pattern &key backward-p)
  (when (or (null pattern) (zerop (length pattern)))
    (setf (editor-status-message app) "No active search pattern (use /pattern).")
    (return-from %search-in-buffer nil))
  (let* ((buf (editor-current-buffer app))
         (lines (buffer-lines buf))
         (n (length lines))
         (cl (buffer-cursor-line buf))
         (cc (buffer-cursor-col buf))
         (found-l nil)
         (found-c nil))
    (if backward-p
        (block bsearch
          ;; Earlier on current line
          (let* ((cur (aref lines cl))
                 (lim (min (length cur) cc))
                 (hit (when (> lim 0)
                        (search pattern cur :end2 lim :from-end t :test #'char-equal))))
            (when hit (setf found-l cl found-c hit) (return-from bsearch)))
          ;; Previous lines up to 0, then wrap from bottom
          (loop for step from 1 to n do
            (let* ((li (mod (- cl step) n))
                   (hit (search pattern (aref lines li) :from-end t :test #'char-equal)))
              (when hit (setf found-l li found-c hit) (return-from bsearch)))))
        (block fsearch
          ;; Later on current line
          (let* ((cur (aref lines cl))
                 (st (min (length cur) (1+ cc)))
                 (hit (when (< st (length cur))
                        (search pattern cur :start2 st :test #'char-equal))))
            (when hit (setf found-l cl found-c hit) (return-from fsearch)))
          ;; Subsequent lines down to n-1, then wrap around to cl
          (loop for step from 1 to n do
            (let* ((li (mod (+ cl step) n))
                   (hit (search pattern (aref lines li) :test #'char-equal)))
              (when hit (setf found-l li found-c hit) (return-from fsearch))))))
    (if found-l
        (let ((total (%count-search-matches lines pattern)))
          (setf (buffer-cursor-line buf) found-l
                (buffer-cursor-col buf) found-c
                (editor-status-message app)
                (format nil "/~A -> L~D:~D (~D matches)" pattern (1+ found-l) found-c total))
          t)
        (progn
          (setf (editor-status-message app) (format nil "Pattern not found: /~A" pattern))
          nil))))

(defun editor-project-grep (app pattern)
  "Search project source files for PATTERN (case-insensitive) and open clickable *grep* buffer."
  (let* ((pat (string-trim '(#\Space #\Tab) (or pattern "")))
         (root (ignore-errors (asdf:system-source-directory :generix)))
         (hits '()))
    (when (zerop (length pat))
      (setf (editor-status-message app) "Usage: :grep <pattern>")
      (return-from editor-project-grep nil))
    (when root
      (dolist (glob '("lisp/*.lisp" "apps/*/*.lisp" "c/*.c" "c/*.cpp" "c/*.h" "tests/*.lisp" "docs/*.md" "scripts/*"))
        (dolist (p (ignore-errors (directory (merge-pathnames glob root))))
          (unless (uiop:directory-pathname-p p)
            (let* ((full (namestring p))
                   (rstr (namestring root))
                   (rel (if (and (>= (length full) (length rstr))
                                 (string= rstr (subseq full 0 (length rstr))))
                            (subseq full (length rstr))
                            (file-namestring p))))
              (ignore-errors
                (with-open-file (in p :direction :input :external-format :utf-8)
                  (loop for line = (read-line in nil nil)
                        for lno from 1
                        while (and line (< (length hits) 120)) do
                          (when (search pat line :test #'char-equal)
                            (push (format nil "~A:~D: ~A" rel lno
                                          (string-trim '(#\Space #\Tab) line))
                                  hits))))))))))
    (setf hits (nreverse hits))
    (let* ((header (format nil ";; Project grep for ~S (~D matches) - press Return on any line to jump!"
                           pat (length hits)))
           (text (format nil "~A~%~{~A~^~%~}" header (or hits (list ";; (no matches)"))))
           (existing (find "*grep*" (editor-buffers app) :key #'buffer-name :test #'string=))
           (buf (or existing (make-editor-buffer :name "*grep*" :text text :sandbox-mode :generix))))
      (setf (buffer-lines buf) (%string->lines-vector text)
            (buffer-cursor-line buf) (if hits 1 0)
            (buffer-cursor-col buf) 0
            (buffer-scroll-line buf) 0
            (buffer-scroll-col buf) 0
            (buffer-modified-p buf) nil)
      (unless existing
        (push buf (editor-buffers app)))
      (setf (editor-current-buffer app) buf
            (editor-mode app) :normal
            (editor-status-message app) (format nil "Grep ~S -> ~D matches" pat (length hits)))
      (length hits))))

(defun %follow-line-ref (app)
  "If current line starts with path:line: (e.g. inside *grep*), open that file at that line."
  (let* ((buf (editor-current-buffer app))
         (line (aref (buffer-lines buf) (buffer-cursor-line buf)))
         (c1 (position #\: line)))
    (when (and c1 (> c1 1) (< (1+ c1) (length line)))
      (let* ((path-part (subseq line 0 c1))
             (rest (subseq line (1+ c1)))
             (c2 (position #\: rest))
             (lstr (if c2 (subseq rest 0 c2) rest))
             (lno (and (> (length lstr) 0) (every #'digit-char-p lstr) (parse-integer lstr)))
             (root (ignore-errors (asdf:system-source-directory :generix)))
             (full (and lno root (probe-file (merge-pathnames path-part root)))))
        (when full
          (editor-open-file app full :line lno)
          t)))))

(defun %execute-ex-command (app win eng raw)
  (declare (ignore eng))
  (let* ((trimmed (string-trim '(#\Space #\Tab) raw))
         (sp (position #\Space trimmed))
         (cmd (if sp (subseq trimmed 0 sp) trimmed))
         (arg (when sp (string-trim '(#\Space #\Tab) (subseq trimmed (1+ sp))))))
    (handler-case
        (cond
          ((or (string= cmd "w") (string= cmd "write"))
           (let ((p (buffer-save (editor-current-buffer app)
                                 (when (and arg (> (length arg) 0)) arg))))
             (setf (editor-status-message app) (format nil "Wrote ~A" p))))
          ((or (string= cmd "e") (string= cmd "edit"))
           (if (and arg (> (length arg) 0))
               (editor-open-file app arg)
               (setf (editor-status-message app) "Usage: :e <filepath>")))
          ((or (string= cmd "b") (string= cmd "buffer"))
           (editor-switch-buffer app (when (and arg (> (length arg) 0)) arg)))
          ((string= cmd "grep")
           (editor-project-grep app arg))
          ((string= cmd "sandbox")
           (cond
             ((and arg (string-equal arg "bare"))
              (setf (buffer-sandbox-mode (editor-current-buffer app)) :bare
                    (editor-status-message app) "Sandbox mode -> :BARE"))
             ((and arg (string-equal arg "generix"))
              (setf (buffer-sandbox-mode (editor-current-buffer app)) :generix
                    (editor-status-message app) "Sandbox mode -> :GENERIX"))
             (t (editor-toggle-sandbox-mode app))))
          ((or (string= cmd "q") (string= cmd "quit"))
           (invoke-command 'close-window (window-entry win)))
          ((and (> (length cmd) 0) (every #'digit-char-p cmd))
           (editor-jump-to-line app (parse-integer cmd)))
          (t
           (setf (editor-status-message app) (format nil "Unknown ex command: :~A" trimmed))))
      (error (c)
        (setf (editor-status-message app) (format nil "ERR: ~A" c))))))

(defun %ensure-cursor-visible (buf visible-rows &optional (visible-cols 72))
  (let ((cl (buffer-cursor-line buf))
        (sl (buffer-scroll-line buf))
        (cc (buffer-cursor-col buf))
        (sc (buffer-scroll-col buf))
        (vc (max 16 visible-cols)))
    (cond
      ((< cl sl) (setf (buffer-scroll-line buf) cl))
      ((>= cl (+ sl visible-rows))
       (setf (buffer-scroll-line buf) (max 0 (- cl visible-rows -1)))))
    (cond
      ((< cc sc) (setf (buffer-scroll-col buf) cc))
      ((>= cc (+ sc vc))
       (setf (buffer-scroll-col buf) (max 0 (- cc vc -4)))))))

(defun buffer-move (buf action &key insert-p)
  "Apply a navigation action; return true when recognized."
  (let ((lines (buffer-lines buf)))
    (case action
      (:move-left
       (setf (buffer-cursor-col buf) (max 0 (1- (buffer-cursor-col buf)))))
      (:move-right
       (incf (buffer-cursor-col buf))
       (%clamp-cursor buf insert-p))
      (:move-up
       (setf (buffer-cursor-line buf) (max 0 (1- (buffer-cursor-line buf))))
       (%clamp-cursor buf insert-p))
      (:move-down
       (setf (buffer-cursor-line buf) (min (1- (length lines)) (1+ (buffer-cursor-line buf))))
       (%clamp-cursor buf insert-p))
      (:word-forward
       (let* ((s (aref lines (buffer-cursor-line buf)))
              (len (length s))
              (c (buffer-cursor-col buf)))
         (loop while (and (< c len) (%sym-char-p (char s c))) do (incf c))
         (loop while (and (< c len) (not (%sym-char-p (char s c)))) do (incf c))
         (setf (buffer-cursor-col buf) c)
         (%clamp-cursor buf insert-p)))
      (:word-backward
       (let* ((s (aref lines (buffer-cursor-line buf)))
              (c (max 0 (1- (buffer-cursor-col buf)))))
         (loop while (and (> c 0) (not (%sym-char-p (char s c)))) do (decf c))
         (loop while (and (> c 0) (%sym-char-p (char s (1- c)))) do (decf c))
         (setf (buffer-cursor-col buf) c)))
      (:line-start (setf (buffer-cursor-col buf) 0))
      (:line-end
       (let ((llen (length (aref lines (buffer-cursor-line buf)))))
         (setf (buffer-cursor-col buf) (if insert-p llen (max 0 (1- llen))))))
      (:goto-top
       (setf (buffer-cursor-line buf) 0 (buffer-cursor-col buf) 0 (buffer-scroll-line buf) 0))
      (:goto-bottom
       (setf (buffer-cursor-line buf) (1- (length lines)) (buffer-cursor-col buf) 0))
      (:page-up
       (setf (buffer-cursor-line buf) (max 0 (- (buffer-cursor-line buf) 12)))
       (%clamp-cursor buf insert-p))
      (:page-down
       (setf (buffer-cursor-line buf) (min (1- (length lines)) (+ (buffer-cursor-line buf) 12)))
       (%clamp-cursor buf insert-p))
      (otherwise (return-from buffer-move nil)))
    t))

(defun %dispatch-editor-action (app win eng action)
  (declare (ignore win))
  (let* ((buf (editor-current-buffer app))
         (lines (buffer-lines buf))
         (insert-p (eq (editor-mode app) :insert)))
    (when (buffer-move buf action :insert-p insert-p)
      (return-from %dispatch-editor-action t))
    (case action
      (:enter-insert
       (setf (editor-mode app) :insert
             (editor-status-message app) "-- INSERT -- (Esc -> Normal | C-c C-c sandbox | C-c C-p promote)"))
      (:append-insert
       (setf (editor-mode app) :insert)
       (incf (buffer-cursor-col buf))
       (%clamp-cursor buf t)
       (setf (editor-status-message app) "-- INSERT --"))
      (:open-below
       (setf (editor-mode app) :insert
             (buffer-cursor-col buf) (length (aref lines (buffer-cursor-line buf))))
       (buffer-newline buf))
      (:open-above
       (%buffer-push-undo buf)
       (let ((l (buffer-cursor-line buf))
             (n (length lines)))
         (vector-push-extend "" lines)
         (loop for k from n downto (1+ l) do
           (setf (aref lines k) (aref lines (1- k))))
         (setf (aref lines l) ""
               (buffer-cursor-col buf) 0
               (buffer-modified-p buf) t
               (editor-mode app) :insert)))
      (:enter-normal
       (setf (editor-mode app) :normal
             (editor-status-message app) "-- NORMAL --")
       (%clamp-cursor buf nil))
      (:enter-visual
       (setf (editor-mode app) :visual
             (%buffer-visual-anchor-line buf) (buffer-cursor-line buf)
             (%buffer-visual-anchor-col buf) (buffer-cursor-col buf)
             (editor-status-message app) "-- VISUAL -- (h/j/k/l move | y yank | d delete | Esc cancel)"))
      (:enter-visual-line
       (setf (editor-mode app) :visual-line
             (%buffer-visual-anchor-line buf) (buffer-cursor-line buf)
             (%buffer-visual-anchor-col buf) 0
             (editor-status-message app) "-- VISUAL LINE -- (j/k move | y yank | d delete | Esc cancel)"))
      (:yank-line
       (let ((line-text (concatenate 'string (aref lines (buffer-cursor-line buf)) (string #\Newline))))
         (%yank-text app eng line-text "line")))
      (:yank-selection
       (let ((linewise-p (eq (editor-mode app) :visual-line)))
         (multiple-value-bind (sl sc el ec) (%visual-bounds buf (editor-mode app))
           (let ((txt (%extract-range-text buf sl sc el ec linewise-p)))
             (%yank-text app eng txt (if linewise-p "visual lines" "visual selection"))
             (setf (editor-mode app) :normal
                   (buffer-cursor-line buf) sl
                   (buffer-cursor-col buf) (if linewise-p 0 sc))
             (%clamp-cursor buf nil)))))
      (:delete-selection
       (let ((linewise-p (eq (editor-mode app) :visual-line)))
         (multiple-value-bind (sl sc el ec) (%visual-bounds buf (editor-mode app))
           (let ((txt (%extract-range-text buf sl sc el ec linewise-p)))
             (%yank-text app eng txt "deleted selection")
             (%delete-range buf sl sc el ec linewise-p)
             (setf (editor-mode app) :normal)))))
      (:paste-after (%paste-text app eng :before-p nil :insert-p nil))
      (:paste-before (%paste-text app eng :before-p t :insert-p nil))
      (:paste-insert (%paste-text app eng :before-p nil :insert-p t))
      (:open-search-prompt
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) "/"
             (editor-minibuffer-text app) ""))
      (:search-next (%search-in-buffer app (editor-search-pattern app) :backward-p nil))
      (:search-prev (%search-in-buffer app (editor-search-pattern app) :backward-p t))
      (:newline-and-indent (buffer-newline buf))
      (:backspace (buffer-backspace buf))
      (:insert-tab
       (buffer-insert-char buf #\Space)
       (buffer-insert-char buf #\Space))
      (:delete-char (buffer-delete-char buf))
      (:delete-line
       (let ((line-text (concatenate 'string (aref lines (buffer-cursor-line buf)) (string #\Newline))))
         (%yank-text app eng line-text "deleted line")
         (buffer-delete-line buf)))
      (:kill-to-eol
       (%buffer-push-undo buf)
       (let ((s (aref lines (buffer-cursor-line buf)))
             (c (buffer-cursor-col buf)))
         (setf (aref lines (buffer-cursor-line buf)) (subseq s 0 c)
               (buffer-modified-p buf) t)))
      (:undo
       (if (buffer-undo buf)
           (setf (editor-status-message app) "Undo.")
           (setf (editor-status-message app) "Already at oldest change.")))
      (:open-ex-prompt
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) ":"
             (editor-minibuffer-text app) ""))
      (:prompt-open-file
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) ":"
             (editor-minibuffer-text app) "e "))
      (:prompt-project-grep
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) ":"
             (editor-minibuffer-text app) "grep "))
      (:follow-line-ref (%follow-line-ref app))
      (:save-buffer
       (handler-case
           (let ((p (buffer-save buf)))
             (setf (editor-status-message app) (format nil "Saved ~A" p)))
         (error (c) (setf (editor-status-message app) (format nil "Save ERR: ~A" c)))))
      (:next-buffer (editor-switch-buffer app))
      (:jump-to-definition
       (let ((sym-str (%symbol-name-at-point lines (buffer-cursor-line buf) (buffer-cursor-col buf))))
         (if sym-str
             (editor-jump-to-symbol app sym-str)
             (setf (editor-status-message app) "No symbol under cursor."))))
      (:sandbox-eval-form (editor-sandbox-eval-form app))
      (:sandbox-eval-buffer (editor-sandbox-eval-buffer app))
      (:promote-pending (editor-promote-pending app))
      (:toggle-sandbox-mode (editor-toggle-sandbox-mode app)))
    t))

;;; ---------------------------------------------------------------------------
;;; 7. APPLICATION-PROTOCOL Methods (Render, Key, Click, Scroll)
;;; ---------------------------------------------------------------------------

(defmethod app-handle-scroll ((app lisp-editor-app) win eng dx dy discrete)
  (declare (ignore eng dx))
  (let* ((buf (editor-current-buffer app))
         (delta (* (normalize-scroll-steps dy discrete) 3)))
    (when (and buf (/= delta 0))
      (setf (buffer-scroll-line buf)
            (max 0 (min (max 0 (1- (length (buffer-lines buf))))
                        (+ (buffer-scroll-line buf) delta)))
            (native-window-dirty-p win) t)
      t)))

(defun %col-for-pixel-x (line code-x click-x insert-p)
  (let ((len (length line)))
    (when (or (zerop len) (<= click-x code-x))
      (return-from %col-for-pixel-x 0))
    (let ((rel (- click-x code-x))
          (prev-w 0))
      (dotimes (i len)
        (let* ((next-w (measure-text (subseq line 0 (1+ i)) :scale 1))
               (mid (truncate (+ prev-w next-w) 2)))
          (when (< rel mid)
            (return-from %col-for-pixel-x i))
          (setf prev-w next-w)))
      (if insert-p len (max 0 (1- len))))))

(defmethod app-handle-click ((app lisp-editor-app) win eng box)
  (let ((obj (presentation-box-object box)))
    (cond
      ((eq obj :code-viewport)
       (let* ((buf (editor-current-buffer app))
              (lines (buffer-lines buf))
              (entry (window-entry win))
              (lx (- (truncate (engine-pointer-x eng)) (surface-entry-x entry)))
              (ly (- (truncate (engine-pointer-y eng)) (surface-entry-y entry)))
              (row-h (max 1 (%editor-viewport-row-h app)))
              (row (max 0 (truncate (- ly (%editor-viewport-code-y app)) row-h)))
              (target-l (min (max 0 (1- (length lines)))
                             (+ (buffer-scroll-line buf) row)))
              (insert-p (eq (editor-mode app) :insert))
              (sc (buffer-scroll-col buf))
              (raw-line (aref lines target-l))
              (vis-line (if (< sc (length raw-line)) (subseq raw-line sc) ""))
              (target-c (+ sc (%col-for-pixel-x vis-line
                                                (%editor-viewport-code-x app)
                                                lx
                                                insert-p))))
         (when (member (editor-mode app) '(:visual :visual-line))
           (setf (editor-mode app) :normal))
         (setf (buffer-cursor-line buf) target-l
               (buffer-cursor-col buf) target-c
               (editor-status-message app)
               (format nil "Cursor -> L~D:~D" (1+ target-l) target-c)
               (native-window-dirty-p win) t)
         t))
      (obj
       (invoke-command 'inspect-anything obj)))))

(defmethod app-handle-key ((app lisp-editor-app) win eng kc ks mods st)
  (declare (ignore kc))
  (when (= st +hal-key-pressed+)
    (let ((clean-mods (logand mods #x0D))) ;; Ctrl | Alt | Shift
      (cond
        ;; 1) Active minibuffer prompt (: ex-command OR / search)
        ((editor-minibuffer-active-p app)
         (cond
           ((= ks #xFF1B)
            (setf (editor-minibuffer-active-p app) nil
                  (editor-minibuffer-text app) ""
                  (editor-status-message app) "Cancelled."))
           ((= ks #xFF0D)
            (let ((prompt (%editor-minibuffer-prompt app))
                  (cmd (editor-minibuffer-text app)))
              (setf (editor-minibuffer-active-p app) nil
                    (editor-minibuffer-text app) "")
              (if (string= prompt "/")
                  (progn
                    (setf (editor-search-pattern app) cmd)
                    (%search-in-buffer app cmd :backward-p nil))
                  (%execute-ex-command app win eng cmd))))
           ((= ks #xFF08)
            (let ((txt (editor-minibuffer-text app)))
              (when (> (length txt) 0)
                (setf (editor-minibuffer-text app) (subseq txt 0 (1- (length txt)))))))
           ((and (>= ks #x20) (<= ks #x7E) (zerop (logand clean-mods #x0C)))
            (setf (editor-minibuffer-text app)
                  (concatenate 'string (editor-minibuffer-text app) (string (code-char ks))))))
         t)

        ;; 2) Active prefix chord map (C-c, C-x, g, d, y)
        ((%editor-pending-prefix app)
         (let ((pmap (%editor-pending-prefix app)))
           (setf (%editor-pending-prefix app) nil)
           (if (= ks #xFF1B)
               (progn (setf (editor-status-message app) "Prefix cancelled.") t)
               (multiple-value-bind (cmd arg found) (lookup-key pmap clean-mods ks)
                 (declare (ignore arg))
                 (if found
                     (%dispatch-editor-action app win eng cmd)
                     (progn
                       (setf (editor-status-message app)
                             (format nil "Unbound key after ~S (0x~X)" pmap ks))
                       t))))))

        ;; 3) Active Visual / Visual-Line selection mode
        ((member (editor-mode app) '(:visual :visual-line))
         (cond
           ((= ks #xFF1B) (%dispatch-editor-action app win eng :enter-normal))
           ((and (zerop clean-mods) (= ks #x79)) (%dispatch-editor-action app win eng :yank-selection))
           ((and (zerop clean-mods) (or (= ks #x64) (= ks #x78)))
            (%dispatch-editor-action app win eng :delete-selection))
           ((and (zerop clean-mods) (= ks #x76))
            (%dispatch-editor-action app win eng (if (eq (editor-mode app) :visual) :enter-normal :enter-visual)))
           ((= ks #x56)
            (%dispatch-editor-action app win eng (if (eq (editor-mode app) :visual-line) :enter-normal :enter-visual-line)))
           (t
            (multiple-value-bind (cmd arg found) (lookup-key *editor-normal-keymap* clean-mods ks)
              (cond
                ((and found (eq cmd :prefix))
                 (setf (%editor-pending-prefix app) arg
                       (editor-status-message app) (format nil "Prefix ~S..." arg))
                 t)
                (found
                 (%dispatch-editor-action app win eng cmd))
                (t nil))))))

        ;; 4) Active mode keymap (:editor-normal or :editor-insert)
        (t
         (let ((km (if (eq (editor-mode app) :insert)
                       *editor-insert-keymap*
                       *editor-normal-keymap*)))
           (multiple-value-bind (cmd arg found) (lookup-key km clean-mods ks)
             (cond
               ((and found (eq cmd :prefix))
                (setf (%editor-pending-prefix app) arg
                      (editor-status-message app) (format nil "Prefix ~S..." arg))
                t)
               (found
                (%dispatch-editor-action app win eng cmd))
               ((and (eq (editor-mode app) :insert)
                     (>= ks #x20) (<= ks #x7E)
                     (zerop (logand clean-mods #x0C)))
                (buffer-insert-char (editor-current-buffer app) (code-char ks))
                t)
               (t nil)))))))))

(defmethod app-render ((app lisp-editor-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (buf (editor-current-buffer app))
         (lines (buffer-lines buf))
         (nlines (length lines))
         (mode (editor-mode app))
         (sstate (%editor-sandbox-state app))
         (smode (buffer-sandbox-mode buf))
         (mode-badge (case mode
                       (:insert "INSERT")
                       (:visual "VISUAL")
                       (:visual-line "V-LINE")
                       (t "NORMAL"))))
    ;; Unified 5px Motif window frame + titlebar
    (pane-header pane (app-title app) :badge mode-badge)

    ;; Sandbox Mode toggle + clickable buffer tabs (Motif raised bevel buttons)
    (let ((tabs (list (list (format nil "[SANDBOX:~A]" smode) buf 'presentation-object
                            (if (eq smode :generix) #xBB9AF7FF #xE0AF68FF)
                            (lambda (h e)
                              (declare (ignore h e))
                              (editor-toggle-sandbox-mode app))))))
      (dolist (b (cons buf (remove buf (editor-buffers app))))
        (let* ((active-p (eq b buf))
               (raw-lbl (format nil "~A~A" (buffer-name b) (if (buffer-modified-p b) "*" "")))
               (lbl (truncate-text raw-lbl 18)))
          (push (list lbl b 'presentation-object
                      (if active-p #x7DCFFFFF #x344363FF)
                      (lambda (h e)
                        (declare (ignore h e))
                        (setf (editor-current-buffer app) b)))
                tabs)))
      (pane-pill-row pane (nreverse tabs) :font :mono))
    (pane-divider pane)

    ;; Motif Sunken Code Well + Recessed Scrollbar
    (let* ((cx (pane-ctx-content-x pane))
           (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
           (cw (pane-ctx-content-w pane))
           (well-x (+ cx 4))
           (well-y (pane-ctx-cursor-y pane))
           (footer-h 58)
           (sb-w 15)
           (well-w (max 80 (- cw sb-w 11)))
           (well-h (max 44 (- cy-end well-y footer-h 4)))
           (code-y (+ well-y 2))
           (code-h (max 36 (- well-h 4)))
           (row-h 17)
           (vis-rows (max 1 (truncate code-h row-h)))
           (gutter-w 34)
           (code-x (+ well-x 2 gutter-w 4))
           (code-right (+ well-x well-w -3))
           (spat (editor-search-pattern app))
           (visual-p (member mode '(:visual :visual-line))))
      (setf (%editor-viewport-code-x app) code-x
            (%editor-viewport-code-y app) code-y
            (%editor-viewport-row-h app) row-h)
      (%ensure-cursor-visible buf vis-rows (max 16 (truncate (- code-right code-x) 8)))

      ;; Sunken Motif data well backdrop + gutter
      (canvas-fill-bevel-rect c well-x well-y well-w well-h
                              (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (canvas-fill-rect c (+ well-x 2) code-y gutter-w code-h (theme-gutter-bg th))
      (canvas-fill-rect c (+ well-x 2 gutter-w) code-y 1 code-h (bevel-ramp-lo cr))

      ;; Recessed Motif scrollbar on right of code well
      (canvas-draw-scrollbar c (+ well-x well-w 3) well-y sb-w well-h
                             nlines vis-rows (buffer-scroll-line buf)
                             (bevel-ramp-base cr) (bevel-ramp-hi cr)
                             (bevel-ramp-lo cr) (bevel-ramp-sel cr)
                             (bevel-ramp-fg cr))

      ;; Register viewport hit-box for pixel-accurate click-to-position cursor
      (pane-record-box pane (+ well-x 2) code-y (- well-w 4) code-h
                       :code-viewport 'presentation-object "[CODE-VIEWPORT]")

      (multiple-value-bind (v-sl v-sc v-el v-ec)
          (if visual-p (%visual-bounds buf mode) (values -1 0 -1 0))
        (multiple-value-bind (match-l match-c)
            (buffer-matching-paren buf)
          (let ((start-l (buffer-scroll-line buf))
                (scol (buffer-scroll-col buf))
                (vis-fill (bevel-ramp-base ar)))
            (dotimes (r vis-rows)
              (let ((li (+ start-l r))
                    (ry (+ code-y (* r row-h))))
                (when (< li nlines)
                  (let* ((full-line (aref lines li))
                         (full-len (length full-line))
                         (line (if (< scol full-len) (subseq full-line scol) ""))
                         (llen (length line))
                         (is-cur (= li (buffer-cursor-line buf))))
                    ;; Active line tint
                    (when is-cur
                      (canvas-fill-rect c (+ well-x 3 gutter-w) ry
                                        (max 4 (- code-right (+ well-x 3 gutter-w)))
                                        row-h (theme-cur-line-bg th)))
                    ;; /search match highlights (drawn under visual selection)
                    (when (> (length spat) 0)
                      (let ((pos 0)
                            (plen (length spat)))
                        (loop for hit = (search spat line :start2 pos :test #'char-equal)
                              while hit do
                                (let* ((sx (+ code-x (measure-text (subseq line 0 hit) :scale 1)))
                                       (sw (max 8 (measure-text (subseq line hit (min llen (+ hit plen))) :scale 1))))
                                  (when (< sx (- code-right 4))
                                    (canvas-fill-rect c sx ry (min sw (max 0 (- code-right sx))) row-h
                                                      (theme-search-bg th))
                                    (canvas-stroke-rect c sx ry (min sw (max 0 (- code-right sx))) row-h 1
                                                        (theme-search-border th))))
                                (setf pos (+ hit (max 1 plen))))))
                    ;; Visual selection highlight (drawn over search matches, under text)
                    (when (and visual-p (<= v-sl li v-el))
                      (if (eq mode :visual-line)
                          (canvas-fill-rect c (+ well-x 3 gutter-w) ry
                                            (max 4 (- code-right (+ well-x 3 gutter-w)))
                                            row-h vis-fill)
                          (let* ((hs (if (= li v-sl) (max 0 (min (- v-sc scol) llen)) 0))
                                 (he (if (= li v-el) (max 0 (min (- (1+ v-ec) scol) llen)) llen))
                                 (hx1 (+ code-x (measure-text (subseq line 0 hs) :scale 1)))
                                 (hx2 (+ code-x (measure-text (subseq line 0 (max hs he)) :scale 1)))
                                 (hw (max 9 (- hx2 hx1))))
                            (canvas-fill-rect c hx1 ry (min hw (max 0 (- code-right hx1))) row-h vis-fill))))
                    ;; Line number in gutter
                    (canvas-draw-text c (format nil "~3D" (1+ li)) (+ well-x 4) (+ ry 1)
                                      (if is-cur (theme-syn-kw th) (theme-muted-fg th)) :font :mono)
                    ;; Matching paren highlight box
                    (when (and match-l (= li match-l) (>= match-c scol))
                      (let* ((mc (- match-c scol))
                             (px (+ code-x (measure-text (subseq line 0 (min mc llen)) :scale 1)))
                             (pw (max 8 (measure-text "(" :scale 1))))
                        (canvas-fill-rect c px ry pw row-h (theme-search-bg th))
                        (canvas-stroke-rect c px ry pw row-h 1 (theme-search-border th))))
                    ;; Syntax-colored spans (adjusted for horizontal scroll)
                    (dolist (sp (buffer-syntax-spans buf li th))
                      (destructuring-bind (a b col) sp
                        (when (> b scol)
                          (let* ((va (max 0 (- a scol)))
                                 (vb (min llen (- b scol)))
                                 (prefix (subseq line 0 va))
                                 (tok (subseq line va vb))
                                 (tx (+ code-x (measure-text prefix :scale 1))))
                            (when (and (> (length tok) 0) (< tx (- code-right 4)))
                              (canvas-draw-text c (truncate-text tok (max 1 (truncate (- code-right tx) 7)))
                                                tx (+ ry 1) col :font :mono))))))
                    ;; Cursor indicator (block in Normal/Visual, thin bar in Insert)
                    (when is-cur
                      (let* ((cc (max 0 (min (- (buffer-cursor-col buf) scol) llen)))
                             (cx-pos (+ code-x (measure-text (subseq line 0 cc) :scale 1))))
                        (if (eq mode :insert)
                            (canvas-fill-rect c cx-pos ry 2 (- row-h 1) (theme-ok-fg th))
                            (canvas-stroke-rect c cx-pos ry 9 (- row-h 1) 2
                                                (if visual-p (bevel-ramp-hi ar) (theme-syn-kw th))))))))))))

      ;; Bottom Motif Etched Groove + Status & Action Bar
      (let ((fy (- cy-end footer-h)))
        (canvas-draw-groove c (+ cx 2) fy (- cw 4) :orientation :horizontal
                            :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
        ;; Status line
        (let ((stat (format nil "~A | L~D:~D | ~A"
                            (buffer-package-name buf)
                            (1+ (buffer-cursor-line buf))
                            (buffer-cursor-col buf)
                            (editor-status-message app))))
          (canvas-draw-text c (truncate-text stat (max 20 (truncate (- cw 16) 7)))
                            (+ cx 6) (+ fy 6) (bevel-ramp-fg cr) :font :mono-small))
        ;; Minibuffer sunken well OR clickable Motif sandbox/promote/result buttons!
        (setf (pane-ctx-cursor-y pane) (+ fy 26))
        (if (editor-minibuffer-active-p app)
            (progn
              (canvas-fill-bevel-rect c (+ cx 4) (+ fy 24) (- cw 8) 24
                                      (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 2 :sunken-p t)
              (canvas-draw-text c (format nil "~A~A_" (%editor-minibuffer-prompt app) (editor-minibuffer-text app))
                                (+ cx 10) (+ fy 29) (theme-syn-num th) :font :mono))
            (let ((pills (list (list "[SANDBOX C-c C-c]" buf 'presentation-object #xBB9AF7FF
                                     (lambda (h e) (declare (ignore h e)) (editor-sandbox-eval-form app))))))
              (when (member sstate '(:ok :promoted))
                (push (list "[PROMOTE LIVE C-c C-p]" buf 'presentation-object #x9ECE6AFF
                            (lambda (h e) (declare (ignore h e)) (editor-promote-pending app)))
                      pills))
              (when (eq sstate :error)
                (push (list "[RESPAWN WORKER]" buf 'presentation-object #xF7768EFF
                            (lambda (h e) (declare (ignore h e)) (%respawn-sandbox-worker app)))
                      pills))
              (when (and (eq sstate :promoted) (editor-last-promoted-object app))
                (let* ((raw-obj (editor-last-promoted-object app))
                       (pobj (or (and (symbolp raw-obj) (find-command raw-obj)) raw-obj)))
                  (multiple-value-bind (pt lbl) (present-object pobj)
                    (push (list (truncate-text (or lbl (format nil "=> ~S" pobj)) 32)
                                pobj (or pt 'presentation-object) #x7DCFFFFF)
                          pills))))
              (pane-pill-row pane (nreverse pills) :font :mono-small))))))))

(define-application lisp-editor
    (:title "Lisp Editor" :default-activity :dev)
  "Evil-mode + SLIME-chord native Common Lisp editor with Layer 2 sandbox-first evaluation and live promotion."
  (make-instance 'lisp-editor-app))
