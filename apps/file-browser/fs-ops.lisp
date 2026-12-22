;;;; Retained filesystem presentations, pure-Lisp git HEAD probe, safe Lisp
;;;; predicate filtering, and local file operations for Generix File Browser v2.

(defpackage #:generix.file-browser
  (:use #:cl #:generix.ui #:generix.protocol)
  (:export
   ;; Core app & commands (all v1 exports preserved)
   #:file-browser #:file-browser-app #:open-file-browser #:browse-directory
   #:browser-directory #:browser-entries #:browser-selection #:navigate-directory
   #:refresh-directory #:intern-fs-entry #:entry-path #:entry-name #:entry-kind
   #:entry-size #:entry-permissions #:fs-entry #:fs-directory #:fs-lisp-file
   #:fs-text-file #:fs-image-file #:edit-lisp-file #:shell-at-directory
   #:splice-pathname #:insert-workbench-pathname
   ;; File Browser v2 additions
   #:entry-rwx-mode #:entry-human-size #:entry-mtime #:entry-symlink-target
   #:fs-git-branch #:compile-file-filter #:entry-matches-filter-p
   #:fs-mkdir #:fs-rename #:fs-copy-entry #:fs-move-entry #:fs-delete-entry
   #:browser-marks #:browser-bookmarks #:browser-clipboard #:browser-show-hidden-p
   #:toggle-entry-mark #:clear-marks #:sort-entries #:pin-current-directory
   #:open-selected-entry #:splice-selected-or-marked
   #:browser-view-mode #:browser-grid #:toggle-view-mode #:preview-file-text))

(in-package #:generix.file-browser)

;;; ---------------------------------------------------------------------------
;;; Retained Filesystem Presentations
;;; ---------------------------------------------------------------------------

(defclass fs-entry ()
  ((path :initarg :path :reader entry-path)
   (name :initarg :name :reader entry-name)
   (stat :initarg :stat :accessor entry-stat)))

(defclass fs-directory (fs-entry) ())
(defclass fs-text-file (fs-entry) ())
(defclass fs-lisp-file (fs-text-file) ())
(defclass fs-image-file (fs-entry) ())

(define-presentation-type fs-entry (presentation-object) "A filesystem directory entry.")
(define-presentation-type fs-directory (fs-entry) "A directory.")
(define-presentation-type fs-text-file (fs-entry) "A text document.")
(define-presentation-type fs-lisp-file (fs-text-file) "Lisp source.")
(define-presentation-type fs-image-file (fs-entry) "An image file.")

(defvar *entries* (make-hash-table :test 'equal :weakness :value))

(defun entry-class (path mode)
  (let ((ext (pathname-type path)))
    (cond ((sb-posix:s-isdir mode) 'fs-directory)
          ((not (sb-posix:s-isreg mode)) 'fs-entry)
          ((member ext '("lisp" "cl" "asd" "lsp") :test #'equalp) 'fs-lisp-file)
          ((member ext '("png" "jpg" "jpeg" "gif" "webp" "bmp" "ppm" "pgm" "svg") :test #'equalp)
           'fs-image-file)
          ((or (member ext '("txt" "md" "org" "log" "c" "h" "hpp" "cpp" "py" "sh" "json" "csv"
                             "toml" "yaml" "yml" "ini" "conf" "sexp" "html" "css" "js" "rs" "go")
                       :test #'equalp)
               (member (pathname-name path) '("README" "Makefile" "LICENSE" "Dockerfile") :test #'equalp))
           'fs-text-file)
          (t 'fs-entry))))

(defun intern-fs-entry (path)
  "Intern the absolute native pathname without resolving the final symlink."
  (let* ((input (if (pathnamep path) path (sb-ext:parse-native-namestring path)))
         (absolute (sb-ext:native-namestring (merge-pathnames input (uiop:getcwd))))
         (key (if (string= absolute "/") "/" (string-right-trim "/" absolute)))
         (stat (sb-posix:lstat key))
         (class (entry-class input (sb-posix:stat-mode stat)))
         (existing (gethash key *entries*)))
    (if (and existing (eq (class-name (class-of existing)) class))
        (progn (setf (entry-stat existing) stat) existing)
        (setf (gethash key *entries*)
              (make-instance class
                :stat stat
                :name (if (equal key "/") "/" (subseq key (1+ (position #\/ key :from-end t))))
                :path (let ((p (sb-ext:parse-native-namestring key)))
                        (if (eq class 'fs-directory) (uiop:ensure-directory-pathname p) p)))))))

(defun entry-size (e) (sb-posix:stat-size (entry-stat e)))
(defun entry-mtime (e) (sb-posix:stat-mtime (entry-stat e)))
(defun entry-permissions (e) (format nil "~4,'0O" (logand #o7777 (sb-posix:stat-mode (entry-stat e)))))

(defun entry-rwx-mode (e)
  (let* ((m (sb-posix:stat-mode (entry-stat e)))
         (type-ch (cond ((sb-posix:s-isdir m) #\d)
                        ((sb-posix:s-islnk m) #\l)
                        ((sb-posix:s-isfifo m) #\p)
                        ((sb-posix:s-issock m) #\s)
                        (t #\-))))
    (coerce
     (list type-ch
           (if (logbitp 8 m) #\r #\-) (if (logbitp 7 m) #\w #\-) (if (logbitp 6 m) #\x #\-)
           (if (logbitp 5 m) #\r #\-) (if (logbitp 4 m) #\w #\-) (if (logbitp 3 m) #\x #\-)
           (if (logbitp 2 m) #\r #\-) (if (logbitp 1 m) #\w #\-) (if (logbitp 0 m) #\x #\-))
     'string)))

(defun entry-human-size (e)
  (if (typep e 'fs-directory)
      "<DIR>"
      (let ((b (max 0 (entry-size e))))
        (cond ((>= b (* 1024 1024 1024)) (format nil "~,1F G" (/ b 1073741824d0)))
              ((>= b (* 1024 1024)) (format nil "~,1F M" (/ b 1048576d0)))
              ((>= b 1024) (format nil "~,1F K" (/ b 1024d0)))
              (t (format nil "~D B" b))))))

(defun entry-kind (e)
  (typecase e
    (fs-directory "Directory")
    (fs-lisp-file "Lisp")
    (fs-text-file "Text")
    (fs-image-file "Image")
    (t (let ((m (sb-posix:stat-mode (entry-stat e))))
         (cond ((sb-posix:s-islnk m) "Symlink")
               ((sb-posix:s-isreg m) "File")
               ((sb-posix:s-isfifo m) "FIFO")
               ((sb-posix:s-issock m) "Socket")
               (t "Device"))))))

(defun entry-symlink-target (e)
  (when (sb-posix:s-islnk (sb-posix:stat-mode (entry-stat e)))
    (ignore-errors (sb-posix:readlink (sb-ext:native-namestring (entry-path e))))))

(defun entry-hidden-p (e)
  (let ((n (entry-name e)))
    (and (plusp (length n)) (char= (char n 0) #\.) (not (string= n "/")))))

(defun shelf-file-key (entry)
  ;; INTERN-FS-ENTRY can refresh an existing entry in place. Snapshot identity
  ;; independently of that cache, including the final path component.
  (let ((stat (entry-stat entry)))
    (list (sb-ext:native-namestring (entry-path entry))
          (sb-posix:stat-dev stat) (sb-posix:stat-ino stat)
          (class-name (class-of entry)))))

(defun resolve-shelf-file (key)
  (handler-case
      (let ((current (intern-fs-entry (first key))))
        (if (equal key (shelf-file-key current))
            current
            (values nil "File replaced. Review in Files and pin again.")))
    (file-error () (values nil "File unavailable"))
    (sb-posix:syscall-error () (values nil "File missing or inaccessible"))))

(defmethod generix.shelf:record-use ((object fs-entry) session)
  (generix.shelf:remember-object object :session session))

(defmethod generix.shelf:describe-item ((entry fs-entry))
  (when (or (typep entry 'fs-directory) (sb-posix:s-isreg (sb-posix:stat-mode (entry-stat entry))))
    (let ((key (shelf-file-key entry)))
      (generix.shelf:value-item (if (typep entry 'fs-directory) "DIR" "FILE")
                                (entry-name entry) key key :detail (first key) :resolver 'resolve-shelf-file))))

(defmethod present-object ((e fs-entry))
  (values (class-name (class-of e)) (entry-name e)))

(defun entry-details (e)
  (list (sb-ext:native-namestring (entry-path e))
        (entry-kind e)
        (format nil "~:D bytes (~A)" (entry-size e) (entry-human-size e))
        (format nil "Mode ~A (~A)   UID ~D   GID ~D"
                (entry-rwx-mode e) (entry-permissions e)
                (sb-posix:stat-uid (entry-stat e)) (sb-posix:stat-gid (entry-stat e)))))

(defgeneric entry-commands (entry))
(defmethod entry-commands ((entry fs-entry)) nil)
(defmethod entry-commands ((entry fs-lisp-file)) '(("Edit source" edit-lisp-file)))
(defmethod entry-commands ((entry fs-directory))
  '(("Browse directory" browse-directory) ("Open in Shell" shell-at-directory)))

(defmethod inspect-object ((e fs-entry) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (append (entry-details e)
            (loop for (label command) in (entry-commands e)
                  collect (generix.apps::item label e (class-name (class-of e)) command)))))

;;; ---------------------------------------------------------------------------
;;; Pure-Lisp Git HEAD Probe (Zero Subprocess Latency)
;;; ---------------------------------------------------------------------------

(defun trim-str (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) (or s "")))

(defun fs-git-branch (dir)
  "Return the current git branch or short commit for DIR (or nearest ancestor), or NIL."
  (loop for cur = (uiop:ensure-directory-pathname dir)
          then (uiop:pathname-parent-directory-pathname cur)
        for git-path = (merge-pathnames ".git" cur)
        for head-file = (cond
                          ((uiop:directory-exists-p (uiop:ensure-directory-pathname git-path))
                           (merge-pathnames ".git/HEAD" cur))
                          ((probe-file git-path)
                           ;; Git worktree .git file: "gitdir: /path/to/gitdir"
                           (let ((line (ignore-errors
                                         (with-open-file (in git-path) (read-line in nil nil)))))
                             (when (and line (>= (length line) 8) (string= line "gitdir: " :end1 8))
                               (merge-pathnames "HEAD"
                                                (uiop:ensure-directory-pathname
                                                 (merge-pathnames (trim-str (subseq line 8)) cur))))))
                          (t nil))
        when (and head-file (probe-file head-file))
          return (ignore-errors
                   (with-open-file (in head-file)
                     (let ((line (trim-str (read-line in nil ""))))
                       (cond ((and (>= (length line) 16) (string= line "ref: refs/heads/" :end1 16))
                              (subseq line 16))
                             ((>= (length line) 8) (subseq line 0 8))
                             ((plusp (length line)) line)))))
        until (equal cur (uiop:pathname-parent-directory-pathname cur))))

;;; ---------------------------------------------------------------------------
;;; Safe Lisp Predicate Filter (Dired-Style Live Query DSL)
;;; ---------------------------------------------------------------------------

(defun eval-file-expr (expr entry marked-p)
  (cond
    ((or (numberp expr) (stringp expr) (characterp expr) (eq expr t) (null expr)) expr)
    ((symbolp expr)
     (let ((k (symbol-name expr)))
       (cond ((string-equal k "NAME") (entry-name entry))
             ((string-equal k "KIND") (entry-kind entry))
             ((string-equal k "SIZE") (entry-size entry))
             ((string-equal k "KB") (/ (entry-size entry) 1024d0))
             ((string-equal k "MB") (/ (entry-size entry) 1048576d0))
             ((string-equal k "MODE") (entry-permissions entry))
             ((string-equal k "EXT") (or (pathname-type (entry-path entry)) ""))
             ((string-equal k "DIR-P") (typep entry 'fs-directory))
             ((string-equal k "LISP-P") (typep entry 'fs-lisp-file))
             ((string-equal k "IMAGE-P") (typep entry 'fs-image-file))
             ((string-equal k "TEXT-P") (typep entry 'fs-text-file))
             ((string-equal k "HIDDEN-P") (entry-hidden-p entry))
             ((string-equal k "MARKED-P") (not (null marked-p)))
             (t (error "Unknown field ~A" k)))))
    ((consp expr)
     (let ((op (and (symbolp (car expr)) (symbol-name (car expr))))
           (args (cdr expr)))
       (unless op (error "Operator must be a symbol"))
       (cond
         ((string-equal op "AND") (every (lambda (a) (eval-file-expr a entry marked-p)) args))
         ((string-equal op "OR") (some (lambda (a) (eval-file-expr a entry marked-p)) args))
         ((string-equal op "NOT") (not (eval-file-expr (first args) entry marked-p)))
         ((string-equal op "=") (apply #'= (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "/=") (apply #'/= (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "<") (apply #'< (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "<=") (apply #'<= (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op ">") (apply #'> (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op ">=") (apply #'>= (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "+") (apply #'+ (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "-") (apply #'- (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "*") (apply #'* (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "/") (apply #'/ (mapcar (lambda (a) (eval-file-expr a entry marked-p)) args)))
         ((string-equal op "SEARCH")
          (not (null (search (princ-to-string (eval-file-expr (first args) entry marked-p))
                             (princ-to-string (eval-file-expr (second args) entry marked-p))
                             :test #'char-equal))))
         ((or (string-equal op "STRING-EQUAL") (string-equal op "EQUAL"))
          (string-equal (princ-to-string (eval-file-expr (first args) entry marked-p))
                        (princ-to-string (eval-file-expr (second args) entry marked-p))))
         (t (error "Unsupported operator ~A" op)))))
    (t (error "Unsupported form ~S" expr))))

(defun compile-file-filter (query)
  "Return (values predicate-of-entry-and-marked-p mode-note).
Starts with '(' -> safe Lisp predicate over name, kind, size, kb, mb, mode, ext,
dir-p, lisp-p, image-p, text-p, hidden-p, marked-p."
  (let ((trimmed (trim-str query)))
    (cond
      ((zerop (length trimmed))
       (values (lambda (e m) (declare (ignore e m)) t) nil))
      ((char= (char trimmed 0) #\()
       (handler-case
           (let ((*read-eval* nil)
                 (*readtable* (copy-readtable nil))
                 (*package* (find-package :generix.file-browser)))
             (set-macro-character #\# (lambda (s c) (declare (ignore s c)) (error "Dispatch macro disallowed")))
             (multiple-value-bind (form end) (read-from-string trimmed)
               (if (< end (length trimmed))
                   (values (lambda (e m) (declare (ignore e m)) t) "Lisp filter: trailing characters")
                   (values (lambda (e m) (ignore-errors (not (null (eval-file-expr form e m)))))
                           (format nil "Lisp filter: ~A" trimmed)))))
         (error ()
           (values (lambda (e m) (declare (ignore e m)) t) "Lisp filter: editing..."))))
      (t
       (values (lambda (e m)
                 (declare (ignore m))
                 (not (null (search trimmed (entry-name e) :test #'char-equal))))
               nil)))))

(defun entry-matches-filter-p (entry query &optional marked-p)
  (funcall (compile-file-filter query) entry marked-p))

;;; ---------------------------------------------------------------------------
;;; Local Safe File Operations
;;; ---------------------------------------------------------------------------

(defun validate-child-name (name)
  (let ((clean (trim-str name)))
    (when (or (zerop (length clean))
              (find #\/ clean)
              (find #\Nul clean)
              (string= clean ".")
              (string= clean ".."))
      (error "Invalid filename ~S" name))
    clean))

(defun fs-mkdir (dir name)
  (let* ((clean (validate-child-name name))
         (target (concatenate 'string
                              (string-right-trim "/" (sb-ext:native-namestring (uiop:ensure-directory-pathname dir)))
                              "/" clean)))
    (sb-posix:mkdir target #o755)
    (intern-fs-entry target)))

(defun fs-rename (entry new-name)
  (let* ((clean (validate-child-name new-name))
         (src (string-right-trim "/" (sb-ext:native-namestring (entry-path entry))))
         (slash (position #\/ src :from-end t))
         (parent (if (and slash (plusp slash)) (subseq src 0 slash) ""))
         (dst (concatenate 'string parent "/" clean)))
    (when (string= src dst) (return-from fs-rename entry))
    (when (ignore-errors (sb-posix:lstat dst))
      (error "Target already exists: ~A" clean))
    (sb-posix:rename src dst)
    (remhash src *entries*)
    (intern-fs-entry dst)))

(defun unique-dest-path (dest-dir base-name)
  (let ((dir-str (string-right-trim "/" (sb-ext:native-namestring (uiop:ensure-directory-pathname dest-dir)))))
    (flet ((candidate (n) (concatenate 'string dir-str "/" n)))
      (if (null (ignore-errors (sb-posix:lstat (candidate base-name))))
          (candidate base-name)
          (loop for i from 1 to 999
                for alt = (let ((dot (position #\. base-name :from-end t)))
                            (if (and dot (plusp dot))
                                (format nil "~A-copy~D~A" (subseq base-name 0 dot) i (subseq base-name dot))
                                (format nil "~A-copy~D" base-name i)))
                unless (ignore-errors (sb-posix:lstat (candidate alt)))
                  return (candidate alt)
                finally (error "Could not pick unique copy name for ~A" base-name))))))

(defun copy-regular-file (src dst)
  (with-open-file (in src :element-type '(unsigned-byte 8))
    (with-open-file (out dst :direction :output :if-exists :error :element-type '(unsigned-byte 8))
      (let ((buf (make-array 32768 :element-type '(unsigned-byte 8))))
        (loop for n = (read-sequence buf in)
              while (plusp n)
              do (write-sequence buf out :end n)))))
  dst)

(defun copy-tree-recursive (src-str dst-str)
  (let ((st (sb-posix:lstat src-str)))
    (cond
      ((sb-posix:s-islnk (sb-posix:stat-mode st))
       (sb-posix:symlink (sb-posix:readlink src-str) dst-str))
      ((sb-posix:s-isdir (sb-posix:stat-mode st))
       (sb-posix:mkdir dst-str (logand #o777 (sb-posix:stat-mode st)))
       (sb-ext:map-directory
        (lambda (child)
          (let* ((cstr (string-right-trim "/" (sb-ext:native-namestring child)))
                 (cname (subseq cstr (1+ (position #\/ cstr :from-end t)))))
            (copy-tree-recursive cstr (concatenate 'string dst-str "/" cname))))
        (uiop:ensure-directory-pathname src-str) :classify-symlinks nil))
      ((sb-posix:s-isreg (sb-posix:stat-mode st))
       (copy-regular-file src-str dst-str))
      (t (error "Cannot copy special file ~A" src-str)))))

(defun fs-copy-entry (entry dest-dir)
  (let* ((src (string-right-trim "/" (sb-ext:native-namestring (entry-path entry))))
         (dst (unique-dest-path dest-dir (entry-name entry))))
    (copy-tree-recursive src dst)
    (intern-fs-entry dst)))

(defun fs-move-entry (entry dest-dir)
  (let* ((src (string-right-trim "/" (sb-ext:native-namestring (entry-path entry))))
         (dst (unique-dest-path dest-dir (entry-name entry))))
    (handler-case
        (sb-posix:rename src dst)
      (sb-posix:syscall-error ()
        ;; Cross-device fallback: copy then delete
        (copy-tree-recursive src dst)
        (fs-delete-entry entry)))
    (remhash src *entries*)
    (intern-fs-entry dst)))

(defun fs-delete-entry (entry)
  (let* ((p (string-right-trim "/" (sb-ext:native-namestring (entry-path entry))))
         (st (sb-posix:lstat p)))
    (when (or (string= p "") (string= p "/"))
      (error "Refusing to delete root directory"))
    (if (and (sb-posix:s-isdir (sb-posix:stat-mode st))
             (not (sb-posix:s-islnk (sb-posix:stat-mode st))))
        (uiop:delete-directory-tree (uiop:ensure-directory-pathname p) :validate t :if-does-not-exist :ignore)
        (sb-posix:unlink p))
    (remhash p *entries*)
    t))

;;; ---------------------------------------------------------------------------
;;; Directory Enumeration & Bounded Safe Previews
;;; ---------------------------------------------------------------------------

(defun directory-entries (directory)
  (let (entries)
    (sb-ext:map-directory
     (lambda (p)
       (handler-case (push (intern-fs-entry p) entries)
         (sb-posix:syscall-error () nil)))
     directory :classify-symlinks nil)
    (stable-sort entries (lambda (a b)
                           (if (eq (typep a 'fs-directory) (typep b 'fs-directory))
                               (string-lessp (entry-name a) (entry-name b))
                               (typep a 'fs-directory))))))

(defun preview-file-text (entry &optional (max-bytes 65536))
  "Read a bounded UTF-8 preview without following links or blocking on pipes.
Return the text and :COMPLETE, :TRUNCATED or :LOSSY. Only :COMPLETE can
round-trip to the entire file. Return NIL for a non-regular file."
  (check-type max-bytes (integer 0))
  ;; Read one extra byte to distinguish an exact fit from a prefix, even
  ;; when stat's cached file size is stale. A short read need not mean EOF.
  (let* ((bytes (make-array (1+ max-bytes) :element-type '(unsigned-byte 8)))
         (fd (sb-posix:open (sb-ext:native-namestring (entry-path entry))
                            (logior sb-posix:o-rdonly sb-posix:o-nonblock sb-posix:o-nofollow))))
    (unwind-protect
         (when (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd)))
           (let ((n 0))
             (sb-sys:with-pinned-objects (bytes)
               (loop while (< n (length bytes))
                     for count = (sb-posix:read fd (sb-sys:sap+ (sb-sys:vector-sap bytes) n)
                                                (- (length bytes) n))
                     until (zerop count) do (incf n count)))
             (let ((text (sb-ext:octets-to-string bytes :end (min n max-bytes)
                                                  :external-format '(:utf-8 :replacement #\?))))
               (values text
                       (cond ((> n max-bytes) :truncated)
                             ((mismatch bytes (sb-ext:string-to-octets text :external-format :utf-8)
                                        :end1 n) :lossy)
                             (t :complete))))))
      (sb-posix:close fd))))

(defun preview-text (entry)
  ;; Open without following a replaced link or blocking on a FIFO. Only read
  ;; from a descriptor confirmed to refer to a regular file.
  (let ((text (preview-file-text entry 4096)))
    (when text
      (with-input-from-string (stream text)
        (loop repeat 26 for line = (read-line stream nil) while line
              collect (subseq line 0 (min 120 (length line))))))))
