;;;; Tier 2 Live Generix Packages:
;;;;   - Generation-keyed FASL cache (~/.cache/lilac/pkg-fasls/<gen>/<sbcl>/<pkg>/<ver>/)
;;;;   - Isolated Layer-2 worker precompile & check-fn gate (generix-desktop --worker)
;;;;   - Live UI-thread hot-load via ASDF + generix.plugins registration tracking
;;;;   - Live rollback to previous sealed version or :base (built-in generation source)
;;;;   - Startup fail-safe overlay loader (never breaks login)

(uiop:define-package #:generix.packages
  (:use #:cl #:generix.protocol)
  (:export
   #:*live-packages*
   #:*package-fasl-cache-root*
   #:*package-worker-timeout-sec*
   #:*package-worker-preload-system*
   #:*package-generations-root*
   #:*builtin-package-systems*
   #:live-package-state
   #:live-package-id
   #:live-package-version
   #:live-package-path
   #:live-package-status
   #:live-package-error
   #:live-package-manifest
   #:live-package-fasl-dir
   #:live-package-reload-mode
   #:live-package-check-result
   #:live-package-loaded-at
   #:package-generation-key
   #:package-fasl-directory
   #:read-package-manifest
   #:read-package-ledger
   #:find-live-package
   #:list-live-packages
   #:live-package-precompiled-p
   #:plan-active-live-packages
   #:precompile-live-package
   #:hot-load-live-package
   #:rollback-live-package
   #:load-active-live-packages))

(in-package #:generix.packages)

;;; ---------------------------------------------------------------------------
;;; Configuration & Session State
;;; ---------------------------------------------------------------------------

(defvar *live-packages* (make-hash-table :test #'equal)
  "Map from package ID string to LIVE-PACKAGE-STATE for the current Generix session.")

(defvar *package-fasl-cache-root* nil
  "Optional override root directory for generation-keyed live package FASLs.
Defaults to ~/.cache/lilac/pkg-fasls/ when NIL.")

(defvar *package-worker-timeout-sec* 45.0
  "Maximum seconds to wait for an isolated worker to precompile and self-check a live package.")

(defvar *package-worker-preload-system* "generix"
  "System preloaded by the isolated package precompile worker when running from source.
Inside a built generix-desktop binary, \"generix\" triggers the fast --worker image path.")

(defvar *package-generations-root* nil
  "Optional override for LILAC generations root (default /var/lib/lilac/generations).")

(defvar *builtin-package-systems*
  '(("calendar"          . "generix/calendar")
    ("solitaire"         . "generix/solitaire")
    ("mahjong"           . "generix/mahjong")
    ("garden"            . "generix/garden")
    ("screensaver"       . "generix/screensaver")
    ("passwords"         . "generix/passwords")
    ("file-browser"      . "generix/file-browser")
    ("process-inspector" . "generix/process-inspector")
    ("ai-quota"          . "generix/ai-quota")
    ("mail"              . "generix/mail")
    ("notes"             . "generix/notes")
    ("irc"               . "generix/irc")
    ("epoch"             . "generix/epoch"))
  "Alist mapping built-in live-updatable package IDs to their base ASDF system names for :base rollback.")

(defvar *active-output-mappings* (make-hash-table :test #'equal)
  "Map from sealed package directory namestring to its generation-keyed FASL cache directory.")

(defun %collect-system-source-files (component)
  "Recursively collect all ASDF:CL-SOURCE-FILE descendants of COMPONENT."
  (cond
    ((typep component 'asdf:cl-source-file) (list component))
    ((typep component 'asdf:parent-component)
     (loop for child in (asdf:component-children component)
           nconc (%collect-system-source-files child)))
    (t nil)))

(defun %component-load-op-time (component)
  "Return ASDF's recorded LOAD-OP completion timestamp for COMPONENT, or NIL."
  (let ((fn (and (find-package :asdf/action)
                 (find-symbol "COMPONENT-OPERATION-TIME" :asdf/action))))
    (when (and fn (fboundp fn))
      (funcall fn (asdf:make-operation 'asdf:load-op) component))))

(defun %system-rollback-source-dirs (sys source-files)
  "Return the narrow source directories belonging to SYS (e.g. apps/<app>/)
so base-rollback FASL output translations never disturb generix/base."
  (let ((dirs nil))
    (dolist (child (asdf:component-children sys))
      (let* ((p (ignore-errors (asdf:component-pathname child)))
             (dir (and p (uiop:pathname-directory-pathname p))))
        (when (and dir (uiop:directory-exists-p dir))
          (pushnew (namestring (truename dir)) dirs :test #'equal))))
    (unless dirs
      (dolist (f source-files)
        (let* ((p (ignore-errors (asdf:component-pathname f)))
               (dir (and p (uiop:pathname-directory-pathname p))))
          (when (and dir (uiop:directory-exists-p dir))
            (pushnew (namestring (truename dir)) dirs :test #'equal)))))
    (nreverse dirs)))

(defgeneric live-package-id (package-state)
  (:documentation "Return the lowercase package identifier string for PACKAGE-STATE."))
(defgeneric live-package-version (package-state)
  (:documentation "Return the active version string (or :base) for PACKAGE-STATE."))
(defgeneric live-package-path (package-state)
  (:documentation "Return the sealed package directory namestring for PACKAGE-STATE, or NIL."))
(defgeneric live-package-status (package-state)
  (:documentation "Return the lifecycle status keyword (:loaded, :base, :failed, :pending-next-login, :unloaded)."))
(defgeneric live-package-error (package-state)
  (:documentation "Return the last error string recorded for PACKAGE-STATE, or NIL."))
(defgeneric live-package-manifest (package-state)
  (:documentation "Return the parsed `package.sexp` manifest plist for PACKAGE-STATE."))
(defgeneric live-package-fasl-dir (package-state)
  (:documentation "Return the generation-keyed FASL cache directory for PACKAGE-STATE."))
(defgeneric live-package-reload-mode (package-state)
  (:documentation "Return the package reload mode (:hot, :reopen-windows, or :next-login)."))
(defgeneric live-package-check-result (package-state)
  (:documentation "Return the worker precompile check result string for PACKAGE-STATE, or NIL."))
(defgeneric live-package-loaded-at (package-state)
  (:documentation "Return the universal-time timestamp when PACKAGE-STATE was last updated."))

(defclass live-package-state ()
  ((id           :initarg :id           :initform ""   :reader live-package-id)
   (version      :initarg :version      :initform nil  :accessor live-package-version)
   (path         :initarg :path         :initform nil  :accessor live-package-path)
   (status       :initarg :status       :initform :new :accessor live-package-status)
   (error        :initarg :error        :initform nil  :accessor live-package-error)
   (manifest     :initarg :manifest     :initform nil  :accessor live-package-manifest)
   (fasl-dir     :initarg :fasl-dir     :initform nil  :accessor live-package-fasl-dir)
   (reload-mode  :initarg :reload-mode  :initform :hot :accessor live-package-reload-mode)
   (check-result :initarg :check-result :initform nil  :accessor live-package-check-result)
   (loaded-at    :initarg :loaded-at    :initform nil  :accessor live-package-loaded-at))
  (:documentation "Session runtime descriptor for an active, rolled-back, or failed Tier 2 live package."))

(defmethod present-object ((pkg live-package-state))
  (values 'presentation-object
          (format nil "Package ~A ~A (~(~A~))"
                  (live-package-id pkg)
                  (or (live-package-version pkg) "base")
                  (live-package-status pkg))))

(defun find-live-package (id)
  "Return the LIVE-PACKAGE-STATE for package ID in the current session, or NIL."
  (when (stringp id)
    (gethash id *live-packages*)))

(defun list-live-packages ()
  "Return a sorted list of all LIVE-PACKAGE-STATE objects tracked in this session."
  (sort (loop for v being the hash-values of *live-packages* collect v)
        #'string< :key #'live-package-id))

(defun %ensure-live-package (id)
  (or (gethash id *live-packages*)
      (setf (gethash id *live-packages*)
            (make-instance 'live-package-state :id id))))

;;; ---------------------------------------------------------------------------
;;; Pure-Data S-Expression Reader (*read-eval* NIL)
;;; ---------------------------------------------------------------------------

(defun %make-strict-readtable ()
  (let ((rt (copy-readtable nil)))
    (flet ((reject (stream ch)
             (declare (ignore stream))
             (error "Forbidden reader macro ~S in package metadata" ch)))
      (dolist (ch '(#\# #\' #\` #\,))
        (set-macro-character ch #'reject nil rt)))
    rt))

(defparameter *strict-pkg-readtable* (%make-strict-readtable))

(defun %pure-data-p (form)
  (cond
    ((or (null form) (eq form t) (keywordp form) (stringp form) (integerp form)) t)
    ((consp form)
     (loop for cell = form then (cdr cell)
           while (consp cell)
           always (%pure-data-p (car cell))
           finally (return (null cell))))
    (t nil)))

(defun %read-pure-sexp-file (path)
  (let ((scratch (make-package (format nil "GENERIX-PKG-READ-~D-~D"
                                       (sb-posix:getpid) (get-internal-real-time))
                               :use nil)))
    (import '(cl:t cl:nil) scratch)
    (unwind-protect
         (with-open-file (in path :direction :input :external-format :utf-8)
           (let ((*read-eval* nil)
                 (*readtable* *strict-pkg-readtable*)
                 (*package* scratch))
             (let ((form (read in nil :%eof%)))
               (when (eq form :%eof%)
                 (error "Empty package metadata file: ~A" path))
               (unless (eq (read in nil :%eof%) :%eof%)
                 (error "Trailing forms in package metadata file: ~A" path))
               (unless (%pure-data-p form)
                 (error "Non-pure-data form in package metadata file: ~A" path))
               form)))
      (ignore-errors (delete-package scratch)))))

(defun read-package-manifest (dir-or-file)
  "Read and minimally validate `package.sexp` from DIR-OR-FILE with *READ-EVAL* NIL."
  (let* ((p (pathname dir-or-file))
         (file (if (uiop:directory-exists-p p)
                   (merge-pathnames "package.sexp" (uiop:ensure-directory-pathname p))
                   p)))
    (unless (probe-file file)
      (error "package.sexp not found at ~A" file))
    (let ((data (%read-pure-sexp-file file)))
      (unless (and (listp data)
                   (eql (getf data :format) 1)
                   (eq (getf data :slot) :pkg)
                   (stringp (getf data :id))
                   (stringp (getf data :version))
                   (consp (getf data :systems))
                   (stringp (getf data :entry-asd)))
        (error "Invalid package.sexp manifest at ~A" file))
      data)))

;;; ---------------------------------------------------------------------------
;;; Generation-Keyed FASL Cache Path & Output Translations
;;; ---------------------------------------------------------------------------

(defun %sanitize-cache-token (s)
  (let ((out (make-string-output-stream)))
    (loop for ch across (or s "unknown") do
      (write-char (if (or (alphanumericp ch) (find ch "._-")) ch #\_) out))
    (let ((res (get-output-stream-string out)))
      (if (plusp (length res)) res "unknown"))))

(defun package-generation-key ()
  "Return a deterministic cache-partition key for the running Generix desktop core.
Changes automatically across desktop generations or SBCL upgrades so FASLs never collide."
  (let ((env-sha (uiop:getenv "LILAC_DESKTOP_TREE_SHA256"))
        (env-gen (uiop:getenv "LILAC_DESKTOP_GENERATION")))
    (cond
      ((and env-sha (>= (length env-sha) 16))
       (%sanitize-cache-token (subseq env-sha 0 (min 24 (length env-sha)))))
      ((and env-gen (plusp (length env-gen)))
       (%sanitize-cache-token env-gen))
      (generix.worker::*generation-executable*
       (let* ((dir (uiop:pathname-directory-pathname generix.worker::*generation-executable*))
              (leaf (car (last (pathname-directory dir)))))
         (%sanitize-cache-token (or leaf "image"))))
      (t "dev"))))

(defun %fasl-cache-root ()
  (cond
    (*package-fasl-cache-root*
     (uiop:ensure-directory-pathname *package-fasl-cache-root*))
    (t
     (let ((xdg (uiop:getenv "XDG_CACHE_HOME")))
       (if (and xdg (plusp (length xdg)) (char= (char xdg 0) #\/))
           (merge-pathnames "lilac/pkg-fasls/" (uiop:ensure-directory-pathname xdg))
           (merge-pathnames ".cache/lilac/pkg-fasls/" (user-homedir-pathname)))))))

(defun package-fasl-directory (pkg-id version &key (gen-key (package-generation-key))
                                                   (sbcl-version (lisp-implementation-version)))
  "Return the generation- and SBCL-keyed FASL cache directory pathname for PKG-ID VERSION."
  (let* ((root (%fasl-cache-root))
         (rel (format nil "~A/sbcl-~A/~A/~A/"
                      (%sanitize-cache-token gen-key)
                      (%sanitize-cache-token sbcl-version)
                      (%sanitize-cache-token pkg-id)
                      (%sanitize-cache-token version))))
    (merge-pathnames rel root)))

(defun %recursive-wild-pathname (dir)
  "Return a recursive `**/*.*` wildcard pathname rooted at DIR for ASDF output translations."
  (merge-pathnames (make-pathname :directory '(:relative :wild-inferiors)
                                  :name :wild :type :wild)
                   (uiop:ensure-directory-pathname dir)))

(defun %output-translation-config-for (src-dir fasl-dir)
  (let ((rules (list (list (%recursive-wild-pathname src-dir)
                           (%recursive-wild-pathname fasl-dir)))))
    (maphash (lambda (s f)
               (unless (equal s (namestring (uiop:ensure-directory-pathname src-dir)))
                 (push (list (%recursive-wild-pathname s)
                             (%recursive-wild-pathname f))
                       rules)))
             *active-output-mappings*)
    (append (list :output-translations)
            (nreverse rules)
            (list :inherit-configuration))))

(defun %register-output-mapping (src-dir fasl-dir)
  (let ((src (namestring (uiop:ensure-directory-pathname (truename src-dir))))
        (dst (namestring (uiop:ensure-directory-pathname fasl-dir))))
    (ensure-directories-exist dst)
    (setf (gethash src *active-output-mappings*) dst)
    (asdf:initialize-output-translations (%output-translation-config-for src dst))
    dst))

;;; ---------------------------------------------------------------------------
;;; Isolated Worker Precompile & Check Gate
;;; ---------------------------------------------------------------------------

(defun %worker-precompile-form-string (pkg-dir fasl-dir entry-asd systems check-fn)
  (let ((form
          `(let* ((pkg-dir (uiop:ensure-directory-pathname ,pkg-dir))
                  (fasl-dir (uiop:ensure-directory-pathname ,fasl-dir))
                  (wild (make-pathname :directory '(:relative :wild-inferiors)
                                       :name :wild :type :wild))
                  (asd-path (merge-pathnames ,entry-asd pkg-dir)))
             (ensure-directories-exist fasl-dir)
             (let ((fn (find-symbol "COMPUTE-USER-CACHE" :uiop/configuration)))
               (when (and fn (fboundp fn))
                 (ignore-errors (funcall fn))))
             (asdf:initialize-output-translations
              (list :output-translations
                    (list (merge-pathnames wild pkg-dir)
                          (merge-pathnames wild fasl-dir))
                    :inherit-configuration))
             (handler-bind ((#+sbcl sb-int:package-at-variance #-sbcl warning #'muffle-warning))
               (dolist (sys ',systems)
                 (ignore-errors (asdf:clear-system sys)))
               (asdf:load-asd asd-path)
               (dolist (sys ',systems)
                 (asdf:load-system sys :force (list sys))))
             (let ((check-res :no-check))
               ,(when check-fn
                  `(let* ((spec ,check-fn)
                          (colon (position #\: spec)))
                     (unless (and colon (plusp colon) (< (1+ colon) (length spec)))
                       (error "Invalid :check-fn ~S (expected PKG:SYM)" spec))
                     (let* ((pkg-name (string-upcase (subseq spec 0 colon)))
                            (sym-start (if (and (< (1+ colon) (length spec))
                                                (char= (char spec (1+ colon)) #\:))
                                           (+ colon 2)
                                           (1+ colon)))
                            (sym-name (string-upcase (subseq spec sym-start)))
                            (pkg (find-package pkg-name)))
                       (unless pkg
                         (error "check-fn package ~A not found after loading" pkg-name))
                       (let ((sym (find-symbol sym-name pkg)))
                         (unless (and sym (fboundp sym))
                           (error "check-fn ~A:~A is not fbound" pkg-name sym-name))
                         (setf check-res (funcall (symbol-function sym)))
                         (unless (and check-res
                                      (or (not (listp check-res))
                                          (not (member :ok check-res))
                                          (getf check-res :ok)))
                           (error "check-fn ~A returned failure: ~S" spec check-res))))))
               (list :ok t :check check-res)))))
    (with-standard-io-syntax
      (let ((*package* (find-package :cl-user))
            (*print-readably* nil)
            (*print-pretty* nil))
        (prin1-to-string form)))))

(defun %precompile-stamp-path (fasl-dir)
  (merge-pathnames ".precompiled.sexp" (uiop:ensure-directory-pathname fasl-dir)))

(defun %newest-source-mtime (pkg-dir)
  "Return the newest FILE-WRITE-DATE among .lisp and .asd files in PKG-DIR, or 0."
  (let ((newest 0)
        (root (uiop:ensure-directory-pathname pkg-dir)))
    (labels ((walk (dir)
               (dolist (f (uiop:directory-files dir))
                 (let ((ty (pathname-type f)))
                   (when (and (stringp ty)
                              (or (string-equal ty "lisp")
                                  (string-equal ty "asd")
                                  (string-equal (file-namestring f) "package.sexp")))
                     (let ((mt (or (ignore-errors (file-write-date f)) 0)))
                       (when (> mt newest) (setf newest mt))))))
               (dolist (sub (uiop:subdirectories dir))
                 (walk sub))))
      (ignore-errors (walk root)))
    newest))

(defun %fasl-files-present-p (fasl-dir)
  "Return T when FASL-DIR contains at least one compiled .fasl file."
  (let ((found nil)
        (root (uiop:ensure-directory-pathname fasl-dir)))
    (labels ((walk (dir)
               (unless found
                 (dolist (f (uiop:directory-files dir "*.fasl"))
                   (declare (ignore f))
                   (setf found t)
                   (return))
                 (unless found
                   (dolist (sub (uiop:subdirectories dir))
                     (walk sub))))))
      (when (uiop:directory-exists-p root)
        (ignore-errors (walk root))))
    found))

(defun %write-precompile-stamp (fasl-dir manifest check-detail)
  "Atomically record a generation-keyed precompile verification stamp in FASL-DIR."
  (let* ((dir (uiop:ensure-directory-pathname fasl-dir))
         (stamp (%precompile-stamp-path dir))
         (tmp (merge-pathnames (format nil ".precompiled-~D.tmp" (sb-posix:getpid)) dir))
         (payload (list :format 1
                        :gen-key (package-generation-key)
                        :sbcl (lisp-implementation-version)
                        :id (getf manifest :id)
                        :version (getf manifest :version)
                        :entry-asd (getf manifest :entry-asd)
                        :systems (getf manifest :systems)
                        :tree-sha256 (or (getf manifest :tree-sha256) "")
                        :check-detail (or check-detail ""))))
    (ensure-directories-exist dir)
    (ignore-errors
      (with-open-file (out tmp :direction :output :if-exists :supersede :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*package* (find-package :cl-user))
                (*print-readably* nil)
                (*print-pretty* nil))
            (prin1 payload out)
            (terpri out))))
      (rename-file tmp stamp)
      stamp)))

(defun live-package-precompiled-p (pkg-dir &key fasl-dir)
  "Return (values T check-detail fasl-dir manifest) when PKG-DIR already has a valid
generation- and SBCL-keyed precompile stamp and fresh FASLs in FASL-DIR; otherwise
return (values NIL NIL fasl-dir manifest)."
  (let* ((tru (uiop:ensure-directory-pathname (truename pkg-dir)))
         (manifest (read-package-manifest tru))
         (id (getf manifest :id))
         (version (getf manifest :version))
         (fdir (namestring (or fasl-dir (package-fasl-directory id version))))
         (stamp-path (%precompile-stamp-path fdir)))
    (if (not (probe-file stamp-path))
        (values nil nil fdir manifest)
        (let ((data (ignore-errors (%read-pure-sexp-file stamp-path)))
              (stamp-mtime (or (ignore-errors (file-write-date stamp-path)) 0)))
          (if (and (listp data)
                   (eql (getf data :format) 1)
                   (equal (getf data :gen-key) (package-generation-key))
                   (equal (getf data :sbcl) (lisp-implementation-version))
                   (equal (getf data :id) id)
                   (equal (getf data :version) version)
                   (equal (getf data :entry-asd) (getf manifest :entry-asd))
                   (equal (getf data :systems) (getf manifest :systems))
                   (equal (or (getf data :tree-sha256) "")
                          (or (getf manifest :tree-sha256) ""))
                   (%fasl-files-present-p fdir)
                   (>= stamp-mtime (%newest-source-mtime tru)))
              (values t (or (getf data :check-detail) ":cached") fdir manifest)
              (values nil nil fdir manifest))))))

(defun precompile-live-package (pkg-dir &key (timeout-sec *package-worker-timeout-sec*)
                                             (preload-system *package-worker-preload-system*)
                                             (memory-mb 512))
  "Precompile and self-check the sealed package at PKG-DIR inside an isolated Layer-2 worker.
Writes FASLs and a generation-keyed verification stamp into the cache and never mutates the
running compositor image. Returns (values ok-p detail fasl-dir manifest)."
  (let* ((tru (uiop:ensure-directory-pathname (truename pkg-dir)))
         (manifest (read-package-manifest tru))
         (id (getf manifest :id))
         (version (getf manifest :version))
         (entry-asd (getf manifest :entry-asd))
         (systems (getf manifest :systems))
         (check-fn (getf manifest :check-fn))
         (fasl-dir (namestring (package-fasl-directory id version)))
         (worker nil))
    (ensure-directories-exist fasl-dir)
    (let ((expr (%worker-precompile-form-string (namestring tru) fasl-dir entry-asd systems check-fn)))
      (unwind-protect
           (handler-case
               (progn
                 (setf worker (generix.worker:spawn-worker
                               (format nil "pkg-precompile-~A-~A" id version)
                               :mode :generix
                               :preload-system preload-system
                               :memory-mb memory-mb
                               :wait-p t))
                 (let ((res (generix.worker:worker-eval-sync worker expr :timeout-sec timeout-sec)))
                   (cond
                     ((null res)
                      (values nil
                              (format nil "Worker precompile timed out after ~Ds for ~A ~A"
                                      (round timeout-sec) id version)
                              fasl-dir manifest))
                     ((generix.worker:worker-eval-result-ok-p res)
                      (let ((detail (generix.worker:worker-eval-result-value-str res)))
                        (%write-precompile-stamp fasl-dir manifest detail)
                        (values t detail fasl-dir manifest)))
                     (t
                      (values nil
                              (generix.worker:worker-eval-result-value-str res)
                              fasl-dir manifest)))))
             (error (c)
               (values nil (princ-to-string c) fasl-dir manifest)))
        (when worker
          (ignore-errors (generix.worker:destroy-worker worker)))))))

;;; ---------------------------------------------------------------------------
;;; Live UI-Thread Hot-Load & Rollback
;;; ---------------------------------------------------------------------------

(defun %refresh-live-session-ui ()
  (let* ((pkg (find-package :generix.session))
         (active-sym (and pkg (find-symbol "*ACTIVE-SESSION*" pkg)))
         (session (and active-sym (boundp active-sym) (symbol-value active-sym))))
    (when session
      (let ((mark-fn (find-symbol "%MARK-ALL-NATIVE-DIRTY" pkg))
            (inv-fn (find-symbol "INVALIDATE-UI-LAYOUTS" pkg)))
        (when (and inv-fn (fboundp inv-fn))
          (ignore-errors (funcall inv-fn session)))
        (when (and mark-fn (fboundp mark-fn))
          (ignore-errors (funcall mark-fn session)))))))

(defun %notify-package-event (summary body &key (timeout-ms 4000))
  (let* ((spkg (find-package :generix.session))
         (asym (and spkg (find-symbol "*ACTIVE-SESSION*" spkg)))
         (active (and asym (boundp asym) (symbol-value asym)))
         (npkg (find-package :generix.notifications))
         (push-fn (and npkg (find-symbol "PUSH-NOTIFICATION" npkg))))
    (when (and active push-fn (fboundp push-fn))
      (ignore-errors
        (funcall push-fn :app-name "generix-packages"
                         :summary summary
                         :body body
                         :timeout-ms timeout-ms)))))

(defun hot-load-live-package (pkg-dir &key (precompile-p t)
                                           (reuse-stamp-p nil)
                                           (timeout-sec *package-worker-timeout-sec*)
                                           (preload-system *package-worker-preload-system*)
                                           (notify-p t))
  "Precompile (in an isolated worker) and live hot-load the sealed package at PKG-DIR
into the running Generix compositor without restarting or logging out.
When REUSE-STAMP-P is true and a valid generation-keyed precompile stamp already exists,
skips spawning the isolated worker and loads the cached FASLs directly.
Returns (values ok-p state-or-error)."
  (let* ((tru (uiop:ensure-directory-pathname (truename pkg-dir)))
         (manifest (read-package-manifest tru))
         (id (getf manifest :id))
         (version (getf manifest :version))
         (entry-asd (getf manifest :entry-asd))
         (systems (getf manifest :systems))
         (reload-mode (or (getf manifest :reload-mode) :hot))
         (fasl-dir (namestring (package-fasl-directory id version)))
         (check-detail nil))
    ;; Step 1: Isolated worker precompile + check-fn gate (live image untouched on failure!)
    (when precompile-p
      (multiple-value-bind (cached-p cached-detail cached-fdir)
          (if reuse-stamp-p
              (live-package-precompiled-p tru :fasl-dir fasl-dir)
              (values nil nil fasl-dir))
        (if cached-p
            (setf fasl-dir cached-fdir check-detail cached-detail)
            (multiple-value-bind (ok detail fdir)
                (precompile-live-package tru :timeout-sec timeout-sec :preload-system preload-system)
              (setf fasl-dir fdir check-detail detail)
              (unless ok
                (when notify-p
                  (%notify-package-event
                   (format nil "Package ~A ~A precompile failed" id version)
                   (or detail "Worker check failed")
                   :timeout-ms 8000))
                (return-from hot-load-live-package (values nil detail)))))))
    ;; Step 2: Respect :next-login reload mode
    (when (eq reload-mode :next-login)
      (let ((st (%ensure-live-package id)))
        (setf (live-package-version st) version
              (live-package-path st) (namestring tru)
              (live-package-manifest st) manifest
              (live-package-fasl-dir st) fasl-dir
              (live-package-reload-mode st) :next-login
              (live-package-check-result st) check-detail
              (live-package-status st) :pending-next-login
              (live-package-error st) nil
              (live-package-loaded-at st) (get-universal-time))
        (when notify-p
          (%notify-package-event
           (format nil "Package ~A ~A ready for next login" id version)
           "Precompile succeeded; activates automatically on next session start."))
        (return-from hot-load-live-package (values t st))))
    ;; Step 3: Live UI-thread load of precompiled FASLs
    (let ((st (%ensure-live-package id)))
      (handler-case
          (progn
            (%register-output-mapping tru fasl-dir)
            (let ((asd-path (merge-pathnames entry-asd tru)))
              (handler-bind ((#+sbcl sb-int:package-at-variance #-sbcl warning #'muffle-warning)
                             (#+sbcl sb-kernel:redefinition-warning #-sbcl style-warning #'muffle-warning))
                (dolist (sys systems)
                  (ignore-errors (asdf:clear-system sys)))
                (asdf:load-asd asd-path)
                (dolist (sys systems)
                  ;; When precompiled, ASDF finds fresh FASLs in fasl-dir and runs load-op immediately.
                  (asdf:load-system sys))))
            (setf (live-package-version st) version
                  (live-package-path st) (namestring tru)
                  (live-package-manifest st) manifest
                  (live-package-fasl-dir st) fasl-dir
                  (live-package-reload-mode st) reload-mode
                  (live-package-check-result st) check-detail
                  (live-package-status st) :loaded
                  (live-package-error st) nil
                  (live-package-loaded-at st) (get-universal-time))
            (%refresh-live-session-ui)
            (when notify-p
              (%notify-package-event
               (format nil "Updated ~A to ~A" id version)
               (if (eq reload-mode :reopen-windows)
                   "Loaded live; reopen existing windows to pick up layout changes."
                   "Loaded live in-session without restart.")))
            (values t st))
        (error (c)
          (let ((msg (princ-to-string c)))
            (setf (live-package-status st) :failed
                  (live-package-error st) msg)
            (when notify-p
              (%notify-package-event
               (format nil "Failed to load ~A ~A" id version)
               msg :timeout-ms 8000))
            (values nil msg)))))))

(defun rollback-live-package (id &key target-dir (precompile-p t)
                                      (timeout-sec *package-worker-timeout-sec*)
                                      (preload-system *package-worker-preload-system*)
                                      (notify-p t))
  "Roll back package ID live in the running session.
When TARGET-DIR is a sealed package directory, precompile and hot-load that version.
When TARGET-DIR is NIL or :BASE, revert a built-in app to the base generation's bundled sources
or unload an add-on plugin."
  (cond
    ((and target-dir (not (eq target-dir :base)))
     (hot-load-live-package target-dir
                            :precompile-p precompile-p
                            :timeout-sec timeout-sec
                            :preload-system preload-system
                            :notify-p notify-p))
    (t
     (let* ((st (%ensure-live-package id))
            (builtin-sys (cdr (assoc id *builtin-package-systems* :test #'string=))))
       (handler-case
           (cond
             (builtin-sys
              (let* ((base-root (or (ignore-errors
                                      (asdf:system-source-directory "generix/base"))
                                    (ignore-errors
                                      (asdf:system-source-directory :generix))))
                     (base-asd (and base-root (merge-pathnames "generix.asd" base-root)))
                     (imm-sym (and (find-package :asdf/find-system)
                                   (find-symbol "*IMMUTABLE-SYSTEMS*" :asdf/find-system)))
                     (imm-tbl (and imm-sym (boundp imm-sym)
                                   (hash-table-p (symbol-value imm-sym))
                                   (symbol-value imm-sym)))
                     (pre-sym (and (find-package :asdf/find-system)
                                   (find-symbol "*PRELOADED-SYSTEMS*" :asdf/find-system)))
                     (pre-tbl (and pre-sym (boundp pre-sym)
                                   (hash-table-p (symbol-value pre-sym))
                                   (symbol-value pre-sym)))
                     (primary-sys (asdf:primary-system-name builtin-sys))
                     (saved-primary-imm (and imm-tbl (gethash primary-sys imm-tbl)))
                     (reloaded-count 0))
                (unless (and base-asd (probe-file base-asd))
                  (error "Base generation system definition not found for ~A (~A)" id base-asd))
                (handler-bind ((#+sbcl sb-int:package-at-variance #-sbcl warning #'muffle-warning)
                               (#+sbcl sb-kernel:redefinition-warning #-sbcl style-warning #'muffle-warning))
                  ;; Dumped generix-desktop images mark all built-in LILAC systems immutable
                  ;; (including primary system "generix"). In ASDF 3.3+, keeping the primary
                  ;; system immutable causes LOAD-ASD + FIND-SYSTEM on secondary systems such
                  ;; as "generix/lispamp" to resolve a 0-child preloaded stub, so forced
                  ;; LOAD-SYSTEM loads 0 files silently. Temporarily unmark the primary system
                  ;; around reload and restore its immutability in UNWIND-PROTECT.
                  (when imm-tbl
                    (remhash builtin-sys imm-tbl)
                    (remhash primary-sys imm-tbl))
                  (when pre-tbl
                    (remhash builtin-sys pre-tbl))
                  (unwind-protect
                       (progn
                         (asdf:clear-system builtin-sys)
                         (asdf:load-asd base-asd)
                         (let* ((sys (asdf:find-system builtin-sys nil))
                                (source-files (and sys (%collect-system-source-files sys))))
                           (unless sys
                             (error "Built-in system ~A not found in ~A" builtin-sys base-asd))
                           (when (null source-files)
                             (error "Built-in system ~A resolved with 0 source files from ~A"
                                    builtin-sys base-asd))
                           ;; Route only this built-in app's source dir(s) into the
                           ;; generation-keyed FASL cache so rollback never writes into
                           ;; a read-only generation tree or triggers generix/base rebuilds.
                           (let ((base-fasl (package-fasl-directory id "base")))
                             (dolist (dir (%system-rollback-source-dirs sys source-files))
                               (%register-output-mapping dir base-fasl)))
                           (let ((before-times
                                   (mapcar (lambda (c) (cons c (%component-load-op-time c)))
                                           source-files)))
                             (asdf:load-system builtin-sys :force (list builtin-sys))
                             (setf reloaded-count
                                   (loop for (c . prev) in before-times
                                         for now = (%component-load-op-time c)
                                         count (and now (not (eql now prev))))))))
                    (when (and imm-tbl saved-primary-imm)
                      (setf (gethash primary-sys imm-tbl) saved-primary-imm))))
                (when (zerop reloaded-count)
                  (error "Rollback of ~A (~A) reloaded 0 source files from ~A"
                         id builtin-sys base-asd)))
              (setf (live-package-version st) :base
                    (live-package-path st) nil
                    (live-package-status st) :base
                    (live-package-error st) nil
                    (live-package-loaded-at st) (get-universal-time))
              (%refresh-live-session-ui)
              (when notify-p
                (%notify-package-event
                 (format nil "Rolled back ~A to base" id)
                 (format nil "Restored built-in ~A from base generation." builtin-sys)))
              (values t st))
             (t
              (ignore-errors (generix.plugins:unload-generix-plugin id))
              (setf (live-package-version st) :base
                    (live-package-path st) nil
                    (live-package-status st) :unloaded
                    (live-package-error st) nil
                    (live-package-loaded-at st) (get-universal-time))
              (%refresh-live-session-ui)
              (values t st)))
         (error (c)
           (let ((msg (princ-to-string c)))
             (setf (live-package-status st) :failed
                   (live-package-error st) msg)
             (when notify-p
               (%notify-package-event
                (format nil "Failed to roll back ~A" id)
                msg :timeout-ms 8000))
             (values nil msg))))))))

;;; ---------------------------------------------------------------------------
;;; Per-Account Ledger Reader & Startup Fail-Safe Loader
;;; ---------------------------------------------------------------------------

(defun %default-package-ledger-path (&optional (generations-root *package-generations-root*))
  (let* ((root (or generations-root
                   (uiop:getenv "LILAC_GENERATIONS_ROOT")
                   "/var/lib/lilac/generations"))
         (uid (sb-posix:getuid)))
    (format nil "~A/pkg/~~users/~D/state.sexp" (string-right-trim "/" root) uid)))

(defun read-package-ledger (&key generations-root ledger-path)
  "Read the calling account's per-account live packages `state.sexp` ledger with *READ-EVAL* NIL.
Returns (:format 1 :packages (...)) or NIL if no ledger exists yet."
  (let ((path (or ledger-path (%default-package-ledger-path generations-root))))
    (when (and path (probe-file path))
      (let ((data (%read-pure-sexp-file path)))
        (when (and (listp data) (eql (getf data :format) 1) (listp (getf data :packages)))
          data)))))

(defun plan-active-live-packages (&key generations-root ledger-path)
  "Inspect the per-account Tier 2 package ledger and partition active packages into
(values warm-list cold-list), where each element is (:id ... :version ... :path ...).
WARM-LIST entries already have a valid generation-keyed precompile stamp and can load
immediately without spawning a worker; COLD-LIST entries require isolated precompile."
  (let ((ledger (handler-case
                    (read-package-ledger :generations-root generations-root
                                         :ledger-path ledger-path)
                  (error (c)
                    (format *error-output* "~&[generix] Warning reading live package ledger: ~A~%" c)
                    nil)))
        (warm nil)
        (cold nil))
    (when ledger
      (dolist (rec (getf ledger :packages))
        (let* ((id (getf rec :id))
               (active (getf rec :active)))
          (when (and (stringp id) (stringp active))
            (let* ((entry (find active (getf rec :installed)
                                :key (lambda (v) (getf v :version)) :test #'string=))
                   (path (and entry (getf entry :path)))
                   (item (list :id id :version active :path path)))
              (if (and (stringp path) (uiop:directory-exists-p path)
                       (ignore-errors (live-package-precompiled-p path)))
                  (push item warm)
                  (push item cold)))))))
    (values (nreverse warm) (nreverse cold))))

(defun load-active-live-packages (&key generations-root ledger-path
                                       (precompile-p t)
                                       (reuse-stamp-p t)
                                       (timeout-sec *package-worker-timeout-sec*)
                                       (preload-system *package-worker-preload-system*)
                                       on-failure)
  "Fail-safe startup loader for active per-account Tier 2 live packages.
Loads every active overlay package inside a guarded HANDLER-CASE so a broken
package can NEVER abort login. When REUSE-STAMP-P is true (default), packages that
already carry a valid generation-keyed precompile stamp skip spawning workers.
Returns a list of (:id ... :version ... :ok ... :error ...) plists."
  (let ((ledger (handler-case
                    (read-package-ledger :generations-root generations-root
                                         :ledger-path ledger-path)
                  (error (c)
                    (format *error-output* "~&[generix] Warning reading live package ledger: ~A~%" c)
                    nil)))
        (results nil))
    (when ledger
      (dolist (rec (getf ledger :packages))
        (let* ((id (getf rec :id))
               (active (getf rec :active)))
          (when (and (stringp id) (stringp active))
            (let* ((entry (find active (getf rec :installed)
                                :key (lambda (v) (getf v :version)) :test #'string=))
                   (path (and entry (getf entry :path))))
              (handler-case
                  (progn
                    (unless (and (stringp path) (uiop:directory-exists-p path))
                      (error "Active package directory missing: ~A" path))
                    (multiple-value-bind (ok detail)
                        (hot-load-live-package path
                                               :precompile-p precompile-p
                                               :reuse-stamp-p reuse-stamp-p
                                               :timeout-sec timeout-sec
                                               :preload-system preload-system
                                               :notify-p nil)
                      (if ok
                          (push (list :id id :version active :ok t) results)
                          (error "~A" detail))))
                (error (c)
                  (let ((msg (princ-to-string c))
                        (st (%ensure-live-package id)))
                    (setf (live-package-version st) active
                          (live-package-path st) path
                          (live-package-status st) :failed
                          (live-package-error st) msg)
                    (format *error-output*
                            "~&[generix] Live package ~A ~A failed on startup (falling back to base): ~A~%"
                            id active msg)
                    (%notify-package-event
                     (format nil "Live package ~A ~A skipped" id active)
                     (format nil "Fell back to base generation: ~A" msg)
                     :timeout-ms 10000)
                    (when on-failure
                      (ignore-errors (funcall on-failure id active msg)))
                    (push (list :id id :version active :ok nil :error msg) results)))))))))
    (nreverse results)))
