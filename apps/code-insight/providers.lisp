;;;; Pluggable Truth Providers for Generix Code Insight:
;;;;   1. :local-git   -- Local git repo + pure-CL Lisp/ASDF/C/Python scanner
;;;;   2. Live SBCL    -- Direct sb-mop / sb-introspect / ASDF live-vs-disk probe
;;;;   3. :code-search -- Remote Forgejo + Zoekt REST gateway (https://code.watson.lan)

(in-package #:generix.code-insight)

;;; ---------------------------------------------------------------------------
;;; 1. Pluggable Provider Registry
;;; ---------------------------------------------------------------------------

(defvar *insight-providers* (make-hash-table :test #'eq)
  "Registry mapping provider keyword IDs (:local-git, :code-search, ...) to plists
(:id :label :description :builder-fn).")

(defun register-insight-provider (id label builder-fn &key (description ""))
  "Register or replace a pluggable Code Insight data provider under keyword ID.
BUILDER-FN receives (TARGET &key MAX-MODULES LIVE-SBCL-P) and returns an INSIGHT-GRAPH."
  (check-type id keyword)
  (check-type label string)
  (check-type builder-fn (or function symbol))
  (setf (gethash id *insight-providers*)
        (list :id id :label label :description description :builder-fn builder-fn))
  id)

(defun find-insight-provider (id)
  "Look up a registered Code Insight provider plist by keyword ID."
  (gethash id *insight-providers*))

(defun list-insight-providers ()
  "Return the list of registered Code Insight provider plists."
  (let ((res nil))
    (maphash (lambda (k v) (declare (ignore k)) (push v res)) *insight-providers*)
    (sort res #'string< :key (lambda (p) (symbol-name (getf p :id))))))

(defun build-insight-graph (target &key (provider :local-git) (max-modules 160) (live-sbcl-p t))
  "Build, analyze, and lay out an INSIGHT-GRAPH for TARGET using PROVIDER.
When LIVE-SBCL-P is true, overlays real live SBCL package/ASDF/drift introspection."
  (let ((spec (find-insight-provider provider)))
    (unless spec
      (error "Unknown Code Insight provider: ~S" provider))
    (let ((graph (funcall (getf spec :builder-fn) target :max-modules max-modules)))
      (when graph
        (when live-sbcl-p
          (annotate-graph-from-live-sbcl graph))
        (analyze-graph-metrics graph)
        (compute-architecture-layout graph :show-tests-p t))
      graph)))

;;; ---------------------------------------------------------------------------
;;; 2. String & File Scanning Helpers (Zero External Dependencies)
;;; ---------------------------------------------------------------------------

(defun %trim (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) (or s "")))

(defun %split-lines (s)
  (when (and (stringp s) (plusp (length s)))
    (let ((out nil) (start 0) (len (length s)))
      (loop for pos = (position #\Newline s :start start) do
        (let ((end (or pos len)))
          (when (and (> end start) (char= (char s (1- end)) #\Return))
            (decf end))
          (push (subseq s start end) out))
        (if pos (setf start (1+ pos)) (return)))
      (nreverse out))))

(defun %path-basename (rel)
  (let ((pos (position #\/ rel :from-end t)))
    (if pos (subseq rel (1+ pos)) rel)))

(defun %path-ext (rel)
  (let* ((base (%path-basename rel))
         (dot (position #\. base :from-end t)))
    (if (and dot (plusp dot)) (string-downcase (subseq base dot)) "")))

(defun %path-stem (rel)
  (let* ((base (%path-basename rel))
         (dot (position #\. base :from-end t)))
    (if (and dot (plusp dot)) (subseq base 0 dot) base)))

(defun %run-cmd (argv &key directory)
  (handler-case
      (multiple-value-bind (out err code)
          (uiop:run-program argv
                            :directory directory
                            :output :string
                            :error-output :string
                            :ignore-error-status t)
        (declare (ignore err))
        (if (zerop code) out ""))
    (error () "")))

(defun %run-git (root &rest args)
  (%run-cmd (list* "git" "-C" (namestring root) args)))

(defun %read-file-text (pathname &optional (max-bytes 262144))
  (handler-case
      (with-open-file (in pathname :direction :input :external-format :utf-8)
        (let* ((len (min max-bytes (or (ignore-errors (file-length in)) max-bytes)))
               (buf (make-string len))
               (n (read-sequence buf in)))
          (if (< n len) (subseq buf 0 n) buf)))
    (error () "")))

(defun %count-lines (text)
  (if (zerop (length text))
      0
      (1+ (count #\Newline text))))

;;; ---------------------------------------------------------------------------
;;; 3. Pure-CL Lisp / ASDF / C / Python Form & Dependency Extractor
;;; ---------------------------------------------------------------------------

(defparameter *%lisp-form-heads*
  '(("(defun " . :defun)
    ("(defmethod " . :defmethod)
    ("(defgeneric " . :defgeneric)
    ("(defclass " . :defclass)
    ("(defstruct " . :defstruct)
    ("(defmacro " . :defmacro)
    ("(defvar " . :defvar)
    ("(defparameter " . :defparameter)
    ("(define-command " . :command)
    ("(define-setting " . :setting)
    ("(define-application " . :app)
    ("(define-workbench-mode " . :mode)
    ("(define-generix-plugin " . :plugin)))

(defun %read-token-after (line start)
  (let* ((len (length line))
         (i start))
    (loop while (and (< i len) (member (char line i) '(#\Space #\Tab #\# #\: #\' #\"))) do (incf i))
    (when (and (< i len) (char= (char line i) #\())
      ;; Handle (setf name) or (struct-name (:option ...))
      (incf i)
      (loop while (and (< i len) (member (char line i) '(#\Space #\Tab))) do (incf i))
      (when (and (<= (+ i 5) len) (string-equal "setf " (subseq line i (+ i 5))))
        (incf i 5)
        (loop while (and (< i len) (member (char line i) '(#\Space #\Tab))) do (incf i))))
    (let ((j i))
      (loop while (and (< j len)
                       (not (member (char line j) '(#\Space #\Tab #\( #\) #\" #\; #\Return))))
            do (incf j))
      (if (> j i) (subseq line i j) ""))))

(defun %extract-lisp-info (text)
  "Extract (VALUES PACKAGE-NAME DOC TOTAL-FORMS SYMBOLS CLASS-COUNT METHOD-COUNT PKG-REFS)."
  (let ((pkg "")
        (doc-lines nil)
        (in-header t)
        (total-forms 0)
        (symbols nil)
        (classes 0)
        (methods 0)
        (pkg-refs (make-hash-table :test #'equal))
        (line-no 0))
    (dolist (line (%split-lines text))
      (incf line-no)
      (let ((trimmed (%trim line)))
        ;; Leading ;; or ;;; comments before first top-level form as deterministic header doc
        (cond
          ((and in-header (<= line-no 35) (uiop:string-prefix-p ";;" trimmed))
           (let ((clean (string-trim '(#\; #\Space #\Tab #\- #\=) trimmed)))
             (when (and (> (length clean) 3) (< (length doc-lines) 2))
               (push clean doc-lines))))
          ((and in-header (plusp (length trimmed)) (char= (char trimmed 0) #\())
           (setf in-header nil)))
        ;; Package declaration
        (when (zerop (length pkg))
          (cond
            ((uiop:string-prefix-p "(in-package " (string-downcase trimmed))
             (setf pkg (string-downcase (string-left-trim "#:'\"" (%read-token-after trimmed 12)))))
            ((uiop:string-prefix-p "(defpackage " (string-downcase trimmed))
             (setf pkg (string-downcase (string-left-trim "#:'\"" (%read-token-after trimmed 12)))))))
        ;; Top-level definitions
        (when (and (plusp (length line)) (char= (char line 0) #\())
          (let ((low (string-downcase line)))
            (dolist (pair *%lisp-form-heads*)
              (when (uiop:string-prefix-p (car pair) low)
                (let ((name (%read-token-after line (length (car pair))))
                      (kind (cdr pair)))
                  (when (plusp (length name))
                    (incf total-forms)
                    (when (member kind '(:defclass :defstruct)) (incf classes))
                    (when (eq kind :defmethod) (incf methods))
                    (when (< (length symbols) 32)
                      (push (make-insight-symbol :kind kind :name name :line line-no) symbols))))
                (return)))))
        ;; Cross-package references (pkg:sym or pkg::sym)
        (unless (uiop:string-prefix-p ";" trimmed)
          (let ((len (length line)) (pos 0))
            (loop for cpos = (position #\: line :start pos)
                  while cpos do
                    (when (and (> cpos 2) (< (1+ cpos) len)
                               (not (char= (char line (1- cpos)) #\#))
                               (not (char= (char line (1- cpos)) #\Space)))
                      (let ((s (1- cpos)))
                        (loop while (and (>= s 0)
                                         (let ((ch (char line s)))
                                           (or (alphanumericp ch) (char= ch #\.) (char= ch #\-))))
                              do (decf s))
                        (incf s)
                        (when (>= (- cpos s) 3)
                          (let ((cand (string-downcase (subseq line s cpos))))
                            (when (or (uiop:string-prefix-p "generix." cand)
                                      (uiop:string-prefix-p "glisp" cand)
                                      (uiop:string-prefix-p "chroma" cand)
                                      (uiop:string-prefix-p "cl-side2" cand)
                                      (uiop:string-prefix-p "cl-lblm" cand)
                                      (uiop:string-prefix-p "lilac" cand)
                                      (uiop:string-prefix-p "herbarium" cand))
                              (unless (string= cand pkg)
                                (setf (gethash cand pkg-refs) t)))))))
                    (setf pos (1+ cpos)))))))
    (let ((refs nil)
          (doc (if doc-lines
                   (let ((joined (format nil "~{~A~^ ~}" (nreverse doc-lines))))
                     (if (> (length joined) 180) (subseq joined 0 180) joined))
                   "")))
      (maphash (lambda (k v) (declare (ignore v)) (push k refs)) pkg-refs)
      (values pkg doc total-forms (nreverse symbols) classes methods refs))))

(defun %extract-generic-info (text ext)
  "Lightweight symbol/doc/ref extractor for C/H/Python/JS files."
  (let ((symbols nil) (total-forms 0) (refs nil) (doc "") (classes 0) (line-no 0))
    (dolist (line (%split-lines text))
      (incf line-no)
      (let ((tr (%trim line)))
        (when (and (zerop (length doc)) (<= line-no 15))
          (cond
            ((and (string= ext ".py") (uiop:string-prefix-p "\"\"\"" tr))
             (setf doc (string-trim '(#\" #\Space) tr)))
            ((and (member ext '(".c" ".h") :test #'string=) (uiop:string-prefix-p "/*" tr))
             (setf doc (string-trim '(#\/ #\* #\Space) tr)))))
        (cond
          ((string= ext ".py")
           (cond
             ((uiop:string-prefix-p "def " line)
              (incf total-forms)
              (when (< (length symbols) 24)
                (push (make-insight-symbol :kind :def :name (%read-token-after line 4) :line line-no) symbols)))
             ((uiop:string-prefix-p "class " line)
              (incf total-forms)
              (incf classes)
              (when (< (length symbols) 24)
                (push (make-insight-symbol :kind :class :name (%read-token-after line 6) :line line-no) symbols)))
             ((or (uiop:string-prefix-p "from " tr) (uiop:string-prefix-p "import " tr))
              (let ((tok (%read-token-after tr (if (uiop:string-prefix-p "from " tr) 5 7))))
                (when (plusp (length tok))
                  (let ((dot (position #\. tok :from-end t)))
                    (pushnew (if dot (subseq tok (1+ dot)) tok) refs :test #'string=)))))))
          ((member ext '(".c" ".h") :test #'string=)
           (when (uiop:string-prefix-p "#include \"" tr)
             (let ((end (position #\" tr :start 10)))
               (when end (pushnew (subseq tr 10 end) refs :test #'string=))))))))
    (values "" (if (> (length doc) 180) (subseq doc 0 180) doc)
            total-forms (nreverse symbols) classes 0 refs)))

(defun %parse-asd-edges (root)
  "Parse top-level .asd files in ROOT for (:file ... :depends-on ...) and :serial t chains.
Returns alist of (SRC-STEM . DST-STEM)."
  (let ((edges nil))
    (dolist (asd (ignore-errors (directory (merge-pathnames "*.asd" (uiop:ensure-directory-pathname root)))))
      (let* ((text (%read-file-text asd 131072))
             (serial-p (not (null (search ":serial t" (string-downcase text)))))
             (ordered nil))
        (dolist (line (%split-lines text))
          (let ((fpos (search "(:file \"" line)))
            (when fpos
              (let* ((s1 (+ fpos 8))
                     (e1 (position #\" line :start s1))
                     (fname (and e1 (subseq line s1 e1))))
                (when fname
                  (push fname ordered)
                  (let ((dpos (search ":depends-on (" line :start2 (1+ e1))))
                    (when dpos
                      (let ((dend (position #\) line :start (+ dpos 13))))
                        (when dend
                          (let ((dstr (subseq line (+ dpos 13) dend))
                                (p 0))
                            (loop for q1 = (position #\" dstr :start p)
                                  while q1 do
                                    (let ((q2 (position #\" dstr :start (1+ q1))))
                                      (unless q2 (return))
                                      (push (cons fname (subseq dstr (1+ q1) q2)) edges)
                                      (setf p (1+ q2))))))))))))))
        (when serial-p
          (let ((seq (nreverse ordered)))
            (loop for a in seq for b in (cdr seq) do
              (push (cons b a) edges))))))
    edges))

;;; ---------------------------------------------------------------------------
;;; 4. Subsystem Classification & Git History Extraction
;;; ---------------------------------------------------------------------------

(defparameter *%generix-core-stems*
  '("package" "local-listener" "json" "mcp-core" "async-jobs" "hostd-client"
    "brightness" "protocol" "world" "sound" "motion" "isolation" "hal-abi"
    "backend-fb" "tier1" "worker"))

(defparameter *%generix-render-stems*
  '("canvas" "patch-geometry" "icons" "image-codec" "theme" "shader"
    "shader-hal" "gpu-ui" "overview" "litho-overlays"))

(defparameter *%generix-ui-stems*
  '("windows" "ui-core" "ui-widgets" "ui-rich-text" "ui-secret" "ui-primitives"
    "ui-diff" "ui-transient" "ui-shader-view" "apps" "editor" "editor-view"
    "lisp-structural" "syntax-engine" "lisp-intel" "lsp-client" "shell"
    "terminal" "palette" "settings" "games"))

(defun %classify-module (repo-id rel ext)
  "Return (VALUES SUBSYSTEM-ID SUBSYSTEM-NAME ROLE HANDBOOK-TOPIC)."
  (let ((stem (%path-stem rel)))
    (cond
      ((or (string-equal repo-id "generix")
           (uiop:string-prefix-p "generix-" (string-downcase repo-id)))
       (cond
         ((uiop:string-prefix-p "c/" rel)
          (values "c-hal" "C11 HAL & Shims" :hal "core-architecture"))
         ((uiop:string-prefix-p "tests/" rel)
          (values "tests" "Test Suites" :test ""))
         ((uiop:string-prefix-p "apps/workbench/" rel)
          (values "workbench" "Super-Workbench" :app "workbench"))
         ((uiop:string-prefix-p "apps/code-insight/" rel)
          (values "code-insight" "Code Insight" :studio "code-insight"))
         ((uiop:string-prefix-p "apps/side2/" rel)
          (values "side2" "SIDE2 Desk & Bridge" :app "side2"))
         ((or (uiop:string-prefix-p "apps/chroma/" rel)
              (uiop:string-prefix-p "apps/gbc-studio/" rel))
          (values "chroma-gbc" "CHROMA & GBC Studio" :studio "chroma"))
         ((or (uiop:string-prefix-p "apps/conductor/" rel)
              (uiop:string-prefix-p "apps/afterimage/" rel))
          (values "visual-prog" "Conductor & Afterimage" :studio "conductor"))
         ((uiop:string-prefix-p "apps/" rel)
          (let* ((rest (subseq rel 5))
                 (slash (position #\/ rest))
                 (app (if slash (subseq rest 0 slash) rest)))
            (cond
              ((member app '("smallweb" "lispamp" "garden" "mahjong" "screensaver"
                             "image-studio" "diffusion-studio") :test #'string=)
               (values "creative-apps" "Media & Creative Apps" :app ""))
              ((member app '("epoch" "handbook" "git-workbench" "merge-train"
                             "microbench" "model-lab" "agentic" "agent-bus"
                             "ai-quota" "llm-chat") :test #'string=)
               (values "dev-ai-apps" "Dev, AI & Agent Apps" :app ""))
              (t (values "system-apps" "System & Utility Apps" :app "")))))
         ((member stem *%generix-core-stems* :test #'string=)
          (values "core-kernel" "Core Kernel & Protocols" :core "core-architecture"))
         ((member stem *%generix-render-stems* :test #'string=)
          (values "rendering" "Rendering & GPU UI" :core "gpu-ui"))
         ((member stem *%generix-ui-stems* :test #'string=)
          (values "ui-editor" "UI Toolkit & Editor" :core "core-architecture"))
         (t
          (values "session-shell" "Session & Shell Chrome" :core "core-architecture"))))
      ((uiop:string-prefix-p "tests/" rel)
       (values "tests" "Test Suites" :test ""))
      ((member ext '(".c" ".h") :test #'string=)
       (values "native-c" "Native C Modules" :hal ""))
      (t
       (let* ((slash (position #\/ rel))
              (top (if slash (subseq rel 0 slash) "root")))
         (values (string-downcase top)
                 (if (string= top "root") "Root Modules" (string-capitalize (substitute #\Space #\- top)))
                 (if (member top '("lisp" "core" "src") :test #'string-equal) :core :app)
                 ""))))))

(defun %collect-git-history (root)
  "Return (VALUES BRANCH HEAD-SHA RECENT-COMMITS FILE-COMMITS-HT C7-HT C30-HT)."
  (let ((branch (%trim (%run-git root "rev-parse" "--abbrev-ref" "HEAD")))
        (head (%trim (%run-git root "rev-parse" "--short" "HEAD")))
        (log-out (%run-git root "log" "-n" "50" "--name-only" "--format=@@@%h|%ar|%s"))
        (c7-out (%run-git root "log" "--since=7 days ago" "--name-only" "--format="))
        (c30-out (%run-git root "log" "--since=30 days ago" "--name-only" "--format="))
        (recent nil)
        (cur nil)
        (fcommits (make-hash-table :test #'equal))
        (c7 (make-hash-table :test #'equal))
        (c30 (make-hash-table :test #'equal)))
    (dolist (line (%split-lines log-out))
      (cond
        ((uiop:string-prefix-p "@@@" line)
         (let* ((rest (subseq line 3))
                (p1 (position #\| rest))
                (p2 (and p1 (position #\| rest :start (1+ p1)))))
           (when (and p1 p2)
             (let ((c (make-insight-commit
                       :hash (subseq rest 0 p1)
                       :age (subseq rest (1+ p1) p2)
                       :subject (let ((s (subseq rest (1+ p2))))
                                  (if (> (length s) 84) (subseq s 0 84) s)))))
               (setf cur c)
               (push c recent)))))
        ((and cur (plusp (length (%trim line))))
         (let ((fn (%trim line)))
           (push fn (insight-commit-files cur))
           (when (< (length (gethash fn fcommits)) 3)
             (push cur (gethash fn fcommits)))))))
    (dolist (c recent)
      (setf (insight-commit-files c) (nreverse (insight-commit-files c))))
    (dolist (line (%split-lines c7-out))
      (let ((fn (%trim line)))
        (when (plusp (length fn))
          (incf (gethash fn c7 0)))))
    (dolist (line (%split-lines c30-out))
      (let ((fn (%trim line)))
        (when (plusp (length fn))
          (incf (gethash fn c30 0)))))
    (values (if (plusp (length branch)) branch "main")
            head
            (nreverse recent)
            fcommits c7 c30)))

;;; ---------------------------------------------------------------------------
;;; 5. Provider 1: Local On-Disk Git + Pure-CL Scanner (:local-git)
;;; ---------------------------------------------------------------------------

(defparameter *%tracked-code-exts* '(".lisp" ".c" ".h" ".py" ".js"))

(defun %walk-local-files (root &optional (limit 400))
  "Fallback directory walk when ROOT is not a git repo."
  (let ((root-dir (uiop:ensure-directory-pathname root))
        (root-len (length (namestring (uiop:ensure-directory-pathname root))))
        (out nil))
    (labels ((visit (dir depth)
               (when (and (<= depth 4) (< (length out) limit))
                 (dolist (p (ignore-errors (uiop:directory-files dir)))
                   (let* ((ns (namestring p))
                          (rel (if (> (length ns) root-len) (subseq ns root-len) (file-namestring p))))
                     (when (member (%path-ext rel) *%tracked-code-exts* :test #'string=)
                       (push rel out))))
                 (dolist (sub (ignore-errors (uiop:subdirectories dir)))
                   (let ((name (car (last (pathname-directory sub)))))
                     (unless (member name '(".git" "build" ".cache" "node_modules" "__pycache__") :test #'string=)
                       (visit sub (1+ depth))))))))
      (visit root-dir 0))
    (nreverse out)))

(defun %build-local-git-graph (target &key (max-modules 160))
  "Build an INSIGHT-GRAPH by scanning local repository directory TARGET."
  (let* ((dir (uiop:ensure-directory-pathname (or target (uiop:getcwd))))
         (root (or (ignore-errors (truename dir)) dir))
         (repo-id (or (car (last (pathname-directory root))) "repo"))
         (ls-out (%run-git root "ls-files"))
         (raw-files (if (plusp (length ls-out))
                        (%split-lines ls-out)
                        (%walk-local-files root 400))))
    (multiple-value-bind (branch head recent-commits fcommits c7-ht c30-ht)
        (%collect-git-history root)
      ;; Filter & prioritize code files
      (let ((cands nil))
        (dolist (rel raw-files)
          (let ((ext (%path-ext rel)))
            (when (member ext *%tracked-code-exts* :test #'string=)
              (let* ((full (merge-pathnames rel root))
                     (size (or (ignore-errors (with-open-file (s full :element-type '(unsigned-byte 8))
                                                (file-length s)))
                               0)))
                (when (>= size 120)
                  (push (list rel full ext size (gethash rel c7-ht 0)) cands))))))
        ;; Keep core/priority files first, plus top remaining and representative tests
        (let* ((non-tests (remove-if (lambda (x) (uiop:string-prefix-p "tests/" (first x))) cands))
               (tests (remove-if-not (lambda (x) (uiop:string-prefix-p "tests/" (first x))) cands))
               (sorted-tests (sort (copy-list tests) #'>
                                   :key (lambda (x) (+ (* (fifth x) 5000) (fourth x)))))
               (keep-tests (subseq sorted-tests 0 (min 12 (length sorted-tests))))
               (priority (remove-if-not
                          (lambda (x)
                            (let ((r (first x)))
                              (or (uiop:string-prefix-p "lisp/" r)
                                  (uiop:string-prefix-p "c/" r)
                                  (uiop:string-prefix-p "apps/workbench/" r)
                                  (uiop:string-prefix-p "apps/code-insight/" r)
                                  (uiop:string-prefix-p "apps/side2/" r)
                                  (uiop:string-prefix-p "apps/conductor/" r)
                                  (uiop:string-prefix-p "apps/afterimage/" r))))
                          non-tests))
               (others (sort (set-difference non-tests priority :test #'eq) #'>
                             :key (lambda (x) (+ (* (fifth x) 8000) (fourth x)))))
               (budget (max 16 (- max-modules (length keep-tests) (length priority))))
               (selected (append priority
                                 (subseq others 0 (min budget (length others)))
                                 keep-tests))
               (modules nil)
               (pkg-to-files (make-hash-table :test #'equal))
               (stem-to-id (make-hash-table :test #'equal))
               (file-refs (make-hash-table :test #'equal))
               (edges nil)
               (edge-seen (make-hash-table :test #'equal)))
          (dolist (item selected)
            (destructuring-bind (rel full ext size c7) item
              (let ((text (%read-file-text full)))
                (multiple-value-bind (pkg doc total-forms syms classes methods refs)
                    (if (string= ext ".lisp")
                        (%extract-lisp-info text)
                        (%extract-generic-info text ext))
                  (multiple-value-bind (sub-id sub-name role hb)
                      (%classify-module repo-id rel ext)
                    (let ((m (make-insight-module
                              :id rel
                              :name (%path-basename rel)
                              :stem (%path-stem rel)
                              :ext ext
                              :subsystem sub-id
                              :subsystem-name sub-name
                              :role role
                              :package-name pkg
                              :loc (%count-lines text)
                              :bytes size
                              :form-count total-forms
                              :class-count classes
                              :method-count methods
                              :symbols syms
                              :doc doc
                              :commits-7d c7
                              :commits-30d (gethash rel c30-ht 0)
                              :recent-commits (nreverse (copy-list (gethash rel fcommits)))
                              :handbook-topic hb)))
                      (push m modules)
                      (setf (gethash (%path-stem rel) stem-to-id) rel)
                      (when (plusp (length pkg))
                        (push rel (gethash pkg pkg-to-files)))
                      (setf (gethash rel file-refs) refs)))))))
          ;; Resolve package primary files
          (let ((pkg-primary (make-hash-table :test #'equal)))
            (maphash (lambda (pkg flist)
                       (let* ((dot (position #\. pkg :from-end t))
                              (suf (if dot (subseq pkg (1+ dot)) pkg))
                              (best (or (find suf flist :key #'%path-stem :test #'string-equal)
                                        (first flist))))
                         (setf (gethash pkg pkg-primary) best)))
                     pkg-to-files)
            (flet ((add-edge (s tt kind)
                     (when (and s tt (not (string= s tt)))
                       (let ((k (cons s tt)))
                         (unless (gethash k edge-seen)
                           (setf (gethash k edge-seen) t)
                           (push (make-insight-edge :source s :target tt :kind kind) edges))))))
              ;; 1. ASD edges
              (dolist (pair (%parse-asd-edges root))
                (add-edge (gethash (car pair) stem-to-id)
                          (gethash (cdr pair) stem-to-id)
                          :asd))
              ;; 2. Package / import / include edges
              (maphash (lambda (src refs)
                         (dolist (r refs)
                           (let ((dst (or (gethash r pkg-primary)
                                          (gethash (%path-stem r) stem-to-id))))
                             (when dst (add-edge src dst :pkg-ref)))))
                       file-refs)))
          (make-insight-graph
           :repo-id repo-id
           :repo-root (namestring root)
           :provider-id :local-git
           :branch branch
           :head-sha head
           :modules (nreverse modules)
           :edges (nreverse edges)
           :recent-commits (subseq recent-commits 0 (min 18 (length recent-commits)))
           :built-at (get-universal-time)))))))

(register-insight-provider :local-git "Local Git" #'%build-local-git-graph
                           :description "Local on-disk git history, churn, ASDF & Lisp/C/Python parser.")

;;; ---------------------------------------------------------------------------
;;; 6. Live SBCL Image Introspection Overlay (sb-mop + sb-introspect + ASDF)
;;; ---------------------------------------------------------------------------

(defun %module-truename-str (graph m)
  (when (plusp (length (insight-graph-repo-root graph)))
    (ignore-errors
      (namestring (truename (merge-pathnames (insight-module-id m)
                                             (uiop:ensure-directory-pathname (insight-graph-repo-root graph))))))))

(defun annotate-graph-from-live-sbcl (graph)
  "Introspect the live SBCL image (loaded packages, ASDF systems, sb-introspect
definition timestamps, and live CLOS classes/generics) and annotate GRAPH's Lisp
modules with :loaded, :redefined (disk newer than compiled image), or :disk."
  (when (null graph) (return-from annotate-graph-from-live-sbcl nil))
  (let ((find-src-fn (and (find-package "SB-INTROSPECT")
                          (find-symbol "FIND-DEFINITION-SOURCE" "SB-INTROSPECT")))
        (src-path-fn (and (find-package "SB-INTROSPECT")
                          (find-symbol "DEFINITION-SOURCE-PATHNAME" "SB-INTROSPECT")))
        (src-time-fn (and (find-package "SB-INTROSPECT")
                          (find-symbol "DEFINITION-SOURCE-FILE-WRITE-DATE" "SB-INTROSPECT"))))
    (dolist (m (insight-graph-modules graph))
      (when (string-equal (insight-module-ext m) ".lisp")
        (ignore-errors
          (let* ((pkg-name (insight-module-package-name m))
                 (pkg (and (plusp (length pkg-name))
                           (find-package (string-upcase pkg-name)))))
            (if (null pkg)
                (setf (insight-module-live-state m) :disk
                      (insight-module-live-details m) "Package not loaded in current SBCL image.")
                (let ((live-fns 0)
                      (live-classes 0)
                      (live-generics 0)
                      (matched-file-p nil)
                      (stale-in-image-p nil)
                      (mod-path (%module-truename-str graph m))
                      (disk-mtime nil))
                  (when mod-path
                    (setf disk-mtime (ignore-errors (file-write-date mod-path))))
                  ;; Sample symbols belonging to this module (bounded for fast O(1) per-module probe)
                  (dolist (sym-rec (insight-module-symbols m))
                    (let* ((sname (string-upcase (insight-symbol-name sym-rec)))
                           (sym (find-symbol sname pkg)))
                      (when sym
                        (when (fboundp sym)
                          (incf live-fns)
                          (when (typep (symbol-function sym) 'generic-function)
                            (incf live-generics))
                          (when (and find-src-fn src-path-fn (fboundp find-src-fn))
                            (let* ((dsrc (ignore-errors (funcall find-src-fn (symbol-function sym))))
                                   (dpath (and dsrc (ignore-errors (funcall src-path-fn dsrc))))
                                   (dtime (and dsrc src-time-fn (ignore-errors (funcall src-time-fn dsrc)))))
                              (when (and dpath mod-path
                                         (string-equal (file-namestring dpath) (insight-module-name m)))
                                (setf matched-file-p t)
                                (when (and disk-mtime dtime (> disk-mtime (+ dtime 2)))
                                  (setf stale-in-image-p t))))))
                        (when (find-class sym nil)
                          (incf live-classes)))))
                  (cond
                    ((and matched-file-p stale-in-image-p)
                     (setf (insight-module-live-state m) :redefined
                           (insight-module-live-details m)
                           (format nil "Live SBCL image differs from disk (~D fns, ~D classes, ~D generics)."
                                   live-fns live-classes live-generics)))
                    ((or matched-file-p (plusp live-fns) (plusp live-classes))
                     (setf (insight-module-live-state m) :loaded
                           (insight-module-live-details m)
                           (format nil "Loaded in SBCL :~A (~D fns, ~D classes, ~D generics)."
                                   pkg-name live-fns live-classes live-generics)))
                    (t
                     (setf (insight-module-live-state m) :disk
                           (insight-module-live-details m)
                           (format nil "Package :~A exists, module forms not bound." pkg-name)))))))))))
  graph)

;;; ---------------------------------------------------------------------------
;;; 7. Provider 2: Remote Pluggable `code-search` Gateway (:code-search)
;;; ---------------------------------------------------------------------------

(defvar *code-search-http-get-fn* nil
  "Optional test/override hook (URL) -> JSON-STRING for the :code-search provider.
When NIL, invokes curl with the pinned watson.lan Caddy CA if present.")

(defun code-search-base-url ()
  "Return the active base URL for the remote code-search REST/MCP gateway."
  (let ((env (uiop:getenv "CODE_SEARCH_URL"))
        (cfg (ignore-errors (setting-value :code-insight-code-search-url))))
    (string-right-trim "/" (or (and env (plusp (length env)) env)
                               (and (stringp cfg) (plusp (length cfg)) cfg)
                               "https://code.watson.lan"))))

(defun %watson-ca-cert-path ()
  (dolist (p '("/etc/lilac/watson-lan-caddy-ca.crt"
               "~/.config/lilac/watson-lan-caddy-ca.crt"))
    (let ((expanded (if (uiop:string-prefix-p "~/" p)
                        (namestring (merge-pathnames (subseq p 2) (user-homedir-pathname)))
                        p)))
      (when (probe-file expanded)
        (return-from %watson-ca-cert-path expanded))))
  nil)

(defun %url-encode-param (s)
  (with-output-to-string (out)
    (loop for ch across (or s "") do
      (if (or (alphanumericp ch) (member ch '(#\- #\_ #\. #\~ #\/)))
          (write-char ch out)
          (format out "%~2,'0X" (char-code ch))))))

(defun %code-search-get-json (path-and-query)
  (let* ((url (concatenate 'string (code-search-base-url) path-and-query))
         (raw (if *code-search-http-get-fn*
                  (funcall *code-search-http-get-fn* url)
                  (let ((ca (%watson-ca-cert-path)))
                    (%run-cmd (append (list "curl" "-fsS" "--max-time" "6")
                                      (when ca (list "--cacert" ca))
                                      (list url)))))))
    (when (and (stringp raw) (plusp (length raw)))
      (ignore-errors (generix.json:parse-json raw)))))

(defun %jget (obj key &optional default)
  (if (hash-table-p obj)
      (multiple-value-bind (v ok) (gethash key obj)
        (if ok v default))
      default))

(defun list-code-search-repos ()
  "Query the remote code-search gateway (/api/repos) and return a list of repo name strings."
  (let ((parsed (%code-search-get-json "/api/repos")))
    (when parsed
      (let ((repos (or (%jget parsed "repos") (and (vectorp parsed) parsed))))
        (when (or (vectorp repos) (listp repos))
          (loop for item in (coerce repos 'list)
                for name = (if (stringp item) item (%jget item "name"))
                when (and (stringp name) (plusp (length name)))
                  collect name))))))

(defun %build-code-search-graph (repo-name &key (max-modules 120))
  "Build an INSIGHT-GRAPH for remote repository REPO-NAME via code-search /api/tree & /api/forms."
  (let* ((target (or repo-name "cl-LILAC/generix"))
         (tree-json (%code-search-get-json
                     (format nil "/api/tree?repo=~A&limit=~D"
                             (%url-encode-param target) (* max-modules 2))))
         (entries (and tree-json (or (%jget tree-json "files") (%jget tree-json "entries"))))
         (repo-short (let ((sl (position #\/ target :from-end t)))
                       (if sl (subseq target (1+ sl)) target)))
         (modules nil))
    (when (or (vectorp entries) (listp entries))
      (let ((count 0))
        (dolist (item (coerce entries 'list))
          (when (>= count max-modules) (return))
          (let* ((rel (if (stringp item) item (or (%jget item "path") "")))
                 (ext (%path-ext rel))
                 (size (if (hash-table-p item) (or (%jget item "size") 0) 0)))
            (when (and (plusp (length rel))
                       (member ext *%tracked-code-exts* :test #'string=))
              (incf count)
              (multiple-value-bind (sub-id sub-name role hb)
                  (%classify-module repo-short rel ext)
                (let ((syms nil) (loc (max 20 (floor size 38))))
                  ;; Fetch Lisp form outlines for top 24 files when available
                  (when (and (string= ext ".lisp") (<= count 24))
                    (let* ((fj (%code-search-get-json
                                (format nil "/api/forms?repo=~A&path=~A"
                                        (%url-encode-param target) (%url-encode-param rel))))
                           (flist (and fj (%jget fj "forms"))))
                      (when (or (vectorp flist) (listp flist))
                        (dolist (f (coerce flist 'list))
                          (let ((nm (%jget f "name"))
                                (kd (%jget f "kind" "defun"))
                                (ln (or (%jget f "line") 1)))
                            (when (stringp nm)
                              (push (make-insight-symbol
                                     :kind (intern (string-upcase kd) :keyword)
                                     :name nm
                                     :line (if (integerp ln) ln 1))
                                    syms)
                              (setf loc (max loc (+ ln 15)))))))))
                  (push (make-insight-module
                         :id rel
                         :name (%path-basename rel)
                         :stem (%path-stem rel)
                         :ext ext
                         :subsystem sub-id
                         :subsystem-name sub-name
                         :role role
                         :loc loc
                         :bytes size
                         :form-count (length syms)
                         :symbols (nreverse syms)
                         :doc (format nil "Indexed remotely via code-search (~A)." target)
                         :handbook-topic hb)
                        modules))))))))
    (make-insight-graph
     :repo-id target
     :repo-root (format nil "code-search://~A" target)
     :provider-id :code-search
     :branch "mirror"
     :head-sha "remote"
     :modules (nreverse modules)
     :built-at (get-universal-time))))

(register-insight-provider :code-search "Code Search (Remote)" #'%build-code-search-graph
                           :description "Remote Forgejo + Zoekt REST gateway (code.watson.lan).")

;;; ---------------------------------------------------------------------------
;;; 8. Local Repository Discovery Helper
;;; ---------------------------------------------------------------------------

(defun discover-local-repos (&key active-path)
  "Return a list of (LABEL . PATH-NAMESTRING) for local Generix/LILAC and ~/Repos git repos."
  (let ((found nil)
        (seen (make-hash-table :test #'equal))
        (priority '("generix" "lilac-os" "lilac-init" "generix-handbook"
                    "herbarium" "glisp" "glish" "side2d" "cl-side2"
                    "cadrlet" "switchyard")))
    (flet ((consider (dir &key allow-wt-p)
             (when dir
               (let ((tr (ignore-errors (truename (uiop:ensure-directory-pathname dir)))))
                 (when (and tr
                            (if allow-wt-p
                                (probe-file (merge-pathnames ".git" tr))
                                (uiop:directory-exists-p (merge-pathnames ".git/" tr))))
                   (let ((ns (namestring tr))
                         (label (or (car (last (pathname-directory tr))) "repo")))
                     (unless (or (and (not allow-wt-p) (search "-wt-" label))
                                 (gethash ns seen))
                       (setf (gethash ns seen) t)
                       (push (cons label ns) found))))))))
      ;; Active repo path + Generix system dir + user-configured extra repo paths
      (when active-path (consider active-path :allow-wt-p t))
      (consider (ignore-errors (asdf:system-source-directory :generix)) :allow-wt-p t)
      (let ((extra (ignore-errors (setting-value :code-insight-repo-paths))))
        (when (or (listp extra) (vectorp extra))
          (dolist (p (coerce extra 'list)) (consider p :allow-wt-p t))))
      ;; Scan sibling repos beside active-path / generix root, plus ~/Repos/*
      (let ((scan-parents nil))
        (dolist (seed (list active-path (ignore-errors (asdf:system-source-directory :generix))))
          (when seed
            (let* ((tr (ignore-errors (truename (uiop:ensure-directory-pathname seed))))
                   (parent (and tr (uiop:pathname-parent-directory-pathname tr))))
              (when (and parent (probe-file parent))
                (pushnew parent scan-parents :test #'equal)))))
        (dolist (rel '("Repos/cl-lilac/" "Repos/lilac/" "Repos/"))
          (let ((base (merge-pathnames rel (user-homedir-pathname))))
            (when (probe-file base)
              (pushnew base scan-parents :test #'equal))))
        (let ((ordered (nreverse scan-parents)))
          (dolist (base ordered)
            (dolist (sub (ignore-errors (uiop:subdirectories base)))
              (let ((nm (car (last (pathname-directory sub)))))
                (when (and nm (member nm priority :test #'string=))
                  (consider sub)))))
          (dolist (base ordered)
            (dolist (sub (ignore-errors (uiop:subdirectories base)))
              (let ((nm (car (last (pathname-directory sub)))))
                (when (and nm
                           (not (search "-wt-" nm))
                           (not (uiop:string-prefix-p "." nm))
                           (< (length found) 24))
                  (consider sub))))))))
    (nreverse found)))

(defun %probe-repo-card (label path)
  "Collect fast lightweight git metadata for one local repository card."
  (let* ((branch (%trim (%run-git path "rev-parse" "--abbrev-ref" "HEAD")))
         (c7-str (%trim (%run-git path "rev-list" "--count" "--since=7.days" "HEAD")))
         (c7 (or (ignore-errors (parse-integer c7-str)) 0))
         (ls-out (%run-git path "ls-files"))
         (files (%split-lines ls-out))
         (fcount (length files))
         (lisp-n 0) (c-n 0) (py-n 0) (js-n 0) (rs-n 0) (go-n 0) (md-n 0))
    (dolist (f files)
      (let ((ext (%path-ext f)))
        (cond
          ((member ext '(".lisp" ".asd" ".cl") :test #'string=) (incf lisp-n))
          ((member ext '(".c" ".h" ".cpp" ".hpp") :test #'string=) (incf c-n))
          ((string= ext ".py") (incf py-n))
          ((member ext '(".js" ".ts" ".tsx") :test #'string=) (incf js-n))
          ((string= ext ".rs") (incf rs-n))
          ((string= ext ".go") (incf go-n))
          ((string= ext ".md") (incf md-n)))))
    (let* ((counts (list (cons "Lisp" lisp-n) (cons "C/C++" c-n) (cons "Python" py-n)
                         (cons "JS/TS" js-n) (cons "Rust" rs-n) (cons "Go" go-n)
                         (cons "Docs" md-n)))
           (best (first (sort counts #'> :key #'cdr)))
           (lang (if (and best (plusp (cdr best))) (car best) "Misc"))
           (role (cond
                   ((member label '("generix" "lilac-os" "lilac-init" "herbarium") :test #'string=) :core)
                   ((member label '("glisp" "glish" "cadrlet") :test #'string=) :studio)
                   ((string= lang "C/C++") :hal)
                   ((string= lang "Docs") :test)
                   (t :app))))
      (make-insight-repo-card
       :id label
       :name label
       :path path
       :branch (if (plusp (length branch)) branch "main")
       :commits-7d c7
       :file-count fcount
       :primary-lang lang
       :role role))))

(defun build-insight-workspace (&key entries (root-label "~/Repos"))
  "Scan discovered local repositories (or ENTRIES alist of (LABEL . PATH)) into a laid-out
INSIGHT-WORKSPACE for Code Insight's top-level ~/Repos semantic zoom level."
  (let* ((pairs (or entries (discover-local-repos)))
         (cards (loop for (label . path) in pairs
                      collect (%probe-repo-card label path)))
         (ws (make-insight-workspace
              :root-label (or root-label "~/Repos")
              :repos cards
              :built-at (get-universal-time))))
    (compute-workspace-layout ws)
    ws))
