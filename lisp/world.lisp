;;;; A packaged desktop always starts from its own immutable source. A fork
;;;; participates in navigation and explicit reloads only, never in startup.

(in-package #:generix.world)

(defvar *build-root* nil)
(defvar *source-order* nil)
(defvar *system-files* nil)
(defvar *loaded-sources* (make-hash-table :test #'equal))

(defun prepare-image ()
  "Before freezing ASDF, capture the source prefix and load order of this desktop."
  (let* ((system (asdf:find-system :generix))
         (root (truename (asdf:system-source-directory system)))
         (files (asdf:required-components system :other-systems t
                          :keep-operation 'asdf:load-op :keep-component 'asdf:cl-source-file))
         (systems nil)
         (order (loop for file in files
                      for path = (truename (asdf:component-pathname file))
                      when (uiop:subpathp path root)
                        do (pushnew (asdf:component-system file) systems)
                        and collect (enough-namestring path root))))
    (unless (member "lisp/protocol.lisp" order :test #'equal)
      (error "Cannot capture Generix source order. Prepare the image before freezing ASDF."))
    (clrhash *loaded-sources*)
    (setf *build-root* root
          *system-files* (remove-duplicates
                          (loop for system in systems
                                for asd = (asdf:system-source-file system)
                                when (and asd (uiop:subpathp asd root))
                                  collect (enough-namestring asd root))
                          :test #'equal)
          *source-order* order)))

(defun packaged-p ()
  "True in a desktop prepared by LILAC, independent of the calling shell's environment."
  (not (null *build-root*)))

(defun check-id (id)
  (unless (and (stringp id) (<= 1 (length id) 128)
               (char/= #\- (char id 0)) (not (equal "." id)) (not (search ".." id))
               (every (lambda (ch) (and (< (char-code ch) 128)
                                        (or (alphanumericp ch) (find ch "._-")))) id))
    (error "Missing or invalid desktop generation ID."))
  id)

(defun generation-id ()
  "Return the current packaged desktop ID or NIL for a standalone source checkout."
  (when (packaged-p)
    (check-id (uiop:getenvp "LILAC_DESKTOP_GENERATION"))))

(defun absolute-directory (string)
  (when string
    (let ((path (uiop:ensure-directory-pathname (sb-ext:parse-native-namestring string))))
      (and (uiop:absolute-pathname-p path) path))))

(defun generation-root ()
  "Return this generation's real directory, never the moving current symlink."
  (when (packaged-p)
    (let ((root (absolute-directory (uiop:getenvp "LILAC_GENERATION_DIR"))))
      (unless (and root (uiop:directory-exists-p root))
        (error "Cannot locate this generation. Check LILAC_GENERATION_DIR."))
      (truename root))))

(defun world-directory ()
  (let ((data (or (absolute-directory (uiop:getenvp "XDG_DATA_HOME"))
                  (merge-pathnames ".local/share/" (user-homedir-pathname)))))
    (merge-pathnames (format nil "lilac/worlds/~A/" (generation-id)) data)))

(defun regular-source (root relative &key optional)
  "Reject redirects below ROOT, including shortcuts back to the installed tree."
  (let* ((file (merge-pathnames relative root))
         (real (probe-file file)))
    (cond ((and optional (not real)) nil)
          ((and real (equal real file) (uiop:subpathp real root)
                (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat real)))) real)
          (t (error "Source missing or redirected: ~A" file)))))

(defun read-metadata (root relative)
  ;; User-writable markers are data. Disable even non-evaluating structure
  ;; readers, which could otherwise call user-supplied constructors.
  (with-open-file (in (regular-source root relative) :external-format :utf-8)
    (when (> (file-length in) (* 1024 1024)) (error "Oversized ~A" relative))
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*readtable* (copy-readtable nil)))
        (set-macro-character #\# (lambda (&rest args) (declare (ignore args))
                                   (error "Reader dispatch in ~A" relative)))
        (let ((data (read in)) (eof (gensym)))
          (unless (and (listp data) (evenp (length data)) (eq eof (read in nil eof)))
            (error "Malformed ~A" relative))
          data)))))

(defun working-root ()
  "Return the matching per-user fork, NIL if absent. Reject stale or foreign forks."
  (when (packaged-p)
    (let* ((dir (world-directory))
           (work (uiop:directory-exists-p dir)))
      (when work
        ;; The discovery path itself may point to a Btrfs clone on another volume.
        (let* ((root (truename work))
               (base (generation-root))
               (id (generation-id))
               (marker (read-metadata root ".lilac/base.sexp"))
               (generation (read-metadata base "generation.sexp"))
               (metadata (getf generation :metadata))
               (digest (or (getf metadata :bundle-sha256) (getf metadata :tree-sha256))))
          (unless (and (not (uiop:subpathp root base)) (not (uiop:subpathp base root))
                       (= (sb-posix:stat-uid (sb-posix:stat root)) (sb-posix:geteuid))
                       (eql 1 (getf marker :format))
                       (equal id (getf marker :base)) (equal id (getf generation :id))
                       (stringp (getf marker :digest)) (plusp (length (getf marker :digest)))
                       ;; On a legacy generation only hostd can recompute the tree hash.
                       (or (null digest) (equal digest (getf marker :digest))))
            (error "The working tree at ~A does not match running generation ~A." dir id))
          (regular-source root "generix.asd")
          root)))))

(defun require-working-root ()
  (or (working-root) (error "Fork World first to create a writable copy of ~A." (generation-id))))

(defun resolve-source (path)
  "Translate a staged source pathname to this generation or its matching fork.
Return NIL and a reason when the recorded file is unavailable. Keep external
sources such as SBCL and personal plugins in their original locations."
  (if (or (not path) (not (packaged-p)) (typep path 'logical-pathname))
      path
      (handler-case
          (let ((base (generation-root)))
            (cond ((uiop:subpathp path base)
                   (regular-source (or (working-root) base) (enough-namestring path base)))
                  ((uiop:subpathp path *build-root*)
                   (regular-source (or (working-root) base) (enough-namestring path *build-root*)))
                  (t path)))
        (error (e) (values nil (princ-to-string e))))))

;; Resolve at query time. A user can fork after a descriptor has been interned,
;; and the new working tree must immediately take precedence.
(macrolet ((relocate (&rest readers)
             `(progn ,@(loop for reader in readers collect
                            `(defmethod ,reader :around (object)
                               (declare (ignore object))
                               (resolve-source (call-next-method)))))))
  (relocate generix.protocol:command-source-location generix.protocol:application-source-location
            generix.protocol:protocol-source-location generix.protocol:setting-source-location
            generix.protocol:presentation-type-source-location generix.protocol::keymap-source-location))

;;; A content comparison also detects same-size edits in a single mtime tick,
;;; edits made before this session and reverts to the original source. Keep
;;; only files previously reloaded, never a second copy of the entire image.
(defun source-bytes (root relative)
  (with-open-file (in (regular-source root relative) :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (unless (= (length bytes) (read-sequence bytes in))
        (error "~A changed during read." relative))
      bytes)))

(defun plan-reload ()
  (let ((base (generation-root)) (work (working-root)))
    (unless work (return-from plan-reload nil))
    (dolist (name *system-files*)
      (unless (equalp (source-bytes work name) (source-bytes base name))
        (error "~A changed. Save World and start a trial to rebuild dependencies." name)))
    (list work
          (loop for name in *source-order*
                for bytes = (source-bytes work name)
                for previous = (or (gethash name *loaded-sources*) (source-bytes base name))
                unless (equalp previous bytes)
                  collect (cons name bytes)))))

(defun apply-reload (plan)
  (unless plan
    (return-from apply-reload "No source fork. Use Fork World to start editing."))
  (destructuring-bind (root changes) plan
    (unless (equal root (require-working-root)) (error "Working tree changed during reload."))
    (let ((count 0))
      (dolist (change changes)
        (let ((name (car change)) (bytes (cdr change)))
          (handler-case
              (progn
                (unless (equalp bytes (source-bytes root name))
                  (error "File changed while preparing reload. Retry."))
                ;; LOAD can redefine objects before signaling. Retry the full
                ;; file even after the user restores the last good contents.
                (setf (gethash name *loaded-sources*) :partial)
                (handler-bind ((sb-int:package-at-variance #'muffle-warning))
                  (load (regular-source root name) :external-format :utf-8 :verbose nil :print nil))
                (unless (equalp bytes (source-bytes root name))
                  (error "File changed during LOAD. Retry."))
                (setf (gethash name *loaded-sources*) bytes)
                (incf count))
            ;; A compiler error may otherwise install a function that signals
            ;; COMPILED-PROGRAM-ERROR only when called, while LOAD returns T.
            ((or sb-c:compiler-error error) (e)
              (error "Partial reload. ~D file~:P loaded. Check ~A, then retry. ~A" count name e)))))
      (if (zerop count)
          "No changes in the loaded Lisp files."
          (format nil "Loaded ~D Lisp file~:P. Rebuild for deleted definitions, inline and macro callers."
                  count)))))

(defun reload-sources ()
  "Synchronously reload changed files from this image's fork in ASDF load order.
The interactive command scans asynchronously. Neither route thaws ASDF or
loads a definition journal over potentially newer LIVE definitions."
  (unless (packaged-p) (error "Use reload-generix for a source checkout."))
  (apply-reload (plan-reload)))

;;; The Workbench can offer a single *successful* LIVE definition for review.
;;; Nothing from the transcript, evaluator environment, printed result or heap
;;; is serialized. A reviewed entry is still inert until Record is requested.
(defstruct definition name package binding text)
(defstruct review entry root previous replacement-p)
(defvar *latest-definition* nil)
(defvar *live-definition-count* 0)
(defvar *pending-review* nil)
(defvar *journal-lock* (sb-thread:make-mutex :name "World journal writer"))
(defvar *journal-relative* ".lilac/changes.lisp")

(defun world-live-marker-path ()
  (let ((runtime (uiop:getenvp "XDG_RUNTIME_DIR")))
    (when (and (stringp runtime) (plusp (length runtime)) (char= #\/ (char runtime 0)))
      (format nil "~A/lilac/world-live.sexp" (string-right-trim "/" runtime)))))

(defun sync-world-live-marker (&optional (count *live-definition-count*))
  "Write or remove $XDG_RUNTIME_DIR/lilac/world-live.sexp so lilac-ctl world
can flag an unsaved live-evaluated session as tainted(+live)."
  (let ((path (world-live-marker-path)))
    (when path
      (ignore-errors
        (if (and (integerp count) (plusp count))
            (let ((tmp (concatenate 'string path ".tmp")))
              (ensure-directories-exist (pathname path))
              (with-open-file (out tmp :direction :output :if-exists :supersede
                                   :if-does-not-exist :create)
                (let ((*print-readably* nil) (*print-pretty* nil))
                  (prin1 (list :generation (ignore-errors (generation-id))
                               :definitions count
                               :journal-p (not (null *latest-definition*)))
                         out)
                  (terpri out)))
              (rename-file tmp path))
            (when (probe-file path)
              (delete-file path)))))))

(defun note-live-definition (entry)
  (setf *latest-definition* entry)
  (incf *live-definition-count*)
  (sync-world-live-marker *live-definition-count*)
  entry)

(defun clear-live-marker ()
  (setf *live-definition-count* 0)
  (sync-world-live-marker 0))

(defun definition-readtable ()
  ;; Use standard syntax and reject dispatch that can hide alternate forms,
  ;; invoke constructors or refer to reader state unavailable to a fresh build.
  (let ((table (copy-readtable nil)))
    (loop for ch across ".+-S=#" do
      (set-dispatch-macro-character #\# ch
        (lambda (&rest args) (declare (ignore args)) (error "Unsupported reader dispatch."))
        table))
    table))

(defun definition-form (source package)
  (let ((*read-eval* nil) (*readtable* (definition-readtable)) (*package* package))
    (multiple-value-bind (form end) (read-from-string source)
      (when (and (consp form) (member (first form) '(defun defmacro))
                 (symbolp (second form)) (symbol-package (second form))
                 (every (lambda (c) (member c '(#\Space #\Newline #\Tab #\Return)))
                        (subseq source end)))
        form))))

(defun definition-candidate (source package value)
  ;; Called only by the LIVE evaluator on success, before the job result is
  ;; published. Preserve function identity to catch intervening redefinitions.
  (when (and (packaged-p) value (symbolp value) (fboundp value)
             (<= (length source) 65536)
             (not (some (lambda (token) (search token source :test #'char-equal))
                        '("PASSWORD" "PASSPHRASE" "PRIVATE KEY" "SECRET" "API-KEY" "API_KEY"
                          "TOKEN" "BEARER " "\"SK-" "RESULT-OBJECT" "%OBJ"))))
    (ignore-errors
      (let* ((pkg (find-package package))
             (text (string-trim '(#\Space #\Newline #\Tab #\Return) source))
             (form (and pkg (char= #\( (char text 0)) (definition-form text pkg))))
        (when (and form (eq value (second form))
                   (not (sb-ext:package-locked-p (symbol-package value)))
                   (eq (eq 'defmacro (first form)) (not (null (macro-function value)))))
          (make-definition :name value :package (package-name pkg)
                           :binding (fdefinition value) :text text))))))

(defun record-text (entry)
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (format nil "(cl:in-package ~S)~%~A~%" (definition-package entry) (definition-text entry)))))

(defun journal-text (root)
  (let ((path (regular-source root *journal-relative* :optional t)))
    (and path (uiop:read-file-string path :external-format :utf-8))))

(defun latest-definition (journal name)
  "Find the last definition of NAME, without executing any journal code."
  (when journal
    (let ((*package* (find-package :cl-user)) (*readtable* (definition-readtable))
          (*read-eval* nil) (end (gensym)) (found nil))
      (with-input-from-string (in journal)
        (loop for header = (read in nil end) until (eq end header) do
          (unless (and (consp header) (eq 'in-package (first header))
                       (stringp (second header)) (null (cddr header)) (find-package (second header)))
            (error "Expected a journal package header."))
          (setf *package* (find-package (second header)))
          (let ((form (read in)))
            (unless (and (consp form) (member (first form) '(defun defmacro)))
              (error "Unexpected form in journal."))
            (when (eq (second form) name) (setf found form)))))
      found)))

(defun check-current (entry)
  (unless (and entry
               (find-package (definition-package entry))
               (eq (definition-name entry)
                   (second (definition-form (definition-text entry) (find-package (definition-package entry)))))
               (fboundp (definition-name entry))
               (eq (definition-binding entry) (fdefinition (definition-name entry))))
    (error "Definition replaced. Evaluate it LIVE again before recording.")))

(defun same-definition-p (old new)
  ;; EQUAL compares array identity, while EQUALP also folds case in strings.
  ;; Compare the reader's normalization, preserving escapes and literal case.
  (with-standard-io-syntax
    (string= (prin1-to-string old) (prin1-to-string new))))

(defun review-definition (entry)
  (unless entry (error "Evaluate one non-sensitive DEFUN or DEFMACRO in LIVE first."))
  (check-current entry)
  (let* ((root (require-working-root))
         (previous (journal-text root))
         (old (latest-definition previous (definition-name entry))))
    (when (and old (same-definition-p old (definition-form (definition-text entry)
                                                          (find-package (definition-package entry)))))
      (error "This definition is already in the journal."))
    (make-review :entry entry :root root :previous previous :replacement-p (not (null old)))))

(defun replace-source (root relative expected text)
  ;; Serialize Workbench and editor writes across processes. The lock lives
  ;; beside the discovery path, outside the tree that Save World snapshots.
  (sb-thread:with-mutex (*journal-lock*)
    (let* ((lock (merge-pathnames ".world-write.lock"
                                  (uiop:pathname-parent-directory-pathname (world-directory))))
           (fd (sb-posix:open lock (logior sb-posix:o-creat sb-posix:o-rdwr sb-posix:o-nofollow)
                              #o600))
           (path (merge-pathnames relative root)))
      (unwind-protect
           (progn
             (sb-posix:lockf fd sb-posix:f-tlock 0)
             (unless (and (equal root (require-working-root))
                          (uiop:subpathp path root)
                          (equal (uiop:pathname-directory-pathname path)
                                 (truename (uiop:pathname-directory-pathname path))))
               (error "Source moved. Reopen it before saving."))
             (multiple-value-bind (out temp)
                 (sb-posix:mkstemp (concatenate 'string (sb-ext:native-namestring path) ".XXXXXX"))
               (unwind-protect
                    (progn
                      (with-open-stream (stream (sb-sys:make-fd-stream out :output t :external-format :utf-8))
                        (write-string text stream)
                        (finish-output stream)
                        (sb-posix:fsync out))
                      (let ((current (regular-source root relative :optional t)))
                        (unless (equal expected (and current (uiop:read-file-string current :external-format :utf-8)))
                          (error "Source changed on disk. Review the new version before saving.")))
                      (sb-posix:rename temp path))
                 (ignore-errors (sb-posix:unlink temp)))))
        (sb-posix:close fd))
      path)))

(defun record-definition (review)
  (unless review (error "Review a LIVE definition first."))
  (let* ((entry (review-entry review))
         (previous (review-previous review)))
    (check-current entry)
    (replace-source (review-root review) *journal-relative* previous
                    (concatenate 'string (or previous "")
                                 (if previous (string #\Newline) "") (record-text entry)))))
