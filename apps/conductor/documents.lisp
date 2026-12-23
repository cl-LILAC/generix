;;;; Patch documents and saved reusable modules are pure data. Never serialize
;;;; a trace, a live target, permissions or an armed state. Unknown operations
;;;; or port kinds cannot intern symbols.
(in-package #:generix.conductor)

(defconstant +max-document-bytes+ (* 6 1024 1024))
(defconstant +max-module-bytes+ 524288)

(defun check-instrument-size (text)
  (unless (and (stringp text) (<= 1 (length text) +max-instrument-bytes+)
               (<= (length (sb-ext:string-to-octets text :external-format :utf-8)) +max-instrument-bytes+))
    (error "An instrument needs a nonempty Afterimage patch of at most 512 KiB."))
  text)

(defun saved-wire (ref)
  (if (consp ref)
      (json:json-object :id (car ref) :port (cdr ref))
      ref))

(defun parse-wire (val version)
  (cond ((null val) nil)
        ((typep val '(integer 1 65535)) val)
        ((and (>= version 5) (hash-table-p val) (= 2 (hash-table-count val)))
         (let ((id (json:json-field val "id"))
               (port (json:json-field val "port")))
           (unless (and (typep id '(integer 1 65535)) (short-text-p port 64))
             (error "Invalid wire reference."))
           (make-wire id port)))
        (t (error "Invalid wire reference."))))

(defun parse-port-kind (name)
  (unless (stringp name) (error "Invalid socket type."))
  (or (find name *port-kinds* :key #'symbol-name :test #'string-equal)
      (error "Unknown socket type.")))

(defun saved-instrument (data)
  (json:json-object
   :name (instrument-name data) :text (check-instrument-size (instrument-text data))
   :inputs (map 'vector
                (lambda (k)
                  (json:json-object :key (knob-key k) :label (knob-label k)
                                    :shown (if (knob-shown k) t :false)
                                    :from (saved-wire (knob-from k))))
                (instrument-knobs data))))

(defun parse-instrument (data version)
  ;; Never pass text to a Lisp reader or a shader compiler when opening a
  ;; board. Afterimage validates the body before creating its own window.
  (unless (hash-table-p data) (error "Invalid instrument."))
  (let ((rows (json:json-records data "inputs")))
    (unless (and (= 3 (hash-table-count data)) (<= 1 (length rows) 56))
      (error "Invalid instrument."))
    (instrument (json:json-field data "name") (check-instrument-size (json:json-field data "text"))
                (loop for row across rows for flag = (json:json-field row "shown")
                      unless (and (= 4 (hash-table-count row)) (member flag '(t :false))
                                  (nth-value 1 (gethash "from" row)))
                        do (error "Invalid input.")
                      collect (knob (json:json-field row "key") (json:json-field row "label")
                                    (eq flag t) (parse-wire (json:json-field row "from") version))))))

(defun saved-subpatch (data &key library-p)
  (json:json-object
   :name (subpatch-name data)
   :inputs (map 'vector
                (lambda (p)
                  (if library-p
                      (json:json-object :key (mport-key p) :label (mport-label p)
                                        :kind (string-downcase (symbol-name (mport-kind p))))
                      (json:json-object :key (mport-key p) :label (mport-label p)
                                        :kind (string-downcase (symbol-name (mport-kind p)))
                                        :from (saved-wire (mport-from p)))))
                (subpatch-inputs data))
   :outputs (map 'vector
                 (lambda (p)
                   (json:json-object :key (mport-key p) :label (mport-label p)
                                     :kind (string-downcase (symbol-name (mport-kind p)))))
                 (subpatch-outputs data))
   :nodes (map 'vector
               (lambda (node)
                 (json:json-object :id (part-id node) :op (string-downcase (part-op node))
                                   :x (part-x node) :y (part-y node) :from (part-from node)
                                   :param (part-param node)))
               (subpatch-parts data))))

(defun parse-subpatch (data &key library-p)
  (unless (and (hash-table-p data) (= 4 (hash-table-count data)))
    (error "Invalid module definition."))
  (let* ((name (json:json-field data "name"))
         (in-rows (json:json-records data "inputs"))
         (out-rows (json:json-records data "outputs"))
         (node-rows (json:json-records data "nodes")))
    (unless (and (valid-name-p name)
                 (<= 1 (length in-rows) +max-inputs+)
                 (<= 1 (length out-rows) +max-inputs+)
                 (<= (length node-rows) (+ +max-parts+ (* 2 +max-inputs+))))
      (error "Invalid module ports or size."))
    (let ((inputs
            (loop for row across in-rows
                  unless (and (hash-table-p row)
                              (if library-p
                                  (= 3 (hash-table-count row))
                                  (and (= 4 (hash-table-count row)) (nth-value 1 (gethash "from" row)))))
                    do (error "Invalid module input.")
                  collect (mport (json:json-field row "key")
                                 (json:json-field row "label")
                                 (parse-port-kind (json:json-field row "kind"))
                                 (unless library-p (parse-wire (json:json-field row "from") 5)))))
          (outputs
            (loop for row across out-rows
                  unless (and (hash-table-p row) (= 3 (hash-table-count row)))
                    do (error "Invalid module output.")
                  collect (mport (json:json-field row "key")
                                 (json:json-field row "label")
                                 (parse-port-kind (json:json-field row "kind")))))
          (interior
            (loop for row across node-rows
                  for op-name = (json:json-field row "op")
                  for spec = (and (stringp op-name) (find op-name *operators* :key #'spec-op :test #'string-equal))
                  for op = (and spec (spec-op spec))
                  unless (and op (or (member op '(:module-in :module-out)) (module-interior-op-p op))
                              (= 6 (hash-table-count row))
                              (nth-value 1 (gethash "from" row)) (nth-value 1 (gethash "param" row)))
                    do (error "Invalid card inside module.")
                  collect (part (json:json-field row "id") op
                                (json:json-field row "x") (json:json-field row "y")
                                (parse-wire (json:json-field row "from") 4)
                                (json:json-field row "param")))))
      (interior-order inputs outputs interior)
      (subpatch name inputs outputs interior))))

(defun patch-text (parts)
  (json:encode-json
   (json:json-object
    :version (cond ((some #'module-node-p parts) 5)
                   ((some (lambda (node) (desktop-operator-p (part-op node))) parts) 4)
                   ((some (lambda (node) (build-operator-p (part-op node))) parts) 3)
                   ((some #'instrument-node-p parts) 2)
                   (t 1))
    :nodes
    (map 'vector
         (lambda (node)
           (json:json-object :id (part-id node) :op (string-downcase (part-op node))
                             :x (part-x node) :y (part-y node) :from (saved-wire (part-from node))
                             :param (cond ((instrument-node-p node) (saved-instrument (part-param node)))
                                          ((module-node-p node) (saved-subpatch (part-param node)))
                                          (t (part-param node)))))
         parts))))

(defun parse-patch (text)
  (let* ((data (json:parse-json text :reject-duplicates t))
         (version (json:json-field data "version"))
         (rows (json:json-records data "nodes")))
    (unless (and (member version '(1 2 3 4 5)) (= 2 (hash-table-count data))
                 (<= (length rows) +max-parts+))
      (error "Unsupported Conductor document."))
    (let ((parts
            (loop for row across rows
                  for name = (json:json-field row "op")
                  for op = (and (stringp name) (find name *operators* :key #'spec-op :test #'string-equal))
                  for param = (json:json-field row "param")
                  unless (and op (not (member (spec-op op) '(:module-in :module-out)))
                              (or (>= version 2) (not (eq :instrument (spec-op op))))
                              (or (>= version 3) (not (build-operator-p (spec-op op))))
                              (or (>= version 4) (not (desktop-operator-p (spec-op op))))
                              (or (>= version 5) (not (eq :module (spec-op op))))
                              (= 6 (hash-table-count row))
                              (nth-value 1 (gethash "from" row)) (nth-value 1 (gethash "param" row)))
                    do (error "Unknown module or field.")
                  collect (part (json:json-field row "id") (spec-op op)
                                (json:json-field row "x") (json:json-field row "y")
                                (parse-wire (json:json-field row "from") version)
                                (cond ((eq :instrument (spec-op op)) (parse-instrument param version))
                                      ((eq :module (spec-op op)) (parse-subpatch param))
                                      (t param))))))
      (graph-order parts)
      parts)))

(defun patch-directory ()
  (merge-pathnames "generix/conductor/"
                   (or (uiop:getenv-absolute-directory "XDG_DATA_HOME")
                       (merge-pathnames ".local/share/" (user-homedir-pathname)))))

(defun module-directory ()
  (merge-pathnames "modules/" (patch-directory)))

(defun document-path (name)
  (unless (valid-name-p name) (error "Use 1-40 letters, numbers, spaces, - or _."))
  (make-pathname :name name :type "json" :defaults (patch-directory)))

(defun module-path (name)
  (unless (valid-name-p name) (error "Use 1-40 letters, numbers, spaces, - or _."))
  (make-pathname :name name :type "json" :defaults (module-directory)))

(defun document-names ()
  (sort (loop for path in (directory (merge-pathnames "*.json" (patch-directory))
                                     :resolve-symlinks nil)
              when (valid-name-p (pathname-name path)) collect (pathname-name path))
        #'string-lessp))

(defun module-names ()
  (sort (loop for path in (directory (merge-pathnames "*.json" (module-directory))
                                     :resolve-symlinks nil)
              when (valid-name-p (pathname-name path)) collect (pathname-name path))
        #'string-lessp))

(defun write-patch (name parts)
  (graph-order parts)
  (let ((path (document-path name)))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname temp :directory (patch-directory)
                               :prefix "save-" :type "tmp" :direction :output :external-format :utf-8)
      (write-line (patch-text parts) out)
      (finish-output out)
      (when (> (file-length out) +max-document-bytes+) (error "Board exceeds 6 MiB."))
      (uiop:rename-file-overwriting-target temp path))))

(defun read-patch (name)
  (with-open-file (in (document-path name) :external-format :utf-8)
    (let ((size (file-length in)))
      (unless (<= 1 size +max-document-bytes+) (error "Choose a board of at most 6 MiB."))
      (let ((text (make-string size)))
        (parse-patch (subseq text 0 (read-sequence text in)))))))

(defun module-text (data)
  (unless (subpatch-p data) (error "Invalid module."))
  (interior-order (subpatch-inputs data) (subpatch-outputs data) (subpatch-parts data))
  (json:encode-json
   (json:json-object :version 1 :module (saved-subpatch data :library-p t))))

(defun parse-module-text (text)
  (let* ((doc (json:parse-json text :reject-duplicates t))
         (version (json:json-field doc "version")))
    (unless (and (eql version 1) (= 2 (hash-table-count doc)))
      (error "Unsupported Conductor module file."))
    (parse-subpatch (json:json-field doc "module") :library-p t)))

(defun write-module (name data)
  (let* ((copy (clone-subpatch data))
         (path (module-path name)))
    (setf (subpatch-name copy) (copy-seq name))
    (dolist (p (subpatch-inputs copy)) (setf (mport-from p) nil))
    (ensure-directories-exist path)
    (uiop:with-temporary-file (:stream out :pathname temp :directory (module-directory)
                               :prefix "mod-" :type "tmp" :direction :output :external-format :utf-8)
      (write-line (module-text copy) out)
      (finish-output out)
      (when (> (file-length out) +max-module-bytes+) (error "Module exceeds 512 KiB."))
      (uiop:rename-file-overwriting-target temp path))))

(defun read-module (name)
  (with-open-file (in (module-path name) :external-format :utf-8)
    (let ((size (file-length in)))
      (unless (<= 1 size +max-module-bytes+) (error "Choose a module of at most 512 KiB."))
      (let ((text (make-string size)))
        (parse-module-text (subseq text 0 (read-sequence text in)))))))
