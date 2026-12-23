;;;; Patch documents are data. Never serialize a trace, a live target,
;;;; permissions or an armed state. Unknown operations cannot intern symbols.
(in-package #:generix.conductor)

(defconstant +max-document-bytes+ (* 6 1024 1024))

(defun check-instrument-size (text)
  (unless (and (stringp text) (<= 1 (length text) +max-instrument-bytes+)
               (<= (length (sb-ext:string-to-octets text :external-format :utf-8)) +max-instrument-bytes+))
    (error "An instrument needs a nonempty Afterimage patch of at most 512 KiB."))
  text)

(defun saved-instrument (data)
  (json:json-object
   :name (instrument-name data) :text (check-instrument-size (instrument-text data))
   :inputs (map 'vector
                (lambda (k)
                  (json:json-object :key (knob-key k) :label (knob-label k)
                                    :shown (if (knob-shown k) t :false) :from (knob-from k)))
                (instrument-knobs data))))

(defun parse-instrument (data)
  ;; Never pass text to a Lisp reader or a shader compiler when opening a
  ;; board. Afterimage validates the body before creating its own window.
  (let ((rows (json:json-records data "inputs")))
    (unless (and (= 3 (hash-table-count data)) (<= 1 (length rows) 56))
      (error "Invalid instrument."))
    (instrument (json:json-field data "name") (check-instrument-size (json:json-field data "text"))
                (loop for row across rows for flag = (json:json-field row "shown")
                      unless (and (= 4 (hash-table-count row)) (member flag '(t :false))
                                  (nth-value 1 (gethash "from" row)))
                        do (error "Invalid input.")
                      collect (knob (json:json-field row "key") (json:json-field row "label")
                                    (eq flag t) (json:json-field row "from"))))))

(defun patch-text (parts)
  (json:encode-json
   (json:json-object
    :version (cond ((some (lambda (node) (desktop-operator-p (part-op node))) parts) 4)
                   ((some (lambda (node) (build-operator-p (part-op node))) parts) 3)
                   ((some #'instrument-node-p parts) 2) (t 1)) :nodes
    (map 'vector
         (lambda (node)
           (json:json-object :id (part-id node) :op (string-downcase (part-op node))
                             :x (part-x node) :y (part-y node) :from (part-from node)
                             :param (if (instrument-node-p node) (saved-instrument (part-param node))
                                        (part-param node))))
         parts))))

(defun parse-patch (text)
  (let* ((data (json:parse-json text :reject-duplicates t))
         (version (json:json-field data "version"))
         (rows (json:json-records data "nodes")))
    (unless (and (member version '(1 2 3 4)) (= 2 (hash-table-count data))
                 (<= (length rows) +max-parts+))
      (error "Unsupported Conductor document."))
    (let ((parts
            (loop for row across rows
                  for name = (json:json-field row "op")
                  for op = (and (stringp name) (find name *operators* :key #'spec-op :test #'string-equal))
                  for param = (json:json-field row "param")
                  unless (and op (or (>= version 2) (not (eq :instrument (spec-op op))))
                              (or (>= version 3) (not (build-operator-p (spec-op op))))
                              (or (>= version 4) (not (desktop-operator-p (spec-op op))))
                              (= 6 (hash-table-count row))
                              (nth-value 1 (gethash "from" row)) (nth-value 1 (gethash "param" row)))
                    do (error "Unknown module or field.")
                  collect (part (json:json-field row "id") (spec-op op)
                                (json:json-field row "x") (json:json-field row "y")
                                (json:json-field row "from")
                                (if (eq :instrument (spec-op op)) (parse-instrument param) param)))))
      (graph-order parts)
      parts)))

(defun patch-directory ()
  (merge-pathnames "generix/conductor/"
                   (or (uiop:getenv-absolute-directory "XDG_DATA_HOME")
                       (merge-pathnames ".local/share/" (user-homedir-pathname)))))

(defun valid-name-p (name)
  (and (stringp name) (<= 1 (length name) 40)
       (string= name (string-trim " " name))
       (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z)
                              (char<= #\0 c #\9) (find c " -_")))
              name)))

(defun document-path (name)
  (unless (valid-name-p name) (error "Use 1-40 letters, numbers, spaces, - or _."))
  (make-pathname :name name :type "json" :defaults (patch-directory)))

(defun document-names ()
  (sort (loop for path in (directory (merge-pathnames "*.json" (patch-directory))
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
