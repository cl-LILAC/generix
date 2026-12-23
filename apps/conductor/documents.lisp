;;;; Patch documents are data. Never serialize a trace, a live target,
;;;; permissions or an armed state. Unknown operations cannot intern symbols.
(in-package #:generix.conductor)

(defun patch-text (parts)
  (json:encode-json
   (json:json-object
    :version 1 :nodes
    (map 'vector
         (lambda (node)
           (json:json-object :id (part-id node) :op (string-downcase (part-op node))
                             :x (part-x node) :y (part-y node) :from (part-from node)
                             :param (part-param node)))
         parts))))

(defun parse-patch (text)
  (let* ((data (json:parse-json text :reject-duplicates t))
         (rows (json:json-records data "nodes")))
    (unless (and (eql 1 (json:json-field data "version")) (= 2 (hash-table-count data))
                 (<= (length rows) +max-parts+))
      (error "Unsupported Conductor document."))
    (let ((parts
            (loop for row across rows
                  for name = (json:json-field row "op")
                  for op = (and (stringp name) (find name *operators* :key #'spec-op :test #'string-equal))
                  unless (and op (= 6 (hash-table-count row))
                              (nth-value 1 (gethash "from" row)) (nth-value 1 (gethash "param" row)))
                    do (error "Unknown module or field.")
                  collect (part (json:json-field row "id") (spec-op op)
                                (json:json-field row "x") (json:json-field row "y")
                                (json:json-field row "from") (json:json-field row "param")))))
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
                               :prefix "save-" :type "tmp" :direction :output)
      (write-line (patch-text parts) out)
      (finish-output out)
      (uiop:rename-file-overwriting-target temp path))))

(defun read-patch (name)
  (with-open-file (in (document-path name) :external-format :utf-8)
    (let ((size (file-length in)))
      (unless (<= 1 size 16384) (error "Not a small Conductor document."))
      (let ((text (make-string size)))
        (parse-patch (subseq text 0 (read-sequence text in)))))))
