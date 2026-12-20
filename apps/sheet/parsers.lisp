(in-package #:generix.sheet)

;;; ===========================================================================
;;; Pure Common Lisp File & String Parsers (CSV, TSV, JSON, JSONL, Safe S-exp)
;;; ===========================================================================

(defun %parse-number-or-bool (text)
  "Coerce CSV/TSV scalar TEXT into integer, double-float, boolean, NIL, or original string."
  (let* ((trimmed (string-trim '(#\Space #\Tab) text))
         (len (length trimmed)))
    (cond
      ((zerop len) nil)
      ((string-equal trimmed "true") t)
      ((string-equal trimmed "false") :false)
      ((or (string-equal trimmed "null") (string-equal trimmed "nil")) nil)
      (t
       ;; Fast integer/float check without invoking arbitrary reader syntax.
       (let ((pos 0) (has-digit nil) (has-dot nil) (has-exp nil) (valid t))
         (when (and (< pos len) (member (char trimmed pos) '(#\+ #\-)))
           (incf pos))
         (loop while (< pos len) do
           (let ((c (char trimmed pos)))
             (cond
               ((digit-char-p c) (setf has-digit t))
               ((and (char= c #\.) (not has-dot) (not has-exp)) (setf has-dot t))
               ((and (member c '(#\e #\E)) has-digit (not has-exp))
                (setf has-exp t has-digit nil)
                (when (and (< (1+ pos) len) (member (char trimmed (1+ pos)) '(#\+ #\-)))
                  (incf pos)))
               (t (setf valid nil) (return))))
           (incf pos))
         (if (and valid has-digit (<= len 40))
             (or (ignore-errors
                   (if (or has-dot has-exp)
                       (with-standard-io-syntax
                         (let ((*read-eval* nil) (*read-default-float-format* 'double-float))
                           (read-from-string trimmed)))
                       (parse-integer trimmed)))
                 text)
             text))))))

(defun %parse-delimited-records (text delimiter)
  "Pure-CL RFC 4180 parser returning a list of lists of raw field strings."
  (let ((len (length text))
        (pos 0)
        (rows nil))
    (declare (type fixnum len pos))
    (loop while (< pos len) do
      (let ((row nil))
        (loop
          (let ((field
                  (if (and (< pos len) (char= (char text pos) #\"))
                      ;; Quoted field with doubled "" escapes and embedded newlines.
                      (progn
                        (incf pos)
                        (with-output-to-string (out)
                          (loop while (< pos len) do
                            (let ((c (char text pos)))
                              (cond
                                ((char= c #\")
                                 (if (and (< (1+ pos) len) (char= (char text (1+ pos)) #\"))
                                     (progn (write-char #\" out) (incf pos 2))
                                     (progn (incf pos) (return))))
                                (t (write-char c out) (incf pos)))))))
                      ;; Unquoted field up to delimiter or newline.
                      (let ((start pos))
                        (loop while (< pos len)
                              for c = (char text pos)
                              until (or (char= c delimiter) (char= c #\Newline) (char= c #\Return))
                              do (incf pos))
                        (subseq text start pos)))))
            (push field row))
          (cond
            ((>= pos len) (return))
            ((char= (char text pos) delimiter) (incf pos))
            ((char= (char text pos) #\Return)
             (incf pos)
             (when (and (< pos len) (char= (char text pos) #\Newline)) (incf pos))
             (return))
            ((char= (char text pos) #\Newline)
             (incf pos)
             (return))
            (t (incf pos))))
        (unless (and (= 1 (length row)) (zerop (length (first row))) (>= pos len))
          (push (nreverse row) rows))))
    (nreverse rows)))

(defun %sniff-delimiter (text)
  (let* ((nl (or (position #\Newline text) (min (length text) 512)))
         (first-line (subseq text 0 nl))
         (commas (count #\, first-line))
         (tabs (count #\Tab first-line)))
    (if (> tabs commas) #\Tab #\,)))

(defun parse-csv-string (text &key (delimiter nil) (header-p t) (infer-types-p t) (title "CSV"))
  "Parse RFC 4180 CSV (or custom DELIMITER) TEXT into a COLLECTION-SOURCE."
  (check-type text string)
  (let* ((delim (or delimiter (%sniff-delimiter text)))
         (raw-rows (%parse-delimited-records text delim)))
    (when (null raw-rows)
      (return-from parse-csv-string
        (make-instance 'collection-source :title title :rows #() :kind :vector :columns #())))
    (let* ((header-row (if header-p (first raw-rows) nil))
           (data-rows (if header-p (rest raw-rows) raw-rows))
           (ncols (max (if header-row (length header-row) 0)
                       (loop for r in data-rows maximize (length r))))
           (nrows (length data-rows))
           (row-vec (make-array nrows)))
      (loop for r in data-rows for i from 0 do
        (let ((rv (make-array ncols :initial-element nil)))
          (loop for cell in r for c from 0 below ncols do
            (setf (aref rv c) (if infer-types-p (%parse-number-or-bool cell) cell)))
          (setf (aref row-vec i) rv)))
      (let* ((sample-n (min nrows 64))
             (cols (make-array ncols)))
        (dotimes (c ncols)
          (let* ((hdr (or (and header-row (< c (length header-row))
                               (let ((h (string-trim '(#\Space #\Tab) (nth c header-row))))
                                 (when (plusp (length h)) h)))
                          (format nil "Col ~D" c)))
                 (samples (loop for i below sample-n collect (aref (aref row-vec i) c)))
                 (col (%make-inferred-column c samples)))
            (setf (column-label col) hdr
                  (column-sensitive-p col) (%sensitive-key-p hdr)
                  (column-width col) (%default-col-width hdr (column-type col))
                  (aref cols c) col)))
        (make-instance 'collection-source
                       :title title
                       :rows row-vec
                       :kind :vector
                       :columns cols)))))

(defun parse-tsv-string (text &key (header-p t) (infer-types-p t) (title "TSV"))
  "Parse tab-separated TEXT into a COLLECTION-SOURCE."
  (parse-csv-string text :delimiter #\Tab :header-p header-p :infer-types-p infer-types-p :title title))

(defun load-csv-file (path &key delimiter (header-p t) (infer-types-p t))
  "Read CSV or TSV file at PATH into a COLLECTION-SOURCE."
  (let* ((p (pathname path))
         (ext (string-downcase (or (pathname-type p) "")))
         (eff-delim (or delimiter (when (string= ext "tsv") #\Tab)))
         (text (uiop:read-file-string p :external-format :utf-8)))
    (parse-csv-string text :delimiter eff-delim :header-p header-p :infer-types-p infer-types-p
                           :title (file-namestring p))))

(defun parse-jsonl-string (text &key (title "JSONL") (max-rows 100000))
  "Parse newline-delimited JSON (JSONL/NDJSON) TEXT into a TABULAR-SOURCE."
  (check-type text string)
  (let ((records nil) (count 0))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil nil)
            while (and line (< count max-rows))
            for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
            when (plusp (length trimmed))
              do (push (parse-json trimmed) records)
                 (incf count)))
    (make-tabular-source (nreverse records) :title title)))

(defun load-json-file (path)
  "Read a JSON or JSONL/NDJSON file at PATH into a TABULAR-SOURCE using GENERIX.JSON:PARSE-JSON."
  (let* ((p (pathname path))
         (ext (string-downcase (or (pathname-type p) "")))
         (name (file-namestring p))
         (text (uiop:read-file-string p :external-format :utf-8)))
    (if (member ext '("jsonl" "ndjson") :test #'string=)
        (parse-jsonl-string text :title name)
        (let ((parsed (parse-json text)))
          (cond
            ((and (hash-table-p parsed) (= 1 (hash-table-count parsed)))
             ;; Unwrap single-key envelope like {"hosts": [...]} automatically.
             (let (only-val only-key)
               (maphash (lambda (k v) (setf only-key k only-val v)) parsed)
               (if (and (vectorp only-val) (not (stringp only-val)) (plusp (length only-val)))
                   (make-tabular-source only-val :title (format nil "~A (~A)" name only-key))
                   (make-tabular-source parsed :title name))))
            (t (make-tabular-source parsed :title name)))))))

(defun %safe-sexp-readtable ()
  (let ((rt (copy-readtable nil)))
    (set-macro-character #\# (lambda (stream char)
                               (declare (ignore stream char))
                               (error "Reader dispatch macro # is disallowed in safe S-exp loading"))
                         nil rt)
    rt))

(defun parse-sexp-string (text &key (title "S-exp"))
  "Safely read S-expression TEXT (*READ-EVAL* NIL, # dispatch disabled) into a TABULAR-SOURCE."
  (check-type text string)
  (let ((*read-eval* nil)
        (*readtable* (%safe-sexp-readtable))
        (*package* (find-package '#:generix.sheet))
        (eof (list :eof))
        (forms nil))
    (with-input-from-string (in text)
      (loop for form = (read in nil eof)
            until (eq form eof)
            do (push form forms)))
    (setf forms (nreverse forms))
    (if (= 1 (length forms))
        (make-tabular-source (first forms) :title title)
        (make-tabular-source forms :title title))))

(defun load-sexp-file (path)
  "Safely load an S-expression file (.sexp / .lisp data) at PATH into a TABULAR-SOURCE."
  (let* ((p (pathname path))
         (text (uiop:read-file-string p :external-format :utf-8)))
    (parse-sexp-string text :title (file-namestring p))))

(defun open-data-file (path)
  "Open a structured data file (.csv, .tsv, .json, .jsonl, .ndjson, .sexp, .lisp) as a TABULAR-SOURCE."
  (let* ((p (pathname path))
         (ext (string-downcase (or (pathname-type p) ""))))
    (cond
      ((member ext '("csv" "tsv") :test #'string=) (load-csv-file p))
      ((member ext '("json" "jsonl" "ndjson") :test #'string=) (load-json-file p))
      ((member ext '("sexp" "lisp" "eld") :test #'string=) (load-sexp-file p))
      (t (error "Unsupported data file extension .~A (expected csv, tsv, json, jsonl, sexp)" ext)))))
