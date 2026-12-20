(in-package #:generix.sheet)

;;; ===========================================================================
;;; Exporters: CSV, JSON, S-exp, Markdown, and Atomic SilverBullet Notes
;;; ===========================================================================

(defun %effective-indices (source indices)
  (or indices
      (let* ((n (source-row-count source))
             (v (make-array n)))
        (dotimes (i n v) (setf (aref v i) i)))))

(defun %csv-escape (str)
  (if (or (find #\, str) (find #\" str) (find #\Newline str) (find #\Return str))
      (with-output-to-string (out)
        (write-char #\" out)
        (loop for c across str do
          (when (char= c #\") (write-char #\" out))
          (write-char c out))
        (write-char #\" out))
      str))

(defun export-sheet-csv (source &key indices)
  "Export SOURCE (optionally filtered/ordered by INDICES) to an RFC 4180 CSV string."
  (let ((cols (source-columns source))
        (idxs (%effective-indices source indices)))
    (with-output-to-string (out)
      (loop for col across cols for c from 0 do
        (when (plusp c) (write-char #\, out))
        (write-string (%csv-escape (column-label col)) out))
      (terpri out)
      (loop for idx across idxs
            for row = (source-row-at source idx) do
        (loop for col across cols for c from 0 do
          (when (plusp c) (write-char #\, out))
          (let ((txt (if (column-sensitive-p col)
                         "[redacted]"
                         (format-cell-value (source-cell-value source row col) col :max-len 4096))))
            (write-string (%csv-escape txt) out)))
        (terpri out)))))

(defun export-sheet-json (source &key indices)
  "Export SOURCE (optionally filtered/ordered by INDICES) to an RFC 8259 JSON array string."
  (let* ((cols (source-columns source))
         (idxs (%effective-indices source indices))
         (arr (make-array (length idxs))))
    (loop for idx across idxs for i from 0
          for row = (source-row-at source idx) do
      (let ((ht (make-hash-table :test #'equal)))
        (loop for col across cols do
          (let* ((k (column-label col))
                 (v (if (column-sensitive-p col)
                        "[redacted]"
                        (let ((raw (source-cell-value source row col)))
                          (cond
                            ((or (null raw) (eq raw t) (eq raw :false)
                                 (stringp raw) (integerp raw) (floatp raw) (rationalp raw))
                             raw)
                            ((keywordp raw) (string-downcase (symbol-name raw)))
                            (t (format-cell-value raw col :max-len 4096)))))))
            (setf (gethash k ht) v)))
        (setf (aref arr i) ht)))
    (encode-json arr)))

(defun export-sheet-sexp (source &key indices)
  "Export SOURCE (optionally filtered/ordered by INDICES) to a readable S-expression string of plists."
  (let ((cols (source-columns source))
        (idxs (%effective-indices source indices)))
    (with-output-to-string (out)
      (write-string "(" out)
      (loop for idx across idxs for i from 0
            for row = (source-row-at source idx) do
        (when (plusp i) (terpri out) (write-char #\Space out))
        (write-char #\( out)
        (loop for col across cols for c from 0 do
          (when (plusp c) (write-char #\Space out))
          (let* ((kw (intern (%normalize-col-token (column-label col)) :keyword))
                 (v (if (column-sensitive-p col)
                        "[redacted]"
                        (let ((raw (source-cell-value source row col)))
                          (if (or (null raw) (eq raw t) (numberp raw) (stringp raw) (keywordp raw))
                              raw
                              (format-cell-value raw col :max-len 4096))))))
            (let ((*print-circle* t) (*print-pretty* nil))
              (prin1 kw out)
              (write-char #\Space out)
              (prin1 v out))))
        (write-char #\) out))
      (write-string ")" out)
      (terpri out))))

(defun %md-escape (str)
  (with-output-to-string (out)
    (loop for c across str do
      (cond ((char= c #\|) (write-string "\\|" out))
            ((or (char= c #\Newline) (char= c #\Return)) (write-char #\Space out))
            (t (write-char c out))))))

(defun export-sheet-markdown (source &key indices (max-rows nil))
  "Export SOURCE (optionally filtered/ordered by INDICES, capped by MAX-ROWS) to a GFM Markdown table string."
  (let* ((cols (source-columns source))
         (idxs (%effective-indices source indices))
         (total (length idxs))
         (limit (if max-rows (min total max-rows) total)))
    (with-output-to-string (out)
      ;; Header row
      (write-string "| " out)
      (loop for col across cols for c from 0 do
        (when (plusp c) (write-string " | " out))
        (write-string (%md-escape (column-label col)) out))
      (write-string " |" out) (terpri out)
      ;; Separator row with numeric right-alignment
      (write-string "| " out)
      (loop for col across cols for c from 0 do
        (when (plusp c) (write-string " | " out))
        (write-string (case (column-align col)
                        (:right "---:")
                        (:center ":---:")
                        (otherwise "---"))
                      out))
      (write-string " |" out) (terpri out)
      ;; Body rows
      (dotimes (i limit)
        (let ((row (source-row-at source (aref idxs i))))
          (write-string "| " out)
          (loop for col across cols for c from 0 do
            (when (plusp c) (write-string " | " out))
            (write-string (%md-escape
                           (if (column-sensitive-p col)
                               "[redacted]"
                               (format-cell-value (source-cell-value source row col) col :max-len 160)))
                          out))
          (write-string " |" out) (terpri out)))
      (when (< limit total)
        (format out "~%_Showing ~D of ~D rows._~%" limit total)))))

(defun %sanitize-note-slug (title)
  (let ((raw (with-output-to-string (out)
               (loop with prev-dash = t
                     for c across (string-downcase (or title "sheet-export")) do
                       (cond
                         ((or (alphanumericp c)) (write-char c out) (setf prev-dash nil))
                         ((not prev-dash) (write-char #\- out) (setf prev-dash t)))))))
    (let ((trimmed (string-trim '(#\-) raw)))
      (if (plusp (length trimmed))
          (subseq trimmed 0 (min 48 (length trimmed)))
          "sheet-export"))))

(defun export-sheet-to-silverbullet-note (source &key indices note-id filter-query (max-rows 200)
                                                      workbench-app (open-in-notes-p nil) notes-dir)
  "Atomically write SOURCE as a Markdown page inside the SilverBullet Notes space.
Uses GENERIX.WORKBENCH::WRITE-NOTE-ATOMICALLY, refreshes live Workbench notes inventory
when WORKBENCH-APP is provided, and returns the created pathname."
  (let* ((root (uiop:ensure-directory-pathname
                (or notes-dir generix.workbench:*notes-dir*)))
         (slug (or note-id (format nil "Exports/~A" (%sanitize-note-slug (source-title source)))))
         (rel (if (uiop:string-suffix-p ".md" (string-downcase slug))
                  slug
                  (concatenate 'string slug ".md")))
         (target (merge-pathnames rel root))
         (idxs (%effective-indices source indices))
         (md (with-output-to-string (out)
               (format out "---~%tags: sheet-export~%---~%# ~A~%~%" (source-title source))
               (format out "- **Rows:** ~D (total ~D)~%" (length idxs) (source-row-count source))
               (when (and filter-query (plusp (length filter-query)))
                 (format out "- **Filter:** `~A`~%" filter-query))
               (terpri out)
               (write-string (export-sheet-markdown source :indices idxs :max-rows max-rows) out))))
    (ensure-directories-exist target)
    (let ((stat (ignore-errors (sb-posix:stat (namestring target)))))
      (generix.workbench::write-note-atomically target md :replacing stat :sync-dir t))
    (when (and workbench-app (generix.workbench::notes-model workbench-app))
      (ignore-errors
        (setf (generix.workbench::local-pages (generix.workbench::notes-model workbench-app))
              (generix.workbench::scan-pages))
        (generix.workbench::update-note-rows workbench-app))
      (when open-in-notes-p
        (ignore-errors (generix.workbench:open-file-at-line workbench-app target 1))))
    target))
