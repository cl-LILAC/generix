;;;; Pure-CL unified diff parser, token-aware intraline word-diff, Lisp defun
;;;; hunk-header resolver, and partial hunk/line patch synthesizer.

(in-package #:generix.git)

;;; ---------------------------------------------------------------------------
;;; 1. String & Path Helpers
;;; ---------------------------------------------------------------------------

(defun %split-lines (text)
  "Split TEXT on LF into a list of strings, stripping trailing CR if present."
  (if (or (null text) (zerop (length text)))
      nil
      (let ((len (length text))
            (start 0)
            (out nil))
        (loop while (<= start len) do
          (let* ((nl (position #\Newline text :start start))
                 (end (or nl len))
                 (clean-end (if (and (> end start) (char= #\Return (char text (1- end))))
                                (1- end)
                                end)))
            (unless (and (null nl) (= start len))
              (push (subseq text start clean-end) out))
            (if nl
                (setf start (1+ nl))
                (return))))
        (nreverse out))))

(defun %unquote-git-path (raw)
  "Decode a Git C-quoted path if wrapped in double quotes, else return RAW."
  (if (and (>= (length raw) 2)
           (char= #\" (char raw 0))
           (char= #\" (char raw (1- (length raw)))))
      (let ((n (1- (length raw)))
            (i 1)
            (octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (flet ((push-byte (b) (vector-push-extend b octets))
               (push-char (ch)
                 (let ((bytes (sb-ext:string-to-octets (string ch) :external-format :utf-8)))
                   (loop for b across bytes do (vector-push-extend b octets)))))
          (loop while (< i n) do
            (let ((ch (char raw i)))
              (cond
                ((and (char= ch #\\) (< (1+ i) n))
                 (incf i)
                 (let ((esc (char raw i)))
                   (cond
                     ((and (char<= #\0 esc #\7) (<= (+ i 3) n)
                           (char<= #\0 (char raw (+ i 1)) #\7)
                           (char<= #\0 (char raw (+ i 2)) #\7))
                      (push-byte (+ (* 64 (- (char-code esc) 48))
                                    (* 8 (- (char-code (char raw (+ i 1))) 48))
                                    (- (char-code (char raw (+ i 2))) 48)))
                      (incf i 3))
                     (t
                      (push-char (case esc
                                   (#\n #\Newline)
                                   (#\r #\Return)
                                   (#\t #\Tab)
                                   (#\\ #\\)
                                   (#\" #\")
                                   (otherwise esc)))
                      (incf i)))))
                (t
                 (push-char ch)
                 (incf i))))))
        (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?)))
      raw))

(defun %strip-diff-prefix (raw prefix)
  "Strip PREFIX (\"a/\" or \"b/\") from a diff path, returning NIL for /dev/null."
  (let* ((tab (position #\Tab raw))
         (trimmed (if tab (subseq raw 0 tab) raw))
         (unq (%unquote-git-path trimmed)))
    (cond
      ((string= unq "/dev/null") nil)
      ((and (>= (length unq) (length prefix))
            (string= unq prefix :end1 (length prefix)))
       (subseq unq (length prefix)))
      (t unq))))

(defun %parse-diff-git-paths (line)
  "Parse `diff --git a/OLD b/NEW` fallback paths before --- / +++ arrive."
  (let ((rest (subseq line 11)))
    (cond
      ;; Quoted form: "a/..." "b/..."
      ((and (plusp (length rest)) (char= #\" (char rest 0)))
       (let ((pos 1) (n (length rest)))
         (loop while (< pos n) do
           (cond ((char= #\\ (char rest pos)) (incf pos 2))
                 ((char= #\" (char rest pos)) (incf pos) (return))
                 (t (incf pos))))
         (let* ((left (subseq rest 0 pos))
                (right (string-left-trim '(#\Space) (subseq rest pos))))
           (values (%strip-diff-prefix left "a/")
                   (%strip-diff-prefix right "b/")))))
      (t
       (let ((sep (search " b/" rest)))
         (if sep
             (values (%strip-diff-prefix (subseq rest 0 sep) "a/")
                     (%strip-diff-prefix (subseq rest (1+ sep)) "b/"))
             (values nil nil)))))))

(defun %parse-hunk-header (line)
  "Parse `@@ -OLD[,OC] +NEW[,NC] @@[ HEADER]` into (VALUES OLD OC NEW NC HEADER)."
  (when (and (>= (length line) 7) (string= line "@@ -" :end1 4))
    (let ((close (search " @@" line :start2 4)))
      (when close
        (let* ((range-str (subseq line 4 close))
               (plus (position #\+ range-str)))
          (when plus
            (labels ((parse-pair (s)
                       (let ((comma (position #\, s)))
                         (if comma
                             (values (parse-integer s :end comma :junk-allowed t)
                                     (parse-integer s :start (1+ comma) :junk-allowed t))
                             (values (parse-integer s :junk-allowed t) 1)))))
              (multiple-value-bind (os oc) (parse-pair (string-trim '(#\Space) (subseq range-str 0 plus)))
                (multiple-value-bind (ns nc) (parse-pair (string-trim '(#\Space) (subseq range-str (1+ plus))))
                  (when (and os oc ns nc)
                    (let ((tail-start (+ close 3)))
                      (values os oc ns nc
                              (if (< tail-start (length line))
                                  (string-left-trim '(#\Space) (subseq line tail-start))
                                  "")))))))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Token-Aware Intraline Word-Diff (Pure Common Lisp)
;;; ---------------------------------------------------------------------------

(defun %tokenize-intraline (text)
  "Split TEXT into a vector of (START END) token spans (identifiers, whitespace, punctuation)."
  (let ((n (length text))
        (i 0)
        (tokens (make-array 16 :adjustable t :fill-pointer 0)))
    (flet ((word-char-p (c) (or (alphanumericp c) (char= c #\_) (char= c #\-)))
           (ws-p (c) (or (char= c #\Space) (char= c #\Tab))))
      (loop while (< i n) do
        (let ((start i) (ch (char text i)))
          (cond
            ((word-char-p ch)
             (incf i)
             (loop while (and (< i n) (word-char-p (char text i))) do (incf i)))
            ((ws-p ch)
             (incf i)
             (loop while (and (< i n) (ws-p (char text i))) do (incf i)))
            (t
             (incf i)))
          (vector-push-extend (cons start i) tokens))))
    tokens))

(defun %merge-adjacent-ranges (ranges)
  "Merge contiguous or overlapping (START . END) pairs in ascending order."
  (let ((out nil))
    (dolist (r ranges (nreverse out))
      (if (and out (>= (cdar out) (car r)))
          (setf (cdar out) (max (cdar out) (cdr r)))
          (push (cons (car r) (cdr r)) out)))))

(defun %prefix-suffix-intraline (old-text new-text)
  "Fast O(N) common-prefix/suffix fallback for very long lines."
  (let* ((lo (length old-text))
         (ln (length new-text))
         (min-len (min lo ln))
         (pre 0)
         (suf 0))
    (loop while (and (< pre min-len)
                     (char= (char old-text pre) (char new-text pre)))
          do (incf pre))
    (loop while (and (< (+ pre suf) min-len)
                     (char= (char old-text (- lo 1 suf))
                            (char new-text (- ln 1 suf))))
          do (incf suf))
    (let ((old-end (- lo suf))
          (new-end (- ln suf)))
      (values (when (< pre old-end) (list (cons pre old-end)))
              (when (< pre new-end) (list (cons pre new-end)))))))

(defun compute-intraline-diff (old-text new-text)
  "Compute intraline character change ranges between OLD-TEXT and NEW-TEXT.
Return (VALUES OLD-RANGES NEW-RANGES) where each value is a list of (START . END)
column pairs. Returns (VALUES NIL NIL) if lines are identical or overwhelmingly
dissimilar so whole-line changes avoid noisy full-row word highlights."
  (check-type old-text string)
  (check-type new-text string)
  (when (string= old-text new-text)
    (return-from compute-intraline-diff (values nil nil)))
  (let ((lo (length old-text))
        (ln (length new-text)))
    (when (or (zerop lo) (zerop ln))
      (return-from compute-intraline-diff (values nil nil)))
    (let* ((ta (%tokenize-intraline old-text))
           (tb (%tokenize-intraline new-text))
           (na (length ta))
           (nb (length tb)))
      ;; Bound DP table size to keep worst-case parsing fast and bounded.
      (when (> (* na nb) 16384)
        (return-from compute-intraline-diff (%prefix-suffix-intraline old-text new-text)))
      (flet ((tok= (i j)
               (let ((a (aref ta i)) (b (aref tb j)))
                 (and (= (- (cdr a) (car a)) (- (cdr b) (car b)))
                      (string= old-text new-text :start1 (car a) :end1 (cdr a)
                                                 :start2 (car b) :end2 (cdr b))))))
        ;; Trim shared prefix and suffix tokens before running LCS DP.
        (let ((pre 0) (suf 0) (min-t (min na nb)))
          (loop while (and (< pre min-t) (tok= pre pre)) do (incf pre))
          (loop while (and (< (+ pre suf) min-t) (tok= (- na 1 suf) (- nb 1 suf))) do (incf suf))
          (let* ((ma (- na pre suf))
                 (mb (- nb pre suf))
                 (old-ranges nil)
                 (new-ranges nil)
                 (matched-chars 0))
            ;; Count prefix/suffix matched characters
            (loop for i from 0 below pre do
              (let ((a (aref ta i))) (incf matched-chars (- (cdr a) (car a)))))
            (loop for i from (- na suf) below na do
              (let ((a (aref ta i))) (incf matched-chars (- (cdr a) (car a)))))
            (cond
              ((zerop ma)
               (loop for j from pre below (- nb suf) do (push (aref tb j) new-ranges)))
              ((zerop mb)
               (loop for i from pre below (- na suf) do (push (aref ta i) old-ranges)))
              (t
               (let* ((cols (1+ mb))
                      (dp (make-array (* (1+ ma) cols) :element-type 'fixnum :initial-element 0)))
                 (declare (type fixnum ma mb cols))
                 (loop for i from (1- ma) downto 0 do
                   (loop for j from (1- mb) downto 0 do
                     (let ((idx (+ (* i cols) j)))
                       (setf (aref dp idx)
                             (if (tok= (+ pre i) (+ pre j))
                                 (1+ (aref dp (+ (* (1+ i) cols) (1+ j))))
                                 (max (aref dp (+ (* (1+ i) cols) j))
                                      (aref dp (+ (* i cols) (1+ j)))))))))
                 ;; Backtrack to extract unmatched spans
                 (let ((i 0) (j 0))
                   (loop while (or (< i ma) (< j mb)) do
                     (cond
                       ((and (< i ma) (< j mb) (tok= (+ pre i) (+ pre j)))
                        (let ((a (aref ta (+ pre i))))
                          (incf matched-chars (- (cdr a) (car a))))
                        (incf i) (incf j))
                       ((and (< i ma)
                             (or (= j mb)
                                 (>= (aref dp (+ (* (1+ i) cols) j))
                                     (aref dp (+ (* i cols) (1+ j))))))
                        (push (aref ta (+ pre i)) old-ranges)
                        (incf i))
                       (t
                        (push (aref tb (+ pre j)) new-ranges)
                        (incf j))))))))
            ;; Suppress intraline highlights when lines share < 20% of their text.
            (let ((max-chars (max lo ln)))
              (if (< (* matched-chars 5) max-chars)
                  (values nil nil)
                  (values (%merge-adjacent-ranges (nreverse old-ranges))
                          (%merge-adjacent-ranges (nreverse new-ranges)))))))))))

(defun %annotate-hunk-intraline (lines-vec)
  "Pair contiguous runs of :DEL and :ADD lines in LINES-VEC and compute intraline word ranges."
  (let ((n (length lines-vec))
        (i 0))
    (loop while (< i n) do
      (if (eq :del (diff-line-kind (svref lines-vec i)))
          (let ((del-start i))
            (loop while (and (< i n) (eq :del (diff-line-kind (svref lines-vec i)))) do (incf i))
            (let ((del-end i)
                  (add-start i))
              (loop while (and (< i n) (eq :add (diff-line-kind (svref lines-vec i)))) do (incf i))
              (let* ((add-end i)
                     (del-len (- del-end del-start))
                     (add-len (- add-end add-start))
                     (pairs (min del-len add-len)))
                ;; Pair 1:1 when counts match or up to a small bounded edit block
                (when (and (plusp pairs) (<= (max del-len add-len) 12))
                  (dotimes (k pairs)
                    (let ((dl (svref lines-vec (+ del-start k)))
                          (al (svref lines-vec (+ add-start k))))
                      (multiple-value-bind (dr ar)
                          (compute-intraline-diff (diff-line-text dl) (diff-line-text al))
                        (setf (diff-line-word-ranges dl) dr
                              (diff-line-word-ranges al) ar))))))))
          (incf i))))
  lines-vec)

;;; ---------------------------------------------------------------------------
;;; 3. Unified Diff Parser
;;; ---------------------------------------------------------------------------

(defun parse-unified-diff (text &key staged-p truncated-p (intraline-p t))
  "Parse unified diff TEXT (as emitted by `git diff --no-ext-diff --no-color`)
into a list of GIT-FILE-DIFF instances containing GIT-HUNK and GIT-DIFF-LINE
objects. When INTRALINE-P is true (default), paired deletion/addition blocks
receive intraline word-diff ranges."
  (let ((raw-lines (%split-lines text))
        (files nil)
        (cur-file nil)
        (cur-hunk nil)
        (cur-hunk-lines nil)
        (cur-headers nil)
        (old-ln 0)
        (new-ln 0)
        (last-diff-line nil))
    (labels ((finish-hunk ()
               (when cur-hunk
                 (let ((vec (coerce (nreverse cur-hunk-lines) 'simple-vector)))
                   (when intraline-p (%annotate-hunk-intraline vec))
                   (setf (git-hunk-lines cur-hunk) vec)
                   (push cur-hunk (file-diff-hunks cur-file))
                   (incf (file-diff-added-count cur-file) (git-hunk-added-count cur-hunk))
                   (incf (file-diff-deleted-count cur-file) (git-hunk-deleted-count cur-hunk)))
                 (setf cur-hunk nil cur-hunk-lines nil last-diff-line nil)))
             (finish-file ()
               (finish-hunk)
               (when cur-file
                 (setf (file-diff-hunks cur-file) (nreverse (file-diff-hunks cur-file))
                       (file-diff-header-lines cur-file) (nreverse cur-headers)
                       (file-diff-language cur-file)
                       (let ((p (or (file-diff-new-path cur-file) (file-diff-old-path cur-file))))
                         (if p (syntax:detect-language p) :plain)))
                 (push cur-file files)
                 (setf cur-file nil cur-headers nil)))
             (ensure-file ()
               (unless cur-file
                 (setf cur-file (make-instance 'git-file-diff
                                               :staged-p staged-p
                                               :truncated-p truncated-p)))))
      (dolist (line raw-lines)
        (cond
          ((uiop:string-prefix-p "diff --git " line)
           (finish-file)
           (multiple-value-bind (oldp newp) (%parse-diff-git-paths line)
             (setf cur-file (make-instance 'git-file-diff
                                           :old-path oldp
                                           :new-path newp
                                           :staged-p staged-p
                                           :truncated-p truncated-p)))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "new file mode " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :added
                 (file-diff-old-path cur-file) nil
                 (file-diff-mode-change cur-file) line)
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "deleted file mode " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :deleted
                 (file-diff-new-path cur-file) nil
                 (file-diff-mode-change cur-file) line)
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "old mode " line))
           (ensure-file)
           (setf (file-diff-mode-change cur-file) line)
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "new mode " line))
           (ensure-file)
           (setf (file-diff-mode-change cur-file)
                 (if (file-diff-mode-change cur-file)
                     (format nil "~A -> ~A" (file-diff-mode-change cur-file) line)
                     line))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "rename from " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :renamed
                 (file-diff-old-path cur-file) (%unquote-git-path (subseq line 12)))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "rename to " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :renamed
                 (file-diff-new-path cur-file) (%unquote-git-path (subseq line 10)))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "copy from " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :copied
                 (file-diff-old-path cur-file) (%unquote-git-path (subseq line 10)))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "copy to " line))
           (ensure-file)
           (setf (file-diff-status cur-file) :copied
                 (file-diff-new-path cur-file) (%unquote-git-path (subseq line 8)))
           (push line cur-headers))
          ((and (null cur-hunk)
                (or (uiop:string-prefix-p "Binary files " line)
                    (string= line "GIT binary patch")))
           (ensure-file)
           (setf (file-diff-binary-p cur-file) t
                 (file-diff-status cur-file) :binary)
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "--- " line))
           (ensure-file)
           (let ((p (%strip-diff-prefix (subseq line 4) "a/")))
             (setf (file-diff-old-path cur-file) p)
             (when (null p) (setf (file-diff-status cur-file) :added)))
           (push line cur-headers))
          ((and (null cur-hunk) (uiop:string-prefix-p "+++ " line))
           (ensure-file)
           (let ((p (%strip-diff-prefix (subseq line 4) "b/")))
             (setf (file-diff-new-path cur-file) p)
             (when (null p) (setf (file-diff-status cur-file) :deleted)))
           (push line cur-headers))
          ((uiop:string-prefix-p "@@ -" line)
           (ensure-file)
           (finish-hunk)
           (multiple-value-bind (os oc ns nc hdr) (%parse-hunk-header line)
             (when os
               (setf old-ln os
                     new-ln ns
                     cur-hunk (make-instance 'git-hunk
                                             :file cur-file
                                             :old-start os :old-count oc
                                             :new-start ns :new-count nc
                                             :header (or hdr "")
                                             :staged-p staged-p)))))
          (cur-hunk
           (cond
             ((string= line "\\ No newline at end of file")
              (when last-diff-line
                (setf (diff-line-no-newline-p last-diff-line) t)))
             ((zerop (length line))
              ;; Empty context line with omitted leading space
              (let ((dl (make-git-diff-line :kind :ctx :text "" :old-no old-ln :new-no new-ln)))
                (incf old-ln) (incf new-ln)
                (setf last-diff-line dl)
                (push dl cur-hunk-lines)))
             ((char= #\+ (char line 0))
              (let ((dl (make-git-diff-line :kind :add :text (subseq line 1)
                                            :old-no nil :new-no new-ln)))
                (incf new-ln)
                (incf (git-hunk-added-count cur-hunk))
                (setf last-diff-line dl)
                (push dl cur-hunk-lines)))
             ((char= #\- (char line 0))
              (let ((dl (make-git-diff-line :kind :del :text (subseq line 1)
                                            :old-no old-ln :new-no nil)))
                (incf old-ln)
                (incf (git-hunk-deleted-count cur-hunk))
                (setf last-diff-line dl)
                (push dl cur-hunk-lines)))
             ((char= #\Space (char line 0))
              (let ((dl (make-git-diff-line :kind :ctx :text (subseq line 1)
                                            :old-no old-ln :new-no new-ln)))
                (incf old-ln) (incf new-ln)
                (setf last-diff-line dl)
                (push dl cur-hunk-lines)))))
          (cur-file
           (push line cur-headers))))
      (finish-file))
    (nreverse files)))

;;; ---------------------------------------------------------------------------
;;; 4. Lisp Enclosing-Symbol Hunk Header Resolver
;;; ---------------------------------------------------------------------------

(defun resolve-lisp-enclosing-symbol (lines target-line-1based &optional engine)
  "Resolve the enclosing Common Lisp definition (e.g. `(defun foo)`) covering
1-based line TARGET-LINE-1BASED in LINES using GENERIX.SYNTAX:SYNTAX-DOCUMENT-OUTLINE.
Returns a display string or NIL if no enclosing definition is found."
  (when (and lines (plusp (length lines)) (integerp target-line-1based) (plusp target-line-1based))
    (let* ((eng (or engine (syntax:make-syntax-engine :lisp :backend :pure)))
           (outline (ignore-errors (syntax:syntax-document-outline eng lines)))
           (target-0 (1- target-line-1based))
           (best nil))
      (dolist (entry outline)
        (let ((ln (getf entry :line)))
          (when (and (integerp ln) (<= ln target-0))
            (setf best entry))))
      (when best
        (let ((kind (getf best :kind))
              (name (getf best :name)))
          (if (and kind name)
              (format nil "(~(~A~) ~A)" kind name)
              name))))))

(defun %read-file-lines-bounded (path &optional (max-bytes (* 2 1024 1024)))
  (handler-case
      (when (and path (probe-file path))
        (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
          (when (<= (file-length in) max-bytes)
            (let ((out (make-array 64 :adjustable t :fill-pointer 0)))
              (loop for line = (read-line in nil nil)
                    while line
                    do (vector-push-extend (string-right-trim '(#\Return) line) out))
              out))))
    (error () nil)))

(defun annotate-diff-with-lisp-outlines (file-diffs &key repo-root lines-provider)
  "Populate GIT-HUNK-CONTEXT-SYMBOL for every :LISP file in FILE-DIFFS.
LINES-PROVIDER, if supplied, is called with (FILE-DIFF) and returns a sequence
of file source lines; otherwise REPO-ROOT is used to read the file from disk."
  (let ((engine (syntax:make-syntax-engine :lisp :backend :pure)))
    (dolist (fd file-diffs file-diffs)
      (when (and (eq :lisp (file-diff-language fd)) (file-diff-hunks fd))
        (let* ((rel (or (file-diff-new-path fd) (file-diff-old-path fd)))
               (lines (cond
                        (lines-provider (funcall lines-provider fd))
                        ((and repo-root rel)
                         (%read-file-lines-bounded
                          (merge-pathnames rel (uiop:ensure-directory-pathname repo-root)))))))
          (when (and lines (plusp (length lines)))
            (syntax:syntax-invalidate engine 0)
            (dolist (h (file-diff-hunks fd))
              ;; Pick the first changed line in the hunk when possible so a hunk whose
              ;; leading context starts just before a DEFUN resolves to the DEFUN itself.
              (let* ((hlines (git-hunk-lines h))
                     (probe-ln
                       (or (loop for dl across hlines
                                 when (and (not (eq :ctx (diff-line-kind dl)))
                                           (diff-line-new-no dl))
                                   return (diff-line-new-no dl))
                           (max 1 (git-hunk-new-start h))))
                     (sym (resolve-lisp-enclosing-symbol lines probe-ln engine)))
                (when sym
                  (setf (git-hunk-context-symbol h) sym))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Partial Hunk & Line-Range Patch Synthesizer
;;; ---------------------------------------------------------------------------

(defun %format-patch-path (path prefix)
  (if (or (null path) (zerop (length path)))
      "/dev/null"
      (concatenate 'string prefix path)))

(defun synthesize-hunk-patch (hunk &key selected-indices (mode :stage))
  "Build a valid unified diff patch string for HUNK suitable for `git apply --unidiff-zero`.
When SELECTED-INDICES is NIL, emits the entire hunk.
When SELECTED-INDICES is a list/vector of 0-based indices into (GIT-HUNK-LINES HUNK):
  - MODE :STAGE   builds a forward patch for `git apply --cached --unidiff-zero`
                  (unselected + omitted, unselected - converted to context).
  - MODE :UNSTAGE builds a reverse-target patch for `git apply --cached --reverse --unidiff-zero`
                  (unselected + converted to context, unselected - omitted).
  - MODE :DISCARD builds a reverse-target patch for `git apply --reverse --unidiff-zero`
                  (same algebra as :UNSTAGE).
Returns NIL if no actionable + or - lines remain in the synthesized patch."
  (check-type hunk git-hunk)
  (check-type mode (member :stage :unstage :discard))
  (let* ((fd (git-hunk-file hunk))
         (old-path (and fd (file-diff-old-path fd)))
         (new-path (and fd (file-diff-new-path fd)))
         (lines (git-hunk-lines hunk))
         (n (length lines))
         (partial-p (not (null selected-indices)))
         (sel-set (when partial-p
                    (let ((ht (make-hash-table :test #'eql)))
                      (if (listp selected-indices)
                          (dolist (idx selected-indices) (setf (gethash idx ht) t))
                          (loop for idx across selected-indices do (setf (gethash idx ht) t)))
                      ht)))
         (reverse-mode-p (member mode '(:unstage :discard)))
         (emitted nil)
         (old-count 0)
         (new-count 0)
         (has-change-p nil))
    (dotimes (i n)
      (let* ((dl (svref lines i))
             (kind (diff-line-kind dl))
             (sel (or (not partial-p) (gethash i sel-set))))
        (ecase kind
          (:ctx
           (incf old-count)
           (incf new-count)
           (push (cons #\Space dl) emitted))
          (:add
           (cond
             (sel
              (setf has-change-p t)
              (incf new-count)
              (push (cons #\+ dl) emitted))
             (reverse-mode-p
              ;; Present in target (index/worktree) and kept unchanged
              (incf old-count)
              (incf new-count)
              (push (cons #\Space dl) emitted))
             (t
              ;; Forward :stage mode: omit unselected additions
              nil)))
          (:del
           (cond
             (sel
              (setf has-change-p t)
              (incf old-count)
              (push (cons #\- dl) emitted))
             (reverse-mode-p
              ;; Reverse :unstage/:discard: not in target and not restored -> omit
              nil)
             (t
              ;; Forward :stage mode: present in old/index, keep as context
              (incf old-count)
              (incf new-count)
              (push (cons #\Space dl) emitted)))))))
    (unless has-change-p
      (return-from synthesize-hunk-patch nil))
    (let* ((ordered (nreverse emitted))
           (eff-old (if (and partial-p (null old-path)) new-path old-path))
           (eff-new (if (and partial-p (null new-path)) old-path new-path))
           (old-start (if (zerop old-count) 0 (git-hunk-old-start hunk)))
           (new-start (if (zerop new-count) 0 (git-hunk-new-start hunk))))
      (with-output-to-string (out)
        (format out "--- ~A~%+++ ~A~%"
                (%format-patch-path eff-old "a/")
                (%format-patch-path eff-new "b/"))
        (format out "@@ -~D,~D +~D,~D @@~%" old-start old-count new-start new-count)
        (dolist (pair ordered)
          (let ((sign (car pair))
                (dl (cdr pair)))
            (write-char sign out)
            (write-string (diff-line-text dl) out)
            (write-char #\Newline out)
            (when (diff-line-no-newline-p dl)
              (write-string "\\ No newline at end of file" out)
              (write-char #\Newline out))))))))
