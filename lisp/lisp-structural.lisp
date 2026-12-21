(defpackage #:generix.lisp-structural
  (:use #:cl)
  (:export #:scan-paren-spans #:paren-span #:paren-span-line #:paren-span-col
           #:paren-span-kind #:paren-span-depth #:paren-span-matched-p
           #:find-matching-paren #:enclosing-sexp-bounds #:enclosing-defun-bounds
           #:extract-form-text #:compute-lisp-indent #:indent-region-lines
           #:forward-sexp #:backward-sexp #:backward-up-list #:down-list
           #:paredit-slurp-forward #:paredit-barf-forward #:paredit-raise-sexp
           #:paredit-wrap-round #:paredit-splice-sexp
           #:*structural-command-cheatsheet* #:structural-cheatsheet-entries))

(in-package #:generix.lisp-structural)

(defstruct (paren-span (:constructor %span (line col kind depth)))
  "A source delimiter. Matching partners share a zero-based rainbow depth."
  (line 0 :type fixnum :read-only t) (col 0 :type fixnum :read-only t)
  (kind :open :type (member :open :close) :read-only t)
  (depth 0 :type fixnum :read-only t) (matched-p nil :type boolean))

(setf (documentation 'paren-span-line 'function) "Return the zero-based source line."
      (documentation 'paren-span-col 'function) "Return the zero-based character column."
      (documentation 'paren-span-kind 'function) "Return :OPEN or :CLOSE."
      (documentation 'paren-span-depth 'function) "Return the zero-based nesting level of this pair."
      (documentation 'paren-span-matched-p 'function) "Return true if the delimiter has a partner."
      (documentation '(setf paren-span-matched-p) 'function) "Set whether this span has a partner.")

;; START includes reader prefixes. CORE is the opening delimiter or atom itself.
;; END is exclusive, and remains NIL for incomplete forms.
(defstruct (node (:constructor %node (kind start core parent)))
  kind start core end parent first last next previous vector-p prefixes)

(defstruct (source (:constructor %source (lines starts root owners protected)))
  lines starts root owners protected)

(defun whitespace-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun terminating-p (ch)
  (or (null ch) (whitespace-p ch) (find ch "()\";'`,")))

(defun append-node (parent kind start core)
  (let ((node (%node kind start core parent))
        (previous (node-last parent)))
    (if previous
        (setf (node-next previous) node (node-previous node) previous)
        (setf (node-first parent) node))
    (setf (node-last parent) node)
    node))

(defun line-starts (lines)
  (let ((starts (make-array (length lines) :element-type 'fixnum)))
    (loop with start = 0 for line across lines for i from 0
          do (setf (aref starts i) start) (incf start (1+ (length line))))
    starts))

(defun walk-tokens (lines on-token on-newline)
  "Call ON-TOKEN with kind, prefixed start, core, exclusive end (NIL if
unfinished), and core line/column. ON-NEWLINE receives the next row and
whether it starts inside a literal or block comment. Never invoke READ."
  (let ((count (length lines)) (row 0) (col 0) (pos 0) (prefix nil))
    (labels ((peek ()
               (when (< row count)
                 (let ((line (aref lines row)))
                   (cond ((< col (length line)) (char line col))
                         ((< (1+ row) count) #\Newline)))))
             (ahead ()
               (let ((line (aref lines row)))
                 (when (< (1+ col) (length line)) (char line (1+ col)))))
             (step-char (&optional literal)
               (incf pos)
               (if (< col (length (aref lines row)))
                   (incf col)
                   (progn (incf row) (setf col 0) (funcall on-newline row literal))))
             (quoted-run (end)
               (step-char)
               (loop for ch = (peek) while ch do
                 (step-char t)
                 (cond ((char= ch end) (return t))
                       ((and (char= ch #\\) (peek)) (step-char t)))))
             (block-comment ()
               (step-char) (step-char)
               (loop with level = 1 for ch = (peek) while ch do
                 (cond ((and (char= ch #\#) (eql (ahead) #\|))
                        (incf level) (step-char) (step-char))
                       ((and (char= ch #\|) (eql (ahead) #\#))
                        (step-char) (step-char) (when (zerop (decf level)) (return)))
                       (t (step-char t)))))
             (symbol-run ()
               (loop for ch = (peek) until (terminating-p ch) do
                 (case ch
                   (#\| (unless (quoted-run #\|) (return nil)))
                   (#\\ (step-char) (unless (peek) (return nil)) (step-char t))
                   (otherwise (step-char)))
                 finally (return t))))
      (loop for ch = (peek) while ch do
        (cond
          ((whitespace-p ch) (step-char))
          ((char= ch #\;) (loop while (and (peek) (char/= (peek) #\Newline)) do (step-char)))
          ((and (char= ch #\#) (eql (ahead) #\|)) (block-comment))
          ((and (char= ch #\#) (eql (ahead) #\())
           (let ((start (or prefix pos)))
             (step-char)
             (funcall on-token :vector-open start pos (1+ pos) row col)
             (setf prefix nil) (step-char)))
          ((or (find ch "'`,") (and (char= ch #\#) (eql (ahead) #\')))
           (let ((start pos) (start-col col))
             (unless prefix (setf prefix pos))
             (when (or (char= ch #\#) (and (char= ch #\,) (member (ahead) '(#\@ #\.))))
               (step-char))
             (step-char)
             (funcall on-token :prefix start start pos row start-col)))
          ((char= ch #\()
           (funcall on-token :open (or prefix pos) pos (1+ pos) row col)
           (setf prefix nil) (step-char))
          ((char= ch #\))
           (funcall on-token :close pos pos (1+ pos) row col)
           (setf prefix nil) (step-char))
          (t
           (let* ((core pos) (start (or prefix pos)) (start-row row) (start-col col)
                  (complete
                    (cond ((char= ch #\") (quoted-run #\"))
                          ((and (char= ch #\#) (eql (ahead) #\\))
                           (step-char) (step-char)
                           (when (peek)
                             (if (alphanumericp (peek))
                                 (loop while (not (terminating-p (peek))) do (step-char))
                                 (step-char t))
                             t))
                          (t (symbol-run)))))
             (setf prefix nil)
             (funcall on-token :atom start core (when complete pos) start-row start-col))))))))

(defun parse-lines (lines)
  (let* ((count (length lines)) (root (%node :root 0 0 nil)) (parent root) (prefixes nil)
         (owners (make-array count :initial-element root))
         (protected (make-array count :element-type 'bit :initial-element 0)))
    (walk-tokens
     lines
     (lambda (kind start core end row col)
       (declare (ignore row col))
       (ecase kind
         (:prefix (push (cons start end) prefixes))
         ((:open :vector-open)
          (setf parent (append-node parent :list start core)
                (node-vector-p parent) (eq kind :vector-open)
                (node-prefixes parent) (nreverse prefixes) prefixes nil))
         (:close (setf prefixes nil)
                 (if (eq parent root)
                     (setf (node-end (append-node parent :error start core)) end)
                     (setf (node-end parent) end parent (node-parent parent))))
         (:atom (setf prefixes nil (node-end (append-node parent :atom start core)) end))))
     (lambda (row literal)
       (setf (aref owners row) parent)
       (when literal (setf (bit protected row) 1))))
    (%source lines (line-starts lines) root owners protected)))

(defun location (starts offset)
  (loop with low = 0 with high = (length starts)
        while (< (1+ low) high) for mid = (ash (+ low high) -1)
        do (if (<= (aref starts mid) offset) (setf low mid) (setf high mid))
        finally (return (values low (- offset (aref starts low))))))

(defun offset-at (source line col)
  (when (and (< -1 line (length (source-lines source)))
             (<= 0 col (length (aref (source-lines source) line))))
    (+ (aref (source-starts source) line) col)))

(defun char-at-offset (src pos)
  (when (and (plusp (length (source-lines src))) (>= pos 0))
    (multiple-value-bind (r c) (location (source-starts src) pos)
      (let ((line (aref (source-lines src) r)))
        (cond ((< c (length line)) (char line c))
              ((and (= c (length line)) (< (1+ r) (length (source-lines src)))) #\Newline))))))

(defun scan-paren-spans (lines &key (start-line 0) (end-line (length lines)))
  "Return two vectors for [START-LINE, END-LINE): ordered lists of PAREN-SPANs,
and nesting depths at each line's start. Both vectors index from START-LINE.
Pairing and lexical context account for the entire buffer, even outside the range."
  (assert (<= 0 start-line end-line (length lines)))
  (let* ((size (- end-line start-line)) (rows (make-array size :initial-element nil))
         (depths (make-array size :element-type 'fixnum :initial-element 0))
         (stack (make-array 16 :adjustable t :fill-pointer 0)))
    (flet ((emit (row col kind depth)
             (when (<= start-line row (1- end-line))
               (let ((span (%span row col kind depth)))
                 (push span (aref rows (- row start-line))) span))))
      (unless (zerop size)
        (walk-tokens
         lines
         (lambda (kind start core end row col)
           (declare (ignore start core end))
           (case kind
             ((:open :vector-open) (vector-push-extend (emit row col :open (length stack)) stack))
             (:close
              (let* ((paired (plusp (length stack))) (open (when paired (vector-pop stack)))
                     (close (emit row col :close (length stack))))
                (when open (setf (paren-span-matched-p open) t))
                (when close (setf (paren-span-matched-p close) paired))))))
         (lambda (row literal)
           (declare (ignore literal))
           (when (<= start-line row (1- end-line))
             (setf (aref depths (- row start-line)) (length stack)))))))
    (loop for i below size do (setf (aref rows i) (nreverse (aref rows i))))
    (values rows depths)))

(defun contains-offset-p (node pos)
  (and (<= (node-start node) pos) (or (null (node-end node)) (< pos (node-end node)))))

(defun node-at (source pos)
  (loop with parent = (source-root source)
        for child = (loop for n = (node-first parent) then (node-next n)
                          while (and n (<= (node-start n) pos))
                          when (contains-offset-p n pos) return n)
        while child do (setf parent child) finally (return parent)))

(defun list-at (source pos)
  (let ((n (node-at source pos)))
    (if (eq (node-kind n) :atom) (node-parent n) n)))

(defun complete-p (n)
  (and n (node-end n) (member (node-kind n) '(:list :atom))))

(defun complete-list-p (n)
  (and (complete-p n) (eq (node-kind n) :list)))

(defun bounds (src n)
  (when (complete-p n)
    (multiple-value-bind (sl sc) (location (source-starts src) (node-start n))
      (multiple-value-bind (el ec) (location (source-starts src) (node-end n))
        (values sl sc el ec)))))

(defun find-matching-paren (lines line col)
  "Return the partner's line and column for a real delimiter under point, or NIL."
  ;; Redraws ask at ordinary characters and end of line, too. Only
  ;; the parser can decide whether a parenthesis is inside a literal.
  (unless (and (< -1 line (length lines))
               (< -1 col (length (aref lines line)))
               (find (char (aref lines line) col) "()"))
    (return-from find-matching-paren nil))
  (let* ((src (parse-lines lines)) (pos (offset-at src line col))
         (n (and pos (node-at src pos))))
    (when (complete-list-p n)
      (let ((open (node-core n)) (close (1- (node-end n))))
        (cond ((= pos open) (location (source-starts src) close))
              ((= pos close) (location (source-starts src) open)))))))

(defun enclosing-sexp-bounds (lines line col)
  "Return start line/col and EXCLUSIVE end line/col of the innermost enclosing
list, including reader prefixes. A top-level atom has its own bounds. Otherwise NIL."
  (let* ((src (parse-lines lines)) (pos (offset-at src line col)))
    (when pos
      (let ((n (list-at src pos)))
        (bounds src (if (eq n (source-root src)) (node-at src pos) n))))))

(defun enclosing-defun-bounds (lines line col)
  "Return the containing complete top-level form's bounds (exclusive end), or NIL."
  (let* ((src (parse-lines lines)) (pos (offset-at src line col)))
    (when pos
      (loop for n = (node-at src pos) then (node-parent n)
            while (node-parent n)
            when (eq (node-parent n) (source-root src)) return (bounds src n)))))

(defun extract-form-text (lines sl sc el ec)
  "Copy text between (SL, SC) inclusive and (EL, EC) exclusive, joining with newlines."
  (with-output-to-string (out)
    (loop for i from sl to el do
      (unless (= i sl) (terpri out))
      (write-string (aref lines i) out :start (if (= i sl) sc 0) :end (when (= i el) ec)))))

;;; Indentation. The batch operation parses once. DELTAS translates anchor
;;; columns from original source into the indentation already assigned above.
(defparameter *body-operators*
  '("DEFUN" "DEFMACRO" "DEFMETHOD" "DEFGENERIC" "DEFCLASS" "DEFSTRUCT"
    "DEFPACKAGE" "LAMBDA" "LET" "LET*" "FLET" "LABELS" "MACROLET"
    "MULTIPLE-VALUE-BIND" "DESTRUCTURING-BIND" "WHEN" "UNLESS" "HANDLER-CASE"
    "HANDLER-BIND" "UNWIND-PROTECT" "PROGN" "BLOCK" "TAGBODY" "DOLIST"
    "DOTIMES" "EVAL-WHEN" "DEFINE-COMMAND" "DEFINE-SETTING" "DEFINE-PROTOCOL"
    "COND" "CASE" "ECASE" "CCASE" "TYPECASE" "ETYPECASE"))

(defun indentation-width (line)
  (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line)
      (length line)))

(defun head-name (src list)
  ;; Escaped names are case sensitive and are not indentation operators.
  (let ((head (node-first list)))
    (when (and (eq :list (node-kind list)) head (eq :atom (node-kind head)) (node-end head)
               (= (node-start head) (node-core head)))
      (multiple-value-bind (row col) (location (source-starts src) (node-core head))
        (let* ((line (aref (source-lines src) row))
               (end (+ col (- (node-end head) (node-core head)))))
          (when (and (<= end (length line))
                     (not (find-if (lambda (c) (find c "|\\\"")) line :start col :end end)))
            (let ((colon (position #\: line :start col :end end :from-end t)))
              (unless (and colon (= col (position #\: line :start col :end end)))
                (nstring-upcase (subseq line (if colon (1+ colon) col) end))))))))))

(defun binding-group-p (src list)
  (let* ((parent (node-parent list)) (head (and parent (node-first parent))))
    (and head (eq list (node-next head))
         (member (head-name src parent) '("LET" "LET*" "FLET" "LABELS" "MACROLET"
                                          "HANDLER-BIND") :test #'equal))))

(defun parameter-list-p (src list)
  (let* ((parent (node-parent list)) (head (and parent (node-first parent)))
         (args (and head (node-next head))) (operator (and head (head-name src parent))))
    (or (and (eq list args) (member operator '("LAMBDA" "DESTRUCTURING-BIND"
                                               "MULTIPLE-VALUE-BIND") :test #'equal))
        (and args (eq list (node-next args))
             (member operator '("DEFUN" "DEFMACRO" "DEFGENERIC" "DEFMETHOD") :test #'equal))
        (and (eq list args) (node-parent parent) (binding-group-p src (node-parent parent))
             (member (head-name src (node-parent (node-parent parent)))
                     '("FLET" "LABELS" "MACROLET") :test #'equal)))))

(defun data-list-p (src list)
  (loop for n = list then (node-parent n) while (node-parent n) do
    (when (or (node-vector-p n) (equal (head-name src (node-parent n)) "QUOTE"))
      (return t))
    (when (< (node-start n) (node-core n))
      ;; Function quote and unquote introduce code. Ordinary quote and
      ;; backquote introduce data; the nearest such context wins.
      (return (member (char-at-offset src (node-start n)) '(#\' #\`))))))

(defun target-indent (src row deltas)
  (let* ((raw (aref (source-lines src) row))
         (leading (indentation-width raw))
         (owner (aref (source-owners src) row)))
    (labels ((anchor (pos)
               (multiple-value-bind (r c) (location (source-starts src) pos)
                 (+ c (if deltas (aref deltas r) 0))))
             (established-anchor-p (child)
               (and child (< (location (source-starts src) (node-start child)) row))))
      (cond
        ((= 1 (bit (source-protected src) row)) leading)
        ((eq (node-kind owner) :root) 0)
        (t
         (let* ((open (anchor (node-core owner))) (first (node-first owner))
                (second (and first (node-next first)))
                (head (head-name src owner)) (parent (node-parent owner)))
           (cond
             ((and (< leading (length raw)) (char= (char raw leading) #\))) open)
             ((or (binding-group-p src owner) (parameter-list-p src owner) (data-list-p src owner)
                  (and first (multiple-value-bind (r c)
                                 (location (source-starts src) (node-core first))
                               (eql #\: (char (aref (source-lines src) r) c)))))
              (if (established-anchor-p first) (anchor (node-start first)) (1+ open)))
             ((or (member head *body-operators* :test #'equal)
                  (and head (>= (length head) 5) (string= "WITH-" head :end2 5))
                  (and (binding-group-p src parent)
                       (member (head-name src (node-parent parent))
                               '("FLET" "LABELS" "MACROLET") :test #'equal))
                  (member (head-name src parent) '("COND" "CASE" "ECASE" "TYPECASE"
                                                   "ETYPECASE" "CCASE") :test #'equal))
              (+ open 2))
             ((established-anchor-p second) (anchor (node-start second)))
             ((equal head "LOOP") (+ open 2))
             (t (1+ open)))))))))

(defun compute-lisp-indent (lines line)
  "Return the target character column for LINE. Body forms and clauses indent
two columns. Calls align under their first argument on an earlier line, else
one past the opener. Preserve indentation within multiline literals/comments."
  (target-indent (parse-lines lines) line nil))

(defun indent-region-lines (lines start-line end-line)
  "Return a vector with [START-LINE, END-LINE) indented, and the changed line
count. Never mutate input. Share unchanged strings and return LINES on a no-op."
  (assert (<= 0 start-line end-line (length lines)))
  (let ((src (parse-lines lines)) (out lines) (count 0)
        (deltas (make-array (length lines) :element-type 'fixnum :initial-element 0)))
    (loop for row from start-line below end-line
          for line = (aref lines row) for old = (indentation-width line)
          for new = (target-indent src row deltas) unless (= old new) do
            (when (zerop count)
              (setf out (make-array (length lines) :initial-contents lines
                                    :adjustable t :fill-pointer (length lines))))
            (incf count)
            (setf (aref deltas row) (- new old)
                  (aref out row) (concatenate 'string (make-string new :initial-element #\Space)
                                              (subseq line old))))
    (values out count)))

;;; Navigation and edits share the same point convention: point is immediately
;;; before the character at (line, col). Whitespace inside a list belongs to it.
(defun following (parent pos)
  (loop for n = (node-first parent) then (node-next n) while n
        when (>= (node-start n) pos) return n))

(defun preceding (parent pos)
  (loop for n = (node-last parent) then (node-previous n) while n
        when (and (node-end n) (<= (node-end n) pos)) return n))

(defun at-or-following (src pos)
  (let ((n (node-at src pos)))
    (cond ((eq :error (node-kind n)) nil)
          ((or (eq :atom (node-kind n))
               (and (eq :list (node-kind n)) (<= pos (node-core n)))) n)
          (t (following n pos)))))

(defun navigate (lines row col direction)
  (let* ((src (parse-lines lines)) (pos (offset-at src row col))
         (n (and pos (node-at src pos)))
         (dest
           (when n
             (case direction
               (:forward (let ((target (at-or-following src pos)))
                           (when (complete-p target) (node-end target))))
               (:backward
                (let ((target
                        (cond ((and (eq :atom (node-kind n)) (> pos (node-start n))) n)
                              ((and (node-parent n) (<= pos (node-core n)))
                               (preceding (node-parent n) pos))
                              (t (preceding n pos)))))
                  (when (complete-p target) (node-start target))))
               (:up (let ((list (list-at src pos)))
                      (when (and (eq :list (node-kind list)) (<= pos (node-core list)))
                        (setf list (node-parent list)))
                      (when (eq :list (node-kind list)) (node-core list))))
               (:down
                (let ((target (at-or-following src pos)))
                  (loop for x = target then (node-next x) while x
                        when (eq :error (node-kind x)) return nil
                        when (eq :list (node-kind x)) return (1+ (node-core x)))))))))
    (if (and dest (/= pos dest))
        (multiple-value-bind (r c) (location (source-starts src) dest)
          (values lines r c t))
        (values lines row col nil))))

(defun forward-sexp (lines line col)
  "Move to the exclusive end of this or the next sibling expression. Return
LINES, new line, new column and moved-p. Never cross an enclosing close."
  (navigate lines line col :forward))

(defun backward-sexp (lines line col)
  "Move to the start of this or the previous expression. Return LINES, line, col, moved-p."
  (navigate lines line col :backward))

(defun backward-up-list (lines line col)
  "Move to the enclosing opening paren, or its parent's opener when already
there. Return the original LINES, resulting line, column and moved-p."
  (navigate lines line col :up))

(defun down-list (lines line col)
  "Enter the next list at this level, just after its opener. Return LINES, line, col, moved-p."
  (navigate lines line col :down))

(defun separator (src left right)
  ;; Deleting a delimiter from foo(bar)baz must not manufacture foobarbaz.
  (if (and (or (not (terminating-p (char-at-offset src left)))
               ;; A single escape also makes whitespace and macro characters
               ;; part of a symbol. Keep the following token separate.
               (oddp (loop for p downfrom (1- left) to 0
                           while (eql (char-at-offset src p) #\\) count t)))
           (not (terminating-p (char-at-offset src right))))
      " " ""))

(defun apply-edits (src edits dest)
  ;; Patches are ordered, disjoint, and insert single-line strings. A stream
  ;; only exists while assembling an edited row. Whole untouched rows share
  ;; their original line strings even when they are between two patches.
  (let* ((lines (source-lines src)) (starts (source-starts src))
         (out (make-array (length lines) :adjustable t :fill-pointer 0))
         (row 0) (col 0) (partial nil))
    (flet ((finish-rows (limit)
             (loop while (< row limit) for line = (aref lines row) do
               (vector-push (if partial
                                (progn (write-string line partial :start col)
                                       (get-output-stream-string partial))
                                line)
                            out)
               (setf partial nil col 0) (incf row))))
      (dolist (patch edits)
        (destructuring-bind (from to replacement) patch
          (multiple-value-bind (sl sc) (location starts from)
            (finish-rows sl)
            (unless partial (setf partial (make-string-output-stream)))
            (write-string (aref lines row) partial :start col :end sc)
            (write-string replacement partial)
            (multiple-value-setq (row col) (location starts to)))))
      (finish-rows (length lines)))
    (multiple-value-bind (r c) (location (line-starts out) dest)
      (values out r c t))))

(defun splice-list (src node pos)
  (let* ((open (node-core node)) (close (1- (node-end node)))
         (ranges (append (unless (node-first node) (node-prefixes node))
                         (list (cons (if (node-vector-p node) (1- open) open) (1+ open))
                               (cons close (1+ close)))))
         (edits nil) (dest pos))
    ;; Merge touching delimiters before deciding whether their removal joins
    ;; two tokens. Disjoint ranges keep comments even between quote prefixes.
    (dolist (range ranges)
      (if (and edits (= (second (first edits)) (car range)))
          (setf (second (first edits)) (cdr range))
          (push (list (car range) (cdr range) "") edits)))
    (setf edits (nreverse edits))
    (dolist (edit edits)
      (destructuring-bind (from to old) edit
        (declare (ignore old))
        (let ((gap (separator src (1- from) to)))
          (setf (third edit) gap)
          (cond ((>= pos to) (incf dest (+ (- from to) (length gap))))
                ((> pos from) (decf dest (- pos from)))))))
    (apply-edits src edits dest)))

(defun transform (lines row col action)
  (let* ((src (parse-lines lines)) (pos (offset-at src row col))
         (list (and pos (list-at src pos)))
         (open (and (complete-list-p list) (node-core list)))
         (close (and open (1- (node-end list)))))
    (when pos
      (case action
        (:slurp
         (let ((sibling (and open (node-next list))))
           (when (complete-p sibling)
             (let ((gap (separator src (1- close) (1+ close))) (end (node-end sibling)))
               (return-from transform
                 (apply-edits src (list (list close (1+ close) gap) (list end end ")")) pos))))))
        (:barf
         (let ((last (and open (node-last list))))
           (when (complete-p last)
             (let* ((prev (node-previous last))
                    (cut (if prev (node-end prev) (1+ open)))
                    (gap (separator src (1- close) (1+ close)))
                    (patches (list (list cut cut ")") (list close (1+ close) gap))))
               (return-from transform (apply-edits src patches (min pos cut)))))))
        (:splice (when open (return-from transform (splice-list src list pos))))
        ((:wrap :raise)
         (let ((target (at-or-following src pos)))
           (when (complete-p target)
             (let ((start (node-start target)) (end (node-end target)) (parent (node-parent target)))
               (cond
                 ((eq action :wrap)
                  (return-from transform
                    (apply-edits src (list (list start start "(") (list end end ")")) (1+ start))))
                 ((complete-list-p parent)
                  (let ((left (separator src (1- (node-start parent)) start))
                        (right (separator src (1- end) (node-end parent))))
                    (return-from transform
                      (apply-edits src (list (list (node-start parent) start left)
                                             (list end (node-end parent) right))
                                   (+ (node-start parent) (length left)))))))))))))
    (values lines row col nil)))

(defun paredit-slurp-forward (lines line col)
  "Move the enclosing close past its next complete sibling. Return a new lines
vector, cursor line, column and changed-p. On failure return the input unchanged."
  (transform lines line col :slurp))

(defun paredit-barf-forward (lines line col)
  "Move the last child outside the enclosing list, retaining trivia. Return
lines, cursor line, column and changed-p without changing the input."
  (transform lines line col :barf))

(defun paredit-raise-sexp (lines line col)
  "Replace the parent list with the expression at or following point. Return
lines, its new starting line and column, and changed-p without mutating input."
  (transform lines line col :raise))

(defun paredit-wrap-round (lines line col)
  "Wrap the expression at or following point. Return lines, cursor just inside
the new opening paren (line and column), and changed-p without mutating input."
  (transform lines line col :wrap))

(defun paredit-splice-sexp (lines line col)
  "Remove the enclosing pair, keeping its body and token boundaries. A reader
quote stays on the first child. Remove the dispatch # of a vector and discard
orphan prefixes of empty lists. Return lines, line, col, changed-p."
  (transform lines line col :splice))

(defparameter *structural-command-cheatsheet*
  '((:chord "C-M-f" :label "Forward sexp" :category :navigation :doc "Move past the next expression.")
    (:chord "C-M-b" :label "Backward sexp" :category :navigation :doc "Move to the previous expression.")
    (:chord "C-M-u" :label "Up list" :category :navigation :doc "Move to the enclosing opening paren.")
    (:chord "C-M-d" :label "Down list" :category :navigation :doc "Enter the next list.")
    (:chord "C-)" :label "Slurp forward" :category :editing :doc "Pull the next sibling into the list.")
    (:chord "C-}" :label "Barf forward" :category :editing :doc "Push the last child out of the list.")
    (:chord "M-r" :label "Raise sexp" :category :editing :doc "Replace the parent list with this expression.")
    (:chord "M-(" :label "Wrap round" :category :editing :doc "Wrap the expression in parentheses.")
    (:chord "M-s" :label "Splice sexp" :category :editing :doc "Remove the enclosing list delimiters.")
    (:chord "TAB" :label "Indent line" :category :indentation :doc "Indent from the surrounding Lisp forms.")
    (:chord "C-M-\\" :label "Indent region" :category :indentation :doc "Reindent the selected lines."))
  "Suggested Workbench HUD bindings. Each plist has :CHORD, :LABEL, :CATEGORY and :DOC.")

(defun structural-cheatsheet-entries ()
  "Return the current structural binding plists for display. Treat the shared list as read-only."
  *structural-command-cheatsheet*)
