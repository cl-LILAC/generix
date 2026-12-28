;;;; Generic blink.cmp-style autocompletion and documentation drill-down popup
;;;; for generix.editor (shared by ui-editor-view and Workbench ui-code-view).
;;;;
;;;; Features:
;;;;   - Unified lazy completion-candidate model (aligned with Glish)
;;;;   - Generic provider protocol supporting live Common Lisp introspection,
;;;;     buffer-local definition/docstring parsing, enclosing-call &key completion,
;;;;     and asynchronous LSP providers (C, Rust, Python, etc.)
;;;;   - Two-pane cursor-anchored popup (candidate list + live signature/doc pane)
;;;;     plus Normal-mode `K` hover documentation card
;;;;   - Strict 0 B steady-state idle render allocation (closed AND open)

(in-package #:generix.editor)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(completion-candidate make-completion-candidate completion-candidate-p
            completion-candidate-text completion-candidate-insert-text
            completion-candidate-kind completion-candidate-source
            completion-candidate-signature completion-candidate-doc
            completion-candidate-symbol completion-candidate-score
            completion-provider provider-complete provider-hover
            lisp-completion-provider make-lisp-completion-provider
            callback-completion-provider make-callback-completion-provider
            lsp-item-to-completion-candidate
            scan-buffer-definitions completion-match-score
            editor-completion-providers editor-completion-auto-p
            editor-completion-open-p editor-completion-items editor-completion-selected
            editor-completion-trigger editor-completion-hover editor-completion-dismiss
            editor-completion-accept editor-completion-move editor-completion-scroll-doc
            editor-completion-handle-key editor-completion-handle-pointer
            editor-completion-after-edit render-editor-completion)))

;;; ---------------------------------------------------------------------------
;;; 1. Unified Lazy Completion Candidate
;;; ---------------------------------------------------------------------------

(defstruct (completion-candidate
            (:conc-name %cc-)
            (:constructor %make-completion-candidate))
  "A single autocompletion or hover candidate with lazy signature and docstring resolution."
  (text "" :type string)
  (insert-text "" :type string)
  (kind :sym :type keyword)
  (source "" :type string)
  (signature :uncomputed)
  (doc :uncomputed)
  (symbol nil)
  (score 0 :type fixnum))

(defun completion-candidate-text (candidate)
  "Return CANDIDATE's display label."
  (%cc-text candidate))

(defun completion-candidate-insert-text (candidate)
  "Return the text inserted when CANDIDATE is accepted."
  (%cc-insert-text candidate))

(defun completion-candidate-kind (candidate)
  "Return CANDIDATE's kind keyword (:FN, :MACRO, :CLASS, :VAR, :KEYWORD, :LSP, etc.)."
  (%cc-kind candidate))

(defun completion-candidate-source (candidate)
  "Return the short source tag naming CANDIDATE's package, buffer, or LSP server."
  (%cc-source candidate))

(defun completion-candidate-symbol (candidate)
  "Return the underlying Common Lisp symbol for CANDIDATE, or NIL."
  (%cc-symbol candidate))

(defun completion-candidate-score (candidate)
  "Return the ranking score assigned to CANDIDATE."
  (%cc-score candidate))

(defun make-completion-candidate (&key (text "") insert-text (kind :sym) (source "")
                                       (signature :uncomputed) (doc :uncomputed)
                                       symbol (score 0))
  "Create a COMPLETION-CANDIDATE with optional lazy signature and docstring resolution."
  (%make-completion-candidate
   :text (or text "")
   :insert-text (or insert-text text "")
   :kind (or kind :sym)
   :source (or source "")
   :signature signature
   :doc doc
   :symbol symbol
   :score score))

(defun %format-lambda-list-string (name lambda-list &optional sym)
  "Format NAME and LAMBDA-LIST into a compact lowercase ASCII signature string."
  (let ((*package* (or (and sym (symbol-package sym)) *package*))
        (*print-case* :downcase)
        (*print-circle* t)
        (*print-length* 16)
        (*print-level* 4)
        (*print-pretty* nil))
    (handler-case
        (cond
          ((null lambda-list) (format nil "(~A)" name))
          ((consp lambda-list) (format nil "(~A ~{~A~^ ~})" name lambda-list))
          ((stringp lambda-list) (format nil "(~A ~A)" name lambda-list))
          (t (format nil "(~A ~A)" name lambda-list)))
      (error () (format nil "(~A ...)" name)))))

(defun %symbol-kind (sym)
  "Classify Common Lisp symbol SYM into a compact completion kind keyword."
  (cond
    ((keywordp sym) :keyword)
    ((macro-function sym) :macro)
    ((special-operator-p sym) :special)
    ((fboundp sym)
     (if (typep (ignore-errors (fdefinition sym)) 'generic-function) :generic :fn))
    ((find-class sym nil)
     (if (typep (find-class sym nil) 'structure-class) :struct :class))
    ((constantp sym) :const)
    ((boundp sym) :var)
    (t :sym)))

(defun %resolve-symbol-signature (sym text kind)
  "Compute a compact signature line for live SBCL symbol SYM."
  (let ((label (string-downcase (or text (symbol-name sym)))))
    (case kind
      ((:fn :macro :generic :special)
       (multiple-value-bind (ll ok)
           (ignore-errors (values (sb-introspect:function-lambda-list sym) t))
         (if ok
             (%format-lambda-list-string label ll sym)
             (format nil "(~A ...)" label))))
      ((:class :struct)
       (let ((cls (find-class sym nil)))
         (if cls
             (let* ((slots (ignore-errors
                             (mapcar #'sb-mop:slot-definition-name
                                     (sb-mop:class-direct-slots cls))))
                    (shown (subseq slots 0 (min 6 (length slots)))))
               (if shown
                   (format nil "~A ~A (~{~(~A~)~^ ~}~A)"
                           (if (eq kind :struct) "struct" "class")
                           label shown (if (> (length slots) 6) " ..." ""))
                   (format nil "~A ~A" (if (eq kind :struct) "struct" "class") label)))
             (format nil "~A ~A" (if (eq kind :struct) "struct" "class") label))))
      ((:var :const)
       (let ((val-type (when (boundp sym)
                         (ignore-errors (type-of (symbol-value sym))))))
         (if val-type
             (let ((*print-case* :downcase) (*print-length* 4) (*print-level* 2))
               (format nil "~A ~A : ~S" (if (eq kind :const) "const" "var") label val-type))
             (format nil "~A ~A" (if (eq kind :const) "const" "var") label))))
      (:package (format nil "package ~A" label))
      (:keyword (format nil "keyword ~A" label))
      (otherwise label))))

(defun %resolve-symbol-doc (sym kind)
  "Fetch the live Common Lisp documentation string for SYM according to KIND."
  (or (case kind
        ((:fn :macro :generic :special) (ignore-errors (documentation sym 'function)))
        ((:class :struct) (or (ignore-errors (documentation sym 'type))
                              (let ((c (find-class sym nil)))
                                (when c (ignore-errors (documentation c t))))))
        ((:var :const) (ignore-errors (documentation sym 'variable)))
        (:package (let ((p (find-package sym)))
                    (when p (ignore-errors (documentation p t)))))
        (otherwise nil))
      (ignore-errors (documentation sym 'function))
      (ignore-errors (documentation sym 'type))
      (ignore-errors (documentation sym 'variable))
      ""))

(defun completion-candidate-signature (candidate)
  "Return CANDIDATE's signature string, computing and caching it lazily if needed."
  (let ((sig (%cc-signature candidate)))
    (if (eq sig :uncomputed)
        (let* ((sym (%cc-symbol candidate))
               (computed (if sym
                             (%resolve-symbol-signature sym
                                                        (%cc-text candidate)
                                                        (%cc-kind candidate))
                             (%cc-text candidate))))
          (setf (%cc-signature candidate) (or computed ""))
          (or computed ""))
        (or sig ""))))

(defun completion-candidate-doc (candidate)
  "Return CANDIDATE's documentation string, computing and caching it lazily if needed."
  (let ((doc (%cc-doc candidate)))
    (if (eq doc :uncomputed)
        (let* ((sym (%cc-symbol candidate))
               (computed (if sym
                             (%resolve-symbol-doc sym (%cc-kind candidate))
                             "")))
          (setf (%cc-doc candidate) computed)
          computed)
        (if (stringp doc) doc ""))))

(setf (documentation 'completion-candidate-p 'function)
      "Return true if OBJECT is a COMPLETION-CANDIDATE."
      (documentation 'editor-completion-providers 'function)
      "Return the list of COMPLETION-PROVIDER instances attached to an editor view."
      (documentation 'editor-completion-auto-p 'function)
      "Return true when typing in Insert mode automatically triggers completion.")

;;; ---------------------------------------------------------------------------
;;; 2. Fuzzy + Prefix Matcher
;;; ---------------------------------------------------------------------------

(defun %word-boundary-p (text i)
  (or (zerop i)
      (let ((prev (char text (1- i))))
        (or (char= prev #\-) (char= prev #\_) (char= prev #\/)
            (char= prev #\:) (char= prev #\.) (char= prev #\%)))))

(defun completion-match-score (query text)
  "Score how well QUERY matches TEXT (case-insensitive). Returns a positive fixnum or NIL."
  (declare (type string query text))
  (let ((qlen (length query))
        (tlen (length text)))
    (cond
      ((zerop qlen) 100)
      ((> qlen tlen) nil)
      ((string-equal query text) 1000)
      ((string-equal query text :end2 qlen)
       (- 850 (min 200 (- tlen qlen))))
      (t
       ;; Check contiguous substring match first.
       (let ((sub (search query text :test #'char-equal)))
         (when sub
           (return-from completion-match-score
             (+ (if (%word-boundary-p text sub) 640 520)
                (- (min 120 (+ sub (- tlen qlen))))))))
       ;; Ordered subsequence match, rewarding word-boundary initials (e.g. mp -> minor-pentatonic).
       (let ((qi 0)
             (boundaries 0)
             (first-hit -1)
             (last-hit 0))
         (declare (type fixnum qi boundaries first-hit last-hit))
         (loop for ti from 0 below tlen
               while (< qi qlen) do
                 (when (char-equal (char query qi) (char text ti))
                   (when (< first-hit 0) (setf first-hit ti))
                   (when (%word-boundary-p text ti) (incf boundaries))
                   (setf last-hit ti)
                   (incf qi)))
         (when (= qi qlen)
           (let ((spread (max 0 (- last-hit first-hit qlen))))
             (max 10 (+ 280 (* boundaries 55) (- (min 150 (+ spread first-hit (floor (- tlen qlen) 2)))))))))))))

;;; ---------------------------------------------------------------------------
;;; 3. Buffer-Local Definition & Docstring Parser (Pure Text, Non-Interning)
;;; ---------------------------------------------------------------------------

(defvar *buffer-def-cache* (make-hash-table :test #'eq :weakness :key)
  "Weak cache mapping buffer line vectors to (revision . defs-list).")

(defun %def-token-char-p (ch)
  (and ch
       (not (member ch '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\; #\' #\` #\,)))))

(defun %skip-ws-and-comments (text pos)
  (let ((n (length text))
        (i pos))
    (loop while (< i n) do
      (let ((ch (char text i)))
        (cond
          ((member ch '(#\Space #\Tab #\Newline #\Return)) (incf i))
          ((char= ch #\;)
           (let ((nl (position #\Newline text :start i)))
             (setf i (if nl (1+ nl) n))))
          (t (return i)))))
    i))

(defun %read-sexp-span (text pos)
  "Read one balanced sexp/atom starting at POS in TEXT. Returns (values kind raw next-pos)."
  (let* ((n (length text))
         (i (%skip-ws-and-comments text pos)))
    (when (>= i n)
      (return-from %read-sexp-span (values nil nil n)))
    (let ((ch (char text i)))
      (cond
        ((char= ch #\")
         (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0))
               (j (1+ i)))
           (loop while (< j n) do
             (let ((c (char text j)))
               (cond
                 ((and (char= c #\\) (< (1+ j) n))
                  (vector-push-extend (char text (1+ j)) out)
                  (incf j 2))
                 ((char= c #\")
                  (return-from %read-sexp-span
                    (values :string (coerce out 'simple-string) (1+ j))))
                 (t
                  (vector-push-extend c out)
                  (incf j)))))
           (values :string (coerce out 'simple-string) n)))
        ((char= ch #\()
         (let ((depth 0)
               (in-str nil)
               (esc nil)
               (j i))
           (loop while (< j n) do
             (let ((c (char text j)))
               (cond
                 (esc (setf esc nil))
                 ((and in-str (char= c #\\)) (setf esc t))
                 ((char= c #\") (setf in-str (not in-str)))
                 ((and (not in-str) (char= c #\;))
                  (setf j (or (position #\Newline text :start j) (1- n))))
                 ((and (not in-str) (char= c #\()) (incf depth))
                 ((and (not in-str) (char= c #\)))
                  (decf depth)
                  (when (zerop depth)
                    (return-from %read-sexp-span
                      (values :list (subseq text i (1+ j)) (1+ j)))))))
             (incf j))
           (values :list (subseq text i n) n)))
        ((member ch '(#\' #\` #\, #\#))
         (if (and (char= ch #\#) (< (1+ i) n) (char= (char text (1+ i)) #\'))
             (multiple-value-bind (k raw nxt) (%read-sexp-span text (+ i 2))
               (declare (ignore k))
               (values :atom (concatenate 'string "#'" (or raw "")) nxt))
             (multiple-value-bind (k raw nxt) (%read-sexp-span text (1+ i))
               (declare (ignore k))
               (values :atom (concatenate 'string (string ch) (or raw "")) nxt))))
        (t
         (let ((j i))
           (loop while (and (< j n) (%def-token-char-p (char text j))) do (incf j))
           (if (= j i)
               (values :punct (subseq text i (1+ i)) (1+ i))
               (values :atom (subseq text i j) j))))))))

(defun %extract-doc-option (text pos end)
  "Look for (:documentation \"...\") inside a defclass/defgeneric body."
  (let ((idx (search ":documentation" text :start2 pos :end2 end :test #'char-equal)))
    (when idx
      (multiple-value-bind (k str) (%read-sexp-span text (+ idx 14))
        (when (eq k :string) str)))))

(defun %collapse-whitespace (str &optional (max-len 96))
  "Collapse newlines/runs of whitespace into single spaces for compact signature display."
  (let ((out (make-array (min (length str) max-len) :element-type 'character :adjustable t :fill-pointer 0))
        (prev-ws nil))
    (loop for ch across str
          while (< (length out) max-len) do
            (if (member ch '(#\Space #\Tab #\Newline #\Return))
                (unless prev-ws
                  (vector-push-extend #\Space out)
                  (setf prev-ws t))
                (progn
                  (vector-push-extend ch out)
                  (setf prev-ws nil))))
    (string-trim '(#\Space) (coerce out 'simple-string))))

(defun %strip-outer-parens (str)
  "Strip at most one outermost matching pair of '(' and ')' around STR."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) str))
         (len (length trimmed)))
    (if (and (>= len 2)
             (char= (char trimmed 0) #\()
             (char= (char trimmed (1- len)) #\)))
        (subseq trimmed 1 (1- len))
        trimmed)))

(defun %extract-keys-from-arglist-str (arglist-str)
  "Parse &key parameter names and optional defaults from raw ARGLIST-STR like \"(a &key (rot 0) vel)\"."
  (when (and (stringp arglist-str) (plusp (length arglist-str)))
    (let ((inner (%strip-outer-parens arglist-str))
          (keys nil)
          (in-key nil)
          (pos 0))
      (loop
        (multiple-value-bind (k raw nxt) (%read-sexp-span inner pos)
          (unless k (return (nreverse keys)))
          (setf pos nxt)
          (cond
            ((and (eq k :atom) (string-equal raw "&key")) (setf in-key t))
            ((and (eq k :atom) (plusp (length raw)) (char= (char raw 0) #\&)) (setf in-key nil))
            (in-key
             (cond
               ((eq k :atom)
                (push (cons (string-downcase raw) nil) keys))
               ((eq k :list)
                (let ((sub (%strip-outer-parens raw)))
                  (multiple-value-bind (k1 r1 n1) (%read-sexp-span sub 0)
                    (when (eq k1 :atom)
                      (multiple-value-bind (k2 r2) (%read-sexp-span sub n1)
                        (push (cons (string-downcase r1)
                                    (when k2 (%collapse-whitespace r2 36)))
                              keys))))))))))))))

(defun %parse-def-form (text open-pos)
  "Try to parse a Lisp definition form starting at OPEN-POS in TEXT. Returns a plist or NIL."
  (multiple-value-bind (k0 head p1) (%read-sexp-span text (1+ open-pos))
    (unless (and (eq k0 :atom) head (>= (length head) 4))
      (return-from %parse-def-form nil))
    (let* ((colon (position #\: head :from-end t))
           (op (string-downcase (if colon (subseq head (1+ colon)) head))))
      (unless (or (and (>= (length op) 3) (string= "def" op :end2 3))
                  (and (>= (length op) 7) (string= "define-" op :end2 7)))
        (return-from %parse-def-form nil))
      (multiple-value-bind (k1 raw-name p2) (%read-sexp-span text p1)
        (unless (member k1 '(:atom :list))
          (return-from %parse-def-form nil))
        (let* ((name (cond
                       ((eq k1 :atom) (string-trim '(#\' #\# #\:) raw-name))
                       ((and (eq k1 :list) (string= op "defstruct"))
                        (multiple-value-bind (ks rs) (%read-sexp-span (subseq raw-name 1) 0)
                          (if (eq ks :atom) rs nil)))
                       ((and (eq k1 :list) (member op '("defun" "defmethod" "defgeneric") :test #'string=))
                        raw-name)
                       (t nil)))
               (kind (cond
                       ((string= op "defun") :fn)
                       ((string= op "defmacro") :macro)
                       ((string= op "defgeneric") :generic)
                       ((string= op "defmethod") :method)
                       ((string= op "defclass") :class)
                       ((string= op "defstruct") :struct)
                       ((member op '("defvar" "defparameter") :test #'string=) :var)
                       ((string= op "defconstant") :const)
                       (t :local))))
          (when (and name (plusp (length name)) (not (char= (char name 0) #\( )))
            (let* ((lname (string-downcase name))
                   (form-end (nth-value 2 (%read-sexp-span text open-pos)))
                   (sig nil)
                   (doc nil)
                   (keys nil))
              (cond
                ((member op '("defun" "defmacro" "defgeneric") :test #'string=)
                 (multiple-value-bind (k2 r2 p3) (%read-sexp-span text p2)
                   (when (eq k2 :list)
                     (setf sig (format nil "(~A ~A)" lname
                                       (%strip-outer-parens (%collapse-whitespace r2 72)))
                           keys (%extract-keys-from-arglist-str r2)))
                   (when (< p3 form-end)
                     (multiple-value-bind (k3 r3) (%read-sexp-span text p3)
                       (cond
                         ((eq k3 :string) (setf doc r3))
                         ((string= op "defgeneric")
                          (setf doc (%extract-doc-option text p3 form-end))))))))
                ((string= op "defmethod")
                 (multiple-value-bind (k2 r2 p3) (%read-sexp-span text p2)
                   (let ((args-raw r2) (after-args p3))
                     (when (eq k2 :atom) ;; qualifier like :before / :after / :around
                       (multiple-value-bind (k2b r2b p3b) (%read-sexp-span text p3)
                         (when (eq k2b :list) (setf args-raw r2b after-args p3b))))
                     (when (and args-raw (char= (char args-raw 0) #\())
                       (setf sig (format nil "(~A ~A)" lname
                                         (%strip-outer-parens (%collapse-whitespace args-raw 72)))
                             keys (%extract-keys-from-arglist-str args-raw)))
                     (when (< after-args form-end)
                       (multiple-value-bind (k3 r3) (%read-sexp-span text after-args)
                         (when (eq k3 :string) (setf doc r3)))))))
                ((string= op "defclass")
                 (multiple-value-bind (k2 r2 p3) (%read-sexp-span text p2)
                   (declare (ignore k2))
                   (setf sig (format nil "class ~A ~A" lname (%collapse-whitespace (or r2 "()") 48))
                         doc (%extract-doc-option text p3 form-end))))
                ((string= op "defstruct")
                 (setf sig (format nil "struct ~A" lname))
                 (when (< p2 form-end)
                   (multiple-value-bind (k2 r2) (%read-sexp-span text p2)
                     (when (eq k2 :string) (setf doc r2)))))
                ((member op '("defvar" "defparameter" "defconstant") :test #'string=)
                 (setf sig (format nil "~A ~A" (if (string= op "defconstant") "const" "var") lname))
                 (when (< p2 form-end)
                   (multiple-value-bind (k2 r2 p3) (%read-sexp-span text p2)
                     (declare (ignore k2 r2))
                     (when (< p3 form-end)
                       (multiple-value-bind (k3 r3) (%read-sexp-span text p3)
                         (when (eq k3 :string) (setf doc r3)))))))
                (t
                 ;; Custom (def* name ...) macro (e.g. defpat, define-command, etc.)
                 (setf sig (format nil "(~A ~A ...)" op lname))
                 (when (< p2 form-end)
                   (multiple-value-bind (k2 r2 p3) (%read-sexp-span text p2)
                     (cond
                       ((eq k2 :string) (setf doc r2))
                       ((eq k2 :list)
                        (setf sig (format nil "(~A ~A ~A)" op lname (%collapse-whitespace r2 48)))
                        (when (< p3 form-end)
                          (multiple-value-bind (k3 r3) (%read-sexp-span text p3)
                            (when (eq k3 :string) (setf doc r3))))))))))
              (list :name lname :kind kind :signature (or sig lname)
                    :doc (or doc "") :keys keys :op op))))))))

(defun scan-buffer-definitions (lines &optional revision)
  "Parse top-level Lisp definitions (defun, defmacro, defclass, defstruct, defvar,
custom def* forms) and their docstrings/arglists from LINES without invoking CL:READ."
  (when revision
    (let ((cached (gethash lines *buffer-def-cache*)))
      (when (and cached (eql (car cached) revision))
        (return-from scan-buffer-definitions (cdr cached)))))
  (let* ((full (with-output-to-string (out)
                 (dotimes (i (length lines))
                   (when (plusp i) (write-char #\Newline out))
                   (write-string (aref lines i) out))))
         (n (length full))
         (defs nil)
         (pos 0))
    (loop while (< pos n) do
      (let ((start (%skip-ws-and-comments full pos)))
        (when (>= start n) (return))
        (if (char= (char full start) #\()
            (let ((parsed (%parse-def-form full start)))
              (when parsed (push parsed defs))
              (setf pos (max (1+ start) (nth-value 2 (%read-sexp-span full start)))))
            (setf pos (max (1+ start) (nth-value 2 (%read-sexp-span full start)))))))
    (let ((result (nreverse defs)))
      (when revision
        (setf (gethash lines *buffer-def-cache*) (cons revision result)))
      result)))

;;; ---------------------------------------------------------------------------
;;; 4. Context Analysis (Token Prefix, String/Comment Guard, Enclosing Call)
;;; ---------------------------------------------------------------------------

(defun %in-string-or-comment-p (lines line col)
  "Return T if (LINE, COL) lies inside a Lisp string literal or ; comment."
  (let ((in-str nil)
        (start-line (max 0 (- line 40))))
    (loop for li from start-line to line do
      (let* ((text (aref lines li))
             (lim (if (= li line) (min col (length text)) (length text)))
             (esc nil))
        (loop for i from 0 below lim
              for ch = (char text i) do
                (cond
                  (esc (setf esc nil))
                  ((and in-str (char= ch #\\)) (setf esc t))
                  ((char= ch #\") (setf in-str (not in-str)))
                  ((and (not in-str) (char= ch #\;))
                   (when (= li line) (return-from %in-string-or-comment-p t))
                   (return))))))
    in-str))

(defun %token-prefix-at (lines line col)
  "Extract the completion token prefix ending at (LINE, COL).
Returns (values prefix start-col end-col)."
  (let* ((text (aref lines line))
         (len (length text))
         (end (max 0 (min col len)))
         (start end))
    (loop while (and (> start 0) (%def-token-char-p (char text (1- start))))
          do (decf start))
    (values (subseq text start end) start end)))

(defun %token-at-cursor (lines line col)
  "Extract the full token surrounding (LINE, COL) for hover documentation."
  (let* ((text (aref lines line))
         (len (length text))
         (c (max 0 (min col len))))
    (when (and (= c len) (plusp c)) (decf c))
    (when (and (< c len) (not (%def-token-char-p (char text c))) (plusp c)
               (%def-token-char-p (char text (1- c))))
      (decf c))
    (when (and (< c len) (%def-token-char-p (char text c)))
      (let ((start c) (end c))
        (loop while (and (> start 0) (%def-token-char-p (char text (1- start))))
              do (decf start))
        (loop while (and (< end len) (%def-token-char-p (char text end)))
              do (incf end))
        (values (subseq text start end) start end)))))

(defun %enclosing-operator-name (lines line col)
  "Find the innermost unclosed '(' before (LINE, COL) and return its operator token string, or NIL."
  (let* ((start-line (max 0 (- line 30)))
         (snippet (with-output-to-string (out)
                    (loop for li from start-line to line do
                      (let ((text (aref lines li)))
                        (when (> li start-line) (write-char #\Newline out))
                        (write-string (if (= li line)
                                          (subseq text 0 (min col (length text)))
                                          text)
                                      out)))))
         (n (length snippet))
         (opens nil)
         (in-str nil)
         (esc nil))
    (loop for i from 0 below n
          for ch = (char snippet i) do
            (cond
              (esc (setf esc nil))
              ((and in-str (char= ch #\\)) (setf esc t))
              ((char= ch #\") (setf in-str (not in-str)))
              ((and (not in-str) (char= ch #\;))
               (setf i (or (position #\Newline snippet :start i) (1- n))))
              ((and (not in-str) (char= ch #\())
               (push i opens))
              ((and (not in-str) (char= ch #\)))
               (pop opens))))
    (when opens
      (let ((op-start (%skip-ws-and-comments snippet (1+ (first opens)))))
        (when (< op-start n)
          (let ((op-end op-start))
            (loop while (and (< op-end n) (%def-token-char-p (char snippet op-end)))
                  do (incf op-end))
            (when (and (> op-end op-start) (< op-end n))
              (subseq snippet op-start op-end))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Generic Provider Protocol + Lisp & LSP Callback Providers
;;; ---------------------------------------------------------------------------

(defclass completion-provider ()
  ((name     :initarg :name     :initform "provider" :reader completion-provider-name)
   (priority :initarg :priority :initform 50         :reader completion-provider-priority))
  (:documentation "Base class for language-agnostic completion and hover providers."))

(defgeneric provider-complete (provider buf line col prefix &key context callback)
  (:documentation "Return a list of COMPLETION-CANDIDATEs synchronously, and/or invoke CALLBACK
asynchronously with (candidates) for BUF at (LINE, COL) with PREFIX.")
  (:method ((provider completion-provider) buf line col prefix &key context callback)
    (declare (ignore buf line col prefix context callback))
    nil))

(defgeneric provider-hover (provider buf line col &key callback)
  (:documentation "Return a COMPLETION-CANDIDATE describing the symbol at (LINE, COL) in BUF,
or invoke CALLBACK asynchronously with that candidate.")
  (:method ((provider completion-provider) buf line col &key callback)
    (declare (ignore buf line col callback))
    nil))

(defclass lisp-completion-provider (completion-provider)
  ((packages            :initarg :packages            :initform nil :accessor lisp-provider-packages)
   (package-fn          :initarg :package-fn          :initform nil :accessor lisp-provider-package-fn)
   (include-buffer-defs :initarg :include-buffer-defs :initform t   :accessor lisp-provider-include-buffer-defs-p)
   (include-cl-p        :initarg :include-cl-p        :initform t   :accessor lisp-provider-include-cl-p)
   (require-lisp-lang-p :initarg :require-lisp-lang-p :initform t   :accessor lisp-provider-require-lisp-lang-p))
  (:default-initargs :name "lisp" :priority 10)
  (:documentation "Generic Common Lisp completion provider combining live SBCL introspection,
buffer-local definition parsing, and enclosing-call &key completion."))

(defun make-lisp-completion-provider (&key packages package-fn (include-buffer-defs t)
                                           (include-cl-p t) (require-lisp-lang-p t))
  "Construct a LISP-COMPLETION-PROVIDER inspecting PACKAGES (or the buffer's package),
buffer-local definitions/docstrings, and live SBCL metadata."
  (make-instance 'lisp-completion-provider
                 :packages packages
                 :package-fn package-fn
                 :include-buffer-defs include-buffer-defs
                 :include-cl-p include-cl-p
                 :require-lisp-lang-p require-lisp-lang-p))

(defun %provider-packages-for-buffer (provider buf)
  "Resolve ordered list of live packages to search for BUF."
  (let ((pkgs nil))
    (flet ((add-pkg (designator)
             (when designator
               (let ((p (or (and (packagep designator) designator)
                            (find-package designator)
                            (and (stringp designator) (find-package (string-upcase designator))))))
                 (when (and p (not (member p pkgs :test #'eq)))
                   (push p pkgs))))))
      (when (lisp-provider-package-fn provider)
        (let ((res (ignore-errors (funcall (lisp-provider-package-fn provider) buf))))
          (if (listp res) (mapc #'add-pkg res) (add-pkg res))))
      (dolist (p (lisp-provider-packages provider))
        (add-pkg p))
      (let ((buf-pkg (buffer-package-name buf)))
        (when (and buf-pkg (plusp (length buf-pkg)))
          (add-pkg buf-pkg)))
      (when (lisp-provider-include-cl-p provider)
        (add-pkg :cl)))
    (nreverse pkgs)))

(defun %resolve-symbol-in-packages (token pkgs)
  "Resolve TOKEN (optionally package-qualified) across PKGS without interning."
  (let* ((colon (position #\: token)))
    (cond
      ((and colon (zerop colon))
       (find-symbol (string-upcase (subseq token 1)) (find-package :keyword)))
      (colon
       (let* ((dbl (and (< (1+ colon) (length token)) (char= (char token (1+ colon)) #\:)))
              (pkg-str (string-upcase (subseq token 0 colon)))
              (sym-str (string-upcase (subseq token (+ colon (if dbl 2 1)))))
              (pkg (find-package pkg-str)))
         (when pkg
           (multiple-value-bind (sym status) (find-symbol sym-str pkg)
             (when (and status (or dbl (eq status :external)))
               sym)))))
      (t
       (let ((up (string-upcase token)))
         (dolist (pkg pkgs)
           (multiple-value-bind (sym status) (find-symbol up pkg)
             (when status (return-from %resolve-symbol-in-packages sym)))))))))

(defun %extract-cl-lambda-keys (lambda-list)
  "Extract (name . default-string-or-nil) entries from a CL LAMBDA-LIST's &key section."
  (let ((in-key nil)
        (out nil)
        (*print-case* :downcase) (*print-length* 6) (*print-level* 2))
    (dolist (item lambda-list)
      (cond
        ((eq item '&key) (setf in-key t))
        ((and (symbolp item) (plusp (length (symbol-name item)))
              (char= (char (symbol-name item) 0) #\&))
         (setf in-key nil))
        (in-key
         (cond
           ((symbolp item)
            (push (cons (string-downcase (symbol-name item)) nil) out))
           ((consp item)
            (let* ((var (car item))
                   (kname (if (consp var) (car var) var))
                   (def (when (cdr item)
                          (ignore-errors (format nil "~S" (second item))))))
              (when (symbolp kname)
                (push (cons (string-downcase (symbol-name kname)) def) out))))))))
    (nreverse out)))

(defun %keyword-candidates-for-call (op-name prefix pkgs buf-defs)
  "Offer &key arguments for enclosing call OP-NAME matching PREFIX (e.g. \":\" or \":ro\")."
  (when (and op-name (plusp (length op-name)))
    (let* ((query (if (and (plusp (length prefix)) (char= (char prefix 0) #\:))
                      (subseq prefix 1)
                      prefix))
           (bdef (find (string-downcase op-name) buf-defs
                       :key (lambda (d) (getf d :name)) :test #'string=))
           (sym (unless bdef (%resolve-symbol-in-packages op-name pkgs)))
           (keys (cond
                   ((and bdef (getf bdef :keys)) (getf bdef :keys))
                   ((and sym (or (fboundp sym) (macro-function sym)))
                    (let ((ll (ignore-errors (sb-introspect:function-lambda-list sym))))
                      (when (consp ll) (%extract-cl-lambda-keys ll))))))
           (op-sig (cond
                     (bdef (getf bdef :signature))
                     (sym (%resolve-symbol-signature sym (string-downcase (symbol-name sym))
                                                     (%symbol-kind sym)))))
           (op-doc (cond
                     (bdef (getf bdef :doc))
                     (sym (%resolve-symbol-doc sym (%symbol-kind sym)))))
           (cands nil))
      (dolist (kv keys)
        (let* ((kname (car kv))
               (kdef (cdr kv))
               (score (completion-match-score query kname)))
          (when score
            (let ((kw-text (concatenate 'string ":" kname)))
              (push (make-completion-candidate
                     :text kw-text
                     :insert-text kw-text
                     :kind :keyword
                     :source "&key"
                     :signature (if kdef
                                    (format nil "~A  (default ~A)~%in ~A" kw-text kdef (or op-sig op-name))
                                    (format nil "~A~%in ~A" kw-text (or op-sig op-name)))
                     :doc (or op-doc "")
                     :score (+ score 250))
                    cands)))))
      (sort cands #'> :key #'completion-candidate-score))))

(defun %package-qualified-candidates (prefix)
  "Complete symbols after PKG: or PKG:: (or package names when prefix ends before colon)."
  (let* ((colon (position #\: prefix))
         (dbl (and colon (< (1+ colon) (length prefix)) (char= (char prefix (1+ colon)) #\:)))
         (pkg-part (subseq prefix 0 colon))
         (sym-part (subseq prefix (+ colon (if dbl 2 1))))
         (pkg (find-package (string-upcase pkg-part)))
         (sep (if dbl "::" ":"))
         (out nil))
    (when pkg
      (let ((pkg-tag (string-downcase (package-name pkg))))
        (flet ((consider (sym)
                 (let* ((sname (string-downcase (symbol-name sym)))
                        (score (completion-match-score sym-part sname)))
                   (when score
                     (let ((full (concatenate 'string (string-downcase pkg-part) sep sname)))
                       (push (make-completion-candidate
                              :text full
                              :insert-text full
                              :kind (%symbol-kind sym)
                              :source pkg-tag
                              :symbol sym
                              :score score)
                             out))))))
          (if dbl
              (do-symbols (sym pkg)
                (when (eq (symbol-package sym) pkg)
                  (consider sym)))
              (do-external-symbols (sym pkg)
                (consider sym))))))
    (sort out #'> :key #'completion-candidate-score)))

(defmethod provider-complete ((provider lisp-completion-provider) buf line col prefix &key context callback)
  (declare (ignore callback))
  (when (and (lisp-provider-require-lisp-lang-p provider)
             (not (eq (buffer-language buf) :lisp)))
    (return-from provider-complete nil))
  (let* ((lines (buffer-lines buf))
         (pkgs (%provider-packages-for-buffer provider buf))
         (buf-defs (when (lisp-provider-include-buffer-defs-p provider)
                     (scan-buffer-definitions lines (buffer-revision buf))))
         (colon (position #\: prefix)))
    ;; 1) Keyword prefix (`:` or `:foo`): complete &key args of enclosing call!
    (when (and colon (zerop colon))
      (let* ((op (or (getf context :enclosing-op) (%enclosing-operator-name lines line col)))
             (kw-cands (%keyword-candidates-for-call op prefix pkgs buf-defs)))
        (return-from provider-complete kw-cands)))
    ;; 2) Package-qualified prefix (`pkg:foo` or `pkg::foo`)
    (when (and colon (plusp colon))
      (return-from provider-complete (%package-qualified-candidates prefix)))
    ;; 3) Normal symbol prefix: merge buffer-local definitions + live packages
    (let ((seen (make-hash-table :test #'equal))
          (results nil)
          (primary-pkg (first pkgs)))
      ;; 3a) Buffer-local definitions (highest priority so user-defined fns/classes appear first)
      (dolist (def buf-defs)
        (let* ((name (getf def :name))
               (score (completion-match-score prefix name)))
          (when (and score (not (gethash name seen)))
            (setf (gethash name seen) t)
            (push (make-completion-candidate
                   :text name
                   :insert-text name
                   :kind (getf def :kind)
                   :source "buffer"
                   :signature (getf def :signature)
                   :doc (getf def :doc)
                   :score (+ score 120))
                  results))))
      ;; 3b) Live SBCL packages
      (loop for pkg in pkgs
            for rank from 0
            for bonus = (cond ((eq pkg primary-pkg) 80)
                              ((eq pkg (find-package :cl)) 0)
                              (t 40))
            for src = (string-downcase (package-name pkg))
            for is-cl = (eq pkg (find-package :cl))
            do (flet ((consider (sym external-p)
                        (let* ((sname (string-downcase (symbol-name sym)))
                               (kind (%symbol-kind sym)))
                          ;; Skip internal %-prefixed helpers unless user explicitly typed '%',
                          ;; and skip bare unbound internal symbols (e.g. slot names).
                          (when (and (not (gethash sname seen))
                                     (or external-p
                                         (and (not (eq kind :sym))
                                              (or (and (plusp (length prefix)) (char= (char prefix 0) #\%))
                                                  (not (and (plusp (length sname)) (char= (char sname 0) #\%)))))))
                            (let ((score (completion-match-score prefix sname)))
                              (when score
                                (setf (gethash sname seen) t)
                                (push (make-completion-candidate
                                       :text sname
                                       :insert-text sname
                                       :kind kind
                                       :source src
                                       :symbol sym
                                       :score (+ score bonus (if external-p 20 0)))
                                      results)))))))
                 (if (and (eq pkg primary-pkg) (not is-cl))
                     (do-symbols (sym pkg)
                       (multiple-value-bind (s status) (find-symbol (symbol-name sym) pkg)
                         (declare (ignore s))
                         (when (or (eq status :external) (eq (symbol-package sym) pkg))
                           (consider sym (eq status :external)))))
                     (do-external-symbols (sym pkg)
                       (consider sym t)))))
      (setf results (sort results (lambda (a b)
                                    (let ((sa (completion-candidate-score a))
                                          (sb (completion-candidate-score b)))
                                      (if (/= sa sb) (> sa sb)
                                          (string< (completion-candidate-text a)
                                                   (completion-candidate-text b)))))))
      (if (> (length results) 64)
          (subseq results 0 64)
          results))))

(defmethod provider-hover ((provider lisp-completion-provider) buf line col &key callback)
  (declare (ignore callback))
  (when (and (lisp-provider-require-lisp-lang-p provider)
             (not (eq (buffer-language buf) :lisp)))
    (return-from provider-hover nil))
  (let* ((lines (buffer-lines buf))
         (token (%token-at-cursor lines line col)))
    (when (and token (plusp (length token)))
      (let* ((lname (string-downcase token))
             (buf-defs (when (lisp-provider-include-buffer-defs-p provider)
                         (scan-buffer-definitions lines (buffer-revision buf))))
             (bdef (find lname buf-defs :key (lambda (d) (getf d :name)) :test #'string=)))
        (when bdef
          (return-from provider-hover
            (make-completion-candidate
             :text lname :insert-text lname
             :kind (getf bdef :kind)
             :source "buffer"
             :signature (getf bdef :signature)
             :doc (getf bdef :doc))))
        (let* ((pkgs (%provider-packages-for-buffer provider buf))
               (sym (%resolve-symbol-in-packages token pkgs)))
          (when sym
            (make-completion-candidate
             :text (string-downcase (symbol-name sym))
             :insert-text (string-downcase (symbol-name sym))
             :kind (%symbol-kind sym)
             :source (if (symbol-package sym)
                         (string-downcase (package-name (symbol-package sym)))
                         "uninterned")
             :symbol sym)))))))

;;; ---------------------------------------------------------------------------
;;; 5b. Generic Callback Provider (for Async LSP & Custom Languages)
;;; ---------------------------------------------------------------------------

(defclass callback-completion-provider (completion-provider)
  ((complete-fn :initarg :complete-fn :initform nil :reader callback-provider-complete-fn)
   (hover-fn    :initarg :hover-fn    :initform nil :reader callback-provider-hover-fn))
  (:default-initargs :name "callback" :priority 20)
  (:documentation "Adapter completion provider delegating completion and hover to host callbacks (e.g. LSP)."))

(defun make-callback-completion-provider (&key (name "lsp") (priority 20) complete-fn hover-fn)
  "Construct a CALLBACK-COMPLETION-PROVIDER delegating to COMPLETE-FN and HOVER-FN."
  (make-instance 'callback-completion-provider
                 :name name :priority priority
                 :complete-fn complete-fn :hover-fn hover-fn))

(defmethod provider-complete ((provider callback-completion-provider) buf line col prefix &key context callback)
  (when (callback-provider-complete-fn provider)
    (funcall (callback-provider-complete-fn provider) buf line col prefix
             :context context :callback callback)))

(defmethod provider-hover ((provider callback-completion-provider) buf line col &key callback)
  (when (callback-provider-hover-fn provider)
    (funcall (callback-provider-hover-fn provider) buf line col :callback callback)))

(defun %normalize-lsp-kind (k)
  (case k
    ((:function :constructor) :fn)
    (:method :method)
    ((:class :interface) :class)
    (:struct :struct)
    ((:variable :value) :var)
    (:constant :const)
    (:keyword :keyword)
    ((:module :file :folder) :package)
    ((:field :property :enum-member) :field)
    (:snippet :snippet)
    (otherwise :lsp)))

(defun lsp-item-to-completion-candidate (item &key (prefix "") (source "lsp"))
  "Convert a normalized GENERIX.LSP completion plist into a COMPLETION-CANDIDATE, or NIL if filtered out."
  (let* ((label (or (getf item :label) ""))
         (filter (or (getf item :filter-text) label))
         (insert (or (getf item :insert-text) label))
         (score (completion-match-score prefix filter)))
    (when score
      (make-completion-candidate
       :text label
       :insert-text insert
       :kind (%normalize-lsp-kind (getf item :kind))
       :source source
       :signature (or (getf item :detail) label)
       :doc (or (getf item :documentation) "")
       :score score))))

;;; ---------------------------------------------------------------------------
;;; 6. Popup State & 0-B Steady-State Render Cache
;;; ---------------------------------------------------------------------------

(defconstant +cp-max-visible+ 8)
(defconstant +cp-row-h+ 18)
(defconstant +cp-hdr-h+ 18)

(defstruct (completion-popup-state (:conc-name cp-))
  (open-p nil)
  (hover-only-p nil)
  (line 0 :type fixnum)
  (start-col 0 :type fixnum)
  (end-col 0 :type fixnum)
  (prefix "" :type string)
  (buffer-rev -1 :type fixnum)
  (items #() :type simple-vector)
  (selected 0 :type fixnum)
  (scroll-offset 0 :type fixnum)
  (doc-scroll 0 :type fixnum)
  (generation 0 :type fixnum)
  ;; Cached geometry from last render (used for 0-B pointer hit-testing)
  (box-x 0 :type fixnum)
  (box-y 0 :type fixnum)
  (box-w 0 :type fixnum)
  (box-h 0 :type fixnum)
  (list-x 0 :type fixnum)
  (list-y 0 :type fixnum)
  (list-w 0 :type fixnum)
  (list-h 0 :type fixnum)
  (visible-count 0 :type fixnum)
  ;; 0-B steady-state render cache (rebuilt ONLY on state/size change)
  (cache-valid-p nil)
  (cache-w 0 :type fixnum)
  (cache-list-w 0 :type fixnum)
  (cache-doc-w 0 :type fixnum)
  (cache-selected -1 :type fixnum)
  (cache-scroll -1 :type fixnum)
  (cache-doc-scroll -1 :type fixnum)
  (cache-header "" :type string)
  (cache-row-labels (make-array +cp-max-visible+ :initial-element ""))
  (cache-row-badges (make-array +cp-max-visible+ :initial-element ""))
  (cache-row-kinds  (make-array +cp-max-visible+ :initial-element :sym))
  (cache-doc-title "" :type string)
  (cache-doc-source "" :type string)
  (cache-sig-lines #() :type simple-vector)
  (cache-doc-lines #() :type simple-vector)
  (cache-doc-footer "" :type string))

(defun %ensure-completion-state (core)
  (or (%editor-completion-state core)
      (setf (%editor-completion-state core) (make-completion-popup-state))))

(defun %default-providers-for-core (core)
  "Return active completion providers for CORE (defaulting to a Lisp provider for :LISP buffers)."
  (let ((explicit (and (slot-boundp core 'completion-providers)
                       (editor-completion-providers core))))
    (or explicit
        (let ((buf (editor-current-buffer core)))
          (when (and buf (eq (buffer-language buf) :lisp))
            (let ((def (list (make-lisp-completion-provider))))
              (setf (editor-completion-providers core) def)
              def))))))

(defun editor-completion-open-p (core)
  "Return T when CORE's completion or hover popup is currently visible."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (and st (cp-open-p st) t)))

(defun editor-completion-items (core)
  "Return the current simple-vector of COMPLETION-CANDIDATEs in CORE's popup."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (if st (cp-items st) #())))

(defun editor-completion-selected (core)
  "Return the currently selected candidate index (or NIL if popup is closed)."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st) (plusp (length (cp-items st))))
      (cp-selected st))))

(defun %invalidate-cp-cache (st)
  (setf (cp-cache-valid-p st) nil))

(defun editor-completion-dismiss (core)
  "Close CORE's completion or hover popup without modifying the buffer."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st))
      (incf (cp-generation st))
      (setf (cp-open-p st) nil
            (cp-hover-only-p st) nil
            (cp-items st) #()
            (cp-selected st) 0
            (cp-scroll-offset st) 0
            (cp-doc-scroll st) 0)
      (%invalidate-cp-cache st)
      t)))

(defun %apply-completion-items (st items line start-col end-col prefix rev &key hover-only-p)
  (let* ((vec (if (vectorp items) (coerce items 'simple-vector) (coerce items 'simple-vector)))
         (n (length vec)))
    (if (zerop n)
        (progn
          (setf (cp-open-p st) nil
                (cp-hover-only-p st) nil
                (cp-items st) #())
          (%invalidate-cp-cache st)
          nil)
        (progn
          (setf (cp-open-p st) t
                (cp-hover-only-p st) (and hover-only-p t)
                (cp-line st) line
                (cp-start-col st) start-col
                (cp-end-col st) end-col
                (cp-prefix st) (or prefix "")
                (cp-buffer-rev st) rev
                (cp-items st) vec
                (cp-selected st) 0
                (cp-scroll-offset st) 0
                (cp-doc-scroll st) 0)
          (%invalidate-cp-cache st)
          t))))

(defun editor-completion-trigger (core &key manual-p (on-async-update nil))
  "Query CORE's completion providers at point and open/refresh the popup.
When MANUAL-P is NIL, auto-trigger skips empty prefixes (except `:`) and strings/comments."
  (let* ((buf (editor-current-buffer core))
         (providers (%default-providers-for-core core)))
    (unless (and buf providers)
      (editor-completion-dismiss core)
      (return-from editor-completion-trigger nil))
    (let* ((lines (buffer-lines buf))
           (line (buffer-cursor-line buf))
           (col (buffer-cursor-col buf))
           (rev (buffer-revision buf)))
      (when (and (eq (buffer-language buf) :lisp)
                 (%in-string-or-comment-p lines line col))
        (editor-completion-dismiss core)
        (return-from editor-completion-trigger nil))
      (multiple-value-bind (prefix start-col end-col) (%token-prefix-at lines line col)
        (when (and (not manual-p)
                   (or (zerop (length prefix))
                       ;; Avoid distracting 1-char popups on bare numbers
                       (every #'digit-char-p prefix)))
          (editor-completion-dismiss core)
          (return-from editor-completion-trigger nil))
        (let* ((st (%ensure-completion-state core))
               (gen (incf (cp-generation st)))
               (ctx (list :manual-p manual-p
                          :enclosing-op (when (eq (buffer-language buf) :lisp)
                                          (%enclosing-operator-name lines line col))))
               (sync-all nil))
          (dolist (p providers)
            (let ((res (provider-complete
                        p buf line col prefix
                        :context ctx
                        :callback (lambda (async-cands)
                                    (when (and (= gen (cp-generation st))
                                               (= rev (buffer-revision buf))
                                               (= line (buffer-cursor-line buf)))
                                      (let ((merged (sort (append (coerce (cp-items st) 'list)
                                                                  (coerce async-cands 'list))
                                                          #'> :key #'completion-candidate-score)))
                                        (%apply-completion-items st merged line start-col end-col prefix rev)
                                        (when on-async-update (funcall on-async-update))))))))
              (when res
                (setf sync-all (nconc sync-all (copy-list res))))))
          (when sync-all
            (setf sync-all (sort sync-all (lambda (a b)
                                            (let ((sa (completion-candidate-score a))
                                                  (sb (completion-candidate-score b)))
                                              (if (/= sa sb) (> sa sb)
                                                  (string< (completion-candidate-text a)
                                                           (completion-candidate-text b))))))))
          (%apply-completion-items st sync-all line start-col end-col prefix rev))))))

(defun editor-completion-hover (core &key (on-async-update nil))
  "Open a focused documentation hover card for the symbol under CORE's cursor."
  (let* ((buf (editor-current-buffer core))
         (providers (%default-providers-for-core core)))
    (unless (and buf providers)
      (return-from editor-completion-hover nil))
    (let* ((line (buffer-cursor-line buf))
           (col (buffer-cursor-col buf))
           (rev (buffer-revision buf))
           (st (%ensure-completion-state core))
           (gen (incf (cp-generation st))))
      (dolist (p providers)
        (let ((cand (provider-hover
                     p buf line col
                     :callback (lambda (async-cand)
                                 (when (and async-cand (= gen (cp-generation st)))
                                   (%apply-completion-items st (vector async-cand)
                                                            line col col "" rev :hover-only-p t)
                                   (when on-async-update (funcall on-async-update)))))))
          (when cand
            (return-from editor-completion-hover
              (%apply-completion-items st (vector cand) line col col "" rev :hover-only-p t)))))
      nil)))

(defun editor-completion-move (core delta)
  "Move the highlighted completion candidate by DELTA rows (wrapping around)."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st) (not (cp-hover-only-p st)))
      (let ((n (length (cp-items st))))
        (when (plusp n)
          (let* ((next (mod (+ (cp-selected st) delta) n))
                 (vis (min +cp-max-visible+ n))
                 (off (cp-scroll-offset st)))
            (cond
              ((< next off) (setf off next))
              ((>= next (+ off vis)) (setf off (1+ (- next vis)))))
            (setf (cp-selected st) next
                  (cp-scroll-offset st) (max 0 (min off (max 0 (- n vis))))
                  (cp-doc-scroll st) 0)
            (%invalidate-cp-cache st)
            t))))))

(defun editor-completion-scroll-doc (core delta)
  "Scroll the documentation drill-down pane by DELTA lines."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st))
      (let* ((total (length (cp-cache-doc-lines st)))
             (max-off (max 0 (- total 4)))
             (next (max 0 (min max-off (+ (cp-doc-scroll st) delta)))))
        (unless (= next (cp-doc-scroll st))
          (setf (cp-doc-scroll st) next)
          (%invalidate-cp-cache st))
        t))))

(defun editor-completion-accept (core)
  "Replace the current prefix in CORE's buffer with the selected candidate's insert-text."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st) (not (cp-hover-only-p st)))
      (let* ((items (cp-items st))
             (idx (cp-selected st)))
        (when (and (plusp (length items)) (< idx (length items)))
          (let* ((cand (aref items idx))
                 (ins (completion-candidate-insert-text cand))
                 (buf (editor-current-buffer core))
                 (line (buffer-cursor-line buf))
                 (col (buffer-cursor-col buf))
                 (start (max 0 (min col (cp-start-col st)))))
            (%with-single-undo (buf)
              (when (< start col)
                (%delete-region buf line start line col))
              (buffer-insert-text buf ins :insert-p t))
            (editor-completion-dismiss core)
            t))))))

(defun editor-completion-after-edit (core &key (on-async-update nil))
  "Auto-trigger or refresh CORE's completion popup after an insert-mode edit."
  (when (and (eq (editor-mode core) :insert)
             (not (editor-minibuffer-active-p core))
             (or (not (slot-boundp core 'completion-auto-p))
                 (editor-completion-auto-p core)))
    (let* ((buf (editor-current-buffer core))
           (line (buffer-cursor-line buf))
           (col (buffer-cursor-col buf))
           (text (aref (buffer-lines buf) line)))
      (if (and (plusp col) (<= col (length text)) (%def-token-char-p (char text (1- col))))
          (editor-completion-trigger core :manual-p nil :on-async-update on-async-update)
          (editor-completion-dismiss core)))))

(defun editor-completion-handle-key (core ks mods &key read-only-p (on-async-update nil))
  "Intercept completion and hover keys for CORE. Returns T if handled, NIL to fall through."
  (let ((ctrl (logbitp 2 mods))
        (alt (logbitp 3 mods))
        (shift (logbitp 0 mods))
        (st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    ;; Ignore Super chords and minibuffer input
    (when (or (logtest mods #x40) (editor-minibuffer-active-p core))
      (return-from editor-completion-handle-key nil))
    ;; 1) Hover-only card open (`K`)
    (when (and st (cp-open-p st) (cp-hover-only-p st))
      (cond
        ((or (= ks #xff1b) (= ks #x71) (= ks #x4b)) ; Esc, q, K
         (editor-completion-dismiss core)
         (return-from editor-completion-handle-key t))
        ((or (= ks #x6a) (= ks #xff54) (and ctrl (= ks #x64)) (= ks #xff56)) ; j, Down, Ctrl+D, PgDn
         (editor-completion-scroll-doc core 3)
         (return-from editor-completion-handle-key t))
        ((or (= ks #x6b) (= ks #xff52) (and ctrl (= ks #x75)) (= ks #xff55)) ; k, Up, Ctrl+U, PgUp
         (editor-completion-scroll-doc core -3)
         (return-from editor-completion-handle-key t))
        (t
         (editor-completion-dismiss core)
         (return-from editor-completion-handle-key nil))))
    ;; 2) Completion popup open
    (when (and st (cp-open-p st))
      (cond
        ((or (= ks #xff1b) (and ctrl (= ks #x65))) ; Esc / Ctrl+E dismiss (stay in insert mode!)
         (editor-completion-dismiss core)
         (return-from editor-completion-handle-key t))
        ((or (and (not ctrl) (not alt) (not shift) (= ks #xff09)) ; Tab
             (and ctrl (not alt) (= ks #x6e))                      ; Ctrl+N
             (and (not ctrl) (not alt) (= ks #xff54)))             ; Down
         (editor-completion-move core 1)
         (return-from editor-completion-handle-key t))
        ((or (= ks #xfe20)                                         ; Shift+Tab (ISO_Left_Tab)
             (and shift (= ks #xff09))
             (and ctrl (not alt) (= ks #x70))                      ; Ctrl+P
             (and (not ctrl) (not alt) (= ks #xff52)))             ; Up
         (editor-completion-move core -1)
         (return-from editor-completion-handle-key t))
        ((or (and (not ctrl) (not alt) (= ks #xff0d))              ; Enter
             (and ctrl (not alt) (= ks #x79)))                     ; Ctrl+Y
         (editor-completion-accept core)
         (return-from editor-completion-handle-key t))
        ((or (and ctrl (not alt) (member ks '(#x64 #x66)))         ; Ctrl+D / Ctrl+F
             (= ks #xff56))                                        ; PageDown
         (editor-completion-scroll-doc core 4)
         (return-from editor-completion-handle-key t))
        ((or (and ctrl (not alt) (member ks '(#x75 #x62)))         ; Ctrl+U / Ctrl+B
             (= ks #xff55))                                        ; PageUp
         (editor-completion-scroll-doc core -4)
         (return-from editor-completion-handle-key t))
        ((and ctrl (not alt) (= ks #x20))                          ; Ctrl+Space refresh
         (editor-completion-trigger core :manual-p t :on-async-update on-async-update)
         (return-from editor-completion-handle-key t))
        (t nil)))
    ;; 3) Popup closed: manual triggers
    (cond
      ;; Ctrl+Space -> manual completion trigger (when editable)
      ((and (not read-only-p) ctrl (not alt) (= ks #x20))
       (editor-completion-trigger core :manual-p t :on-async-update on-async-update)
       t)
      ;; Shift+K (`K`) in Normal mode -> hover documentation card
      ((and (eq (editor-mode core) :normal) (not ctrl) (not alt) (= ks #x4b))
       (editor-completion-hover core :on-async-update on-async-update)
       t)
      (t nil))))

(defun editor-completion-handle-pointer (core phase x y button)
  "Handle pointer clicks inside CORE's completion popup. Returns T if consumed."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (when (and st (cp-open-p st) (eq phase :press) (= button 272))
      (let ((bx (cp-box-x st)) (by (cp-box-y st))
            (bw (cp-box-w st)) (bh (cp-box-h st)))
        (if (and (<= bx x (+ bx bw)) (<= by y (+ by bh)))
            (progn
              (unless (cp-hover-only-p st)
                (let ((lx (cp-list-x st)) (ly (cp-list-y st))
                      (lw (cp-list-w st)) (lh (cp-list-h st)))
                  (when (and (<= lx x (+ lx lw)) (<= ly y (+ ly lh)))
                    (let* ((row (floor (- y ly) +cp-row-h+))
                           (idx (+ (cp-scroll-offset st) row)))
                      (when (and (<= 0 row) (< row (cp-visible-count st))
                                 (< idx (length (cp-items st))))
                        (if (= idx (cp-selected st))
                            (editor-completion-accept core)
                            (progn
                              (setf (cp-selected st) idx
                                    (cp-doc-scroll st) 0)
                              (%invalidate-cp-cache st))))))))
              t)
            (progn
              (editor-completion-dismiss core)
              nil))))))

;;; ---------------------------------------------------------------------------
;;; 7. 0-B Steady-State Two-Pane Popup Renderer (ASCII Chrome, Theme-Aware)
;;; ---------------------------------------------------------------------------

(defun %ascii-sanitize (str)
  "Ensure STR contains only crisp ASCII glyphs for Generix bitmap pixel fonts."
  (if (or (null str) (zerop (length str)))
      ""
      (let ((needs nil))
        (loop for ch across str
              for code = (char-code ch)
              when (or (> code 126) (and (< code 32) (not (member ch '(#\Newline #\Tab)))))
                do (setf needs t) (return))
        (if (not needs)
            str
            (with-output-to-string (out)
              (loop for ch across str
                    for code = (char-code ch) do
                      (cond
                        ((or (<= 32 code 126) (char= ch #\Newline)) (write-char ch out))
                        ((char= ch #\Tab) (write-string "  " out))
                        ((member code '(#x2013 #x2014 #x2212)) (write-char #\- out))
                        ((member code '(#x00B7 #x2022)) (write-char #\| out))
                        ((member code '(#x2018 #x2019)) (write-char #\' out))
                        ((member code '(#x201C #x201D)) (write-char #\" out))
                        ((= code #x2026) (write-string "..." out))
                        ((= code #x2192) (write-string "->" out))
                        (t (write-char #\? out)))))))))

(defun %truncate-ascii (str max-chars)
  (let ((clean (%ascii-sanitize str)))
    (if (<= (length clean) max-chars)
        clean
        (if (> max-chars 3)
            (concatenate 'string (subseq clean 0 (- max-chars 3)) "...")
            (subseq clean 0 (max 0 max-chars))))))

(defun %wrap-ascii-lines (text max-cols &optional (max-lines 48))
  "Word-wrap ASCII-sanitized TEXT into a simple-vector of lines fitting MAX-COLS."
  (let* ((clean (%ascii-sanitize text))
         (cols (max 12 max-cols))
         (out nil)
         (n (length clean))
         (pos 0))
    (loop while (and (< pos n) (< (length out) max-lines)) do
      (let* ((nl (or (position #\Newline clean :start pos) n))
             (seg (subseq clean pos nl)))
        (if (zerop (length seg))
            (push "" out)
            (let ((i 0) (slen (length seg)))
              (loop while (and (< i slen) (< (length out) max-lines)) do
                (if (<= (- slen i) cols)
                    (progn (push (subseq seg i slen) out) (setf i slen))
                    (let* ((limit (+ i cols))
                           (brk (position #\Space seg :start i :end limit :from-end t)))
                      (if (and brk (> brk i))
                          (progn (push (subseq seg i brk) out)
                                 (setf i (1+ brk)))
                          (progn (push (subseq seg i limit) out)
                                 (setf i limit))))))))
        (setf pos (1+ nl))))
    (coerce (nreverse out) 'simple-vector)))

(defun %kind-badge (kind)
  (case kind
    (:fn      "FN ")
    (:macro   "MAC")
    (:special "SPL")
    (:generic "GEN")
    (:method  "MTH")
    (:class   "CLS")
    (:struct  "STR")
    (:var     "VAR")
    (:const   "CST")
    (:keyword "KEY")
    (:package "PKG")
    (:field   "FLD")
    (:snippet "SNP")
    (:local   "LOC")
    (:lsp     "LSP")
    (otherwise "SYM")))

(defun %kind-badge-color (kind theme)
  (case kind
    ((:fn :generic :method) (theme-syn-def theme))
    ((:macro :special :keyword) (theme-syn-kw theme))
    ((:class :struct :package) (theme-syn-num theme))
    ((:var :const :field) (theme-syn-str theme))
    ((:local :snippet) (theme-ok-fg theme))
    (otherwise (theme-muted-fg theme))))

(defun %rebuild-cp-render-cache (st box-w list-w doc-w char-w visible-count)
  "Recompute cached ASCII strings for the completion popup (called ONLY on state/size change)."
  (let* ((items (cp-items st))
         (total (length items))
         (sel (min (max 0 (cp-selected st)) (max 0 (1- total))))
         (off (cp-scroll-offset st))
         (cand (when (plusp total) (aref items sel)))
         (row-labels (cp-cache-row-labels st))
         (row-badges (cp-cache-row-badges st))
         (row-kinds (cp-cache-row-kinds st)))
    (setf (cp-cache-header st)
          (if (cp-hover-only-p st)
              (format nil "DOC [~A]" (string-trim '(#\Space) (%kind-badge (if cand (completion-candidate-kind cand) :sym))))
              (format nil "COMPLETIONS ~D/~D" (1+ sel) total)))
    (unless (cp-hover-only-p st)
      (let ((label-cols (max 8 (floor (max 40 (- list-w 44)) (max 1 char-w)))))
        (dotimes (i +cp-max-visible+)
          (let ((idx (+ off i)))
            (if (and (< i visible-count) (< idx total))
                (let ((c (aref items idx)))
                  (setf (aref row-labels i) (%truncate-ascii (completion-candidate-text c) label-cols)
                        (aref row-badges i) (%kind-badge (completion-candidate-kind c))
                        (aref row-kinds i) (completion-candidate-kind c)))
                (setf (aref row-labels i) ""
                      (aref row-badges i) ""
                      (aref row-kinds i) :sym))))))
    (if cand
        (let* ((doc-cols (max 16 (floor (max 60 (- doc-w 14)) (max 1 char-w))))
               (sig (completion-candidate-signature cand))
               (doc (completion-candidate-doc cand))
               (src (completion-candidate-source cand))
               (sig-lines (%wrap-ascii-lines sig doc-cols 3))
               (doc-lines (if (plusp (length doc))
                              (%wrap-ascii-lines doc doc-cols 48)
                              #("(No docstring)"))))
          (setf (cp-cache-doc-title st) (%truncate-ascii (completion-candidate-text cand) (max 10 (- doc-cols 10)))
                (cp-cache-doc-source st) (%truncate-ascii (if (plusp (length src)) src "sym") 18)
                (cp-cache-sig-lines st) sig-lines
                (cp-cache-doc-lines st) doc-lines
                (cp-cache-doc-footer st)
                (cond
                  ((cp-hover-only-p st)
                   (if (< box-w 240) "Esc/q | j/k" "Esc/q close | j/k scroll"))
                  ((< box-w 360)
                   "Tab/Enter | C-d/u doc | Esc")
                  (t
                   "Tab next | Enter accept | C-d/u doc | Esc close"))))
        (setf (cp-cache-doc-title st) ""
              (cp-cache-doc-source st) ""
              (cp-cache-sig-lines st) #()
              (cp-cache-doc-lines st) #()
              (cp-cache-doc-footer st) ""))
    (setf (cp-cache-valid-p st) t
          (cp-cache-w st) box-w
          (cp-cache-list-w st) list-w
          (cp-cache-doc-w st) doc-w
          (cp-cache-selected st) sel
          (cp-cache-scroll st) off
          (cp-cache-doc-scroll st) (cp-doc-scroll st))))

(defun render-editor-completion (core canvas theme x y w h)
  "Paint CORE's floating completion or hover popup within editor rect (X, Y, W, H).
Allocates 0 B on steady-state frames when closed OR open."
  (let ((st (and (slot-boundp core 'completion-state) (%editor-completion-state core))))
    (unless (and st (cp-open-p st) (plusp (length (cp-items st))) (> w 160) (> h 60))
      (return-from render-editor-completion nil))
    (let* ((items (cp-items st))
           (total (length items))
           (hover-p (cp-hover-only-p st))
           (side-by-side (and (not hover-p) (>= w 440)))
           (vis (cond
                  (hover-p 0)
                  (side-by-side (min +cp-max-visible+ total))
                  (t (min 5 total))))
           (char-w (max 6 (canvas-measure-text canvas "M" :font :mono-small)))
           (max-w (max 150 (- w 12)))
           (box-w (cond
                    (hover-p (min 400 max-w))
                    (side-by-side (min 520 max-w))
                    (t (min 340 max-w))))
           (list-w (cond
                     (hover-p 0)
                     (side-by-side (min 220 (floor (* box-w 43) 100)))
                     (t box-w)))
           (doc-w (cond
                    (hover-p box-w)
                    (side-by-side (- box-w list-w 1))
                    (t box-w)))
           (list-h (if hover-p 0 (* vis +cp-row-h+)))
           (footer-h 16)
           (ramp (theme-chrome-ramp theme))
           (active (theme-active-ramp theme))
           (well-bg (theme-well-base theme))
           (gutter-bg (theme-gutter-bg theme)))
      ;; Rebuild cached ASCII strings ONLY when selection/scroll/size changed -> 0 B idle!
      (unless (and (cp-cache-valid-p st)
                   (= box-w (cp-cache-w st))
                   (= list-w (cp-cache-list-w st))
                   (= doc-w (cp-cache-doc-w st))
                   (= (cp-selected st) (cp-cache-selected st))
                   (= (cp-scroll-offset st) (cp-cache-scroll st))
                   (= (cp-doc-scroll st) (cp-cache-doc-scroll st)))
        (%rebuild-cp-render-cache st box-w list-w doc-w char-w vis))
      ;; Compute tight height for hover cards now that wrapped line counts are cached
      (let* ((sig-n (length (cp-cache-sig-lines st)))
             (doc-n (length (cp-cache-doc-lines st)))
             (needed-doc-h (+ 12 (* (+ sig-n (min 10 (max 1 doc-n))) 14) (if (plusp sig-n) 6 0)))
             (doc-h (if side-by-side
                        (max list-h 126)
                        (if hover-p
                            (min 210 (max 56 (min needed-doc-h (- h 44))))
                            (min 136 (max 92 needed-doc-h)))))
             (body-h (cond
                       (hover-p doc-h)
                       (side-by-side (max list-h doc-h))
                       (t (+ list-h 1 doc-h))))
             (box-h (min (max 68 (- h 10)) (+ +cp-hdr-h+ body-h footer-h 2)))
             ;; Anchor right below cursor, flipping above when near the bottom edge
             (cx (if (slot-boundp core 'cursor-screen-x) (%editor-cursor-screen-x core) (+ x 48)))
             (cy (if (slot-boundp core 'cursor-screen-y) (%editor-cursor-screen-y core) (+ y 24)))
             (ch (if (slot-boundp core 'cursor-screen-h) (%editor-cursor-screen-h core) 18))
             (below-y (+ cy ch 4))
             (above-y (- cy box-h 4))
             (box-y (cond
                      ((<= (+ below-y box-h) (+ y h -4)) below-y)
                      ((>= above-y (+ y 4)) above-y)
                      (t (max (+ y 4) (- (+ y h) box-h 4)))))
             (box-x (max (+ x 4) (min cx (- (+ x w) box-w 4)))))
        ;; Record geometry for 0-B click hit-testing
        (setf (cp-box-x st) box-x (cp-box-y st) box-y
              (cp-box-w st) box-w (cp-box-h st) box-h
              (cp-list-x st) (+ box-x 2) (cp-list-y st) (+ box-y +cp-hdr-h+ 1)
              (cp-list-w st) (max 0 (- list-w 3)) (cp-list-h st) list-h
              (cp-visible-count st) vis)
        ;; Outer beveled frame + drop accent border
        (canvas-fill-bevel-rect canvas box-x box-y box-w box-h well-bg
                                (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 1)
        (canvas-stroke-rect canvas box-x box-y box-w box-h 1 (bevel-ramp-base active))
        ;; Header bar
        (canvas-fill-rect canvas (+ box-x 1) (+ box-y 1) (- box-w 2) +cp-hdr-h+ gutter-bg)
        (canvas-draw-text canvas (cp-cache-header st) (+ box-x 6) (+ box-y 3)
                          (theme-well-fg theme) :font :mono-small)
        (let* ((src (cp-cache-doc-source st))
               (sw (canvas-measure-text canvas src :font :mono-small)))
          (when (and (plusp (length src)) (< (+ sw 16) box-w))
            (canvas-draw-text canvas src (- (+ box-x box-w) sw 6) (+ box-y 3)
                              (theme-muted-fg theme) :font :mono-small)))
        (canvas-fill-rect canvas (+ box-x 1) (+ box-y +cp-hdr-h+) (- box-w 2) 1 (bevel-ramp-lo ramp))
        ;; Body region
        (let* ((body-y (+ box-y +cp-hdr-h+ 1))
               (actual-body-h (max 16 (- box-h +cp-hdr-h+ footer-h 2)))
               (doc-x (if side-by-side (+ box-x list-w 1) (+ box-x 1)))
               (doc-y (if (or hover-p side-by-side) body-y (+ body-y list-h 1)))
               (doc-avail-h (if (or hover-p side-by-side)
                                actual-body-h
                                (max 16 (- actual-body-h list-h 1)))))
          ;; Left pane: candidate list
          (unless hover-p
            (let ((row-labels (cp-cache-row-labels st))
                  (row-badges (cp-cache-row-badges st))
                  (row-kinds (cp-cache-row-kinds st))
                  (sel-rel (- (cp-selected st) (cp-scroll-offset st))))
              (dotimes (i vis)
                (let ((ry (+ body-y (* i +cp-row-h+))))
                  (when (<= (+ ry +cp-row-h+) (+ body-y actual-body-h))
                    (let* ((is-sel (= i sel-rel))
                           (fg (if is-sel (bevel-ramp-fg active) (theme-well-fg theme)))
                           (kind (aref row-kinds i))
                           (badge-fg (if is-sel (bevel-ramp-fg active) (%kind-badge-color kind theme))))
                      (when is-sel
                        (canvas-fill-rect canvas (+ box-x 2) ry (max 4 (- list-w 3)) +cp-row-h+
                                          (bevel-ramp-base active)))
                      (canvas-draw-text canvas (aref row-badges i) (+ box-x 6) (+ ry 2)
                                        badge-fg :font :mono-small)
                      (canvas-draw-text canvas (aref row-labels i) (+ box-x 34) (+ ry 2)
                                        fg :font :mono-small)))))))
          ;; Pane divider
          (cond
            (side-by-side
             (canvas-fill-rect canvas (+ box-x list-w) body-y 1 actual-body-h (bevel-ramp-lo ramp)))
            ((not hover-p)
             (canvas-fill-rect canvas (+ box-x 1) (+ body-y list-h) (- box-w 2) 1 (bevel-ramp-lo ramp))))
          ;; Right / bottom pane: signature + wrapped docstring
          (let* ((dy (+ doc-y 3))
                 (doc-bottom (+ doc-y doc-avail-h -2))
                 (sig-lines (cp-cache-sig-lines st))
                 (doc-lines (cp-cache-doc-lines st))
                 (line-h 14))
            (dotimes (i (length sig-lines))
              (when (<= (+ dy line-h) doc-bottom)
                (canvas-draw-text canvas (aref sig-lines i) (+ doc-x 6) dy
                                  (theme-syn-kw theme) :font :mono-small)
                (incf dy line-h)))
            (when (and (plusp (length sig-lines)) (< (+ dy 4) doc-bottom))
              (canvas-fill-rect canvas (+ doc-x 6) (+ dy 1) (max 4 (- doc-w 14)) 1 (bevel-ramp-lo ramp))
              (incf dy 5))
            (loop for i from (cp-doc-scroll st) below (length doc-lines)
                  while (<= (+ dy line-h) doc-bottom) do
                    (canvas-draw-text canvas (aref doc-lines i) (+ doc-x 6) dy
                                      (theme-well-fg theme) :font :mono-small)
                    (incf dy line-h))))
        ;; Footer hint bar
        (let ((fy (- (+ box-y box-h) footer-h 1)))
          (canvas-fill-rect canvas (+ box-x 1) fy (- box-w 2) 1 (bevel-ramp-lo ramp))
          (canvas-fill-rect canvas (+ box-x 1) (+ fy 1) (- box-w 2) (- footer-h 1) gutter-bg)
          (canvas-draw-text canvas (cp-cache-doc-footer st) (+ box-x 6) (+ fy 2)
                            (theme-muted-fg theme) :font :mono-small))
        t))))
