;;;; In-process Workbench queries. Loading this file needs only SBCL contribs.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect)
  (require :sb-cltl2))

(defpackage #:generix.lisp-intel
  (:use #:cl)
  (:export #:symbol-at-point #:enclosing-call-at-point #:arglist-hint
           #:find-symbol-definitions #:jump-stack #:make-jump-stack
           #:push-jump-location #:pop-jump-location #:jump-stack-depth #:clear-jump-stack
           #:xref-callers #:xref-references #:macroexpand-form-string
           #:list-generix-packages #:list-package-symbols #:list-class-methods
           #:compile-form-with-diagnostics #:format-inline-result))

(in-package #:generix.lisp-intel)

(defun lookup-package (name)
  (if name (or (find-package name) (find-package (string-upcase name))) *package*))

(defun whitespace-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun token-break-p (char)
  (or (whitespace-p char) (find char "()'\";,`")))

(defun token-end (source start)
  (loop with escaped and bars
        for i from start below (length source)
        for c = (char source i)
        do (cond (escaped (setf escaped nil))
                 ((char= c #\\) (setf escaped t))
                 ((char= c #\|) (setf bars (not bars)))
                 ((and (not bars) (token-break-p c)) (return i)))
        finally (return (length source))))

(defun next-token (s position)
  "Scan standard Lisp editing syntax without invoking the reader or interning names."
  (let ((n (length s)) (i position))
    (labels ((pair-at (a b)
               (and (< (1+ i) n) (char= (char s i) a) (char= (char s (1+ i)) b))))
      (loop while (< i n) for c = (char s i) do
        (cond ((whitespace-p c) (incf i))
              ((char= c #\;) (setf i (or (position #\Newline s :start i) n)))
              ((pair-at #\# #\|)
               (incf i 2)
               (loop with depth = 1 while (and (plusp depth) (< i n)) do
                 (cond ((pair-at #\# #\|) (incf depth) (incf i 2))
                       ((pair-at #\| #\#) (decf depth) (incf i 2))
                       (t (incf i)))))
              (t (return-from next-token
                   (values
                    (cond ((char= c #\() :open) ((char= c #\)) :close)
                          ((or (find c "'`,") (pair-at #\# #\')) :prefix)
                          ((pair-at #\# #\() :vector)
                          ((or (char= c #\") (pair-at #\# #\\)) :literal)
                          (t :symbol))
                    i
                    (cond ((find c "()'`") (1+ i))
                          ((char= c #\,) (+ i (if (pair-at #\, #\@) 2 1)))
                          ((or (pair-at #\# #\() (pair-at #\# #\')) (+ i 2))
                          ((pair-at #\# #\\)
                           (let ((j (+ i 2)))
                             (cond ((= j n) n) ((token-break-p (char s j)) (1+ j))
                                   (t (token-end s j)))))
                          ((char= c #\")
                           (loop for j from (1+ i) below n
                                 do (case (char s j) (#\\ (incf j)) (#\" (return (1+ j))))
                                 finally (return n)))
                          (t (token-end s i)))))))))))

(defun resolve-token (text package-name)
  ;; Split on unescaped colons only. Single colon honors package exports.
  (let ((part (make-array (length text) :element-type 'character :fill-pointer 0))
        (colons 0) qualifier bars escaped)
    (loop for ch across text do
      (cond (escaped (vector-push ch part) (setf escaped nil))
            ((char= ch #\\) (setf escaped t))
            ((char= ch #\|) (setf bars (not bars)))
            ((and (not bars) (char= ch #\:))
             (when (or (> colons 1) (and qualifier (plusp (length part))))
               (return-from resolve-token nil))
             (unless qualifier
               (setf qualifier (copy-seq part) (fill-pointer part) 0))
             (incf colons))
            (t (vector-push (if bars ch (char-upcase ch)) part))))
    (let* ((name (coerce part 'simple-string))
           (context (lookup-package package-name))
           (pkg (cond ((null qualifier) context)
                      ((zerop (length qualifier)) (find-package :keyword))
                      (t (let ((*package* (or context *package*))) (find-package qualifier))))))
      (multiple-value-bind (sym status) (when pkg (find-symbol name pkg))
        (let ((found (and status (not bars) (not escaped)
                          (or (/= colons 1) (eq status :external)))))
          (values (and found sym) name
                  (if found (package-name (symbol-package sym))
                      (if pkg (package-name pkg) qualifier))
                  found))))))

(defun buffer-prefix (lines line col)
  (when (and (typep line 'unsigned-byte) (< line (length lines))
             (typep col 'unsigned-byte) (<= col (length (aref lines line))))
    (let ((base (+ line (loop for i below line sum (length (aref lines i))))))
      (values (with-output-to-string (out)
                (loop for i below line do (write-line (aref lines i) out))
                (write-string (aref lines line) out))
              (+ base col) base))))

(defun symbol-at-point (lines line col &key package-name)
  "Return symbol, unqualified name, package name and half-open column range at point.
Positions are zero-based. Unknown names return spelling and bounds without interning.
At a delimiter immediately after a symbol, use the preceding symbol."
  (multiple-value-bind (source point base) (buffer-prefix lines line col)
    (when source
      (loop with position = 0 do
        (multiple-value-bind (kind start end) (next-token source position)
          (when (or (null kind) (> start point)) (return nil))
          (when (and (eq kind :symbol) (<= base start point end))
            (multiple-value-bind (sym name pkg) (resolve-token (subseq source start end) package-name)
              (return (values sym name pkg (- start base) (- end base)))))
          (setf position end))))))

(defstruct call-frame operator (items 0) (quotation 0))

(defun prefixed-quotation (char quotation)
  ;; Hard quotes and vectors contain data; commas unwind one backquote.
  ;; Function quotation leaves the body of a #'(lambda ...) in code context.
  (cond ((eq quotation :literal) :literal)
        ((char= char #\') :literal)
        ((char= char #\`) (1+ quotation))
        ((char= char #\,) (max 0 (1- quotation)))
        (t quotation)))

(defun enclosing-call-at-point (lines line col &key package-name)
  "Return the innermost operator symbol, its spelling and the zero-based argument index.
Incomplete forms are accepted. Strings, comments, quoted lists and vectors do not
introduce calls. An unresolved operator still has a name and argument index."
  (multiple-value-bind (source point) (buffer-prefix lines line col)
    (unless source (return-from enclosing-call-at-point nil))
    (let (stack prefix (position 0))
      (loop do
        (multiple-value-bind (kind start end) (next-token source position)
          (when (or (null kind) (>= start point)) (return))
          (let* ((frame (first stack))
                 (quotation (or prefix (and frame (call-frame-quotation frame)) 0)))
            (case kind
              (:prefix (setf prefix (prefixed-quotation (char source start) quotation)))
              ((:open :vector)
               (when (or (eq kind :vector)
                         (and frame (eql 0 quotation) (call-frame-operator frame)
                              (eq 'quote (resolve-token (call-frame-operator frame) package-name))))
                 (setf quotation :literal))
               (push (make-call-frame :quotation quotation) stack)
               (setf prefix nil))
              (:close
               (pop stack)
               (when stack (incf (call-frame-items (first stack))))
               (setf prefix nil))
              (otherwise
               (when frame
                 (when (and (zerop (call-frame-items frame)) (eq kind :symbol) (not prefix))
                   (setf (call-frame-operator frame) (subseq source start end)))
                 (when (< end point) (incf (call-frame-items frame))))
               (setf prefix nil))))
          (setf position end)
          (when (>= end point) (return))))
      (let ((frame (find-if (lambda (f) (and (call-frame-operator f)
                                             (eql 0 (call-frame-quotation f))))
                            stack)))
        (when frame
          (multiple-value-bind (symbol name) (resolve-token (call-frame-operator frame) package-name)
            (values symbol name (max 0 (1- (call-frame-items frame))))))))))

(defun function-kind (sym)
  (cond ((macro-function sym) :macro)
        ((special-operator-p sym) :special-operator)
        ((fboundp sym) (if (typep (fdefinition sym) 'generic-function) :generic :function))))

(defun arglist-hint (lines line col &key package-name)
  "Describe the function, macro, generic or special operator called at point.
Return NIL for an unknown operator. :ARGLIST is the Lisp lambda list."
  (multiple-value-bind (symbol name index) (enclosing-call-at-point lines line col :package-name package-name)
    (let ((kind (and symbol (function-kind symbol))))
      (when kind
        (list :symbol symbol :name name :arglist (sb-introspect:function-lambda-list symbol)
              :arg-index index :docstring (documentation symbol 'function) :kind kind)))))

(defun symbol-designator (object package-name)
  (etypecase object
    (symbol (values object t))
    (string (multiple-value-bind (sym name pkg found) (resolve-token object package-name)
              (declare (ignore name pkg))
              (values sym found)))))

(defun line-column (source offset)
  (let ((end (min offset (length source))))
    (values (count #\Newline source :end end)
            (- end (1+ (or (position #\Newline source :end end :from-end t) -1))))))

(defstruct source-file text top-level-offsets)

(defun read-source-file (path)
  (with-open-file (in path)
    (let* ((buffer (make-string (file-length in)))
           (count (read-sequence buffer in)))
      (make-source-file :text (if (= count (length buffer)) buffer (subseq buffer 0 count))))))

(defun top-level-offsets (path)
  ;; Classes/methods often retain only the top-level form number. Suppress
  ;; reader evaluation and interning while recovering all offsets in one pass.
  (let ((offsets (make-array 32 :adjustable t :fill-pointer 0))
        (*read-eval* nil) (*read-suppress* t) (*readtable* (copy-readtable nil))
        (eof (gensym)))
    (with-open-file (in path :class 'sb-int:form-tracking-stream)
      (handler-case
          (loop do (setf (sb-int:form-tracking-stream-form-start-char-pos in) nil)
                until (eq eof (read in nil eof))
                do (vector-push-extend (sb-int:form-tracking-stream-form-start-char-pos in) offsets))
        (reader-error () nil)
        (end-of-file () nil)))
    offsets))

(defun source-pathname (location)
  ;; This module is also loadable on its own with just the SBCL contribs.
  (let* ((path (sb-introspect:definition-source-pathname location))
         (pkg (find-package :generix.world))
         (resolver (and pkg (find-symbol "RESOLVE-SOURCE" pkg))))
    (if (and resolver (fboundp resolver)) (funcall resolver path) path)))

(defun source-position (location files &optional (path (source-pathname location)))
  ;; FILES lasts for one query, so xrefs share reads without caching stale
  ;; buffer contents across an edit or reload.
  (let ((offset (sb-introspect:definition-source-character-offset location))
        (number (first (sb-introspect:definition-source-form-path location))))
    (when path
      (handler-case
          (let* ((file (or (gethash path files) (setf (gethash path files) (read-source-file path))))
                 (source (source-file-text file)))
            (when (and (null offset) number)
              (let ((starts (or (source-file-top-level-offsets file)
                                (setf (source-file-top-level-offsets file) (top-level-offsets path)))))
                (when (< number (length starts)) (setf offset (aref starts number)))))
            (when offset
              ;; Source-load offsets can precede the form's leading trivia.
              (multiple-value-bind (kind start) (next-token source offset)
                (when kind
                  (multiple-value-bind (line col) (line-column source start)
                    (return-from source-position (values start line col)))))))
        (error () nil)))
    (values offset nil nil)))

(defun find-symbol-definitions (symbol-or-name &key package-name)
  "List SBCL definitions with kind, name, pathname, character offset, zero-based
line and column, and form path. Unknown source coordinates are NIL."
  (multiple-value-bind (symbol found) (symbol-designator symbol-or-name package-name)
    (when found
      (loop with files = (make-hash-table :test #'equal)
            for kind in '(:function :generic-function :method :macro :compiler-macro
                          :class :structure :condition :type :variable :constant
                          :symbol-macro :setf-expander :method-combination :package
                          :declaration :alien-type :alien-callback)
            append (loop for location in (sb-introspect:find-definition-sources-by-name symbol kind)
                         collect (multiple-value-bind (path reason) (source-pathname location)
                                   (multiple-value-bind (offset line col) (source-position location files path)
                                     (list :kind kind :name symbol :pathname path :source-error reason
                                           :offset offset :line line :col col
                                           :form-path (sb-introspect:definition-source-form-path location)))))))))

(defstruct (jump-stack (:constructor %make-jump-stack))
  "An editor-owned LIFO history of source locations."
  locations)

(defun make-jump-stack ()
  "Create an empty navigation stack for an editor or Workbench session."
  (%make-jump-stack))

(defun push-jump-location (stack location)
  "Save LOCATION (typically a pathname/line/col plist) on STACK and return it."
  (push location (jump-stack-locations stack))
  location)

(defun pop-jump-location (stack)
  "Remove and return the last saved location, or NIL if STACK is empty."
  (pop (jump-stack-locations stack)))

(defun jump-stack-depth (stack)
  "Return the number of locations saved in STACK."
  (length (jump-stack-locations stack)))

(defun clear-jump-stack (stack)
  "Discard all saved locations in STACK and return the empty stack."
  (setf (jump-stack-locations stack) nil)
  stack)

(defun xref-rows (entries kind files)
  (loop for (name . location) in entries
        collect (multiple-value-bind (path reason) (source-pathname location)
                  (list :caller name :kind kind :pathname path :source-error reason
                        :line (nth-value 1 (source-position location files path))))))

(defun xref-callers (symbol)
  "List recorded call sites of SYMBOL with caller name, pathname and zero-based line."
  (xref-rows (sb-introspect:who-calls symbol) :calls (make-hash-table :test #'equal)))

(defun xref-references (symbol)
  "List recorded variable references to SYMBOL, classified as :REFERENCES, :BINDS or :SETS."
  (let ((files (make-hash-table :test #'equal)))
    (append (xref-rows (sb-introspect:who-references symbol) :references files)
            (xref-rows (sb-introspect:who-binds symbol) :binds files)
            (xref-rows (sb-introspect:who-sets symbol) :sets files))))

(defun list-generix-packages (&key (prefix "GENERIX"))
  "Return sorted canonical names of live packages starting with PREFIX, ignoring case."
  (sort (loop for pkg in (list-all-packages) for name = (package-name pkg)
              when (eql 0 (search prefix name :test #'char-equal)) collect name)
        #'string<))

(defun browser-kind (sym find-command)
  (let ((callable (function-kind sym))
        (class (find-class sym nil)))
    (cond ((and find-command (funcall find-command sym)) :command)
          (callable (if (eq callable :special-operator) :function callable))
          (class (if (typep class 'structure-class) :struct :class))
          ((or (boundp sym) (eq (sb-cltl2:variable-information sym) :special)) :variable))))

(defun list-package-symbols (package-name &key exported-only kind filter)
  "Describe present symbols in PACKAGE-NAME, ordered by name. Restrict by export
status, KIND or a case-insensitive FILTER substring. Return NIL for a missing package."
  (let* ((pkg (lookup-package package-name))
         (protocol (find-package "GENERIX.PROTOCOL"))
         (finder (and protocol (find-symbol "FIND-COMMAND" protocol)))
         rows)
    (when pkg
      (do-symbols (sym pkg)
        (let* ((name (symbol-name sym)) (status (nth-value 1 (find-symbol name pkg))))
          (when (and (member status '(:external :internal))
                     (or (not exported-only) (eq status :external))
                     (or (null filter) (search filter name :test #'char-equal)))
            (let ((category (browser-kind sym (and finder (fboundp finder) finder))))
              (when (and category (or (null kind) (eq kind category)))
                (push (list :symbol sym :name name :kind category :exported-p (eq status :external)
                            :arglist (when (member category '(:function :generic :macro :command))
                                       (sb-introspect:function-lambda-list sym))
                            :docstring (documentation sym (case category
                                                            ((:class :struct) 'type)
                                                            (:variable 'variable)
                                                            (otherwise 'function))))
                      rows)))))))
    (sort rows #'string< :key (lambda (row) (getf row :name)))))

(defun list-class-methods (class-or-name)
  "Describe methods directly specializing on CLASS-OR-NAME, with generic names,
qualifiers, specializer names (including EQL objects) and available source coordinates."
  (let ((class (if (typep class-or-name 'class) class-or-name
                   (find-class (symbol-designator class-or-name nil) nil))))
    (when class
      (loop with files = (make-hash-table :test #'equal)
            for method in (sb-mop:specializer-direct-methods class)
            for location = (sb-introspect:find-definition-source method)
            collect (list :generic (sb-mop:generic-function-name (sb-mop:method-generic-function method))
                          :qualifiers (method-qualifiers method)
                          :specializers (loop for spec in (sb-mop:method-specializers method)
                                              collect (if (typep spec 'sb-mop:eql-specializer)
                                                          (list 'eql (sb-mop:eql-specializer-object spec))
                                                          (class-name spec)))
                          :pathname (source-pathname location)
                          :line (nth-value 1 (source-position location files)))))))


;;; Stop the printer at its output budget even for one enormous string or
;;; a user PRINT-OBJECT method. *PRINT-LENGTH* alone only limits sequences.
(defclass preview-stream (sb-gray:fundamental-character-output-stream)
  ((limit :initarg :limit :reader preview-limit)
   (buffer :initform (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)
           :reader preview-buffer)))

(defmethod sb-gray:stream-write-char ((out preview-stream) char)
  (if (< (length (preview-buffer out)) (preview-limit out))
      (vector-push-extend char (preview-buffer out))
      (throw out :truncated))
  char)

(defun preview (limit writer)
  (check-type limit unsigned-byte)
  (let* ((out (make-instance 'preview-stream :limit limit))
         (*print-length* 40) (*print-level* 12) (*print-circle* t)
         (*print-readably* nil) (*print-pretty* t) (*print-right-margin* 78)
         (truncated (catch out (funcall writer out) nil))
         (text (preview-buffer out)))
    (when truncated
      (fill text #\. :start (max 0 (- (length text) 3))))
    (coerce text 'simple-string)))

(defun format-inline-result (values-list &key (max-len 160))
  "Return a bounded single-line => preview and the original primary presentation object.
Show all returned values in order, distinguishing zero values from one NIL."
  (values (substitute #\Space #\Newline
                      (preview max-len
                               (lambda (out)
                                 (write-string "=> " out)
                                 (if values-list
                                     (loop for (value . rest) on values-list do
                                       (write value :stream out :pretty nil)
                                       (when rest (write-string ", " out)))
                                     (write-string "(no values)" out)))))
          (first values-list)))

(defun read-one-form (stream &optional positions)
  (let* ((*readtable* (copy-readtable nil)) (*read-eval* nil)
         (left-paren (get-macro-character #\()) (eof (gensym)))
    (when positions
      (set-macro-character #\(
        (lambda (s char)
          (let* ((offset (1- (file-position s))) (form (funcall left-paren s char)))
            (when (consp form) (setf (gethash form positions) offset))
            form))))
    (let ((form (read stream nil eof)))
      (when (eq form eof) (error "Expected a Lisp form."))
      (unless (eq eof (read stream nil eof)) (error "Expected exactly one Lisp form."))
      form)))

(defun requested-package (name)
  (or (lookup-package name) (error "Unknown Lisp package ~S." name)))

(defun condition-message (condition)
  (handler-case (preview 4096 (lambda (out) (princ condition out)))
    (error () (format nil "Condition of type ~S (reporter failed)." (type-of condition)))))

(defun report-debugger-entry (condition previous-hook)
  (declare (ignore previous-hook))
  (error "~A" (condition-message condition)))

(defun macroexpand-form-string (source &key package-name all-p)
  "Read one form with reader evaluation disabled. Expand once, or walk nested
forms with ALL-P. Return bounded printed output, changed-p and an error string.
Expansion invokes macro functions in the live image."
  (handler-case
      (let ((*package* (requested-package package-name))
            (sb-ext:*invoke-debugger-hook* #'report-debugger-entry))
        (with-input-from-string (in source)
          (let ((form (read-one-form in)))
            (multiple-value-bind (expansion changed)
                (if all-p
                    (let ((result (sb-cltl2:macroexpand-all form)))
                      (values result (not (equal result form))))
                    (macroexpand-1 form))
              (values (preview 4096 (lambda (out) (prin1 expansion out))) changed nil)))))
    (serious-condition (c) (values nil nil (condition-message c)))))

(defun compiler-form-offset (positions)
  ;; SBCL's condition does not expose its form. Isolate the internal context
  ;; lookup here and degrade to the submission's start if metadata is absent.
  (ignore-errors
    (let ((context (sb-c::find-error-context nil)))
      (when context (gethash (sb-c::compiler-error-context-original-form context) positions)))))

(defun compile-form-with-diagnostics (source &key package-name pathname (base-line 0))
  "Compile and execute one form in the live image. Return :OK-P, raw :VALUES,
a preview in :VALUE-STRING, :DIAGNOSTICS and captured :STDOUT. PATHNAME names
the buffer for the compiler. Diagnostics use zero-based buffer coordinates,
adding BASE-LINE to the submitted source's lines. Reader evaluation is disabled."
  (let ((positions (make-hash-table :test #'eq)) diagnostics results rendered ok
        (output (make-string-output-stream)) (start 0) (reading t) compiling)
    (with-input-from-string (in source)
      (labels ((record (condition severity)
                 (let ((offset (or (and compiling (compiler-form-offset positions))
                                   (and reading (file-position in)) start)))
                   (multiple-value-bind (line col) (line-column source offset)
                     (push (list :severity severity :message (condition-message condition)
                                 :line (+ base-line line) :col col)
                           diagnostics))))
               (observe (condition)
                 (record condition (typecase condition
                                     (sb-c:compiler-error :error)
                                     (style-warning :style-warning)
                                     (warning :warning)
                                     (t :note)))
                 (let ((restart (find-restart 'muffle-warning condition)))
                   (when restart (invoke-restart restart))))
               (evaluate (form)
                 ;; PROGN at top level installs definitions in order. In particular,
                 ;; a later sibling must compile with macros defined by earlier ones.
                 (setf start (or (gethash form positions) start))
                 (if (and (consp form) (eq (car form) 'progn))
                     (loop for (child . more) on (cdr form)
                           unless more return (evaluate child)
                           do (evaluate child)
                           finally (return nil))
                     (progn
                       (setf compiling t)
                       (let ((fn (with-compilation-unit
                                     (:override t :source-namestring (when pathname (namestring pathname)))
                                   (compile nil (list 'lambda nil form)))))
                         (setf compiling nil)
                         (when (find :error diagnostics :key (lambda (d) (getf d :severity)))
                           (return-from compile-form-with-diagnostics
                             (result)))
                         (funcall fn)))))
               (result ()
                 (list :ok-p ok :values results :value-string rendered
                       :diagnostics (nreverse diagnostics) :stdout (get-output-stream-string output))))
        (handler-case
            (let ((*standard-output* output) (*trace-output* output)
                  (*error-output* output) (*package* (requested-package package-name))
                  (sb-ext:*invoke-debugger-hook* #'report-debugger-entry))
              (handler-bind ((sb-c:compiler-error #'observe) (warning #'observe)
                             (sb-ext:compiler-note #'observe))
                (let ((form (read-one-form in positions)))
                  (setf reading nil start (or (gethash form positions)
                                              (nth-value 1 (next-token source 0)) 0)
                        results (multiple-value-list (evaluate form))
                        rendered (format-inline-result results)
                        ok t))))
          (serious-condition (c) (record c :error)))
        (result)))))
