;;;; Run with sbcl --noinform --non-interactive --load tests/test-lisp-intel.lisp.
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(load (merge-pathnames "../lisp/lisp-intel.lisp" *load-truename*))
(load (merge-pathnames "../lisp/package.lisp" *load-truename*))
(load (merge-pathnames "../lisp/protocol.lisp" *load-truename*))

(defpackage #:generix.intel-fixture
  (:use #:cl)
  (:local-nicknames (#:intel #:generix.lisp-intel))
  (:export #:sample #:twice #:sample-view #:describe-view #:widget #:*selection* #:visit))
(in-package #:generix.intel-fixture)

(defvar *selection* 20 "Current selection.")
;; λ marks a multibyte character before the definition under test.
(defun sample (n) "Add one to N." (1+ n))
(defmacro twice (n) "Double N." (list '+ n n))
(defclass sample-view () () (:documentation "A browser fixture."))
(defstruct widget "A structured browser fixture." name)
(defgeneric describe-view (view target) (:documentation "Describe a view."))
(defmethod describe-view ((view sample-view) (target (eql :source))) (list view target))
(generix.protocol:define-command visit () () "Visit the current selection." *selection*)
(defun caller (n) (sample n))
(defun read-selection () *selection*)
(defun set-selection (n) (setf *selection* n))
(defun bind-selection (n) (let ((*selection* n)) (read-selection)))
(defun |Mixed:Case| () nil)

(defpackage #:generix.intel-tests
  (:use #:cl #:generix.lisp-intel #:generix.test-helpers))
(in-package #:generix.intel-tests)

(defvar *fixture* "GENERIX.INTEL-FIXTURE")
(defun hint (source &optional (col (length source)))
  (arglist-hint (vector source) 0 col :package-name *fixture*))
(defun line-from (row)
  (with-open-file (in (getf row :pathname))
    (loop repeat (getf row :line) do (read-line in))
    (read-line in)))
(defun has-reference (rows caller kind)
  (some (lambda (entry) (and (eq caller (getf entry :caller))
                             (eq kind (getf entry :kind))
                             (probe-file (getf entry :pathname))
                             (integerp (getf entry :line))))
        rows))
(defun diagnostic (result severity)
  (find severity (getf result :diagnostics) :key (lambda (row) (getf row :severity))))

(with-checks ("Workbench in-process Lisp intelligence")
  (run-check "Symbol spelling, home package and half-open cursor bounds"
    (equal (multiple-value-list (symbol-at-point #("  (sample 1)") 0 6 :package-name *fixture*))
           '(generix.intel-fixture:sample "SAMPLE" "GENERIX.INTEL-FIXTURE" 3 9)))
  (run-check "Respect qualification, escaping and external visibility"
    (and (eq (symbol-at-point #("cl:car") 0 6) 'car)
         (eq (symbol-at-point #("generix.intel-fixture::|Mixed:Case|") 0 10)
             'generix.intel-fixture::|Mixed:Case|)
         (null (symbol-at-point #("generix.intel-fixture:caller") 0 9))))
  (run-check "Package-local nicknames are resolved in the editing buffer's package"
    (eq (symbol-at-point #("intel:arglist-hint") 0 8 :package-name *fixture*) 'arglist-hint))
  (run-check "Unrecognized editor tokens never intern symbols"
    (let ((text "no-such-intel-token"))
      (and (equal (subseq (multiple-value-list
                           (symbol-at-point (vector text) 0 3 :package-name *fixture*)) 0 2)
                  '(nil "NO-SUCH-INTEL-TOKEN"))
           (null (hint "(no-such-intel-token "))
           (null (find-symbol-definitions text :package-name *fixture*))
           (null (find-symbol (string-upcase text) *fixture*)))))
  (run-check "Strings, line and nested block comments yield no symbol; invalid positions are quiet"
    (and (null (symbol-at-point #("\"car\"") 0 3))
         (null (symbol-at-point #(";car") 0 3))
         (null (symbol-at-point #("#| #| |# car |#") 0 11))
         (null (symbol-at-point #("x") 1 0))))
  (run-check "Nested call reports operator, name and argument index"
    (equal (multiple-value-list
            (enclosing-call-at-point #("(list 0" "  (sample 123") 1 12 :package-name *fixture*))
           '(generix.intel-fixture:sample "SAMPLE" 0)))
  (run-check "Resume enclosing call after nested forms, a string and a quoted list"
    (= 4 (getf (hint "(list (sample 0) \"(hi)\" '(a b) #\\) ") :arg-index)))
  (run-check "Quoted lists, vectors and comments never supply a bogus operator"
    (every (lambda (source) (eq 'list (getf (hint source) :symbol)))
           '("(list '(car " "(list #(car " "(list #| (car ")))
  (run-check "Unquote and function quotation expose nested executable calls"
    (every (lambda (s) (eq 'generix.intel-fixture:sample (getf (hint s) :symbol)))
           '("(list `(data ,(sample " "(mapcar #'(lambda (x) (sample ")))
  (run-check "Nested function hint includes lambda list, exact documentation and active argument"
    (let ((h (hint "(list (sample ")))
      (and (eq :function (getf h :kind)) (eq 'generix.intel-fixture:sample (getf h :symbol))
           (equal (getf h :arglist) '(generix.intel-fixture::n))
           (zerop (getf h :arg-index)) (string= (getf h :docstring) "Add one to N."))))
  (run-check "Macros, special operators and generic functions have hints"
    (equal (mapcar (lambda (s) (getf (hint s) :kind)) '("(twice " "(if " "(describe-view "))
           '(:macro :special-operator :generic)))
  (run-check "M-. resolves an actual loaded definition to its exact source form"
    (let ((row (first (find-symbol-definitions "sample" :package-name *fixture*))))
      (and (eq :function (getf row :kind)) (eq 'generix.intel-fixture:sample (getf row :name))
           (integerp (getf row :offset)) (listp (getf row :form-path))
           (zerop (getf row :col)) (search "(defun sample " (line-from row)))))
  (run-check "M-, history is LIFO, local to its owner and clearable"
    (let ((a (make-jump-stack)) (b (make-jump-stack)) (location (list :line 4 :col 3)))
      (push-jump-location a location)
      (push-jump-location a :second)
      (and (= 2 (jump-stack-depth a)) (zerop (jump-stack-depth b))
           (eq :second (pop-jump-location a)) (eq location (pop-jump-location a))
           (progn (push-jump-location a :third) (clear-jump-stack a) (null (pop-jump-location a))))))
  (run-check "who-calls identifies loaded caller with a file and line"
    (has-reference (xref-callers 'generix.intel-fixture:sample) 'generix.intel-fixture::caller :calls))
  (run-check "Variable xrefs distinguish reads, writes and bindings"
    (let ((rows (xref-references 'generix.intel-fixture:*selection*)))
      (and (has-reference rows 'generix.intel-fixture::read-selection :references)
           (has-reference rows 'generix.intel-fixture::set-selection :sets)
           (has-reference rows 'generix.intel-fixture::bind-selection :binds))))
  (run-check "One-step expansion uses requested package"
    (equal (multiple-value-list (macroexpand-form-string "(twice 5)" :package-name *fixture*))
           '("(+ 5 5)" t nil)))
  (run-check "Full expansion walks nested macros; one step leaves ordinary outer call alone"
    (let ((source "(list (twice 5))"))
      (and (null (nth-value 1 (macroexpand-form-string source :package-name *fixture*)))
           (multiple-value-bind (s changed err)
               (macroexpand-form-string source :package-name *fixture* :all-p t)
             (and changed (not err) (equal (read-from-string s) '(list (+ 5 5))))))))
  (run-check "Reader evaluation, extra forms, malformed input and missing packages yield errors"
    (and (every (lambda (s) (stringp (nth-value 2 (macroexpand-form-string s))))
                '("#.(setf generix.intel-fixture:*selection* 999)" "(" "nil nil"))
         (= 20 generix.intel-fixture:*selection*)
         (stringp (nth-value 2 (macroexpand-form-string "nil" :package-name "NO-SUCH-INTEL-PACKAGE")))))
  (run-check "Large macroexpansion preview is bounded"
    (= 4096 (length (macroexpand-form-string (prin1-to-string (make-string 9000 :initial-element #\a))))))
  (run-check "System Browser lists sorted package names and supports a prefix"
    (let ((names (list-generix-packages)))
      (and (member *fixture* names :test #'equal) (equal names (sort (copy-list names) #'string<))
           (equal '("GENERIX.INTEL-FIXTURE") (list-generix-packages :prefix "generix.intel-fi")))))
  (run-check "All seven domain kinds, arglists and docs come from live definitions"
    (let ((rows (list-package-symbols *fixture* :exported-only t)))
      (and (equal (mapcar (lambda (r) (getf r :kind)) rows)
                  '(:variable :generic :function :class :macro :command :struct))
           (every (lambda (r) (and (getf r :exported-p) (stringp (getf r :docstring)))) rows)
           (equal '(generix.intel-fixture::n) (getf (third rows) :arglist)))))
  (run-check "Symbol browser filters combine and private entries retain their status"
    (let ((rows (list-package-symbols *fixture* :kind :function :filter "CallER")))
      (and (= 1 (length rows)) (eq 'generix.intel-fixture::caller (getf (car rows) :symbol))
           (not (getf (car rows) :exported-p)) (null (list-package-symbols "NO-SUCH-INTEL-PACKAGE")))))
  (run-check "Method browser returns generic, specializers, qualifiers and exact definition line"
    (let ((row (first (list-class-methods "generix.intel-fixture:sample-view"))))
      (and (eq 'generix.intel-fixture:describe-view (getf row :generic)) (null (getf row :qualifiers))
           (equal '(generix.intel-fixture:sample-view (eql :source)) (getf row :specializers))
           (search "(defmethod describe-view " (line-from row)))))
  (run-check "Compile/eval captures all values and standard output"
    (let ((result (compile-form-with-diagnostics "(progn (princ \"ok\") (values (sample 5) nil))"
                                                :package-name *fixture* :pathname #p"buffer.lisp")))
      (and (getf result :ok-p) (equal '(6 nil) (getf result :values))
           (equal "=> 6, NIL" (getf result :value-string)) (equal "ok" (getf result :stdout)))))
  (run-check "Top-level PROGN makes a new macro available to its following form"
    (let ((result (compile-form-with-diagnostics
                   "(progn (defmacro plus-three (v) (list '+ v 3)) (plus-three 9))"
                   :package-name *fixture*)))
      (and (getf result :ok-p) (equal '(12) (getf result :values)))))
  (run-check "An explicit debugger entry becomes a diagnostic in-process"
    (let ((row (diagnostic (compile-form-with-diagnostics "(break \"pause\")") :error)))
      (and row (search "pause" (getf row :message)))))
  (run-check "Compile-time type warning identifies nested offending form in buffer coordinates"
    (let* ((result (compile-form-with-diagnostics (format nil "(progn~%   (car 42))") :base-line 40))
           (d (diagnostic result :warning)))
      (and d (= 41 (getf d :line)) (= 3 (getf d :col)) (plusp (length (getf d :message))))))
  (run-check "Compiler optimization notes carry source coordinates"
    (let* ((result (compile-form-with-diagnostics (format nil "(list~%  (car 42))") :base-line 4))
           (note (diagnostic result :note)))
      ;; LIST is unreachable because its argument always fails.
      (and note (= 4 (getf note :line)) (= 0 (getf note :col)))))
  (run-check "Invalid special form yields a structured compiler error without execution"
    (let* ((result (compile-form-with-diagnostics (format nil "~% (if 1 2 3 4)") :base-line 7))
           (d (diagnostic result :error)))
      (and (not (getf result :ok-p)) d (= 8 (getf d :line)) (= 1 (getf d :col)))))
  (run-check "A style warning is separate from failure"
    (let ((result (compile-form-with-diagnostics "(let ((unused 42)) :done)")))
      (and (getf result :ok-p) (diagnostic result :style-warning))))
  (run-check "Evaluation errors preserve stdout and reader errors preserve line numbers"
    (let ((bad (compile-form-with-diagnostics "(progn (princ 17) (error \"broken\"))"))
          (reader (compile-form-with-diagnostics (format nil "~%(") :base-line 10)))
      (and (not (getf bad :ok-p)) (equal "17" (getf bad :stdout))
           (equal "broken" (getf (diagnostic bad :error) :message))
           (= 11 (getf (diagnostic reader :error) :line)))))
  (run-check "Evaluation disables reader eval even when enclosing Lisp permits it"
    (let ((result (compile-form-with-diagnostics "#.(setf generix.intel-fixture:*selection* 999)")))
      (and (diagnostic result :error) (= 20 generix.intel-fixture:*selection*))))
  (run-check "Inline results retain object identity, bound text and distinguish no values"
    (let ((obj (list (make-string 1200 :initial-element #\a))))
      (multiple-value-bind (text primary) (format-inline-result (list obj) :max-len 24)
        (and (= 24 (length text)) (eq primary obj) (search "..." text)
             (not (equal (format-inline-result nil) (format-inline-result '(nil))))))))
  (run-check "Each exported API symbol documents its function or type"
    (loop for sym being the external-symbols of :generix.lisp-intel
          always (stringp (if (fboundp sym) (documentation sym 'function) (documentation sym 'type))))))
