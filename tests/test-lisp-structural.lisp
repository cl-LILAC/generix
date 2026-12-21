;;;; Standalone. No Generix image, HAL, or live editor is needed.
(load (merge-pathnames "../lisp/lisp-structural.lisp" *load-truename*))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.test-lisp-structural
  (:use #:cl #:generix.lisp-structural #:generix.test-helpers))
(in-package #:generix.test-lisp-structural)

(defun span-data (span)
  (list (paren-span-col span) (paren-span-kind span)
        (paren-span-depth span) (paren-span-matched-p span)))

(defun scan-checks ()
  (let* ((lines #("(real" "  \"escaped \\\"( and \\\\" "    )\" |two\\| ("
                  "    )| pre|(|post \\) ; ("
                  "  #| ( #| nested )" "  |# still ( |# (#\\( #\\) #\\\\ #\\; #\\Space))" ")("))
         (ends (aref lines 5))
         (inner (search "(#\\" ends))
         (outer-close (1- (length ends))))
    (multiple-value-bind (spans depths) (scan-paren-spans lines)
      (run-check "lexical state and depth cross physical lines"
        (equalp depths #(0 1 1 1 1 1 0)))
      (run-check "strings, comments, barred and escaped symbols have no delimiter spans"
        (loop for i from 1 to 4 always (null (aref spans i))))
      (run-check "character literals leave exactly the real nested and outer delimiters"
        (equal (mapcar #'span-data (aref spans 5))
               (list (list inner :open 1 t) (list (1- outer-close) :close 1 t)
                     (list outer-close :close 0 t))))
      (run-check "unmatched closes and opens remain visible at the buffer boundary"
        (equal (mapcar #'span-data (aref spans 6)) '((0 :close 0 nil) (1 :open 0 nil))))
      (run-check "range-relative indexing retains absolute coordinates and pair status"
        (multiple-value-bind (range d) (scan-paren-spans lines :start-line 5 :end-line 6)
          (and (equalp d #(1))
               (every (lambda (s) (= 5 (paren-span-line s))) (aref range 0))
               (equalp (aref range 0) (aref spans 5)))))
      (run-check "a range ending before the closing partner still reports a match"
        (paren-span-matched-p (first (aref (scan-paren-spans lines :end-line 1) 0))))
      (run-check "matching works in both directions across the buffer"
        (and (equal (multiple-value-list (find-matching-paren lines 0 0)) (list 5 outer-close))
             (equal (multiple-value-list (find-matching-paren lines 5 outer-close)) '(0 0))))
      (run-check "ordinary text, line ends and off-buffer positions have no partner"
        (and (null (find-matching-paren lines 0 1))
             (null (find-matching-paren lines 0 (length (aref lines 0))))
             (null (find-matching-paren lines 0 -1))
             (null (find-matching-paren lines -1 0))
             (null (find-matching-paren lines (length lines) 0))
             (null (find-matching-paren #() 0 0))))
      (run-check "no matches inside comment, string, character literal, or for stray close"
        (every #'null (list (find-matching-paren lines 2 4) (find-matching-paren lines 4 5)
                            (find-matching-paren lines 5 (+ inner 3))
                            (find-matching-paren lines 6 0))))))
  (dolist (raw '("\"unclosed ( )" "#| unclosed ()" "|unclosed ()"
                 "#\\( #\\) #\\\\ #\\\" #\\| #\\Newline" "escaped\\(name\\)" ";(()"))
    (run-check (format nil "lexical delimiter suppression in ~S" raw)
      (null (aref (scan-paren-spans (vector raw)) 0))))
  (run-check "scanning never evaluates read-time forms"
    (equal (mapcar #'paren-span-kind (aref (scan-paren-spans #("#.(error \"do not run me\")")) 0))
           '(:open :close)))
  (run-check "empty viewport within an incomplete buffer"
    (multiple-value-bind (rows depths) (scan-paren-spans #("(list" "x") :start-line 1 :end-line 1)
      (and (zerop (length rows)) (zerop (length depths)))))
  (run-check "balanced subexpressions inside incomplete outer forms still match"
    (equal (mapcar #'span-data (aref (scan-paren-spans #("(()")) 0))
           '((0 :open 0 nil) (1 :open 1 t) (2 :close 1 t))))
  (run-check "empty document has no spans or enclosing form"
    (and (zerop (length (scan-paren-spans #()))) (null (enclosing-defun-bounds #() 0 0)))))

(defun bounds-checks ()
  (let ((lines #(" 'outside  (defun f (x)" "    (list x \"()\")) ; done" "")))
    (run-check "top-level form beginning mid-line ends immediately after its closing delimiter"
      (equal (multiple-value-list (enclosing-defun-bounds lines 1 11)) '(0 11 1 18)))
    (run-check "innermost list at string content"
      (equal (multiple-value-list (enclosing-sexp-bounds lines 1 13)) '(1 4 1 17)))
    (run-check "exclusive multiline bounds extract the exact source"
      (string= (apply #'extract-form-text lines (multiple-value-list (enclosing-defun-bounds lines 0 17)))
               (format nil "(defun f (x)~%    (list x \"()\"))")))
    (run-check "bounds of a top-level quoted symbol include its reader prefix"
      (equal (multiple-value-list (enclosing-sexp-bounds lines 0 4)) '(0 1 0 9)))
    (run-check "right boundary and top-level trivia are outside the form"
      (and (null (enclosing-defun-bounds lines 1 18)) (null (enclosing-sexp-bounds lines 2 0))))
    (run-check "empty slice and virtual newline extraction"
      (and (string= "" (extract-form-text lines 1 4 1 4))
           (string= (string #\Newline) (extract-form-text lines 0 (length (aref lines 0)) 1 0)))))
  (run-check "incomplete top-level form has no extractable bounds"
    (null (enclosing-defun-bounds #("(defun f ()" "(list 42)") 1 7))))

(defun indent-checks ()
  (dolist (op '("defun" "defmacro" "defmethod" "defgeneric" "defclass" "defstruct" "defpackage"
                "lambda" "let" "let*" "flet" "labels" "macrolet" "multiple-value-bind"
                "destructuring-bind" "when" "unless" "with-open-file" "handler-case" "handler-bind"
                "unwind-protect" "progn" "block" "tagbody" "dolist" "dotimes" "eval-when"
                "define-command" "define-setting" "define-protocol" "cl:DEFUN" "ext::with-something"))
    (run-check (format nil "~A body indentation in an incomplete buffer" op)
      (= 4 (compute-lisp-indent (vector (format nil "  (~A header" op) "body") 1))))
  (dolist (case '((#("(foo a" "b)") 5) (#("(foo" "b)") 1)
                  (#("(let ((x 1)" "(y 2))") 6)
                  (#("(defun f (first second" "third)") 10)
                  (#("(lambda (a b" "c)") 9)
                  (#("#'(lambda (x)" "x)") 4)
                  (#("(call" "      first" "second)") 6)
                  (#("(labels ((sum (a b)" "(+ a b)))") 11)
                  (#("(cond ((plusp n) a)" "((minusp n) b))") 2)
                  (#("(cond" "  ((plusp n)" "body))") 4)
                  (#("(ecase value" "(:one 1))") 2)
                  (#("(case value" "(otherwise nil))") 2)
                  (#("(loop for x in xs" "collect x)") 6)
                  (#("(loop" "while x") 2)
                  (#("'(first second" "third)") 2)
                  (#("(:key value" ":another value)") 1)
                  (#("  (list a" ")") 2)
                  (#("(list \"multi" "    line\")") 4)
                  (#("(list |multi" "    symbol|)") 4)
                  (#("(list #| one" "   #| two |# |# 1)") 3)
                  (#("(when ok" "; comment") 2)))
    (destructuring-bind (lines expected) case
      (run-check (format nil "indentation of ~S" lines)
        (= expected (compute-lisp-indent lines (1- (length lines)))))))
  (let* ((lines (make-array 7 :adjustable t :fill-pointer 6
                            :initial-contents '("(defun f ()" "(let ((x 1)" "(y 2))"
                                                "(foo x" "y)))" "outside" "inactive capacity")))
         (saved (copy-seq lines)))
    (multiple-value-bind (out count) (indent-region-lines lines 1 5)
      (run-check "region reindent updates later anchors using earlier edits"
        (and (= count 4) (equalp out #("(defun f ()" "  (let ((x 1)" "        (y 2))"
                                       "    (foo x" "         y)))" "outside"))))
      (run-check "region preserves input, fill pointer, and untouched strings"
        (and (equalp lines saved) (= (fill-pointer lines) 6) (eq (aref out 5) (aref lines 5))))
      (run-check "already-indented region returns original vector and zero"
        (multiple-value-bind (again n) (indent-region-lines out 0 6) (and (eq out again) (zerop n)))))))

(defun movement-p (operation lines row col expected-row expected-col moved)
  (multiple-value-bind (out r c changed) (funcall operation lines row col)
    (and (eq out lines) (= r expected-row) (= c expected-col) (eql moved changed))))

(defun navigation-checks ()
  (let ((src #("(a '(b c) ; fake )" "  \"d(e)\" |f g|) tail")))
    (dolist (entry '((forward-sexp 0 0 1 15 t) (forward-sexp 0 2 0 9 t)
                     (backward-sexp 0 9 0 3 t) (backward-sexp 1 15 0 0 t)
                     (forward-sexp 0 9 1 8 t) (backward-sexp 1 13 1 9 t)
                     (backward-up-list 0 7 0 4 t) (backward-up-list 0 4 0 0 t)
                     (down-list 0 1 0 5 t) (down-list 0 0 0 1 t)
                     (forward-sexp 1 14 1 14 nil) (backward-up-list 0 0 0 0 nil)))
      (run-check (format nil "navigation ~S" entry)
        (apply #'movement-p (first entry) src (rest entry)))))
  (run-check "forward skips nested block comments and enters no synthetic list"
    (movement-p #'forward-sexp #(" #| #| ( |# ) |# #\\(") 0 0 0 20 t))
  (run-check "navigation treats function quote, backquote and unquote-splicing as prefixes"
    (let ((lines #("#'f `(a ,@b)")))
      (and (movement-p #'forward-sexp lines 0 0 0 3 t)
           (movement-p #'forward-sexp lines 0 3 0 12 t)
           (movement-p #'backward-sexp lines 0 11 0 8 t))))
  (run-check "backward from leading trivia is a no-op"
    (movement-p #'backward-sexp #("  x") 0 1 0 1 nil))
  (run-check "unterminated strings do not yield forward destinations"
    (movement-p #'forward-sexp #("\"pending") 0 2 0 2 nil)))

(defun edit-checks ()
  (dolist (case '((paredit-slurp-forward #("(a) b") 0 1 #("(a b)") 0 1)
                  (paredit-barf-forward #("(a b)") 0 1 #("(a) b") 0 1)
                  (paredit-wrap-round #("a '(b c)") 0 1 #("a ('(b c))") 0 3)
                  (paredit-raise-sexp #("(choose '(a b) c)") 0 8 #("'(a b)") 0 0)
                  (paredit-splice-sexp #("a(b)c") 0 2 #("a b c") 0 2)
                  (paredit-splice-sexp #("'(first second)") 0 3 #("'first second") 0 2)
                  (paredit-splice-sexp #("#(1 2)") 0 2 #("1 2") 0 0)
                  (paredit-splice-sexp #("a'()b") 0 2 #("a b") 0 1)
                  (paredit-splice-sexp #("a\\)(b)c") 0 4 #("a\\) b c") 0 4)
                  (paredit-splice-sexp #("' ; preserve this comment" "()") 1 0
                                       #(" ; preserve this comment" "") 1 0)
                  (paredit-splice-sexp #("a()c") 0 1 #("a c") 0 1)
                  (paredit-slurp-forward #("(a)b") 0 1 #("(a b)") 0 1)
                  (paredit-raise-sexp #("a(discard keep)c") 0 12 #("a keep c") 0 2)
                  (paredit-wrap-round #("  \"(" " )\"") 0 2 #("  (\"(" " )\")") 0 3)
                  (paredit-slurp-forward #("(a) ; keep )" "'(b c)" "outside") 0 1
                                        #("(a ; keep )" "'(b c))" "outside") 0 1)))
    (destructuring-bind (fn lines row col want want-row want-col) case
      (let ((before (map 'vector #'copy-seq lines)))
        (run-check (format nil "~A at ~D,~D on ~S" fn row col lines)
          (multiple-value-bind (out r c changed) (funcall fn lines row col)
            (and changed (equalp before lines) (not (eq lines out)) (equalp out want)
                 (= r want-row) (= c want-col)))))))
  (let ((lines #("(abc" "  (inner)" "  def)")))
    (run-check "multi-line wrap shares interior strings and yields a growable editor buffer"
      (multiple-value-bind (out row col changed) (paredit-wrap-round lines 0 0)
        (and changed (= row 0) (= col 1) (eq (aref lines 1) (aref out 1))
             (= (vector-push-extend "next" out) 3) (= 3 (length lines))))))
  (run-check "raising across lines drops only the unselected siblings and parents"
    (multiple-value-bind (out row col changed)
        (paredit-raise-sexp #("before (drop" "    (keep" "     me)" "    drop) after") 1 4)
      (and changed (= row 0) (= col 7) (equalp out #("before (keep" "     me) after")))))
  (dolist (case '((paredit-slurp-forward #("(a)") 0 1)
                  (paredit-barf-forward #("()") 0 1)
                  (paredit-slurp-forward #("(a) ) b") 0 1)
                  (paredit-slurp-forward #("(a) (unfinished") 0 1)
                  (paredit-splice-sexp #("(unfinished") 0 1)
                  (paredit-raise-sexp #("single") 0 2)
                  (paredit-wrap-round #("; nothing here") 0 0)
                  (paredit-wrap-round #() 0 0)))
    (destructuring-bind (fn lines row col) case
      (run-check (format nil "~A no-op on ~S preserves undo identity" fn lines)
        (movement-p fn lines row col row col nil))))
  (dolist (case '((paredit-slurp-forward paredit-barf-forward #("(a) ; comment" "'(b c)") 0 1)
                  (paredit-wrap-round paredit-splice-sexp #("before" " #\\( after") 1 1)
                  (paredit-wrap-round paredit-splice-sexp #("a |spaced name| b") 0 2)))
    (destructuring-bind (forward inverse lines row col) case
      (run-check (format nil "~A / ~A round trip with ~S" forward inverse lines)
        (multiple-value-bind (out r c edited) (funcall forward lines row col)
          (multiple-value-bind (restored rr cc undone) (funcall inverse out r c)
            (declare (ignore rr cc))
            (and edited undone (equalp lines restored))))))))

(defun metadata-checks ()
  (run-check "HUD entries have distinct chords and all four fields"
    (let* ((entries (structural-cheatsheet-entries))
           (chords (mapcar (lambda (e) (getf e :chord)) entries)))
      (and (eq entries *structural-command-cheatsheet*) (>= (length entries) 11)
           (= (length entries) (length (remove-duplicates chords :test #'equal)))
           (every (lambda (e) (and (keywordp (getf e :category))
                                   (every (lambda (key) (plusp (length (getf e key))))
                                          '(:chord :label :doc)))) entries))))
  (do-external-symbols (symbol :generix.lisp-structural)
    (run-check (format nil "public documentation for ~A" symbol)
      (let ((kind (cond ((fboundp symbol) 'function) ((boundp symbol) 'variable) (t 'type))))
        (plusp (length (documentation symbol kind)))))))

(with-checks ("Lisp structural editing")
  (scan-checks) (bounds-checks) (indent-checks) (navigation-checks) (edit-checks) (metadata-checks))
