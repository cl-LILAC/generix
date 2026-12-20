;;;; Tests for lisp/syntax-engine.lisp: language detection, the Lisp scanners
;;;; (highlighting, outline, folds), the line cache and the optional
;;;; tree-sitter shim.
;;;;
;;;;   sbcl --noinform --non-interactive --load tests/test-syntax-engine.lisp
;;;;
;;;; The engine is compiled and loaded on its own: it needs nothing else of
;;;; Generix. The tree-sitter checks run when build/libgenerix_ts.so exists,
;;;; and the checks that need a grammar run when a JSON grammar is installed
;;;; (see GENERIX_TS_GRAMMAR_DIR). What was skipped is printed as a [NOTE].
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.syntax-engine-tests
  (:use #:cl #:generix.test-helpers))
(in-package #:generix.syntax-engine-tests)

(defparameter *root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :version nil
                                                  :defaults *load-truename*))))

(defvar *compilation* nil "What COMPILE-FILE said about the engine: (warnings-p failure-p text).")

;;; Compile the engine into a private directory, so that a warning is seen
;;; here and no fasl is left in the source tree.
(with-temp-dir (directory "syntax-engine-")
  (let* ((output (make-string-output-stream))
         (fasl (merge-pathnames "syntax-engine.fasl" directory)))
    (multiple-value-bind (truename warnings failure)
        (let ((*error-output* output) (*standard-output* output))
          (compile-file (merge-pathnames "lisp/syntax-engine.lisp" *root*) :output-file fasl))
      (setf *compilation* (list warnings failure (get-output-stream-string output)))
      (unless truename
        (format t "~A~%" (third *compilation*))
        (error "lisp/syntax-engine.lisp did not compile."))
      (load truename))))

(use-package '#:generix.syntax)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun doc (&rest lines)
  (coerce lines 'simple-vector))

(defun pure (language)
  (make-syntax-engine language :backend :pure))

(defun kind-of (engine lines index text &optional (occurrence 1))
  "The kind of the span that covers the OCCURRENCE-th TEXT on line INDEX:
:PLAIN when none does, :MIXED when the text lies in more than one span."
  (let* ((line (aref lines index))
         (start (let ((from 0) (found nil))
                  (dotimes (n occurrence found)
                    (setf found (search text line :start2 from))
                    (unless found
                      (error "~S is not on line ~D (~S)." text index line))
                    (setf from (1+ found)))))
         (end (+ start (length text)))
         (covering (remove-if-not (lambda (span) (and (< (first span) end) (> (second span) start)))
                                  (syntax-highlight-line engine lines index :fill t))))
    (if (= (length covering) 1) (third (first covering)) :mixed)))

(defun expect-kinds (engine lines index &rest texts-and-kinds)
  "True when every TEXT on line INDEX has its KIND. Signals an error that
names the first one that does not."
  (loop for (text kind) on texts-and-kinds by #'cddr
        do (let ((got (kind-of engine lines index text)))
             (unless (eq got kind)
               (error "~S on line ~D is ~S, not ~S." text index got kind))))
  t)

(defun expect-line (language line &rest texts-and-kinds)
  "EXPECT-KINDS for a document of one line."
  (apply #'expect-kinds (pure language) (doc line) 0 texts-and-kinds))

(defun well-formed-p (spans length)
  "True when SPANS are ordered, apart, inside the line and of known kinds."
  (let ((position 0))
    (dolist (span spans t)
      (destructuring-bind (start end kind) span
        (unless (and (integerp start) (integerp end) (<= position start) (< start end)
                     (<= end length) (token-kind-p kind) (not (eq kind :plain)))
          (error "Bad span ~S after column ~D in a line of ~D." span position length))
        (setf position end)))))

(defun read-lines (path)
  (with-open-file (stream path :external-format :utf-8)
    (coerce (loop for line = (read-line stream nil)
                  while line collect line)
            'simple-vector)))

(defun repository-lines (relative)
  (read-lines (merge-pathnames relative *root*)))

(defun all-spans (engine lines)
  (loop for index from 0 below (length lines)
        collect (syntax-highlight-line engine lines index)))

(defun outline-names (engine lines &optional kind)
  (loop for entry in (syntax-document-outline engine lines)
        when (or (null kind) (eq (getf entry :kind) kind))
          collect (getf entry :name)))

(defun outline-entry (engine lines name)
  (find name (syntax-document-outline engine lines)
        :key (lambda (entry) (getf entry :name)) :test #'string=))

(defun folds-well-formed-p (folds count)
  (let ((previous -1))
    (dolist (fold folds t)
      (destructuring-bind (start . end) fold
        (unless (and (< previous start) (< start end) (< end count))
          (error "Bad fold ~S after a fold starting on line ~D, in ~D lines."
                 fold previous count))
        (setf previous start)))))

(defun folds-nested-p (folds)
  "True when no two folds cross: each pair is apart or one holds the other."
  (loop for (a . rest) on folds
        always (loop for b in rest
                     never (and (< (car a) (car b)) (< (car b) (cdr a)) (< (cdr a) (cdr b))))))

;;; ---------------------------------------------------------------------------
;;; The interface
;;; ---------------------------------------------------------------------------

(defun undocumented-exports ()
  "Every exported symbol with a binding that has no docstring, and every
exported symbol with no binding at all."
  (let ((missing '()))
    (do-external-symbols (symbol '#:generix.syntax)
      (let ((bindings (append (and (fboundp symbol) '(function))
                              (and (boundp symbol) '(variable))
                              (and (find-class symbol nil) '(type)))))
        (when (null bindings)
          (push (list symbol :unbound) missing))
        (dolist (binding bindings)
          (let ((text (documentation symbol binding)))
            (unless (and (stringp text) (> (length text) 20))
              (push (list symbol binding) missing))))))
    missing))

(defun interface-tests ()
  (run-check "The engine compiles on its own without a warning"
    (or (and (null (first *compilation*)) (null (second *compilation*)))
        (error "~A" (third *compilation*))))
  (run-check "Every exported symbol of GENERIX.SYNTAX has a docstring"
    (let ((missing (undocumented-exports)))
      (or (null missing) (error "Undocumented: ~S" missing))))
  (run-check "The package exports the whole interface"
    (let ((exported (let ((names '()))
                      (do-external-symbols (symbol '#:generix.syntax names)
                        (push (symbol-name symbol) names)))))
      (and (>= (length exported) 24)
           (every (lambda (name) (member name exported :test #'string=))
                  '("DETECT-LANGUAGE" "MAKE-SYNTAX-ENGINE" "SYNTAX-HIGHLIGHT-LINE"
                    "SYNTAX-HIGHLIGHT-RANGE" "SYNTAX-DOCUMENT-OUTLINE" "SYNTAX-FOLD-RANGES"
                    "LOAD-TREESITTER-LIBRARY")))))
  (run-check "The token kinds are the sixteen standard ones"
    (and (equal *token-kinds*
                '(:keyword :function :type :string :comment :number :constant :operator
                  :punctuation :heading :bold :link :checkbox-open :checkbox-done :directive
                  :plain))
         (every #'token-kind-p *token-kinds*)
         (not (token-kind-p :italic))
         (not (token-kind-p "keyword"))))
  (run-check "An engine reports its language and backend"
    (let ((engine (pure :c)))
      (and (syntax-engine-p engine)
           (not (syntax-engine-p "c"))
           (eq (syntax-engine-language engine) :c)
           (eq (syntax-engine-backend engine) :pure)
           (eq (syntax-engine-language (make-syntax-engine :cobol)) :plain)
           (search "C" (prin1-to-string engine))))))

(defun detection-tests ()
  (run-check "File types give the language"
    (loop for (name language) in '(("foo.lisp" :lisp) ("generix.asd" :lisp) ("init.el" :lisp)
                                   ("main.c" :c) ("api.h" :c) ("widget.cpp" :c) ("x.HPP" :c)
                                   ("README.md" :markdown) ("notes.markdown" :markdown)
                                   ("run.sh" :shell) ("setup.bash" :shell) ("x.zsh" :shell)
                                   ("Cargo.toml" :toml) ("package.json" :json)
                                   ("tsconfig.jsonc" :json) ("notes.txt" :plain)
                                   ("Makefile" :plain) ("archive.tar.gz" :plain))
          always (or (eq (detect-language name) language)
                     (error "~S is ~S, not ~S." name (detect-language name) language))))
  (run-check "Pathnames, directories, buffer names and backups are understood"
    (and (eq (detect-language #p"/home/user/src/hal_mock.c") :c)
         (eq (detect-language "/tmp/with.dots/notes.md") :markdown)
         (eq (detect-language "main.c<2>") :c)
         (eq (detect-language "editor.lisp~") :lisp)
         (eq (detect-language "*scratch*") :plain)
         (eq (detect-language "weird [name") :plain)
         (eq (detect-language "") :plain)
         (eq (detect-language nil) :plain)))
  (run-check "Well-known file names give the language"
    (and (eq (detect-language ".bashrc") :shell)
         (eq (detect-language "/home/user/.zshrc") :shell)
         (eq (detect-language "PKGBUILD") :shell)
         (eq (detect-language ".sbclrc") :lisp)
         (eq (detect-language "Cargo.lock") :toml)))
  (run-check "A script line gives the language of a file without a type"
    (and (eq (detect-language "run" "#!/bin/sh") :shell)
         (eq (detect-language "run" "#!/usr/bin/env bash") :shell)
         (eq (detect-language "run" "#! /usr/bin/env -S zsh -f") :shell)
         (eq (detect-language nil "#!/usr/bin/sbcl --script") :lisp)
         (eq (detect-language "run" "#!/usr/bin/env python3") :plain)
         (eq (detect-language "run" "#!") :plain)))
  (run-check "An Emacs mode line gives the language"
    (and (eq (detect-language "x" ";;; -*- Mode: Lisp; Syntax: Common-Lisp -*-") :lisp)
         (eq (detect-language "x" "/* -*- c -*- */") :c)
         (eq (detect-language "x" "# -*- mode: sh -*-") :shell)
         (eq (detect-language "x" "# -*- coding: utf-8 -*-") :plain)))
  (run-check "The file type wins over the first line"
    (and (eq (detect-language "tool.c" "#!/bin/sh") :c)
         (eq (detect-language "notes.txt" "plain words") :plain))))

;;; ---------------------------------------------------------------------------
;;; Lisp
;;; ---------------------------------------------------------------------------

(defparameter *lisp-document*
  (doc "(defun foo (x &optional (y 2)) ; add"                              ; 0
       "  \"doc"                                                          ; 1
       "string\" #| block"                                                ; 2
       "still |# (let ((z #\\( )) (+ x y -1.5e3 #xFF :key 'sym +const+ nil)))" ; 3
       "(defmethod (setf bar) :after (v (o thing))"                       ; 4
       "  #+sbcl (when v t))"                                             ; 5
       "(defstruct (point (:conc-name pt-)) x y)"                         ; 6
       "(defclass shape () ())"                                           ; 7
       "(defvar *x* 1/2)"                                                 ; 8
       "(eval-when (:compile-toplevel)"                                   ; 9
       "  (defmacro with-it (&body b) `(progn ,@b)))"                     ; 10
       "(defpackage #:my.pkg (:use #:cl))"                                ; 11
       "#| one #| two |# still one"                                       ; 12
       "(defun hidden ()) |# (defgeneric shown (x))"))                    ; 13

(defun lisp-tests ()
  (let ((engine (pure :lisp)) (lines *lisp-document*))
    (run-check "Lisp: a defining form, its name, lambda-list words and a comment"
      (and (equal (syntax-highlight-line engine lines 0)
                  '((0 1 :punctuation) (1 6 :keyword) (7 10 :function) (11 12 :punctuation)
                    (14 23 :keyword) (24 25 :punctuation) (27 28 :number)
                    (28 30 :punctuation) (31 36 :comment)))
           (expect-kinds engine lines 0 "x" :plain)))
    (run-check "Lisp: a string runs across lines"
      (and (equal (syntax-highlight-line engine lines 1) '((2 6 :string)))
           (expect-kinds engine lines 2 "string\"" :string)))
    (run-check "Lisp: a block comment runs across lines and ends in the middle of one"
      (expect-kinds engine lines 2 "#| block" :comment)
      (expect-kinds engine lines 3 "still |#" :comment "let" :keyword))
    (run-check "Lisp: a character that is a parenthesis does not open a list"
      (expect-kinds engine lines 3 "#\\(" :string)
      (equal (syntax-fold-ranges engine (doc "(list #\\( #\\\")" "(a" " b)")) '((1 . 2))))
    (run-check "Lisp: numbers, keywords, quotes and constants"
      (expect-kinds engine lines 3 "-1.5e3" :number "#xFF" :number ":key" :constant
                    "'" :operator "sym" :plain "+const+" :constant "nil" :constant
                    "x" :plain)
      (expect-kinds engine lines 8 "1/2" :number)
      (expect-line :lisp "(list 12 -7 +3 1. .5 1e10 2/3 1+ - + e5 1.5d0 #b101 #36rZZ)"
                   "12" :number "-7" :number "+3" :number "1." :number ".5" :number
                   "1e10" :number "2/3" :number "1+" :plain "e5" :plain "1.5d0" :number
                   "#b101" :number "#36rZZ" :number))
    (run-check "Lisp: special forms count only at the head of a list"
      (expect-line :lisp "(let ((if 3) (when 4)) (if if when))" "let" :keyword)
      (equal (remove :punctuation
                     (syntax-highlight-line (pure :lisp) (doc "(when (unless a) loop)") 0)
                     :key #'third)
             '((1 5 :keyword) (7 13 :keyword))))
    (run-check "Lisp: the kinds of defined names"
      (expect-kinds engine lines 4 "defmethod" :keyword "bar" :function ":after" :constant)
      (expect-kinds engine lines 6 "defstruct" :keyword "point" :type ":conc-name" :constant)
      (expect-kinds engine lines 7 "shape" :type)
      (expect-kinds engine lines 8 "*x*" :constant)
      (expect-kinds engine lines 10 "with-it" :function "&body" :keyword "`" :operator
                    ",@" :operator "progn" :keyword)
      (expect-kinds engine lines 11 "#:my.pkg" :type "#:cl" :constant))
    (run-check "Lisp: read-time conditionals are directives"
      (expect-kinds engine lines 5 "#+sbcl" :directive "when" :keyword "t" :constant))
    (run-check "Lisp: block comments nest"
      (expect-kinds engine lines 12 "#| one #| two |# still one" :comment)
      (expect-kinds engine lines 13 "(defun hidden ()) |#" :comment "defgeneric" :keyword
                    "shown" :function))
    (run-check "Lisp: package prefixes, user macros and words that only look like definers"
      (expect-line :lisp "(cl:defun pkg::thing ())" "cl:defun" :keyword "pkg::thing" :function)
      (expect-line :lisp "(with-my-lock (l) (default-value x) (define-thing zed))"
                   "with-my-lock" :keyword "default-value" :plain "define-thing" :keyword
                   "zed" :function)
      (expect-line :lisp "(default x) (deftest t1 ())" "default" :plain "deftest" :keyword
                   "t1" :function))
    (run-check "Lisp: the outline lists definitions with kind, place and depth"
      (equal (syntax-document-outline engine lines)
             '((:name "foo" :kind :defun :line 0 :col 7 :depth 0)
               (:name "(setf bar)" :kind :defmethod :line 4 :col 17 :depth 0)
               (:name "point" :kind :defstruct :line 6 :col 12 :depth 0)
               (:name "shape" :kind :defclass :line 7 :col 10 :depth 0)
               (:name "*x*" :kind :defvar :line 8 :col 8 :depth 0)
               (:name "with-it" :kind :defmacro :line 10 :col 12 :depth 1)
               (:name "my.pkg" :kind :defpackage :line 11 :col 14 :depth 0)
               (:name "shown" :kind :defgeneric :line 13 :col 33 :depth 0))))
    (run-check "Lisp: definitions in strings, comments and macro templates are not outlined"
      (equal (outline-names (pure :lisp)
                            (doc "\"(defun in-string ())\"" "; (defun in-comment ())"
                                 "`(defun ,name ())" "(defpackage \"STR\")"
                                 "(define-condition oops (error) ())" "(defthing custom)"))
             '("STR" "oops" "custom"))
      (equal (mapcar (lambda (entry) (getf entry :kind))
                     (syntax-document-outline (pure :lisp)
                                              (doc "(define-condition oops (error) ())"
                                                   "(defthing custom)")))
             '(:define-condition :definition)))
    (run-check "Lisp: top-level forms, nested definitions and block comments fold"
      (equal (syntax-fold-ranges engine lines) '((0 . 3) (4 . 5) (9 . 10) (12 . 13)))
      (equal (syntax-fold-ranges (pure :lisp)
                                 (doc "(progn" " (defun a ()" "   1)" " (list 1" "  2))" "#|" "x" "|#"))
             '((0 . 4) (1 . 2) (5 . 7))))
    (run-check "Lisp: shader DSL definers, control forms, vector types and builtins highlight"
      (and (expect-line :lisp "(define-shader :demo (:kind :effect) (let ((c (vec4 1.0 0.0 0.0 1.0))) (while (< i 4) (break)) (mix c (texel-fetch u-tex p 0) (smoothstep 0.0 1.0 x))))"
                        "define-shader" :keyword
                        "vec4" :type
                        "while" :keyword
                        "break" :keyword
                        "mix" :function
                        "texel-fetch" :function
                        "smoothstep" :function)
           (equal (mapcar (lambda (e) (list (getf e :name) (getf e :kind)))
                          (syntax-document-outline
                           (pure :lisp)
                           (doc "(define-shader :plasma () (vec4 1.0))"
                                "(define-shader-fn hash21 ((p :vec2)) :float 0.5)"
                                "(define-shader-macro rot2 (a) `(mat2 ,a))")))
                  '((":plasma" :define-shader)
                    ("hash21" :define-shader-fn)
                    ("rot2" :define-shader-macro)))
           (eq (detect-language "shader.frag") :c)
           (eq (detect-language "pass.glsl") :c)
           (expect-line :c "precision highp float; uniform vec4 u_base; uniform sampler2D u_tex;"
                        "precision" :keyword "highp" :keyword "uniform" :keyword
                        "vec4" :type "sampler2D" :type)))))

;;; ---------------------------------------------------------------------------
;;; C
;;; ---------------------------------------------------------------------------

(defparameter *c-document*
  (doc "#include <stdio.h>"                                        ; 0
       "#include \"x.h\""                                          ; 1
       "#define MAX(a, b) ((a) > (b) ? (a) : (b)) \\"              ; 2
       "   /* cont */"                                             ; 3
       "#define LIMIT 0x1Fu"                                       ; 4
       "/* block"                                                  ; 5
       "   comment */ static const uint32_t table[] = {1, 2, 3};"  ; 6
       "typedef struct point {"                                    ; 7
       "  int x; size_t y;"                                        ; 8
       "} point_t;"                                                ; 9
       "typedef void (*handler_t)(int sig);"                       ; 10
       "enum color { RED, GREEN = 2 };"                            ; 11
       "static int add(int a, int b)"                              ; 12
       "{"                                                         ; 13
       "  char c = 'x'; const char *s = \"a\\\"b\"; // tail"       ; 14
       "  if (a > 1.5e-3f) { return printf(\"%d\\n\", a + b); }"   ; 15
       "  return NULL == s ? 0 : MAX(a, b);"                       ; 16
       "}"                                                         ; 17
       "int proto(void);"                                          ; 18
       "#ifdef FOO"                                                ; 19
       "void Foo::bar(int x) const {"                              ; 20
       "}"                                                         ; 21
       "#endif"))                                                  ; 22

(defun c-tests ()
  (let ((engine (pure :c)) (lines *c-document*))
    (run-check "C: directives and both kinds of include file"
      (and (equal (syntax-highlight-line engine lines 0) '((0 8 :directive) (9 18 :string)))
           (equal (syntax-highlight-line engine lines 1) '((0 8 :directive) (9 14 :string)))
           (expect-kinds engine lines 2 "#define" :directive "MAX" :function "?" :operator)
           (expect-kinds engine lines 4 "#define" :directive "LIMIT" :constant "0x1Fu" :number)
           (expect-kinds engine lines 19 "#ifdef" :directive)
           (expect-line :c "  #  pragma once" "#  pragma" :directive)
           (expect-line :c "#error don't panic" "don't panic" :string)))
    (run-check "C: a block comment runs across lines and code follows it"
      (expect-kinds engine lines 5 "/* block" :comment)
      (expect-kinds engine lines 6 "comment */" :comment "static" :keyword "const" :keyword
                    "uint32_t" :type "table" :plain "=" :operator "1" :number "{" :punctuation))
    (run-check "C: keywords, built-in types and the _t types"
      (expect-kinds engine lines 7 "typedef" :keyword "struct" :keyword "point" :type)
      (expect-kinds engine lines 8 "int" :type "size_t" :type "x" :plain)
      (expect-kinds engine lines 9 "point_t" :type)
      (expect-kinds engine lines 10 "void" :type "handler_t" :type "int" :type "sig" :plain)
      (expect-line :c "unsigned long long n; bool ok; ssize_t r; FILE *f; uint8_t b;"
                   "unsigned" :type "long" :type "bool" :type "ssize_t" :type "FILE" :type
                   "uint8_t" :type))
    (run-check "C: C++ keywords"
      (expect-line :c "template <typename T> class Box : public Base { virtual ~Box() noexcept; };"
                   "template" :keyword "typename" :keyword "T" :type "class" :keyword
                   "Box" :type "public" :keyword "virtual" :keyword "noexcept" :keyword)
      (expect-line :c "constexpr auto x = nullptr; co_return static_cast<int>(y);"
                   "constexpr" :keyword "auto" :keyword "nullptr" :constant
                   "co_return" :keyword "static_cast" :keyword))
    (run-check "C: string and character literals with escapes, and a line comment"
      (expect-kinds engine lines 14 "char" :type "'x'" :string "\"a\\\"b\"" :string
                    "// tail" :comment "=" :operator)
      (expect-line :c "char q = '\\''; char *t = \"// not a comment\"; /* c */ int z;"
                   "'\\''" :string "\"// not a comment\"" :string "/* c */" :comment
                   "z" :plain)
      (expect-line :c "wchar_t *w = L\"wide\"; char8_t *u = u8\"utf\";"
                   "L\"wide\"" :string "u8\"utf\"" :string))
    (run-check "C: numbers"
      (expect-kinds engine lines 15 "1.5e-3f" :number "if" :keyword "return" :keyword
                    "printf" :function "\"%d\\n\"" :string)
      (expect-line :c "x = 0x1F + 0b101 + 1'000'000 + .5 + 1e+10 + 42UL + 0x1p-3;"
                   "0x1F" :number "0b101" :number "1'000'000" :number ".5" :number
                   "1e+10" :number "42UL" :number "0x1p-3" :number "+" :operator))
    (run-check "C: constants and calls"
      (expect-kinds engine lines 16 "NULL" :constant "==" :operator "MAX" :function
                    "0" :number)
      (expect-kinds engine lines 11 "enum" :keyword "color" :type "RED" :constant
                    "GREEN" :constant))
    (run-check "C: a raw string runs across lines to its own delimiter"
      (let ((raw (doc "const char *s = R\"sql(select \"x\""
                      "  from t) not yet"
                      ")sql\"; int after;")))
        (and (expect-kinds engine raw 0 "R\"sql(select \"x\"" :string)
             (equal (syntax-highlight-line engine raw 1) '((0 17 :string)))
             (expect-kinds engine raw 2 ")sql\"" :string "int" :type "after" :plain))))
    (run-check "C: a backslash continues a line comment, a string and a directive"
      (let ((continued (doc "// comment \\" "still comment" "int a;"
                            "char *s = \"abc\\" "def\"; int b;"
                            "#define TWO \\" "  (1 + 1)" "int c;")))
        (and (equal (syntax-highlight-line engine continued 1) '((0 13 :comment)))
             (expect-kinds engine continued 2 "int" :type)
             (expect-kinds engine continued 4 "def\"" :string "int" :type)
             (expect-kinds engine continued 6 "1" :number)
             (expect-kinds engine continued 7 "int" :type))))
    (run-check "C: the outline has functions, types and macros, not prototypes or calls"
      (equal (syntax-document-outline engine lines)
             '((:name "MAX" :kind :macro :line 2 :col 8 :depth 0)
               (:name "LIMIT" :kind :macro :line 4 :col 8 :depth 0)
               (:name "point" :kind :struct :line 7 :col 15 :depth 0)
               (:name "point_t" :kind :typedef :line 9 :col 2 :depth 0)
               (:name "handler_t" :kind :typedef :line 10 :col 15 :depth 0)
               (:name "color" :kind :enum :line 11 :col 5 :depth 0)
               (:name "add" :kind :function :line 12 :col 11 :depth 0)
               (:name "Foo::bar" :kind :function :line 20 :col 10 :depth 0))))
    (run-check "C: harder declarations are outlined correctly"
      (equal (mapcar (lambda (entry)
                       (list (getf entry :name) (getf entry :kind) (getf entry :depth)))
                     (syntax-document-outline
                      (pure :c)
                      (doc "static const struct ops table = { .open = do_open };"
                           "int counter = compute(1);"
                           "typedef enum { A, B } mode_t;"
                           "typedef unsigned long word;"
                           "union value { int i; float f; };"
                           "struct node *make_node(int v) {"
                           "  if (check(v)) { return alloc(v); }"
                           "  return 0;"
                           "}"
                           "extern \"C\" {"
                           "void exported(void) { }"
                           "}"
                           "namespace app {"
                           "class Window {"
                           "  void show() { draw(); }"
                           "  Window(int w) : width_(w), height_(0) { }"
                           "};"
                           "}"
                           "void attributed(void) __attribute__((noreturn)) { }"
                           "TEST(suite, name) { }")))
             '(("mode_t" :typedef 0) ("word" :typedef 0) ("value" :union 0)
               ("make_node" :function 0) ("exported" :function 1) ("app" :namespace 0)
               ("Window" :class 1) ("show" :function 2) ("Window" :function 2)
               ("attributed" :function 0) ("TEST" :function 0))))
    (run-check "C: blocks, block comments and #if groups fold"
      (equal (syntax-fold-ranges engine lines)
             '((5 . 6) (7 . 9) (13 . 17) (19 . 22) (20 . 21))))))

;;; ---------------------------------------------------------------------------
;;; Markdown
;;; ---------------------------------------------------------------------------

(defparameter *markdown-document*
  (doc "---"                                                              ; 0
       "tags: memory"                                                     ; 1
       "---"                                                              ; 2
       "# Title here ##"                                                  ; 3
       "Some **bold** and *italic* and `code` and [[Wiki Link]] and [text](http://x.y/z) snake_case_word." ; 4
       "- [ ] open task"                                                  ; 5
       "- [x] done task"                                                  ; 6
       "1. numbered https://example.com/a."                               ; 7
       "```lisp"                                                          ; 8
       "(defun x ())"                                                     ; 9
       "# not heading"                                                    ; 10
       "```"                                                              ; 11
       "## Second"                                                        ; 12
       "> quote with ![img](a.png) <!-- hidden"                           ; 13
       "still hidden --> visible"                                         ; 14
       ""                                                                 ; 15
       "### Third"                                                        ; 16
       "text"))                                                           ; 17

(defun markdown-tests ()
  (let ((engine (pure :markdown)) (lines *markdown-document*))
    (run-check "Markdown: ATX headings"
      (and (equal (syntax-highlight-line engine lines 3) '((0 15 :heading)))
           (equal (syntax-highlight-line engine lines 12) '((0 9 :heading)))
           (expect-line :markdown "###### six" "###### six" :heading)
           (expect-line :markdown "####### seven is text" "seven" :plain)
           (expect-line :markdown "#hashtag is text" "#hashtag" :plain)))
    (run-check "Markdown: bold, italic, inline code, wiki links and links"
      (equal (syntax-highlight-line engine lines 4)
             '((5 13 :bold) (18 26 :bold) (31 37 :string) (42 55 :link) (60 80 :link))))
    (run-check "Markdown: emphasis needs flanking and does not split a_snake_case word"
      (expect-line :markdown "a_snake_case and 2 * 3 * 4 and __strong__ and _em_"
                   "a_snake_case" :plain "2 * 3 * 4" :plain "__strong__" :bold "_em_" :bold)
      (expect-line :markdown "**bold with `code` inside** and \\*not emphasis\\*"
                   "**bold with " :bold "`code`" :string " inside**" :bold
                   "not emphasis" :plain))
    (run-check "Markdown: task checkboxes and list marks"
      (and (equal (syntax-highlight-line engine lines 5)
                  '((0 1 :punctuation) (2 5 :checkbox-open)))
           (equal (syntax-highlight-line engine lines 6)
                  '((0 1 :punctuation) (2 5 :checkbox-done)))
           (expect-line :markdown "  * [X] nested done" "[X]" :checkbox-done)
           (expect-line :markdown "- [link] is not a box" "[link]" :plain)
           (expect-kinds engine lines 7 "1." :punctuation "https://example.com/a" :link)))
    (run-check "Markdown: a fenced block is literal text until its closing fence"
      (and (equal (syntax-highlight-line engine lines 8) '((0 3 :punctuation) (3 7 :directive)))
           (equal (syntax-highlight-line engine lines 9) '((0 12 :string)))
           (equal (syntax-highlight-line engine lines 10) '((0 13 :string)))
           (equal (syntax-highlight-line engine lines 11) '((0 3 :punctuation)))
           (let ((tildes (doc "~~~~" "```" "~~~" "~~~~" "after **b**")))
             (and (equal (syntax-highlight-line engine tildes 1) '((0 3 :string)))
                  (equal (syntax-highlight-line engine tildes 2) '((0 3 :string)))
                  (expect-kinds engine tildes 4 "**b**" :bold)))))
    (run-check "Markdown: front matter, quotes, images and comments across lines"
      (and (equal (syntax-highlight-line engine lines 0) '((0 3 :punctuation)))
           (expect-kinds engine lines 1 "tags" :keyword "memory" :plain)
           (expect-kinds engine lines 13 ">" :punctuation "![img](a.png)" :link
                         "<!-- hidden" :comment)
           (expect-kinds engine lines 14 "still hidden -->" :comment "visible" :plain)
           ;; Three dashes further down are a rule, not front matter.
           (equal (all-spans engine (doc "text" "---" "tags: x"))
                  '(() ((0 3 :punctuation)) ()))))
    (run-check "Markdown: reference links, autolinks and link definitions"
      (expect-line :markdown "See [the docs][ref] or <https://a.b/c>." "[the docs][ref]" :link
                   "<https://a.b/c>" :link)
      (expect-line :markdown "[ref]: https://a.b/c \"Title\"" "[ref]: https://a.b/c \"Title\"" :link))
    (run-check "Markdown: the outline is the headings, with their level as depth"
      (equal (syntax-document-outline engine lines)
             '((:name "Title here" :kind :heading :line 3 :col 2 :depth 0)
               (:name "Second" :kind :heading :line 12 :col 3 :depth 1)
               (:name "Third" :kind :heading :line 16 :col 4 :depth 2))))
    (run-check "Markdown: sections, fenced blocks and front matter fold"
      (and (equal (syntax-fold-ranges engine lines)
                  '((0 . 2) (3 . 17) (8 . 11) (12 . 17) (16 . 17)))
           ;; A section ends before the next heading of its level, less blank lines.
           (equal (syntax-fold-ranges engine (doc "# A" "a" "" "# B" "## C" "c" "" "## D"))
                  '((0 . 1) (3 . 7) (4 . 5)))))))

;;; ---------------------------------------------------------------------------
;;; Shell
;;; ---------------------------------------------------------------------------

(defparameter *shell-document*
  (doc "#!/bin/bash"                                                          ; 0
       "# comment"                                                            ; 1
       "FOO=bar; export BAR=\"baz $FOO ${HOME}/x\""                           ; 2
       "if [ -f \"$1\" ] && [[ $x == y ]]; then"                              ; 3
       "  echo 'single' --long-flag=3 -v 42 | grep -q foo > /dev/null 2>&1"   ; 4
       "fi"                                                                   ; 5
       "greet() {"                                                            ; 6
       "  local name=$1"                                                      ; 7
       "  cat <<EOF"                                                          ; 8
       "hello $name # not a comment"                                          ; 9
       "EOF"                                                                  ; 10
       "}"                                                                    ; 11
       "function other {"                                                     ; 12
       "  for f in *.txt; do wc -l \"$f\"; done"                              ; 13
       "}"                                                                    ; 14
       "case $x in"                                                           ; 15
       "  a|b) ls ;;"                                                         ; 16
       "esac"                                                                 ; 17
       "x=$(( 1 << 2 )); y=$(date +%s) # tail"))                              ; 18

(defun shell-tests ()
  (let ((engine (pure :shell)) (lines *shell-document*))
    (run-check "Shell: the script line and comments"
      (and (equal (syntax-highlight-line engine lines 0) '((0 11 :directive)))
           (equal (syntax-highlight-line engine lines 1) '((0 9 :comment)))
           (expect-kinds engine lines 18 "# tail" :comment)
           (expect-line :shell "echo a#b $# ${#arr} # real" "a#b" :plain "$#" :constant
                        "${#arr}" :constant "# real" :comment)))
    (run-check "Shell: assignments, variables and strings"
      (expect-kinds engine lines 2 "FOO" :constant "export" :function "BAR" :constant
                    "\"baz " :string "$FOO" :constant "${HOME}" :constant "/x\"" :string)
      (expect-kinds engine lines 7 "local" :function "name" :constant "$1" :constant)
      (expect-line :shell "echo '$not expanded' \"$@\" $? ${x:-default}"
                   "'$not expanded'" :string "$@" :constant "$?" :constant
                   "${x:-default}" :constant))
    (run-check "Shell: keywords, tests and operators"
      (expect-kinds engine lines 3 "if" :keyword "[" :punctuation "-f" :directive
                    "&&" :operator "[[" :punctuation "==" :operator "then" :keyword)
      (expect-kinds engine lines 5 "fi" :keyword)
      (expect-kinds engine lines 13 "for" :keyword "*.txt" :plain "in" :keyword "do" :keyword
                    "wc" :function "-l" :directive "done" :keyword)
      (expect-kinds engine lines 15 "case" :keyword "in" :keyword)
      (expect-kinds engine lines 17 "esac" :keyword)
      (expect-line :shell "while read line; do echo done; done" "while" :keyword
                   "read" :function "do" :keyword "echo" :function "done" :plain))
    (run-check "Shell: commands, flags, numbers and redirections"
      (expect-kinds engine lines 4 "echo" :function "'single'" :string "--long-flag" :directive
                    "3" :plain "-v" :directive "42" :number "|" :operator "grep" :function
                    "-q" :directive "foo" :plain ">" :operator "/dev/null" :plain))
    (run-check "Shell: a here-document is literal text up to its delimiter"
      (and (expect-kinds engine lines 8 "cat" :function "<<" :operator "EOF" :string)
           (equal (syntax-highlight-line engine lines 9) '((0 27 :string)))
           (equal (syntax-highlight-line engine lines 10) '((0 3 :string)))
           (equal (syntax-highlight-line engine lines 11) '((0 1 :punctuation)))
           (let ((tabs (doc "cat <<-'END'" (format nil "~Cbody" #\Tab)
                            (format nil "~CEND" #\Tab) "ls")))
             (and (equal (syntax-highlight-line engine tabs 1) '((0 5 :string)))
                  (expect-kinds engine tabs 3 "ls" :function)))))
    (run-check "Shell: a shift or a here-string never opens a here-document"
      (equal (all-spans engine (doc "x=$(( 1 << n ))" "ls"))
             '(((0 1 :constant) (1 5 :operator) (13 15 :operator)) ((0 2 :function))))
      (expect-kinds engine (doc "grep x <<< \"$text\"" "ls") 1 "ls" :function))
    (run-check "Shell: quoted strings run across lines"
      (let ((quoted (doc "echo \"first" "second $x\" 'third" "fourth' done-word")))
        (and (expect-kinds engine quoted 1 "second " :string "$x" :constant "'third" :string)
             (expect-kinds engine quoted 2 "fourth'" :string "done-word" :plain))))
    (run-check "Shell: function definitions, case patterns and arithmetic"
      (expect-kinds engine lines 6 "greet" :function "{" :punctuation)
      (expect-kinds engine lines 12 "function" :keyword "other" :function "{" :punctuation)
      (expect-kinds engine lines 16 "a|b" :plain ")" :punctuation "ls" :function
                    ";;" :operator)
      (expect-kinds engine lines 18 "x" :constant "y" :constant "date" :function))
    (run-check "Shell: the outline is the functions"
      (equal (syntax-document-outline engine lines)
             '((:name "greet" :kind :function :line 6 :col 0 :depth 0)
               (:name "other" :kind :function :line 12 :col 9 :depth 0))))
    (run-check "Shell: blocks and here-documents fold"
      (equal (syntax-fold-ranges engine lines)
             '((3 . 5) (6 . 11) (8 . 10) (12 . 14) (15 . 17))))))

;;; ---------------------------------------------------------------------------
;;; TOML and JSON
;;; ---------------------------------------------------------------------------

(defparameter *toml-document*
  (doc "# comment"                     ; 0
       "[package]"                     ; 1
       "name = \"generix\" # tail"     ; 2
       "version = '1.0'"               ; 3
       "enabled = true"                ; 4
       "count = 42"                    ; 5
       "ratio = -1.5e3"                ; 6
       "date = 1979-05-27T07:32:00Z"   ; 7
       "[[bin.target]]"                ; 8
       "list = ["                      ; 9
       "  \"a\", 2,"                   ; 10
       "]"                             ; 11
       "point = { x = 1, y = 2 }"      ; 12
       "text = \"\"\""                 ; 13
       "multi # not comment"           ; 14
       "\"\"\""                        ; 15
       "\"quoted key\" = 0x1F"         ; 16
       "[dependencies.serde]"          ; 17
       "a.b = inf"))                   ; 18

(defun toml-tests ()
  (let ((engine (pure :toml)) (lines *toml-document*))
    (run-check "TOML: section headers and comments"
      (and (equal (syntax-highlight-line engine lines 0) '((0 9 :comment)))
           (equal (syntax-highlight-line engine lines 1) '((0 9 :heading)))
           (equal (syntax-highlight-line engine lines 8) '((0 14 :heading)))
           (expect-kinds engine lines 2 "# tail" :comment)
           (expect-line :toml "[a.\"b]c\"] # note" "[a.\"b]c\"]" :heading "# note" :comment)))
    (run-check "TOML: keys, strings, booleans and numbers"
      (and (equal (syntax-highlight-line engine lines 2)
                  '((0 4 :keyword) (5 6 :operator) (7 16 :string) (17 23 :comment)))
           (expect-kinds engine lines 3 "version" :keyword "'1.0'" :string)
           (expect-kinds engine lines 4 "enabled" :keyword "true" :constant)
           (expect-kinds engine lines 5 "42" :number)
           (expect-kinds engine lines 6 "-1.5e3" :number)
           (expect-kinds engine lines 7 "1979-05-27T07:32:00Z" :number)
           (expect-kinds engine lines 16 "\"quoted key\"" :keyword "0x1F" :number)
           (expect-kinds engine lines 18 "a.b" :keyword "inf" :number)
           (expect-line :toml "path = \"C:\\\\dir # x\" # c" "\"C:\\\\dir # x\"" :string
                        "# c" :comment)))
    (run-check "TOML: arrays, inline tables and multi-line strings"
      (and (expect-kinds engine lines 9 "list" :keyword "[" :punctuation)
           (expect-kinds engine lines 10 "\"a\"" :string "2" :number "," :punctuation)
           (equal (syntax-highlight-line engine lines 11) '((0 1 :punctuation)))
           (expect-kinds engine lines 12 "point" :keyword "x" :keyword "1" :number
                         "y" :keyword "}" :punctuation)
           (equal (syntax-highlight-line engine lines 14) '((0 19 :string)))
           (equal (syntax-highlight-line engine lines 15) '((0 3 :string)))
           ;; A nested array row is not a section header.
           (equal (all-spans engine (doc "m = [" "[1, 2]," "]" "[next]"))
                  '(((0 1 :keyword) (2 3 :operator) (4 5 :punctuation))
                    ((0 1 :punctuation) (1 2 :number) (2 3 :punctuation) (4 5 :number)
                     (5 7 :punctuation))
                    ((0 1 :punctuation))
                    ((0 6 :heading))))))
    (run-check "TOML: an unbalanced bracket does not hide the sections below it"
      (equal (outline-names engine (doc "broken = [1, 2" "[after]" "k = 1")) '("after")))
    (run-check "TOML: the outline is the sections, with dots as depth"
      (equal (syntax-document-outline engine lines)
             '((:name "package" :kind :section :line 1 :col 1 :depth 0)
               (:name "bin.target" :kind :section :line 8 :col 2 :depth 1)
               (:name "dependencies.serde" :kind :section :line 17 :col 1 :depth 1))))
    (run-check "TOML: sections, arrays and multi-line strings fold"
      (equal (syntax-fold-ranges engine lines)
             '((1 . 7) (8 . 16) (9 . 11) (13 . 15) (17 . 18))))))

(defparameter *json-document*
  (doc "{"                                          ; 0
       "  \"name\": \"x \\\" y\", \"n\": -1.5e3,"   ; 1
       "  \"list\": [true, false, null],"           ; 2
       "  \"obj\": {"                               ; 3
       "    \"deep\": {\"deeper\": 1}"              ; 4
       "  }, // jsonc"                              ; 5
       "  /* block"                                 ; 6
       "     comment */ \"last\": []"               ; 7
       "}"))                                        ; 8

(defun json-tests ()
  (let ((engine (pure :json)) (lines *json-document*))
    (run-check "JSON: keys, strings, numbers and constants"
      (and (equal (syntax-highlight-line engine lines 1)
                  '((2 8 :keyword) (8 9 :punctuation) (10 18 :string) (18 19 :punctuation)
                    (20 23 :keyword) (23 24 :punctuation) (25 31 :number)
                    (31 32 :punctuation)))
           (expect-kinds engine lines 2 "\"list\"" :keyword "true" :constant "false" :constant
                         "null" :constant "[" :punctuation)))
    (run-check "JSON: the comments of JSONC, across lines too"
      (expect-kinds engine lines 5 "// jsonc" :comment)
      (expect-kinds engine lines 6 "/* block" :comment)
      (expect-kinds engine lines 7 "comment */" :comment "\"last\"" :keyword))
    (run-check "JSON: the outline is the keys of the two outermost levels"
      (equal (mapcar (lambda (entry) (list (getf entry :name) (getf entry :line)
                                           (getf entry :depth)))
                     (syntax-document-outline engine lines))
             '(("name" 1 0) ("n" 1 0) ("list" 2 0) ("obj" 3 0) ("deep" 4 1) ("last" 7 0))))
    (run-check "JSON: objects and arrays fold"
      (equal (syntax-fold-ranges engine lines) '((0 . 8) (3 . 5))))
    (run-check "Plain text has no spans, outline or folds"
      (let ((plain (pure :plain)) (text (doc "(defun x ())" "# heading" "int main() {" "}")))
        (and (null (syntax-highlight-line plain text 0))
             (equal (syntax-highlight-line plain text 0 :fill t) '((0 12 :plain)))
             (null (syntax-document-outline plain text))
             (null (syntax-fold-ranges plain text)))))))

;;; ---------------------------------------------------------------------------
;;; The engine: spans, ranges and the cache
;;; ---------------------------------------------------------------------------

(defparameter *samples*
  '((:lisp *lisp-document*) (:c *c-document*) (:markdown *markdown-document*)
    (:shell *shell-document*) (:toml *toml-document*) (:json *json-document*)))

(defun engine-tests ()
  (run-check "Spans are ordered, apart, inside the line and never plain"
    (loop for (language name) in *samples*
          always (let ((engine (pure language)) (lines (symbol-value name)))
                   (loop for index from 0 below (length lines)
                         always (well-formed-p (syntax-highlight-line engine lines index)
                                               (length (aref lines index)))))))
  (run-check "With :FILL the spans cover the line without a gap"
    (loop for (language name) in *samples*
          always (let ((engine (pure language)) (lines (symbol-value name)))
                   (loop for index from 0 below (length lines)
                         always (let ((filled (syntax-highlight-line engine lines index :fill t))
                                      (position 0))
                                  (and (loop for (start end kind) in filled
                                             always (and (= start position) (< start end)
                                                         (token-kind-p kind))
                                             do (setf position end))
                                       (= position (length (aref lines index)))
                                       (equal (remove :plain filled :key #'third)
                                              (syntax-highlight-line engine lines index))))))))
  (run-check "SYNTAX-FILL-SPANS adds the plain gaps and leaves its argument alone"
    (let ((spans (list (list 2 4 :keyword) (list 4 6 :string))))
      (and (equal (syntax-fill-spans spans 9)
                  '((0 2 :plain) (2 4 :keyword) (4 6 :string) (6 9 :plain)))
           (equal spans '((2 4 :keyword) (4 6 :string)))
           (equal (syntax-fill-spans '() 3) '((0 3 :plain)))
           (null (syntax-fill-spans '() 0)))))
  (run-check "A range is the lines one by one, and is cut to the document"
    (loop for (language name) in *samples*
          always (let ((lines (symbol-value name)))
                   (and (equal (syntax-highlight-range (pure language) lines 0 (length lines))
                               (all-spans (pure language) lines))
                        (equal (syntax-highlight-range (pure language) lines 3 6)
                               (subseq (all-spans (pure language) lines) 3 6))
                        (equal (syntax-highlight-range (pure language) lines -5 1000)
                               (all-spans (pure language) lines))
                        (null (syntax-highlight-range (pure language) lines 4 4))))))
  (run-check "Lines can be asked for in any order"
    (loop for (language name) in *samples*
          always (let* ((lines (symbol-value name))
                        (forward (all-spans (pure language) lines))
                        (engine (pure language)))
                   (equal forward
                          (reverse (loop for index from (1- (length lines)) downto 0
                                         collect (syntax-highlight-line engine lines index)))))))
  (run-check "A line outside the document has no spans"
    (let ((engine (pure :lisp)))
      (and (null (syntax-highlight-line engine *lisp-document* -1))
           (null (syntax-highlight-line engine *lisp-document* (length *lisp-document*)))
           (null (syntax-highlight-line engine (doc) 0))
           (null (syntax-highlight-range engine (doc) 0 10))
           (null (syntax-document-outline engine (doc)))
           (null (syntax-fold-ranges engine (doc))))))
  (run-check "The document may be a list, an adjustable vector or hold adjustable strings"
    (let* ((expected (all-spans (pure :c) *c-document*))
           (adjustable (make-array (length *c-document*) :adjustable t :fill-pointer t
                                                         :initial-contents *c-document*))
           (soft (map 'vector (lambda (line)
                                (make-array (length line) :element-type 'character
                                                          :adjustable t :fill-pointer t
                                                          :initial-contents line))
                      *c-document*)))
      (and (equal (all-spans (pure :c) adjustable) expected)
           (equal (all-spans (pure :c) soft) expected)
           (equal (syntax-highlight-range (pure :c) (coerce *c-document* 'list) 0 100) expected)
           (equal (syntax-document-outline (pure :c) (coerce *c-document* 'list))
                  (syntax-document-outline (pure :c) *c-document*)))))
  (run-check "Results are fresh: changing one does not change the next"
    (let* ((engine (pure :lisp))
           (first (syntax-highlight-line engine *lisp-document* 0))
           (outline (syntax-document-outline engine *lisp-document*))
           (folds (syntax-fold-ranges engine *lisp-document*)))
      (setf (third (first first)) :broken
            (getf (first outline) :name) "broken"
            (car (first folds)) 99)
      (and (equal (first (syntax-highlight-line engine *lisp-document* 0)) '(0 1 :punctuation))
           (equal (getf (first (syntax-document-outline engine *lisp-document*)) :name) "foo")
           (equal (first (syntax-fold-ranges engine *lisp-document*)) '(0 . 3)))))
  (run-check "Replacing a line is noticed, on that line and below it"
    (let* ((engine (pure :c))
           (lines (doc "int a;" "int b;" "int c; */ int d;")))
      (and (expect-kinds engine lines 2 "int" :type)
           (progn (setf (aref lines 0) "int a; /* open")
                  (equal (syntax-highlight-line engine lines 1) '((0 6 :comment))))
           (expect-kinds engine lines 2 "int c; */" :comment "d" :plain)
           (progn (setf (aref lines 0) "int a;")
                  (equal (syntax-highlight-line engine lines 1)
                         '((0 3 :type) (5 6 :punctuation)))))))
  (run-check "Inserting and deleting lines is noticed"
    (let* ((engine (pure :markdown))
           (before (doc "# One" "text" "## Two" "more"))
           (after (doc "# One" "```" "text" "## Two" "```" "more"))
           (first (list (all-spans engine before) (syntax-document-outline engine before)
                        (syntax-fold-ranges engine before))))
      (and (equal (outline-names engine after) '("One"))
           (equal (syntax-highlight-line engine after 3) '((0 6 :string)))
           (equal (syntax-fold-ranges engine after) '((0 . 5) (1 . 4)))
           (equal (list (all-spans engine before) (syntax-document-outline engine before)
                        (syntax-fold-ranges engine before))
                  first)
           (equal (outline-names engine (doc "# One")) '("One"))
           (null (syntax-fold-ranges engine (doc "# One"))))))
  (run-check "SYNTAX-INVALIDATE makes a line changed in place count"
    (let* ((engine (pure :lisp))
           (line (copy-seq "(list 1 2)"))
           (lines (doc line "(next)")))
      (and (expect-kinds engine lines 0 "1" :number)
           (progn (replace line "(list ; 2)")
                  (syntax-invalidate engine 0)
                  (expect-kinds engine lines 0 "; 2)" :comment))
           (null (syntax-invalidate engine 5))))))

(defun random-edit-check (language relative &key (rounds 30) (seed 7))
  "Edit the lines of a real file at random and compare the engine that saw
every edit with a new one."
  (let* ((state (sb-ext:seed-random-state seed))
         (lines (coerce (repository-lines relative) 'list))
         (openers '("/* open" "\"unclosed" "#|" "```" "cat <<EOF" "'''" "*/" "|#" "EOF" ""))
         (engine (pure language)))
    (syntax-fold-ranges engine (coerce lines 'simple-vector))
    (dotimes (round rounds t)
      (let ((at (random (length lines) state)))
        (ecase (random 3 state)
          (0 (setf (nth at lines) (nth (random (length openers) state) openers)))
          (1 (setf lines (append (subseq lines 0 at)
                                 (list (nth (random (length openers) state) openers))
                                 (subseq lines at))))
          (2 (when (> (length lines) 5)
               (setf lines (append (subseq lines 0 at) (subseq lines (1+ at))))))))
      (let* ((vector (coerce lines 'simple-vector))
             (fresh (pure language))
             (count (length vector)))
        (dotimes (probe 12)
          (let ((index (random count state)))
            (unless (equal (syntax-highlight-line engine vector index)
                           (syntax-highlight-line fresh vector index))
              (error "Round ~D: line ~D of ~A differs from a new engine." round index relative))))
        (when (zerop (mod round 5))
          (unless (and (equal (syntax-document-outline engine vector)
                              (syntax-document-outline fresh vector))
                       (equal (syntax-fold-ranges engine vector)
                              (syntax-fold-ranges fresh vector))
                       (equal (all-spans engine vector) (all-spans fresh vector)))
            (error "Round ~D: ~A differs from a new engine." round relative)))))))

(defparameter *repository-files*
  '((:lisp "lisp/syntax-engine.lisp") (:lisp "lisp/editor.lisp") (:lisp "tests/test-helpers.lisp")
    (:c "c/ts_shim.c") (:c "c/hal_mock.c") (:c "c/hal.h") (:c "c/side2_grid_cabi.cpp")
    (:markdown "README.md") (:markdown "docs/architecture.md")
    (:shell "scripts/build-container.sh") (:shell "scripts/generix-session.sh")))

(defun repository-tests ()
  (run-check "Real files: every line has well-formed spans, and folds are in order"
    (loop for (language relative) in *repository-files*
          always (let* ((lines (repository-lines relative))
                        (engine (pure language)))
                   (and (eq (detect-language relative (and (plusp (length lines)) (aref lines 0)))
                            language)
                        (loop for index from 0 below (length lines)
                              always (well-formed-p (syntax-highlight-line engine lines index)
                                                    (length (aref lines index))))
                        (folds-well-formed-p (syntax-fold-ranges engine lines) (length lines))
                        (every (lambda (entry)
                                 (and (plusp (length (getf entry :name)))
                                      (keywordp (getf entry :kind))
                                      (< -1 (getf entry :line) (length lines))
                                      (<= 0 (getf entry :col)
                                          (length (aref lines (getf entry :line))))
                                      (<= 0 (getf entry :depth))
                                      ;; The name is written where the entry says.
                                      (search (string-left-trim "(" (subseq (getf entry :name) 0 1))
                                              (aref lines (getf entry :line)))))
                               (syntax-document-outline engine lines))))))
  (run-check "Real files: folds never cross in Lisp and Markdown"
    (loop for (language relative) in *repository-files*
          always (or (not (member language '(:lisp :markdown)))
                     (folds-nested-p (syntax-fold-ranges (pure language)
                                                         (repository-lines relative))))))
  (run-check "Real Lisp: the engine outlines its own source"
    (let* ((lines (repository-lines "lisp/syntax-engine.lisp"))
           (engine (pure :lisp)))
      (and (equal (getf (outline-entry engine lines "scan-lisp") :kind) :defun)
           (equal (getf (outline-entry engine lines "syntax-engine") :kind) :defstruct)
           (equal (getf (outline-entry engine lines "generix.syntax") :kind) :defpackage)
           (equal (getf (outline-entry engine lines "*token-kinds*") :kind) :defparameter)
           (equal (getf (outline-entry engine lines "ts-call") :kind) :defmacro)
           (every (lambda (entry) (<= (getf entry :depth) 1))
                  (syntax-document-outline engine lines))
           (> (length (syntax-fold-ranges engine lines)) 100))))
  (run-check "Real C: the shim's functions, types and macros are outlined"
    (let* ((lines (repository-lines "c/ts_shim.c"))
           (engine (pure :c))
           (functions (outline-names engine lines :function)))
      (and (member "generix_ts_version" functions :test #'string=)
           (member "generix_ts_load_grammar" functions :test #'string=)
           (member "generix_ts_query_highlights" functions :test #'string=)
           (member "translate_regex" functions :test #'string=)
           (notany (lambda (name)
                     (member name '("if" "for" "while" "switch" "return" "sizeof" "memcmp"
                                    "snprintf" "free")
                             :test #'string=))
                   functions)
           (equal (getf (outline-entry engine lines "GenerixTsSpan") :kind) :struct)
           (member "GenerixTsQuery" (outline-names engine lines :typedef) :test #'string=)
           (member "KIND_SKIP" (outline-names engine lines :macro) :test #'string=)
           (every (lambda (entry) (zerop (getf entry :depth)))
                  (remove :macro (syntax-document-outline engine lines)
                          :key (lambda (entry) (getf entry :kind)))))))
  (run-check "Real Markdown and shell: headings and functions are outlined"
    (and (plusp (length (outline-names (pure :markdown) (repository-lines "README.md") :heading)))
         (let ((engine (pure :shell)) (lines (repository-lines "scripts/generix-session.sh")))
           (and (equal (syntax-highlight-line engine lines 0 :fill t)
                       (list (list 0 (length (aref lines 0)) :directive)))
                (folds-well-formed-p (syntax-fold-ranges engine lines) (length lines))))))
  (run-check "Real files: an engine that saw random edits agrees with a new one"
    (and (random-edit-check :lisp "tests/test-helpers.lisp")
         (random-edit-check :c "c/ts_shim.c" :seed 11)
         (random-edit-check :markdown "README.md" :seed 13)
         (random-edit-check :shell "scripts/build-container.sh" :seed 17)))
  (run-check "A large file is highlighted, outlined and redrawn quickly"
    (let* ((lines (repository-lines "lisp/editor.lisp"))
           (engine (pure :lisp))
           (start (get-internal-real-time)))
      (all-spans engine lines)
      (syntax-document-outline engine lines)
      (syntax-fold-ranges engine lines)
      (let ((first (/ (- (get-internal-real-time) start) internal-time-units-per-second))
            (again (get-internal-real-time)))
        (dotimes (frame 20)
          (syntax-highlight-range engine lines 1000 1060))
        (let ((redraws (/ (- (get-internal-real-time) again) internal-time-units-per-second)))
          (format t "~&  ~D lines: ~,1F ms for everything once, ~,2F ms for a 60-line redraw~%"
                  (length lines) (* 1000.0 first) (* 1000.0 (/ redraws 20)))
          (and (< first 3) (< redraws 1)))))))

;;; ---------------------------------------------------------------------------
;;; Robustness
;;; ---------------------------------------------------------------------------

(defparameter *fuzz-alphabet*
  (format nil "ab_Z09 ~C\"'`\\#|;:,.()[]{}<>!?*-+=/&$%@~~^~C~C~C" #\Tab
          (code-char 233) (code-char 955) (code-char 10003)))

(defparameter *fuzz-words*
  '("defun" "(setf" "#|" "|#" "/*" "*/" "//" "<<EOF" "EOF" "```" "~~~" "---" "\"\"\"" "'''"
    "R\"x(" ")x\"" "#include" "#define" "struct" "typedef" "if" "fi" "case" "esac"
    "function" "$((" "))" "${" "<!--" "-->" "[[" "]]" "- [ ]" "# " "[a]" "[[a]]" "= " "\\"
    "<<-" "$(" "export" "do" "done" "{" "}"))

(defun fuzz-line (state)
  (with-output-to-string (out)
    (dotimes (i (random 9 state))
      (if (zerop (random 3 state))
          (write-string (nth (random (length *fuzz-words*) state) *fuzz-words*) out)
          (dotimes (j (random 6 state))
            (write-char (char *fuzz-alphabet* (random (length *fuzz-alphabet*) state)) out)))
      (when (zerop (random 3 state))
        (write-char #\Space out)))))

(defun robustness-tests ()
  (run-check "Scanners take arbitrary text without an error or a hang"
    (let ((state (sb-ext:seed-random-state 99)))
      (handler-case
          (sb-ext:with-timeout 120
            (dolist (language (remove :plain *languages*) t)
              (dotimes (round 150)
                (let ((lines (coerce (loop repeat (1+ (random 25 state))
                                           collect (fuzz-line state))
                                     'simple-vector))
                      (engine (pure language)))
                  (dotimes (index (length lines))
                    (well-formed-p (syntax-highlight-line engine lines index)
                                   (length (aref lines index))))
                  (folds-well-formed-p (syntax-fold-ranges engine lines) (length lines))
                  (dolist (entry (syntax-document-outline engine lines))
                    (unless (and (stringp (getf entry :name))
                                 (< -1 (getf entry :line) (length lines))
                                 (<= 0 (getf entry :col) (length (aref lines (getf entry :line)))))
                      (error "Bad outline entry ~S for ~S." entry lines)))))))
        (sb-ext:timeout () (error "A scanner did not finish.")))))
  (run-check "One engine serves several threads"
    (let* ((lines *c-document*)
           (engine (pure :c))
           (expected (all-spans (pure :c) lines))
           (outline (syntax-document-outline (pure :c) lines))
           (threads (loop repeat 4
                          collect (sb-thread:make-thread
                                   (lambda ()
                                     (loop repeat 40
                                           always (and (equal (all-spans engine lines) expected)
                                                       (equal (syntax-document-outline engine lines)
                                                              outline)
                                                       (progn (syntax-invalidate engine 3) t))))
                                   :name "Syntax engine test"))))
      (every #'sb-thread:join-thread threads))))

;;; ---------------------------------------------------------------------------
;;; Tree-sitter
;;; ---------------------------------------------------------------------------

(defparameter *shim* (probe-file (merge-pathnames "build/libgenerix_ts.so" *root*)))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text stream))
  path)

(defun install-grammar (grammar directory &optional query)
  "Link the grammar library into DIRECTORY and write QUERY as its highlights.scm."
  (ensure-directories-exist directory)
  (sb-posix:symlink (sb-ext:native-namestring grammar)
                    (sb-ext:native-namestring (merge-pathnames "libtree-sitter-json.so" directory)))
  (when query
    (write-text (merge-pathnames "queries/json/highlights.scm" directory) query))
  directory)

(defmacro with-grammar-directory ((directory) &body body)
  "Run BODY with DIRECTORY as the only place grammars are looked for."
  `(let ((*treesitter-grammar-directories* (list ,directory)))
     (reset-treesitter-grammars)
     (unwind-protect (progn ,@body)
       (reset-treesitter-grammars))))

(defun shim-tests (empty)
  (run-check "A library that is not there is refused without an error"
    (null (ignore-errors (load-treesitter-library "/nonexistent/libgenerix_ts.so"))))
  (run-check "The shim loads, and loading it again returns the same library"
    (let ((library (load-treesitter-library)))
      (and (pathnamep library)
           (equal library (truename *shim*))
           (equal (load-treesitter-library) library)
           (treesitter-available-p))))
  (run-check "The shim reports the grammar ABI versions of the tree-sitter runtime"
    (multiple-value-bind (current minimum) (treesitter-version)
      (format t "~&  tree-sitter grammar ABI ~D, oldest accepted ~D~%" current minimum)
      (and (integerp current) (integerp minimum) (<= 13 minimum current) (>= current 14))))
  (run-check "A grammar file that is not there gives NIL and a reason"
    (and (null (load-treesitter-grammar "/nonexistent/libtree-sitter-nope.so" "tree_sitter_nope"))
         (search "cannot open grammar" (treesitter-last-error))))
  (run-check "A library without the grammar's symbol gives NIL and a reason"
    (and (null (load-treesitter-grammar *shim* "tree_sitter_nope"))
         (search "no symbol" (treesitter-last-error))
         (null (load-treesitter-grammar *shim* ""))))
  (run-check "The default grammar directories follow the environment"
    (let ((saved (sb-posix:getenv "GENERIX_TS_GRAMMAR_DIR")))
      (unwind-protect
           (progn
             (sb-posix:setenv "GENERIX_TS_GRAMMAR_DIR" "/opt/grammars:/srv/more" 1)
             (let ((directories (mapcar #'sb-ext:native-namestring
                                        (treesitter-grammar-directories))))
               (and (equal (subseq directories 0 2) '("/opt/grammars/" "/srv/more/"))
                    (find "generix/grammars/" directories :test #'search)
                    (member "/usr/lib/tree-sitter/" directories :test #'string=)
                    (let ((*treesitter-grammar-directories* (list empty)))
                      (equal (treesitter-grammar-directories) (list empty))))))
        (if saved
            (sb-posix:setenv "GENERIX_TS_GRAMMAR_DIR" saved 1)
            (sb-posix:unsetenv "GENERIX_TS_GRAMMAR_DIR")))))
  (run-check "Without a grammar every engine uses the Lisp scanners"
    (with-grammar-directory (empty)
      (and (null (find-treesitter-grammar :c))
           (null (find-treesitter-grammar :plain))
           (loop for language in *languages*
                 always (and (eq (syntax-engine-backend (make-syntax-engine language)) :pure)
                             (eq (syntax-engine-backend
                                  (make-syntax-engine language :backend :tree-sitter))
                                 :pure)))
           (equal (all-spans (make-syntax-engine :c :backend :tree-sitter) *c-document*)
                  (all-spans (pure :c) *c-document*))))))

(defparameter *predicate-query*
  "(string) @string
(number) @number
((string) @keyword (#match? @keyword \"^.[A-Z][A-Z\\\\d_]*.$\"))
((number) @type (#eq? @type \"42\"))
((number) @function (#any-of? @function \"7\" \"8\"))
((number) @directive (#not-any-of? @directive \"42\" \"7\" \"9\" \"13\"))
((string) @bold (#any-eq? @bold \"\\\"beta\\\"\"))
((string) @comment (#lua-match? @comment \"^.%d+.$\"))
((number) @operator (#not-eq? @operator \"42\") (#has-ancestor? @operator array))
((string) @link (#contains? @link \"://\"))
((string) @heading (#not-match? @heading \"[a-zA-Z0-9:/]\"))
((number) @spell (#eq? @spell \"9\"))
(true) @constant.builtin
")

(defun ts-highlight-once (grammar text query)
  "Run generix_ts_query_highlights, the one-call form, on TEXT."
  (let* ((octets (sb-ext:string-to-octets text :external-format :utf-8))
         (buffer (sb-alien:make-alien (sb-alien:unsigned 8) (length octets)))
         (records (sb-alien:make-alien (sb-alien:unsigned 32) 300))
         (parser (generix.syntax::ts-call "generix_ts_parser_new" sb-sys:system-area-pointer)))
    (unwind-protect
         (progn
           (dotimes (i (length octets))
             (setf (sb-sys:sap-ref-8 (sb-alien:alien-sap buffer) i) (aref octets i)))
           (generix.syntax::ts-call "generix_ts_parser_set_language" sb-alien:int
                                    (sb-sys:system-area-pointer parser)
                                    (sb-sys:system-area-pointer grammar))
           (let ((tree (generix.syntax::ts-call
                        "generix_ts_parser_parse_utf8" sb-sys:system-area-pointer
                        (sb-sys:system-area-pointer parser)
                        (sb-sys:system-area-pointer (sb-alien:alien-sap buffer))
                        ((sb-alien:unsigned 32) (length octets)))))
             (unwind-protect
                  (let ((count (generix.syntax::ts-call
                                "generix_ts_query_highlights" (sb-alien:signed 32)
                                (sb-sys:system-area-pointer tree)
                                (sb-sys:system-area-pointer grammar)
                                ((sb-alien:c-string :external-format :utf-8) query)
                                (sb-sys:system-area-pointer (sb-alien:alien-sap records))
                                ((sb-alien:unsigned 32) 100))))
                    (if (minusp count)
                        count
                        (loop for i from 0 below (min count 100)
                              collect (list (sb-sys:sap-ref-32 (sb-alien:alien-sap records) (* 12 i))
                                            (sb-sys:sap-ref-32 (sb-alien:alien-sap records)
                                                               (+ 4 (* 12 i)))
                                            (sb-sys:sap-ref-32 (sb-alien:alien-sap records)
                                                               (+ 8 (* 12 i)))))))
               (generix.syntax::ts-call "generix_ts_tree_free" sb-alien:void
                                        (sb-sys:system-area-pointer tree)))))
      (generix.syntax::ts-call "generix_ts_parser_free" sb-alien:void
                               (sb-sys:system-area-pointer parser))
      (sb-alien:free-alien records)
      (sb-alien:free-alien buffer))))

(defun grammar-tests (grammar scratch)
  "GRAMMAR is an installed JSON grammar library with its highlights.scm."
  (let ((stock (make-pathname :name nil :type nil :version nil :defaults grammar))
        (lines (doc "{"
                    "  \"name\": \"x\", \"n\": -1.5e3, // note"
                    "  \"list\": [true, false, null],"
                    "  \"ключ\": \"значение €\", \"after\": 42"
                    "}")))
    (run-check "The JSON grammar loads, and a wrong entry symbol is refused"
      (and (load-treesitter-grammar grammar "tree_sitter_json")
           (null (load-treesitter-grammar grammar "tree_sitter_c"))
           (search "no symbol" (treesitter-last-error))))
    (with-grammar-directory (stock)
      (run-check "With a grammar and its query, an engine highlights through tree-sitter"
        (multiple-value-bind (path symbol) (find-treesitter-grammar :json)
          (and (equal path grammar)
               (equal symbol "tree_sitter_json")
               (eq (syntax-engine-backend (make-syntax-engine :json)) :tree-sitter)
               (eq (syntax-engine-backend (make-syntax-engine :json :backend :pure)) :pure)
               ;; The other languages have no grammar here.
               (eq (syntax-engine-backend (make-syntax-engine :c)) :pure))))
      (let ((engine (make-syntax-engine :json)))
        (run-check "Tree-sitter spans carry the kinds the grammar's query names"
          (and (equal (syntax-highlight-line engine lines 1)
                      '((2 8 :string) (10 13 :string) (15 18 :string) (20 26 :number)
                        (28 35 :comment)))
               (expect-kinds engine lines 2 "true" :constant "null" :constant
                             "\"list\"" :string "[" :plain)
               (null (syntax-highlight-line engine lines 0))))
        (run-check "Tree-sitter byte offsets become character columns"
          (equal (syntax-highlight-line engine lines 3)
                 '((2 8 :string) (10 22 :string) (24 31 :string) (33 35 :number))))
        (run-check "Tree-sitter spans are well formed, fill, and match a range"
          (and (loop for index from 0 below (length lines)
                     always (well-formed-p (syntax-highlight-line engine lines index)
                                           (length (aref lines index))))
               (equal (syntax-highlight-range engine lines 0 99) (all-spans engine lines))
               (equal (syntax-highlight-line engine lines 4 :fill t) '((0 1 :plain)))
               (null (syntax-highlight-line engine lines 9))
               (null (syntax-highlight-range engine (doc) 0 3))))
        (run-check "A tree-sitter engine notices edits"
          (let ((edited (copy-seq lines)))
            (setf (aref edited 2) "  \"list\": 7,")
            (and (equal (syntax-highlight-line engine edited 2) '((2 8 :string) (10 11 :number)))
                 (equal (syntax-highlight-line engine lines 2)
                        '((2 8 :string) (11 15 :constant) (17 22 :constant)
                          (24 28 :constant)))
                 (eq (syntax-engine-backend engine) :tree-sitter))))
        (run-check "Outline and folds of a tree-sitter engine come from the Lisp scanner"
          (and (equal (syntax-document-outline engine lines)
                      (syntax-document-outline (pure :json) lines))
               (equal (syntax-fold-ranges engine lines) '((0 . 4)))))
        (run-check "A document over the size limit is highlighted by the Lisp scanner"
          (let ((*treesitter-max-bytes* 16)
                (big (make-syntax-engine :json)))
            (and (equal (all-spans big lines) (all-spans (pure :json) lines))
                 (equal (all-spans big lines) (all-spans (pure :json) lines))
                 (eq (syntax-engine-backend big) :tree-sitter))))
        (run-check "The one-call highlight function returns flat records"
          (let ((language (load-treesitter-grammar grammar "tree_sitter_json")))
            (and (equal (ts-highlight-once language "[1, \"é\", true]"
                                           "(number) @number (string) @string (true) @constant")
                        '((1 2 6) (4 8 4) (10 14 7)))
                 (eql (ts-highlight-once language "[1]" "(no_such_node) @number") -1)
                 (eql (ts-highlight-once language "[1]" "(number @number") -1))))
        (run-check "After RESET-TREESITTER-GRAMMARS an old engine falls back safely"
          (progn
            (reset-treesitter-grammars)
            (let ((edited (copy-seq lines)))
              (setf (aref edited 0) "{ ")
              (and (equal (all-spans engine edited) (all-spans (pure :json) edited))
                   (eq (syntax-engine-backend engine) :pure)
                   (eq (syntax-engine-backend (make-syntax-engine :json)) :tree-sitter)))))))
    (let ((directory (install-grammar grammar (merge-pathnames "predicates/" scratch)
                                      *predicate-query*)))
      (with-grammar-directory (directory)
        (run-check "Query predicates are honoured, and later patterns win on a node"
          (let ((engine (make-syntax-engine :json))
                (text (doc "[\"ALPHA_1\", \"beta\", 42, 7, 9, 13, 55, \"123\", \"http://x\", \"--\", true]")))
            (and (eq (syntax-engine-backend engine) :tree-sitter)
                 (expect-kinds engine text 0
                               "\"ALPHA_1\"" :keyword    ; #match? with \d in a class
                               "\"beta\"" :bold          ; #any-eq?
                               "42" :type                ; #eq?
                               "7" :function             ; #any-of?
                               "55" :directive           ; #not-any-of?
                               "9" :number               ; @spell is not a highlight
                               "13" :number              ; an unknown predicate disables its pattern
                               "\"123\"" :comment        ; #lua-match?
                               "\"http://x\"" :link      ; #contains?
                               "\"--\"" :heading         ; #not-match?
                               "true" :constant))))))
    (let ((directory (install-grammar grammar (merge-pathnames "broken/" scratch)
                                      "(no_such_node) @keyword")))
      (with-grammar-directory (directory)
        (run-check "A query the grammar rejects means the Lisp scanner, with a reason"
          (and (eq (syntax-engine-backend (make-syntax-engine :json)) :pure)
               (search "does not compile" (treesitter-last-error))
               (search "unknown node type" (treesitter-last-error))))))
    (let ((directory (install-grammar grammar (merge-pathnames "bare/" scratch))))
      (with-grammar-directory (directory)
        (run-check "A grammar without a highlights.scm means the Lisp scanner, with a reason"
          (and (find-treesitter-grammar :json)
               (eq (syntax-engine-backend (make-syntax-engine :json :backend :tree-sitter)) :pure)
               (search "highlights.scm" (treesitter-last-error))))))))

(defun treesitter-tests ()
  (cond
    ((null *shim*)
     (format t "~&[NOTE] build/libgenerix_ts.so is not built: the tree-sitter checks were skipped.~%")
     (run-check "Without the shim every engine uses the Lisp scanners"
       (let ((engine (make-syntax-engine :c :backend :tree-sitter)))
         (and (null (ignore-errors (load-treesitter-library "/nonexistent/libgenerix_ts.so")))
              (eq (syntax-engine-backend engine) :pure)
              (equal (all-spans engine *c-document*) (all-spans (pure :c) *c-document*))))))
    (t
     (with-temp-dir (scratch "syntax-grammars-")
       (let ((empty (ensure-directories-exist (merge-pathnames "empty/" scratch)))
             ;; Looked up before the tests point the search elsewhere.
             (grammar (ignore-errors (find-treesitter-grammar :json))))
         (shim-tests empty)
         (cond ((and grammar (treesitter-available-p))
                (grammar-tests grammar scratch))
               (t (format t "~&[NOTE] No JSON grammar is installed (GENERIX_TS_GRAMMAR_DIR): ~
                             the checks that parse with tree-sitter were skipped.~%"))))))))

(with-checks ("Syntax engine")
  (interface-tests)
  (detection-tests)
  (lisp-tests)
  (c-tests)
  (markdown-tests)
  (shell-tests)
  (toml-tests)
  (json-tests)
  (engine-tests)
  (repository-tests)
  (robustness-tests)
  (treesitter-tests))
