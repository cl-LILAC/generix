;;;; syntax-engine.lisp: language detection, syntax highlighting, document
;;;; outline and fold ranges for the Workbench editor.
;;;;
;;;; Everything works in plain SBCL. Each language has a line scanner written
;;;; in Lisp that paints token kinds into a byte buffer and returns the state
;;;; the next line starts in (inside a block comment, a string, a fenced code
;;;; block, a here-document ...). An engine caches that state per line and
;;;; notices edits by the identity of the line strings, so a redraw after an
;;;; edit rescans only from the edited line on.
;;;;
;;;; Tree-sitter is optional. When build/libgenerix_ts.so (c/ts_shim.c) is
;;;; present and a grammar library with a highlight query is installed, an
;;;; engine highlights through tree-sitter instead. Without either it uses the
;;;; Lisp scanners, with no difference for the caller. Outline and fold ranges
;;;; always come from the Lisp scanners.
;;;;
;;;; The file depends on nothing else in Generix.

(defpackage #:generix.syntax
  (:use #:cl)
  (:export
   ;; Languages and token kinds
   #:*languages* #:detect-language
   #:*token-kinds* #:token-kind-p
   ;; Engines
   #:syntax-engine #:syntax-engine-p #:make-syntax-engine
   #:syntax-engine-language #:syntax-engine-backend
   #:syntax-highlight-line #:syntax-highlight-range #:syntax-fill-spans
   #:syntax-document-outline #:syntax-fold-ranges #:syntax-invalidate
   ;; Tree-sitter
   #:load-treesitter-library #:treesitter-available-p #:treesitter-version
   #:treesitter-last-error
   #:*treesitter-grammar-directories* #:treesitter-grammar-directories
   #:find-treesitter-grammar #:load-treesitter-grammar #:reset-treesitter-grammars
   #:*treesitter-languages* #:*treesitter-max-bytes*))
(in-package #:generix.syntax)

;;; ---------------------------------------------------------------------------
;;; Token kinds
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *kind-names*
    #(:plain :keyword :function :type :string :comment :number :constant :operator
      :punctuation :heading :bold :link :checkbox-open :checkbox-done :directive)
    "Token kinds by id. c/ts_shim.c uses the same ids."))

(defparameter *token-kinds*
  '(:keyword :function :type :string :comment :number :constant :operator :punctuation
    :heading :bold :link :checkbox-open :checkbox-done :directive :plain)
  "Every kind a highlight span can have.
:BOLD is any emphasised markup, italic included. :PLAIN appears only in spans
made by SYNTAX-FILL-SPANS or with :FILL T: text that no span covers is plain.")

(defun token-kind-p (object)
  "True when OBJECT is one of *TOKEN-KINDS*."
  (and (member object *token-kinds* :test #'eq) t))

(defparameter *languages* '(:lisp :c :markdown :shell :toml :json :plain)
  "The languages DETECT-LANGUAGE can return and MAKE-SYNTAX-ENGINE accepts.
:C covers C and C++. :PLAIN has no highlighting, outline or folds.")

(defmacro k (kind)
  "The id of the token kind KIND, as a constant."
  (or (position kind *kind-names*) (error "Unknown token kind ~S." kind)))

(deftype paint-buffer () '(simple-array (unsigned-byte 8) (*)))

(declaim (inline mark))
(defun mark (buffer start end kind)
  "Paint columns START to END of the line with KIND. No effect without a buffer."
  (declare (type (or null paint-buffer) buffer) (type fixnum start end)
           (type (unsigned-byte 8) kind))
  (when (and buffer (< start end))
    (fill buffer kind :start start :end (min end (length buffer))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Character and token helpers
;;; ---------------------------------------------------------------------------

(declaim (inline ws-char-p ident-start-p ident-char-p))
(defun ws-char-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Return) (char= ch #\Page)))

(defun ident-start-p (ch)
  (or (alpha-char-p ch) (char= ch #\_)))

(defun ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_)))

(defun token= (line start end word)
  (declare (type simple-string line word) (type fixnum start end))
  (and (= (- end start) (length word)) (string= line word :start1 start :end1 end)))

(defun token-equal (line start end word)
  (declare (type simple-string line word) (type fixnum start end))
  (and (= (- end start) (length word)) (string-equal line word :start1 start :end1 end)))

(defun string-at-p (line start prefix)
  (declare (type simple-string line prefix) (type fixnum start))
  (let ((end (+ start (length prefix))))
    (and (<= end (length line)) (string= line prefix :start1 start :end1 end))))

(defun run-end (line start ch)
  "The index after the run of CH that starts at START."
  (declare (type simple-string line) (type fixnum start))
  (or (position ch line :start start :test #'char/=) (length line)))

(defun skip-ws (line start)
  (declare (type simple-string line) (type fixnum start))
  (or (position-if-not #'ws-char-p line :start start) (length line)))

(defun line-continued-p (line)
  "True when LINE ends with a backslash."
  (declare (type simple-string line))
  (let ((n (length line)))
    (and (plusp n) (char= (schar line (1- n)) #\\))))

(defun quoted-end (line start quote)
  "START is inside a literal that QUOTE closes and in which a backslash
escapes. Returns the index after the closing quote, or NIL."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((char= ch #\\) (incf i 2))
                     ((char= ch quote) (return-from quoted-end (1+ i)))
                     (t (incf i)))))
    nil))

(defun word-set (test &rest words)
  (let ((table (make-hash-table :test test :size (max 16 (* 2 (length words))))))
    (dolist (word words table)
      (setf (gethash word table) t))))

;;; A scanner is a function of (LINE STATE BUFFER SINK). LINE is a simple
;;; string. STATE is what the previous line returned, or :START for the first
;;; line. BUFFER is the paint buffer or NIL. SINK is NIL or a function of
;;; (EVENT START END DATA) that receives the structure events the outline and
;;; fold builders need. The scanner returns the state for the next line.

;;; ---------------------------------------------------------------------------
;;; Lisp
;;; ---------------------------------------------------------------------------

(defparameter *lisp-definers*
  '(("defun" . :defun) ("defmacro" . :defmacro) ("defgeneric" . :defgeneric)
    ("defmethod" . :defmethod) ("defclass" . :defclass) ("defstruct" . :defstruct)
    ("deftype" . :deftype) ("defvar" . :defvar) ("defparameter" . :defparameter)
    ("defconstant" . :defconstant) ("defglobal" . :defglobal) ("defpackage" . :defpackage)
    ("defsetf" . :defsetf) ("define-condition" . :define-condition)
    ("define-compiler-macro" . :define-compiler-macro)
    ("define-modify-macro" . :define-modify-macro)
    ("define-setf-expander" . :define-setf-expander)
    ("define-symbol-macro" . :define-symbol-macro)
    ("define-method-combination" . :define-method-combination)
    ;; CL -> GLSL shader DSL definers
    ("define-shader" . :define-shader)
    ("define-shader-fn" . :define-shader-fn)
    ("define-shader-macro" . :define-shader-macro))
  "Defining forms whose own name is the outline kind. Others are :DEFINITION.")

(defparameter *lisp-not-definers*
  (word-set 'equalp "default" "defaults" "defer" "deferred" "deflate" "defeat" "defect"
            "defend" "defense" "defined" "definition" "definitions" "defrost"))

(defparameter *lisp-specials*
  (word-set 'equalp
            "block" "catch" "eval-when" "flet" "function" "go" "if" "labels" "let" "let*"
            "load-time-value" "locally" "macrolet" "multiple-value-call"
            "multiple-value-prog1" "progn" "progv" "quote" "return-from" "setq"
            "symbol-macrolet" "tagbody" "the" "throw" "unwind-protect"
            "and" "or" "when" "unless" "cond" "case" "ccase" "ecase" "typecase" "ctypecase"
            "etypecase" "loop" "do" "do*" "dolist" "dotimes" "do-symbols"
            "do-external-symbols" "do-all-symbols" "return" "prog" "prog*" "prog1" "prog2"
            "lambda" "setf" "psetf" "psetq" "incf" "decf" "push" "pushnew" "pop" "rotatef"
            "shiftf" "remf" "multiple-value-bind" "multiple-value-setq"
            "multiple-value-list" "nth-value" "destructuring-bind" "handler-case"
            "handler-bind" "restart-case" "restart-bind" "ignore-errors" "declare"
            "declaim" "proclaim" "in-package" "assert" "check-type" "time" "trace"
            "untrace" "step" "print-unreadable-object" "pprint-logical-block"
            ;; CHROMA GBC DSL & SM83 macro-assembler special forms
            "goal" "go-state" "with-chroma-program" "with-section"
            "wait-vblank" "lcd-off" "lcd-on" "emit-oam-dma-routine"
            "import-uge-song" "org" "db" "dw" "ds" "lbl"
            ;; glisp / CL shader DSL control forms
            "while" "break" "continue" "for" "discard" "swizzle"))

(defparameter *lisp-shader-types*
  (word-set 'equalp
            "vec2" "vec3" "vec4" "ivec2" "ivec3" "ivec4" "bvec2" "bvec3" "bvec4"
            "mat2" "mat3" "mat4" "sampler2d")
  "Vector, matrix, and sampler constructors in the CL shader DSL.")

(defparameter *lisp-shader-builtins*
  (word-set 'equalp
            "mix" "smoothstep" "clamp" "fract" "step" "sample" "texel-fetch"
            "texture-lod" "tex-size" "dot" "cross" "normalize" "length" "distance"
            "reflect" "refract" "fwidth" "dfdx" "dfdy" "inversesqrt" "radians"
            "degrees" "transpose" "determinant" "inverse" "imod")
  "Built-in GLSL math and sampling functions in the CL shader DSL.")

(declaim (inline lisp-terminator-p))
(defun lisp-terminator-p (ch)
  (case ch
    ((#\Space #\Tab #\Return #\Page #\Newline #\( #\) #\" #\; #\' #\` #\,) t)
    (t nil)))

(defun lisp-token-end (line start)
  "The index after the token that starts at START."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((char= ch #\\) (setf i (min n (+ i 2))))
                     ((char= ch #\|)
                      (let ((close (position #\| line :start (1+ i))))
                        (setf i (if close (1+ close) n))))
                     ((lisp-terminator-p ch) (return))
                     (t (incf i)))))
    i))

(defun lisp-comment-end (line start depth)
  "START is inside a block comment nested DEPTH deep. Returns the index after
the bar and hash that close it, or NIL and the depth the line ends at."
  (declare (type simple-string line) (type fixnum start depth))
  (let ((n (length line)) (i start))
    (declare (type fixnum n i))
    (loop while (< i (1- n))
          do (let ((a (schar line i)) (b (schar line (1+ i))))
               (cond ((and (char= a #\|) (char= b #\#))
                      (incf i 2)
                      (decf depth)
                      (when (zerop depth)
                        (return-from lisp-comment-end (values i 0))))
                     ((and (char= a #\#) (char= b #\|))
                      (incf i 2)
                      (incf depth))
                     (t (incf i)))))
    (values nil depth)))

(defun lisp-number-p (line start end)
  "True when the token is an integer, a ratio or a float."
  (declare (type simple-string line) (type fixnum start end))
  (let ((i start))
    (declare (type fixnum i))
    (flet ((digits ()
             (let ((from i))
               (loop while (and (< i end) (digit-char-p (schar line i)))
                     do (incf i))
               (> i from)))
           (peek ()
             (and (< i end) (schar line i))))
      (when (member (peek) '(#\+ #\-))
        (incf i))
      (let ((int (digits)))
        (cond ((and int (eql (peek) #\/))
               (incf i)
               (and (digits) (= i end)))
              (t
               (let ((fraction nil))
                 (when (eql (peek) #\.)
                   (incf i)
                   (setf fraction (digits)))
                 (when (or int fraction)
                   (when (and (peek) (find (peek) "esfdlESFDL"))
                     (incf i)
                     (when (member (peek) '(#\+ #\-))
                       (incf i))
                     (unless (digits)
                       (return-from lisp-number-p nil)))
                   (= i end)))))))))

(defun lisp-definer (name)
  "When NAME names a defining form, return its outline kind and the kind id to
paint the defined name with."
  (declare (type simple-string name))
  (let ((known (cdr (assoc name *lisp-definers* :test #'string-equal)))
        (n (length name)))
    (when (or known
              (string-equal name "define")
              (and (> n 7) (string-equal name "define-" :end1 7))
              (and (> n 4) (string-equal name "def-" :end1 4))
              (and (> n 3) (string-equal name "def" :end1 3)
                   (not (find #\- name))
                   (not (gethash name *lisp-not-definers*))))
      (flet ((mentions (&rest parts)
               (some (lambda (part) (search part name :test #'char-equal)) parts)))
        (values (or known :definition)
                (cond ((mentions "class" "struct" "type" "condition" "package") (k :type))
                      ((mentions "var" "parameter" "constant" "global" "symbol-macro")
                       (k :constant))
                      (t (k :function))))))))

(defun scan-lisp (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let ((n (length line)) (i 0)
        (head nil)              ; the next token is the first of a list
        (pending nil)           ; kind id for the name a defining form expects
        (pending-kind nil)      ; its outline kind
        (pending-list nil)      ; the name is inside a list: (setf name), (name options)
        (pending-setf nil))
    (declare (type fixnum n i))
    (cond ((eq state :string)
           (let ((end (quoted-end line 0 #\")))
             (mark buffer 0 (or end n) (k :string))
             (if end (setf i end) (return-from scan-lisp :string))))
          ((integerp state)
           (multiple-value-bind (end depth) (lisp-comment-end line 0 state)
             (mark buffer 0 (or end n) (k :comment))
             (if end (setf i end) (return-from scan-lisp depth)))))
    (flet ((definition-name (start end)
             (mark buffer start end pending)
             (when sink
               (funcall sink (cond (pending-setf :def-setf) (pending-list :def-list) (t :def))
                        start end pending-kind))
             (setf pending nil)))
      (loop while (< i n)
            do (let ((ch (schar line i)))
                 (cond
                   ((ws-char-p ch) (incf i))
                   ((char= ch #\;)
                    (mark buffer i n (k :comment))
                    (setf i n))
                   ((char= ch #\")
                    (let ((end (quoted-end line (1+ i) #\")))
                      (mark buffer i (or end n) (k :string))
                      (when (and pending end (not pending-list) sink)
                        (funcall sink :def (1+ i) (1- end) pending-kind))
                      (setf pending nil head nil)
                      (if end (setf i end) (return-from scan-lisp :string))))
                   ((char= ch #\()
                    (when sink (funcall sink :open i (1+ i) nil))
                    (mark buffer i (1+ i) (k :punctuation))
                    (if (and pending (not pending-list))
                        (setf pending-list t)
                        (setf pending nil))
                    (setf head t)
                    (incf i))
                   ((char= ch #\))
                    (when sink (funcall sink :close i (1+ i) nil))
                    (mark buffer i (1+ i) (k :punctuation))
                    (setf pending nil head nil)
                    (incf i))
                   ((or (char= ch #\') (char= ch #\`))
                    (mark buffer i (1+ i) (k :operator))
                    (setf pending nil head nil)
                    (incf i))
                   ((char= ch #\,)
                    (let ((end (if (and (< (1+ i) n) (find (schar line (1+ i)) "@."))
                                   (+ i 2)
                                   (1+ i))))
                      (mark buffer i end (k :operator))
                      (setf pending nil head nil i end)))
                   ((char= ch #\#)
                    (let ((next (if (< (1+ i) n) (schar line (1+ i)) #\Space)))
                      (case next
                        (#\|
                         (multiple-value-bind (end depth) (lisp-comment-end line (+ i 2) 1)
                           (mark buffer i (or end n) (k :comment))
                           (if end (setf i end) (return-from scan-lisp depth))))
                        (#\\
                         (let ((end (min n (+ i 3))))
                           (when (and (< (+ i 2) n) (alphanumericp (schar line (+ i 2))))
                             (setf end (lisp-token-end line (+ i 2))))
                           (mark buffer i end (k :string))
                           (setf i end pending nil head nil)))
                        (#\'
                         (mark buffer i (+ i 2) (k :operator))
                         (setf i (+ i 2) pending nil head nil))
                        ((#\+ #\-)
                         (let ((end (+ i 2)))
                           (when (and (< end n) (not (lisp-terminator-p (schar line end))))
                             (setf end (lisp-token-end line end)))
                           (mark buffer i end (k :directive))
                           (setf i end)))
                        (#\:
                         (let ((end (max (min n (+ i 2)) (lisp-token-end line (min n (+ i 2))))))
                           (cond (pending
                                  (mark buffer i (+ i 2) pending)
                                  (definition-name (min end (+ i 2)) end))
                                 (t (mark buffer i end (k :constant))))
                           (setf i end head nil)))
                        ((#\x #\X #\b #\B #\o #\O)
                         (let ((end (lisp-token-end line (+ i 2))))
                           (mark buffer i end (k :number))
                           (setf i end pending nil head nil)))
                        (#\!
                         (cond ((zerop i)
                                (mark buffer 0 n (k :comment))
                                (setf i n))
                               (t (mark buffer i (1+ i) (k :operator))
                                  (incf i))))
                        (#\(
                         (mark buffer i (1+ i) (k :punctuation))
                         (incf i))
                        (t
                         (let ((digits (or (position-if-not #'digit-char-p line :start (1+ i))
                                           n)))
                           (cond ((and (> digits (1+ i)) (< digits n)
                                       (char-equal (schar line digits) #\r))
                                  (let ((end (lisp-token-end line digits)))
                                    (mark buffer i end (k :number))
                                    (setf i end)))
                                 (t (let ((end (min n (1+ digits))))
                                      (mark buffer i end (k :operator))
                                      (setf i end))))
                           (setf pending nil head nil))))))
                   (t
                    (let ((end (max (1+ i) (lisp-token-end line i))))
                      (cond
                        ((not (or buffer sink)))
                        (pending
                         (if (and pending-list (not pending-setf) (token-equal line i end "setf"))
                             (setf pending-setf t)
                             (definition-name i end)))
                        ((char= ch #\:) (mark buffer i end (k :constant)))
                        ((lisp-number-p line i end) (mark buffer i end (k :number)))
                        ((char= ch #\&) (mark buffer i end (k :keyword)))
                        (head
                         (let* ((colon (position #\: line :start i :end end :from-end t))
                                (name (subseq line (if colon (1+ colon) i) end)))
                           (multiple-value-bind (kind paint) (lisp-definer name)
                             (cond (kind
                                    (mark buffer i end (k :keyword))
                                    (setf pending paint pending-kind kind
                                          pending-list nil pending-setf nil))
                                   ((or (gethash name *lisp-specials*)
                                        (and (> (length name) 5)
                                             (string-equal name "with-" :end1 5)))
                                    (mark buffer i end (k :keyword)))
                                   ((gethash name *lisp-shader-types*)
                                    (mark buffer i end (k :type)))
                                   ((gethash name *lisp-shader-builtins*)
                                    (mark buffer i end (k :function)))))))
                        ((or (token-equal line i end "t") (token-equal line i end "nil"))
                         (mark buffer i end (k :constant)))
                        ((and (> (- end i) 2) (char= ch #\+) (char= (schar line (1- end)) #\+))
                         (mark buffer i end (k :constant))))
                      (setf head nil i end)))))))
    nil))

;;; ---------------------------------------------------------------------------
;;; C and C++
;;; ---------------------------------------------------------------------------

(defparameter *c-keywords*
  (word-set 'equal
            "auto" "break" "case" "const" "continue" "default" "do" "else" "enum" "extern"
            "for" "goto" "if" "inline" "register" "restrict" "return" "sizeof" "static"
            "struct" "switch" "typedef" "typeof" "union" "volatile" "while"
            "_Alignas" "_Alignof" "_Atomic" "_Generic" "_Noreturn" "_Static_assert"
            "_Thread_local"
            "alignas" "alignof" "and" "and_eq" "asm" "bitand" "bitor" "catch" "class" "compl"
            "concept" "const_cast" "consteval" "constexpr" "constinit" "co_await"
            "co_return" "co_yield" "decltype" "delete" "dynamic_cast" "explicit" "export"
            "final" "friend" "mutable" "namespace" "new" "noexcept" "not" "not_eq"
            "operator" "or" "or_eq" "override" "private" "protected" "public"
            "reinterpret_cast" "requires" "static_assert" "static_cast" "template" "this"
            "thread_local" "throw" "try" "typeid" "typename" "using" "virtual" "xor"
            "xor_eq"
            ;; GLSL ES qualifiers & control keywords
            "uniform" "precision" "highp" "mediump" "lowp" "discard" "varying" "attribute" "layout"))

(defparameter *c-types*
  (word-set 'equal
            "void" "char" "short" "int" "long" "float" "double" "signed" "unsigned" "bool"
            "_Bool" "_Complex" "_Imaginary" "wchar_t" "char8_t" "char16_t" "char32_t"
            "FILE" "va_list" "DIR"
            ;; GLSL ES vector, matrix, and sampler types
            "vec2" "vec3" "vec4" "ivec2" "ivec3" "ivec4" "bvec2" "bvec3" "bvec4"
            "mat2" "mat3" "mat4" "sampler2D"))

(defparameter *c-constants*
  (word-set 'equal "NULL" "true" "false" "nullptr" "EOF" "stdin" "stdout" "stderr" "errno"))

(defparameter *c-tag-keywords*
  '(("struct" . :struct) ("union" . :union) ("enum" . :enum) ("class" . :class)
    ("namespace" . :namespace)))

(defun c-type-name-p (word)
  (declare (type simple-string word))
  (let ((n (length word)))
    (and (> n 2) (char= (schar word (- n 2)) #\_) (char= (schar word (1- n)) #\t))))

(defun c-constant-name-p (word)
  "True for an all-capitals name such as BUFFER_SIZE."
  (declare (type simple-string word))
  (and (> (length word) 1)
       (char<= #\A (schar word 0) #\Z)
       (every (lambda (ch) (or (char<= #\A ch #\Z) (char<= #\0 ch #\9) (char= ch #\_))) word)))

(defun c-literal-prefix-p (line start end)
  (some (lambda (prefix) (token= line start end prefix))
        '("L" "u" "U" "u8" "R" "LR" "uR" "UR" "u8R")))

(defun c-number-end (line start)
  (declare (type simple-string line) (type fixnum start))
  (let* ((n (length line)) (i start)
         (hex (and (< (1+ start) n) (char= (schar line start) #\0)
                   (char-equal (schar line (1+ start)) #\x))))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((or (alphanumericp ch) (char= ch #\.) (char= ch #\_)) (incf i))
                     ((and (char= ch #\') (> i start) (< (1+ i) n)
                           (alphanumericp (schar line (1+ i))))
                      (incf i))
                     ((and (or (char= ch #\+) (char= ch #\-)) (> i start)
                           (char-equal (schar line (1- i)) (if hex #\p #\e)))
                      (incf i))
                     (t (return)))))
    i))

(defun scan-c (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let ((n (length line)) (i 0)
        (directive (eq state :directive)) ; inside a preprocessor directive
        (tag nil))                        ; the next identifier names a type
    (declare (type fixnum n i))
    (when (eq state :start)
      (setf state nil))
    (labels ((string-literal (start quote raw)
               ;; START is where the literal begins, prefix included; QUOTE is
               ;; the index of its opening quote.
               (let ((open (and raw (position #\( line :start (1+ quote)))))
                 (cond (open
                        (let* ((closer (concatenate 'string ")"
                                                    (subseq line (1+ quote) open) "\""))
                               (close (search closer line :start2 (1+ open))))
                          (mark buffer start (if close (+ close (length closer)) n) (k :string))
                          (if close
                              (setf i (+ close (length closer)))
                              (return-from scan-c (cons :raw closer)))))
                       (t
                        (let ((end (quoted-end line (1+ quote) #\")))
                          (mark buffer start (or end n) (k :string))
                          (if end
                              (setf i end)
                              (return-from scan-c (and (line-continued-p line) :string))))))))
             (event (name start end data)
               (when (and sink (not directive))
                 (funcall sink name start end data))))
      ;; Constructs left open by the previous line.
      (cond ((eq state :comment)
             (let ((close (search "*/" line)))
               (mark buffer 0 (if close (+ close 2) n) (k :comment))
               (if close (setf i (+ close 2)) (return-from scan-c :comment))))
            ((eq state :line-comment)
             (mark buffer 0 n (k :comment))
             (return-from scan-c (and (line-continued-p line) :line-comment)))
            ((eq state :string)
             (let ((end (quoted-end line 0 #\")))
               (mark buffer 0 (or end n) (k :string))
               (if end
                   (setf i end)
                   (return-from scan-c (and (line-continued-p line) :string)))))
            ((consp state)
             (let* ((closer (cdr state)) (close (search closer line)))
               (mark buffer 0 (if close (+ close (length closer)) n) (k :string))
               (if close
                   (setf i (+ close (length closer)))
                   (return-from scan-c state)))))
      ;; A preprocessor directive.
      (when (null state)
        (let ((hash (skip-ws line 0)))
          (when (and (< hash n) (char= (schar line hash) #\#))
            (let* ((word-start (skip-ws line (1+ hash)))
                   (word-end (or (position-if-not #'ident-char-p line :start word-start) n))
                   (word (subseq line word-start word-end)))
              (mark buffer hash word-end (k :directive))
              (setf i word-end)
              (flet ((is (&rest names) (member word names :test #'string=)))
                (cond ((is "include" "include_next" "import" "embed")
                       (let ((open (skip-ws line word-end)))
                         (when (and (< open n) (char= (schar line open) #\<))
                           (let ((close (position #\> line :start open)))
                             (mark buffer open (if close (1+ close) n) (k :string))
                             (setf i (if close (1+ close) n))))))
                      ((is "define" "undef")
                       (let* ((name (skip-ws line word-end))
                              (end (or (position-if-not #'ident-char-p line :start name) n)))
                         (when (< name end)
                           (mark buffer name end
                                 (if (and (< end n) (char= (schar line end) #\())
                                     (k :function)
                                     (k :constant)))
                           (when (and sink (string= word "define"))
                             (funcall sink :macro name end nil))
                           (setf i end))))
                      ((is "error" "warning")
                       (mark buffer (skip-ws line word-end) n (k :string))
                       (setf i n))
                      ((is "if" "ifdef" "ifndef")
                       (when sink (funcall sink :pp-open hash word-end nil)))
                      ((is "endif")
                       (when sink (funcall sink :pp-close hash word-end nil)))))
              (setf directive t)))))
      (loop while (< i n)
            do (let ((ch (schar line i)))
                 (cond
                   ((ws-char-p ch) (incf i))
                   ((and (char= ch #\/) (< (1+ i) n) (char= (schar line (1+ i)) #\/))
                    (mark buffer i n (k :comment))
                    (return-from scan-c (and (line-continued-p line) :line-comment)))
                   ((and (char= ch #\/) (< (1+ i) n) (char= (schar line (1+ i)) #\*))
                    (let ((close (search "*/" line :start2 (+ i 2))))
                      (mark buffer i (if close (+ close 2) n) (k :comment))
                      (if close (setf i (+ close 2)) (return-from scan-c :comment))))
                   ((char= ch #\")
                    (setf tag nil)
                    (string-literal i i nil))
                   ((char= ch #\')
                    (let ((end (or (quoted-end line (1+ i) #\') n)))
                      (mark buffer i end (k :string))
                      (setf i end tag nil)))
                   ((or (digit-char-p ch)
                        (and (char= ch #\.) (< (1+ i) n) (digit-char-p (schar line (1+ i)))))
                    (let ((end (c-number-end line i)))
                      (mark buffer i end (k :number))
                      (setf i end tag nil)))
                   ((ident-start-p ch)
                    (let ((end (or (position-if-not #'ident-char-p line :start i) n)))
                      (cond
                        ((and (< end n) (char= (schar line end) #\")
                              (c-literal-prefix-p line i end))
                         (setf tag nil)
                         (string-literal i end (char= (schar line (1- end)) #\R)))
                        ((and (< end n) (char= (schar line end) #\')
                              (c-literal-prefix-p line i end)
                              (char/= (schar line (1- end)) #\R))
                         (let ((close (or (quoted-end line (1+ end) #\') n)))
                           (mark buffer i close (k :string))
                           (setf i close tag nil)))
                        ((not (or buffer sink)) (setf i end))
                        (t
                         (let* ((word (subseq line i end))
                                (after (skip-ws line end))
                                (kind (cond ((gethash word *c-keywords*) :keyword)
                                            ((or tag (gethash word *c-types*)
                                                 (c-type-name-p word))
                                             :type)
                                            ((gethash word *c-constants*) :constant)
                                            ((and (< after n) (char= (schar line after) #\())
                                             :function)
                                            ((c-constant-name-p word) :constant)
                                            (t :plain))))
                           (mark buffer i end (ecase kind
                                                (:keyword (k :keyword))
                                                (:type (k :type))
                                                (:constant (k :constant))
                                                (:function (k :function))
                                                (:plain (k :plain))))
                           (event :word i end kind)
                           (setf tag (and (eq kind :keyword)
                                          (or (assoc word *c-tag-keywords* :test #'string=)
                                              (string= word "typename"))
                                          t)
                                 i end))))))
                   ((find ch "{}()[];,")
                    (mark buffer i (1+ i) (k :punctuation))
                    (event :punct i (1+ i) nil)
                    (setf tag nil)
                    (incf i))
                   ((find ch "+-*/%=<>!&|^~?:.")
                    (let ((end (1+ i)))
                      (loop while (and (< end n)
                                       (find (schar line end) "+-*/%=<>!&|^~?:.")
                                       (not (and (char= (schar line end) #\/) (< (1+ end) n)
                                                 (find (schar line (1+ end)) "/*")))
                                       (not (and (char= (schar line end) #\.) (< (1+ end) n)
                                                 (digit-char-p (schar line (1+ end))))))
                            do (incf end))
                      (mark buffer i end (k :operator))
                      (event :punct i end nil)
                      (setf i end tag nil)))
                   (t (incf i)))))
      (and directive (line-continued-p line) :directive))))

;;; ---------------------------------------------------------------------------
;;; Markdown
;;; ---------------------------------------------------------------------------

(defun md-delimiter-p (line marker)
  "True when LINE is MARKER, three characters, and then only white space."
  (declare (type simple-string line marker))
  (and (string-at-p line 0 marker)
       (= (skip-ws line 3) (length line))))

(defun md-rule-p (line start ch)
  "True for a thematic break made of CH from START on."
  (declare (type simple-string line) (type fixnum start))
  (let ((count 0))
    (loop for i from start below (length line)
          do (let ((c (schar line i)))
               (cond ((char= c ch) (incf count))
                     ((not (ws-char-p c)) (return-from md-rule-p nil)))))
    (>= count 3)))

(defun md-fence-close-p (line indent ch count)
  (declare (type simple-string line) (type fixnum indent count))
  (let ((n (length line)))
    (and (<= indent 3) (< indent n) (char= (schar line indent) ch)
         (let ((end (run-end line indent ch)))
           (and (>= (- end indent) count) (= (skip-ws line end) n))))))

(defun md-heading-text (line start)
  "The range of the title of an ATX heading whose marks end at START."
  (declare (type simple-string line) (type fixnum start))
  (let* ((n (length line))
         (a (skip-ws line start))
         (b (or (position-if-not #'ws-char-p line :from-end t) -1)))
    (setf b (1+ b))
    (when (< a b)
      ;; A closing run of marks counts only after a space.
      (let ((marks (position #\# line :end b :from-end t :test #'char/=)))
        (when (and marks (< marks (1- b)) (>= marks a) (ws-char-p (schar line marks)))
          (setf b (1+ (or (position-if-not #'ws-char-p line :end marks :from-end t) (1- a)))))))
    (values (min a n) (max a b))))

(defun md-code-close (line start run)
  "The index of the run of exactly RUN backquotes at or after START, or NIL."
  (declare (type simple-string line) (type fixnum start run))
  (let ((j start))
    (loop
      (let ((open (position #\` line :start j)))
        (unless open (return nil))
        (let ((end (run-end line open #\`)))
          (when (= (- end open) run) (return open))
          (setf j end))))))

(defun md-bracket-close (line start open close)
  "START is inside a bracket pair. Returns the index of the CLOSE that ends it."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start) (depth 1))
    (declare (type fixnum n i depth))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((char= ch #\\) (incf i 2))
                     ((char= ch open) (incf depth) (incf i))
                     ((char= ch close)
                      (decf depth)
                      (when (zerop depth) (return-from md-bracket-close i))
                      (incf i))
                     (t (incf i)))))
    nil))

(defun md-emphasis-close (line start ch run)
  "The index of the run of RUN CH characters that closes emphasis opened
before START, or NIL."
  (declare (type simple-string line) (type fixnum start run))
  (let ((n (length line)) (j start))
    (declare (type fixnum n j))
    (loop while (< j n)
          do (let ((c (schar line j)))
               (cond ((char= c #\\) (incf j 2))
                     ((char= c #\`)
                      (let* ((end (run-end line j #\`))
                             (close (md-code-close line end (- end j))))
                        (setf j (if close (+ close (- end j)) end))))
                     ((char= c ch)
                      (let ((end (run-end line j ch)))
                        (when (and (= (- end j) run)
                                   (not (ws-char-p (schar line (1- j))))
                                   (or (char= ch #\*) (= end n)
                                       (not (alphanumericp (schar line end)))))
                          (return-from md-emphasis-close j))
                        (setf j end)))
                     (t (incf j)))))
    nil))

(defun md-url-end (line start)
  (declare (type simple-string line) (type fixnum start))
  (let ((end (or (position-if (lambda (ch) (or (ws-char-p ch) (find ch "<>\""))) line
                              :start start)
                 (length line))))
    (loop while (and (> end (1+ start)) (find (schar line (1- end)) ".,;:!?)'"))
          do (decf end))
    end))

(defun md-link (line start bracket buffer)
  "BRACKET is the index of an opening square bracket and START where the link
would begin (an image has an exclamation mark first). Paints a link and
returns the index to go on from."
  (declare (type simple-string line) (type fixnum start bracket))
  (let ((n (length line)))
    (if (and (= start bracket) (< (1+ bracket) n) (char= (schar line (1+ bracket)) #\[))
        ;; [[wiki link]]
        (let ((close (search "]]" line :start2 (+ bracket 2))))
          (cond (close (mark buffer bracket (+ close 2) (k :link))
                       (+ close 2))
                (t (1+ bracket))))
        (let ((close (md-bracket-close line (1+ bracket) #\[ #\])))
          (cond ((null close) (1+ bracket))
                ((and (< (1+ close) n) (char= (schar line (1+ close)) #\())
                 (let ((paren (md-bracket-close line (+ close 2) #\( #\))))
                   (cond (paren (mark buffer start (1+ paren) (k :link))
                                (1+ paren))
                         (t (1+ bracket)))))
                ((and (< (1+ close) n) (char= (schar line (1+ close)) #\[))
                 (let ((reference (position #\] line :start (+ close 2))))
                   (cond (reference (mark buffer start (1+ reference) (k :link))
                                    (1+ reference))
                         (t (1+ bracket)))))
                (t (1+ bracket)))))))

(defun md-inline (line start buffer)
  "Paint the inline markup from START on. Returns the state the line ends in."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start) (closers '()))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i))
                   (closer (and closers (assoc i closers))))
               (cond
                 (closer (setf i (cdr closer)))
                 ((char= ch #\\) (incf i 2))
                 ((char= ch #\`)
                  (let* ((end (run-end line i #\`))
                         (run (- end i))
                         (close (md-code-close line end run)))
                    (cond (close (mark buffer i (+ close run) (k :string))
                                 (setf i (+ close run)))
                          (t (setf i end)))))
                 ((char= ch #\<)
                  (cond ((string-at-p line i "<!--")
                         (let ((close (search "-->" line :start2 (+ i 4))))
                           (mark buffer i (if close (+ close 3) n) (k :comment))
                           (if close
                               (setf i (+ close 3))
                               (return-from md-inline :comment))))
                        ((or (string-at-p line i "<http://") (string-at-p line i "<https://")
                             (string-at-p line i "<mailto:"))
                         (let ((close (position #\> line :start i)))
                           (cond (close (mark buffer i (1+ close) (k :link))
                                        (setf i (1+ close)))
                                 (t (incf i)))))
                        (t (incf i))))
                 ((char= ch #\[)
                  (setf i (md-link line i i buffer)))
                 ((and (char= ch #\!) (< (1+ i) n) (char= (schar line (1+ i)) #\[))
                  (setf i (md-link line i (1+ i) buffer)))
                 ((or (char= ch #\*) (char= ch #\_))
                  (let* ((end (run-end line i ch))
                         (run (- end i)))
                    (when (and (<= run 3) (< end n) (not (ws-char-p (schar line end)))
                               (or (char= ch #\*) (zerop i)
                                   (not (alphanumericp (schar line (1- i))))))
                      (let ((close (md-emphasis-close line end ch run)))
                        (when close
                          (mark buffer i (+ close run) (k :bold))
                          (push (cons close (+ close run)) closers))))
                    (setf i end)))
                 ((and (char= ch #\h)
                       (or (string-at-p line i "http://") (string-at-p line i "https://"))
                       (or (zerop i) (not (alphanumericp (schar line (1- i))))))
                  (let ((end (md-url-end line i)))
                    (mark buffer i end (k :link))
                    (setf i end)))
                 (t (incf i)))))
    nil))

(defun md-prefix (line buffer)
  "Paint block quote marks, a list mark and a task checkbox. Returns the index
where the inline text starts."
  (declare (type simple-string line))
  (let* ((n (length line)) (i (skip-ws line 0)))
    (declare (type fixnum n i))
    (loop while (and (< i n) (char= (schar line i) #\>))
          do (mark buffer i (1+ i) (k :punctuation))
             (setf i (skip-ws line (1+ i))))
    (when (< i n)
      (let* ((ch (schar line i))
             (marker-end
               (cond ((and (find ch "-*+") (< (1+ i) n) (ws-char-p (schar line (1+ i))))
                      (1+ i))
                     ((digit-char-p ch)
                      (let ((d (or (position-if-not #'digit-char-p line :start i) n)))
                        (and (< (1+ d) n) (<= (- d i) 9) (find (schar line d) ".)")
                             (ws-char-p (schar line (1+ d)))
                             (1+ d)))))))
        (when marker-end
          (mark buffer i marker-end (k :punctuation))
          (setf i (skip-ws line marker-end))
          (when (and (< (+ i 2) n) (char= (schar line i) #\[) (char= (schar line (+ i 2)) #\])
                     (or (= (+ i 3) n) (ws-char-p (schar line (+ i 3)))))
            (let ((box (schar line (1+ i))))
              (cond ((char= box #\Space)
                     (mark buffer i (+ i 3) (k :checkbox-open))
                     (incf i 3))
                    ((char-equal box #\x)
                     (mark buffer i (+ i 3) (k :checkbox-done))
                     (incf i 3))))))))
    i))

(defun md-frontmatter-line (line buffer)
  (declare (type simple-string line))
  (let* ((n (length line)) (start (skip-ws line 0)))
    (cond ((>= start n))
          ((char= (schar line start) #\#) (mark buffer start n (k :comment)))
          (t (let ((colon (position #\: line :start start)))
               (when (and colon (> colon start)
                          (every (lambda (ch) (or (alphanumericp ch) (find ch "_-.")))
                                 (subseq line start colon)))
                 (mark buffer start colon (k :keyword))
                 (mark buffer colon (1+ colon) (k :punctuation))))))))

(defun scan-markdown (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let* ((n (length line))
         (first (eq state :start))
         (state (if first nil state))
         (indent (skip-ws line 0))
         (i 0))
    (declare (type fixnum n indent i))
    (cond
      ((eq state :frontmatter)
       (cond ((or (md-delimiter-p line "---") (md-delimiter-p line "..."))
              (mark buffer 0 n (k :punctuation))
              nil)
             (t (md-frontmatter-line line buffer)
                :frontmatter)))
      ((consp state)
       (destructuring-bind (ch count) (rest state)
         (cond ((md-fence-close-p line indent ch count)
                (mark buffer indent n (k :punctuation))
                nil)
               (t (mark buffer 0 n (k :string))
                  state))))
      (t
       (when (eq state :comment)
         (let ((close (search "-->" line)))
           (mark buffer 0 (if close (+ close 3) n) (k :comment))
           (if close
               (setf i (+ close 3))
               (return-from scan-markdown :comment))))
       (when (zerop i)
         (when (and first (md-delimiter-p line "---"))
           (mark buffer 0 n (k :punctuation))
           (return-from scan-markdown :frontmatter))
         (when (>= indent n)
           (return-from scan-markdown nil))
         (when (<= indent 3)
           (let ((ch (schar line indent)))
             (cond
               ((or (char= ch #\`) (char= ch #\~))
                (let* ((end (run-end line indent ch))
                       (count (- end indent)))
                  (when (and (>= count 3)
                             (or (char= ch #\~) (not (find #\` line :start end))))
                    (mark buffer indent end (k :punctuation))
                    (mark buffer (skip-ws line end) n (k :directive))
                    (return-from scan-markdown (list :fence ch count)))))
               ((char= ch #\#)
                (let* ((end (run-end line indent #\#))
                       (level (- end indent)))
                  (when (and (<= level 6) (or (= end n) (ws-char-p (schar line end))))
                    (mark buffer indent n (k :heading))
                    (when sink
                      (multiple-value-bind (a b) (md-heading-text line end)
                        (funcall sink :heading a b level)))
                    (return-from scan-markdown nil))))
               ((and (find ch "-*_") (md-rule-p line indent ch))
                (mark buffer indent n (k :punctuation))
                (return-from scan-markdown nil))
               ((and (char= ch #\[) (< (1+ indent) n) (char/= (schar line (1+ indent)) #\[))
                (let ((close (position #\] line :start indent)))
                  (when (and close (> close (1+ indent)) (< (1+ close) n)
                             (char= (schar line (1+ close)) #\:))
                    (mark buffer indent n (k :link))
                    (return-from scan-markdown nil)))))))
         (setf i (md-prefix line buffer)))
       (md-inline line i buffer)))))

;;; ---------------------------------------------------------------------------
;;; Shell
;;; ---------------------------------------------------------------------------

(defparameter *sh-keywords*
  (word-set 'equal "if" "then" "else" "elif" "fi" "for" "while" "until" "do" "done" "case"
            "esac" "in" "function" "select" "time" "coproc" "!"))

(defparameter *sh-declarers*
  (word-set 'equal "export" "local" "declare" "typeset" "readonly"))

(defun sh-word-end (line start)
  (declare (type simple-string line) (type fixnum start))
  (or (position-if (lambda (ch) (or (ws-char-p ch) (find ch "|&;<>()\"'`$\\"))) line
                   :start start)
      (length line)))

(defun sh-number-p (line start end)
  (declare (type simple-string line) (type fixnum start end))
  (let ((i (if (and (< start end) (find (schar line start) "+-")) (1+ start) start)))
    (and (< i end)
         (digit-char-p (schar line i))
         (loop for j from i below end
               always (or (digit-char-p (schar line j)) (char= (schar line j) #\.))))))

(defun sh-assignment (line start end)
  "When the word starts with NAME= or NAME+=, return the end of the name and
the index after the equals sign."
  (declare (type simple-string line) (type fixnum start end))
  (when (and (< start end) (ident-start-p (schar line start)))
    (let* ((name-end (or (position-if-not #'ident-char-p line :start start :end end) end))
           (j name-end))
      (when (and (< j end) (char= (schar line j) #\[))
        (let ((close (position #\] line :start j :end end)))
          (when close (setf j (1+ close)))))
      (when (and (< j end) (char= (schar line j) #\+))
        (incf j))
      (when (and (< j end) (char= (schar line j) #\=))
        (values name-end (1+ j))))))

(defun sh-brace-close (line start end)
  "START is inside a parameter expansion. The index of its closing brace."
  (declare (type simple-string line) (type fixnum start end))
  (let ((depth 1))
    (loop for i from start below end
          do (let ((ch (schar line i)))
               (cond ((char= ch #\{) (incf depth))
                     ((char= ch #\})
                      (decf depth)
                      (when (zerop depth) (return-from sh-brace-close i))))))
    nil))

(defun sh-expansion (line i end buffer)
  "LINE has a dollar sign at I. Paint the expansion that starts there, looking
no further than END, and return the index after it."
  (declare (type simple-string line) (type fixnum i end))
  (let ((next (if (< (1+ i) end) (schar line (1+ i)) #\Space)))
    (cond ((char= next #\{)
           (let ((close (sh-brace-close line (+ i 2) end)))
             (mark buffer i (if close (1+ close) end) (k :constant))
             (if close (1+ close) end)))
          ((char= next #\()
           (let ((close (and (< (+ i 2) end) (char= (schar line (+ i 2)) #\()
                             (search "))" line :start2 (+ i 3) :end2 end))))
             (cond (close
                    ;; Arithmetic: paint the delimiters and leave the inside.
                    (mark buffer i (+ i 3) (k :operator))
                    (mark buffer close (+ close 2) (k :operator))
                    (+ close 2))
                   (t (mark buffer i (1+ i) (k :operator))
                      (1+ i)))))
          ((ident-start-p next)
           (let ((stop (or (position-if-not #'ident-char-p line :start (1+ i) :end end) end)))
             (mark buffer i stop (k :constant))
             stop))
          ((or (digit-char-p next) (find next "@*#?$!-"))
           (mark buffer i (+ i 2) (k :constant))
           (+ i 2))
          (t (1+ i)))))

(defun sh-double-quoted-end (line start open buffer)
  "START is inside a double-quoted string that began at OPEN (0 when it began
on an earlier line). Paints it and the expansions in it. Returns the index
after the closing quote, or NIL."
  (declare (type simple-string line) (type fixnum start open))
  (let* ((n (length line))
         (end (quoted-end line start #\"))
         (limit (if end (1- end) n)))
    (mark buffer open (or end n) (k :string))
    (when buffer
      (let ((j start))
        (declare (type fixnum j))
        (loop while (< j limit)
              do (let ((ch (schar line j)))
                   (cond ((char= ch #\\) (incf j 2))
                         ((and (char= ch #\$) (< (1+ j) limit)
                               (let ((next (schar line (1+ j))))
                                 (or (char= next #\{) (ident-start-p next) (digit-char-p next)
                                     (find next "@*#?$!"))))
                          (setf j (max (1+ j) (sh-expansion line j limit buffer))))
                         (t (incf j)))))))
    end))

(defun sh-heredoc (line i)
  "LINE has a less-than sign at I. When a here-document starts there, return
its delimiter, whether leading tabs are stripped, the end of the operator and
the range of the delimiter word."
  (declare (type simple-string line) (type fixnum i))
  (let ((n (length line)))
    (when (and (< (1+ i) n) (char= (schar line (1+ i)) #\<)
               (not (and (< (+ i 2) n) (char= (schar line (+ i 2)) #\<))))
      (let* ((strip (and (< (+ i 2) n) (char= (schar line (+ i 2)) #\-)))
             (operator-end (if strip (+ i 3) (+ i 2)))
             (d (skip-ws line operator-end)))
        (when (< d n)
          (let ((quote (schar line d)))
            (if (or (char= quote #\') (char= quote #\"))
                (let ((close (position quote line :start (1+ d))))
                  (when (and close (> close (1+ d)))
                    (values (subseq line (1+ d) close) strip operator-end d (1+ close))))
                (let* ((s (if (char= quote #\\) (1+ d) d))
                       (e (or (position-if-not
                               (lambda (ch) (or (alphanumericp ch) (find ch "_-.")))
                               line :start s)
                              n)))
                  ;; A bare delimiter starts with a letter, so that a shift
                  ;; such as 1 << 2 never opens a here-document.
                  (when (and (< s e) (ident-start-p (schar line s)))
                    (values (subseq line s e) strip operator-end d e))))))))))

(defun sh-case-pattern-end (line)
  "When LINE starts with the pattern of a case branch, such as a|b) or
\"x y\"), return the index of the parenthesis that ends the pattern."
  (declare (type simple-string line))
  (let* ((n (length line)) (i (skip-ws line 0)) (start i))
    (declare (type fixnum n i start))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((char= ch #\\) (incf i 2))
                     ((or (char= ch #\') (char= ch #\"))
                      (let ((close (position ch line :start (1+ i))))
                        (unless close (return-from sh-case-pattern-end nil))
                        (setf i (1+ close))))
                     ((char= ch #\))
                      (return-from sh-case-pattern-end (and (> i start) i)))
                     ((ws-char-p ch)
                      ;; Spaces belong to a pattern only around a bar.
                      (let ((next (skip-ws line i)))
                        (unless (and (< next n)
                                     (or (find (schar line next) "|)")
                                         (char= (schar line (1- i)) #\|)))
                          (return-from sh-case-pattern-end nil))
                        (setf i next)))
                     ((find ch "(;&<>`$#=") (return-from sh-case-pattern-end nil))
                     (t (incf i)))))
    nil))

(defun scan-shell (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let* ((n (length line)) (i 0)
         (first (eq state :start))
         (state (if first nil state))
         (command t)       ; the next word is a command name
         (word-start t)    ; the next character begins a word
         (expect-in nil)   ; after for, select or case
         (declaring nil)   ; after export, local, ...: names follow
         (redirect nil)    ; the next word is a file name
         (naming nil)      ; after the word function
         (depth 0)         ; open parentheses
         (heredoc nil))
    (declare (type fixnum n i depth))
    (cond ((consp state)
           (destructuring-bind (delimiter strip) (rest state)
             (mark buffer 0 n (k :string))
             (return-from scan-shell
               (if (string= delimiter (if strip (string-left-trim '(#\Tab) line) line))
                   nil
                   state))))
          ((eq state :single)
           (let ((close (position #\' line)))
             (mark buffer 0 (if close (1+ close) n) (k :string))
             (if close
                 (setf i (1+ close) command nil word-start nil)
                 (return-from scan-shell :single))))
          ((eq state :double)
           (let ((end (sh-double-quoted-end line 0 0 buffer)))
             (if end
                 (setf i end command nil word-start nil)
                 (return-from scan-shell :double)))))
    (when (and first (string-at-p line 0 "#!"))
      (mark buffer 0 n (k :directive))
      (return-from scan-shell nil))
    (when (zerop i)
      ;; The pattern of a case branch is not a command.
      (let ((pattern-end (sh-case-pattern-end line)))
        (when pattern-end (setf i pattern-end))))
    (flet ((word-began ()
             ;; A word that starts with a quote or an expansion.
             (when word-start
               (if redirect (setf redirect nil) (setf command nil)))
             (setf word-start nil))
           (event (name start end)
             (when sink (funcall sink name start end nil))))
      (loop while (< i n)
            do (let ((ch (schar line i)))
                 (cond
                   ((ws-char-p ch)
                    (incf i)
                    (setf word-start t))
                   ((and (char= ch #\#) word-start)
                    (mark buffer i n (k :comment))
                    (setf i n))
                   ((char= ch #\\)
                    (word-began)
                    (setf i (min n (+ i 2))))
                   ((char= ch #\')
                    (let ((close (position #\' line :start (1+ i))))
                      (mark buffer i (if close (1+ close) n) (k :string))
                      (word-began)
                      (if close
                          (setf i (1+ close))
                          (return-from scan-shell :single))))
                   ((char= ch #\")
                    (let ((end (sh-double-quoted-end line (1+ i) i buffer)))
                      (word-began)
                      (if end
                          (setf i end)
                          (return-from scan-shell :double))))
                   ((char= ch #\$)
                    (word-began)
                    (setf i (sh-expansion line i n buffer)))
                   ((char= ch #\`)
                    (mark buffer i (1+ i) (k :operator))
                    (incf i)
                    (setf command t word-start t))
                   ((find ch "|&;")
                    (let ((end (or (position-if-not (lambda (c) (find c "|&;")) line :start i)
                                   n)))
                      (cond ((and (char= ch #\&) (< end n) (char= (schar line end) #\>))
                             ;; &> and &>> redirect.
                             (setf end (run-end line end #\>))
                             (mark buffer i end (k :operator))
                             (setf redirect t))
                            (t (mark buffer i end (k :operator))
                               (setf command t declaring nil expect-in nil redirect nil)))
                      (setf i end word-start t)))
                   ((or (char= ch #\<) (char= ch #\>))
                    (multiple-value-bind (delimiter strip operator-end from to)
                        (and (char= ch #\<) (sh-heredoc line i))
                      (cond (delimiter
                             (mark buffer i operator-end (k :operator))
                             (mark buffer from to (k :string))
                             (setf heredoc (list :heredoc delimiter strip)
                                   i to))
                            (t (let ((end (or (position-if-not (lambda (c) (find c "<>&|")) line
                                                               :start i)
                                              n)))
                                 (mark buffer i end (k :operator))
                                 (setf i end redirect t))))
                      (setf word-start t)))
                   ((char= ch #\()
                    (let ((close (and (< (1+ i) n) (char= (schar line (1+ i)) #\() command
                                      (search "))" line :start2 (+ i 2)))))
                      (cond (close
                             ;; An arithmetic command: leave the inside alone.
                             (mark buffer i (+ i 2) (k :punctuation))
                             (mark buffer close (+ close 2) (k :punctuation))
                             (setf i (+ close 2) command nil))
                            (t (mark buffer i (1+ i) (k :punctuation))
                               (incf depth)
                               ;; name=( ... ) is an array, not a subshell.
                               (setf command (not (and (plusp i)
                                                       (char= (schar line (1- i)) #\=))))
                               (incf i)))
                      (setf word-start t)))
                   ((char= ch #\))
                    (mark buffer i (1+ i) (k :punctuation))
                    ;; A closing parenthesis with nothing open ends a case pattern.
                    (if (plusp depth) (decf depth) (setf command t))
                    (setf word-start t)
                    (incf i))
                   (t
                    (let ((end (max (1+ i) (sh-word-end line i))))
                      (cond
                        ((not (or buffer sink)))
                        ((not word-start))
                        (redirect (setf redirect nil))
                        (naming
                         (mark buffer i end (k :function))
                         (event :function i end)
                         ;; The body, a brace group, comes next.
                         (setf naming nil command t))
                        (command
                         (multiple-value-bind (name-end value-start) (sh-assignment line i end)
                           (cond
                             (name-end
                              (mark buffer i name-end (k :constant))
                              (mark buffer (1- value-start) value-start (k :operator)))
                             ((token= line i end "{")
                              (mark buffer i end (k :punctuation))
                              (event :open i end))
                             ((token= line i end "}")
                              (mark buffer i end (k :punctuation))
                              (event :close i end)
                              (setf command nil))
                             ((or (token= line i end "[[") (token= line i end "["))
                              (mark buffer i end (k :punctuation))
                              (setf command nil))
                             ((gethash (subseq line i end) *sh-keywords*)
                              (mark buffer i end (k :keyword))
                              (flet ((is (&rest words)
                                       (some (lambda (word) (token= line i end word)) words)))
                                (cond ((is "for" "select" "case")
                                       (event :open i end)
                                       (setf command nil expect-in t))
                                      ((is "if" "while" "until") (event :open i end))
                                      ((is "fi" "done" "esac")
                                       (event :close i end)
                                       (setf command nil))
                                      ((is "function") (setf command nil naming t))
                                      ((is "in") (setf command nil)))))
                             ((let ((open (skip-ws line end)))
                                (and (< (1+ open) n) (char= (schar line open) #\()
                                     (char= (schar line (1+ open)) #\))))
                              (mark buffer i end (k :function))
                              (event :function i end)
                              (setf command nil))
                             (t
                              (mark buffer i end (k :function))
                              (setf command nil
                                    declaring (and (gethash (subseq line i end) *sh-declarers*)
                                                   t))))))
                        ((and expect-in (token= line i end "in"))
                         (mark buffer i end (k :keyword))
                         (setf expect-in nil))
                        ((or (token= line i end "]]") (token= line i end "]"))
                         (mark buffer i end (k :punctuation)))
                        ((every (lambda (c) (find c "=!~")) (subseq line i end))
                         (mark buffer i end (k :operator)))
                        ((sh-number-p line i end) (mark buffer i end (k :number)))
                        ((char= ch #\-)
                         (mark buffer i (or (position #\= line :start i :end end) end)
                               (k :directive)))
                        (declaring
                         (multiple-value-bind (name-end value-start) (sh-assignment line i end)
                           (cond (name-end
                                  (mark buffer i name-end (k :constant))
                                  (mark buffer (1- value-start) value-start (k :operator)))
                                 ((and (ident-start-p ch)
                                       (every #'ident-char-p (subseq line i end)))
                                  (mark buffer i end (k :constant)))))))
                      (setf i end word-start nil)))))))
    heredoc))

;;; ---------------------------------------------------------------------------
;;; TOML
;;; ---------------------------------------------------------------------------

(declaim (inline toml-bare-char-p))
(defun toml-bare-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_) (char= ch #\-) (char= ch #\+) (char= ch #\.)
      (char= ch #\:)))

(defun toml-key-follows-p (line end)
  "True when the token that ends at END is a key: an equals sign or the dot
of a dotted key comes next."
  (declare (type simple-string line) (type fixnum end))
  (let ((i (skip-ws line end)))
    (and (< i (length line))
         (or (char= (schar line i) #\.)
             (and (char= (schar line i) #\=)
                  (not (and (< (1+ i) (length line)) (char= (schar line (1+ i)) #\=))))))))

(defun toml-number-p (line start end)
  (declare (type simple-string line) (type fixnum start end))
  (let ((first (schar line start)))
    (or (digit-char-p first)
        (token= line start end "inf") (token= line start end "nan")
        (and (find first "+-") (> (- end start) 1)
             (or (digit-char-p (schar line (1+ start)))
                 (token= line (1+ start) end "inf") (token= line (1+ start) end "nan"))))))

(defun toml-multiline-end (line start quote)
  "START is inside a multi-line string. The index after its closing quotes."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((and (char= ch #\\) (char= quote #\")) (incf i 2))
                     ((and (char= ch quote) (< (+ i 2) n) (char= (schar line (1+ i)) quote)
                           (char= (schar line (+ i 2)) quote))
                      (return-from toml-multiline-end (+ i 3)))
                     (t (incf i)))))
    nil))

(defun toml-header-end (line start)
  "The index of the bracket that closes a table header opened before START."
  (declare (type simple-string line) (type fixnum start))
  (let ((n (length line)) (i start))
    (declare (type fixnum n i))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond ((char= ch #\]) (return-from toml-header-end i))
                     ((char= ch #\") (setf i (or (quoted-end line (1+ i) #\") n)))
                     ((char= ch #\')
                      (let ((close (position #\' line :start (1+ i))))
                        (setf i (if close (1+ close) n))))
                     ((char= ch #\#) (return-from toml-header-end nil))
                     (t (incf i)))))
    nil))

(defun toml-stray-header-p (line)
  "True when LINE can only be a table header although a bracket is still open
above it: a bracket in the first column around a bare name."
  (declare (type simple-string line))
  (let ((n (length line)))
    (and (> n 2) (char= (schar line 0) #\[)
         (let* ((start (if (char= (schar line 1) #\[) 2 1))
                (close (position #\] line :start start))
                (name (and close (string-trim " " (subseq line start close)))))
           (and name (plusp (length name))
                (ident-start-p (char name 0))
                (every (lambda (ch) (or (alphanumericp ch) (find ch "_-. "))) name)
                (not (member name '("true" "false" "inf" "nan") :test #'string=))
                (let ((rest (skip-ws line (if (= start 2) (min n (+ close 2)) (1+ close)))))
                  (or (= rest n) (char= (schar line rest) #\#))))))))

(defun scan-toml (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let ((n (length line)) (i 0) (depth 0))
    (declare (type fixnum n i depth))
    (when (eq state :start)
      (setf state nil))
    (cond ((integerp state) (setf depth state))
          ((consp state)
           (destructuring-bind (quote open) (rest state)
             (setf depth open)
             (let ((end (toml-multiline-end line 0 quote)))
               (mark buffer 0 (or end n) (k :string))
               (if end (setf i end) (return-from scan-toml state))))))
    ;; A table header. An unbalanced bracket above must not hide every header
    ;; below it, so a line that can only be a header is taken as one.
    (when (and (zerop i) (not (consp state))
               (or (zerop depth) (toml-stray-header-p line)))
      (let ((open (skip-ws line 0)))
        (when (and (< open n) (char= (schar line open) #\[))
          (let* ((double (and (< (1+ open) n) (char= (schar line (1+ open)) #\[)))
                 (name-start (+ open (if double 2 1)))
                 (close (toml-header-end line name-start)))
            (when close
              (let ((end (if (and double (< (1+ close) n) (char= (schar line (1+ close)) #\]))
                             (+ close 2)
                             (1+ close))))
                (mark buffer open end (k :heading))
                (when sink (funcall sink :section name-start close double))
                (setf i end depth 0)))))))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond
                 ((ws-char-p ch) (incf i))
                 ((char= ch #\#)
                  (mark buffer i n (k :comment))
                  (setf i n))
                 ((or (char= ch #\") (char= ch #\'))
                  (cond ((and (< (+ i 2) n) (char= (schar line (1+ i)) ch)
                              (char= (schar line (+ i 2)) ch))
                         (let ((end (toml-multiline-end line (+ i 3) ch)))
                           (mark buffer i (or end n) (k :string))
                           (if end
                               (setf i end)
                               (return-from scan-toml (list :string ch depth)))))
                        (t
                         (let ((end (or (if (char= ch #\")
                                            (quoted-end line (1+ i) ch)
                                            (let ((close (position ch line :start (1+ i))))
                                              (and close (1+ close))))
                                        n)))
                           (mark buffer i end (if (toml-key-follows-p line end)
                                                  (k :keyword)
                                                  (k :string)))
                           (setf i end)))))
                 ((or (char= ch #\[) (char= ch #\{))
                  (mark buffer i (1+ i) (k :punctuation))
                  (when sink (funcall sink :open i (1+ i) nil))
                  (incf depth)
                  (incf i))
                 ((or (char= ch #\]) (char= ch #\}))
                  (mark buffer i (1+ i) (k :punctuation))
                  (when sink (funcall sink :close i (1+ i) nil))
                  (when (plusp depth) (decf depth))
                  (incf i))
                 ((char= ch #\,)
                  (mark buffer i (1+ i) (k :punctuation))
                  (incf i))
                 ((char= ch #\=)
                  (mark buffer i (1+ i) (k :operator))
                  (incf i))
                 ((toml-bare-char-p ch)
                  (let ((end (or (position-if-not #'toml-bare-char-p line :start i) n)))
                    (when buffer
                      (cond ((toml-key-follows-p line end) (mark buffer i end (k :keyword)))
                            ((or (token= line i end "true") (token= line i end "false"))
                             (mark buffer i end (k :constant)))
                            ((toml-number-p line i end) (mark buffer i end (k :number)))))
                    (setf i end)))
                 (t (incf i)))))
    (and (plusp depth) depth)))

;;; ---------------------------------------------------------------------------
;;; JSON, with the comments of JSONC
;;; ---------------------------------------------------------------------------

(defun scan-json (line state buffer sink)
  (declare (type simple-string line) (type (or null paint-buffer) buffer))
  (let ((n (length line)) (i 0))
    (declare (type fixnum n i))
    (when (eq state :comment)
      (let ((close (search "*/" line)))
        (mark buffer 0 (if close (+ close 2) n) (k :comment))
        (if close (setf i (+ close 2)) (return-from scan-json :comment))))
    (loop while (< i n)
          do (let ((ch (schar line i)))
               (cond
                 ((ws-char-p ch) (incf i))
                 ((char= ch #\")
                  (let* ((end (or (quoted-end line (1+ i) #\") n))
                         (after (skip-ws line end))
                         (key (and (< after n) (char= (schar line after) #\:))))
                    (mark buffer i end (if key (k :keyword) (k :string)))
                    (when (and key sink)
                      (funcall sink :key (1+ i) (max (1+ i) (1- end)) nil))
                    (setf i end)))
                 ((and (char= ch #\/) (< (1+ i) n) (char= (schar line (1+ i)) #\/))
                  (mark buffer i n (k :comment))
                  (setf i n))
                 ((and (char= ch #\/) (< (1+ i) n) (char= (schar line (1+ i)) #\*))
                  (let ((close (search "*/" line :start2 (+ i 2))))
                    (mark buffer i (if close (+ close 2) n) (k :comment))
                    (if close (setf i (+ close 2)) (return-from scan-json :comment))))
                 ((or (char= ch #\{) (char= ch #\[))
                  (mark buffer i (1+ i) (k :punctuation))
                  (when sink (funcall sink :open i (1+ i) ch))
                  (incf i))
                 ((or (char= ch #\}) (char= ch #\]))
                  (mark buffer i (1+ i) (k :punctuation))
                  (when sink (funcall sink :close i (1+ i) ch))
                  (incf i))
                 ((or (char= ch #\,) (char= ch #\:))
                  (mark buffer i (1+ i) (k :punctuation))
                  (incf i))
                 ((or (digit-char-p ch) (char= ch #\-))
                  (let ((end (or (position-if-not
                                  (lambda (c) (or (digit-char-p c) (find c "+-.eE")))
                                  line :start (1+ i))
                                 n)))
                    (mark buffer i end (k :number))
                    (setf i end)))
                 ((alpha-char-p ch)
                  (let ((end (or (position-if-not #'alpha-char-p line :start i) n)))
                    (when (or (token= line i end "true") (token= line i end "false")
                              (token= line i end "null"))
                      (mark buffer i end (k :constant)))
                    (setf i end)))
                 (t (incf i)))))
    nil))

;;; ---------------------------------------------------------------------------
;;; Language detection
;;; ---------------------------------------------------------------------------

(defparameter *extension-languages*
  '((:lisp "lisp" "lsp" "cl" "asd" "el" "scm" "ss" "sexp" "ros")
    (:c "c" "h" "cc" "cpp" "cxx" "c++" "hh" "hpp" "hxx" "h++" "inl" "ipp" "tcc" "ino"
        "glsl" "frag" "vert" "fs" "vs")
    (:markdown "md" "markdown" "mdown" "mkd" "mkdn")
    (:shell "sh" "bash" "zsh" "ksh" "ash" "dash" "bats")
    (:toml "toml")
    (:json "json" "jsonc" "json5" "geojson" "webmanifest")))

(defparameter *file-name-languages*
  '((:lisp ".sbclrc" ".clisprc" ".emacs" ".stumpwmrc")
    (:shell ".bashrc" ".bash_profile" ".bash_login" ".bash_logout" ".bash_aliases"
     ".profile" ".zshrc" ".zshenv" ".zprofile" ".zlogin" ".zlogout" ".xinitrc" ".xprofile"
     "PKGBUILD" "APKBUILD")
    (:toml "Cargo.lock" "Pipfile" "poetry.lock" "uv.lock")
    (:json "flake.lock" "composer.lock")))

(defparameter *interpreter-languages*
  '((:shell "sh" "bash" "zsh" "ksh" "dash" "ash" "mksh")
    (:lisp "sbcl" "ccl" "ecl" "clisp" "abcl" "lisp" "ros" "guile" "racket" "scheme" "csi"
     "emacs")))

(defparameter *mode-languages*
  '((:lisp "lisp" "common-lisp" "emacs-lisp" "lisp-interaction" "scheme")
    (:c "c" "c++" "objc")
    (:markdown "markdown" "gfm")
    (:shell "sh" "shell-script" "bash" "zsh")
    (:toml "toml" "conf-toml")
    (:json "json" "jsonc" "js-json")))

(defun table-language (table name &key (test #'string-equal))
  (car (find-if (lambda (entry) (member name (rest entry) :test test)) table)))

(defun file-name-of (designator)
  "The last component of a pathname, a file name or a buffer name, without a
uniquifying <2> suffix or a backup tilde."
  (let* ((text (etypecase designator
                 (string designator)
                 (pathname (or (ignore-errors (sb-ext:native-namestring designator))
                               (ignore-errors (namestring designator))
                               ""))))
         (slash (position #\/ text :from-end t))
         (name (if slash (subseq text (1+ slash)) text))
         (n (length name)))
    (when (and (> n 3) (char= (char name (1- n)) #\>))
      (let ((open (position #\< name :from-end t)))
        (when (and open (plusp open) (< (1+ open) (1- n))
                   (every #'digit-char-p (subseq name (1+ open) (1- n))))
          (setf name (subseq name 0 open)))))
    (string-right-trim "~" name)))

(defun language-from-name (name)
  (or (table-language *file-name-languages* name :test #'string=)
      (let ((dot (position #\. name :from-end t)))
        (and dot (plusp dot) (< (1+ dot) (length name))
             (table-language *extension-languages* (subseq name (1+ dot)))))))

(defun split-words (text)
  (let ((words '()) (start nil))
    (dotimes (i (length text))
      (if (or (ws-char-p (char text i)) (char= (char text i) #\Newline))
          (when start
            (push (subseq text start i) words)
            (setf start nil))
          (unless start (setf start i))))
    (when start (push (subseq text start) words))
    (nreverse words)))

(defun language-from-first-line (line)
  "The language a script line (#!) or an Emacs mode line (-*- mode -*-) names."
  (or (when (and (> (length line) 2) (string= line "#!" :end1 2))
        (let* ((words (split-words (subseq line 2)))
               (base (lambda (word)
                       (let ((slash (position #\/ word :from-end t)))
                         (if slash (subseq word (1+ slash)) word))))
               (program (and words (funcall base (first words)))))
          (when (equal program "env")
            (setf program (let ((next (find-if-not (lambda (word)
                                                     (or (char= (char word 0) #\-)
                                                         (find #\= word)))
                                                   (rest words))))
                            (and next (funcall base next)))))
          (and program (table-language *interpreter-languages* program))))
      (let* ((open (search "-*-" line))
             (close (and open (search "-*-" line :start2 (+ open 3)))))
        (when close
          (let* ((body (subseq line (+ open 3) close))
                 (mode (search "mode:" body :test #'char-equal))
                 (value (cond (mode (subseq body (+ mode 5)
                                            (or (position #\; body :start mode) (length body))))
                              ((find #\: body) nil)
                              (t body))))
            (and value
                 (table-language *mode-languages* (string-trim " 	" value))))))))

(defun detect-language (pathname &optional first-line)
  "Return the language of a file: :LISP, :C, :MARKDOWN, :SHELL, :TOML, :JSON
or :PLAIN.
PATHNAME is a pathname, a file name, a buffer name or NIL. Its name or type
decides when it is a known one. Otherwise FIRST-LINE, the first line of the
text, decides when it is a script line such as #!/bin/sh or an Emacs mode
line such as -*- mode: lisp -*-. Anything else is :PLAIN."
  (or (and pathname
           (let ((name (file-name-of pathname)))
             (and (plusp (length name)) (language-from-name name))))
      (and (stringp first-line) (language-from-first-line first-line))
      :plain))

;;; ---------------------------------------------------------------------------
;;; Engines
;;; ---------------------------------------------------------------------------

(defstruct (syntax-engine (:constructor %make-syntax-engine)
                          (:conc-name %e-)
                          (:copier nil)
                          (:predicate syntax-engine-p))
  "Highlights and outlines the lines of one document in one language.
Make one with MAKE-SYNTAX-ENGINE and keep it with the buffer: it caches the
scanner state at the start of every line it has seen. Its operations may be
called from any thread, one at a time."
  (language :plain :read-only t)
  (backend :pure)
  (scanner nil :read-only t)
  (lock (sb-thread:make-mutex :name "Syntax engine") :read-only t)
  ;; The Lisp scanners. REFS holds the line strings the cache was made from,
  ;; STATES the state at the start of each line, SPANS the spans of a line or
  ;; NIL when they are not known (:NONE when it has none). VALID lines of
  ;; REFS and VALID + 1 states are current.
  (refs (make-array 0) :type simple-vector)
  (states (make-array 1 :initial-element :start) :type simple-vector)
  (spans (make-array 0) :type simple-vector)
  (valid 0 :type fixnum)
  (buffer (make-array 256 :element-type '(unsigned-byte 8)) :type paint-buffer)
  (structure nil)                       ; (line-count outline folds)
  ;; Tree-sitter: the kinds of every character of the last parsed text.
  (grammar nil)
  (ts-refs nil)
  (ts-kinds nil)
  (ts-starts nil))

(defmethod print-object ((engine syntax-engine) stream)
  (print-unreadable-object (engine stream :type t :identity t)
    (format stream "~S ~S" (%e-language engine) (%e-backend engine))))

(setf (documentation 'syntax-engine-p 'function)
      "True when the argument is a syntax engine.")

(defun syntax-engine-language (engine)
  "The language ENGINE was made for, one of *LANGUAGES*."
  (%e-language engine))

(defun syntax-engine-backend (engine)
  "How ENGINE highlights: :TREE-SITTER, or :PURE for the Lisp scanners.
An engine falls back from :TREE-SITTER to :PURE for good when a parse fails."
  (%e-backend engine))

(defun scanner-for (language)
  (ecase language
    (:lisp #'scan-lisp)
    (:c #'scan-c)
    (:markdown #'scan-markdown)
    (:shell #'scan-shell)
    (:toml #'scan-toml)
    (:json #'scan-json)
    (:plain nil)))

(defun lines-vector (lines)
  (etypecase lines
    (vector lines)
    (list (coerce lines 'simple-vector))))

(declaim (inline simple-line))
(defun simple-line (line)
  (if (simple-string-p line) line (coerce (the string line) 'simple-string)))

(defun ensure-capacity (engine count)
  "Make room in the caches of ENGINE for COUNT lines."
  (when (< (length (%e-refs engine)) count)
    (let ((size (max count 64 (* 2 (length (%e-refs engine))))))
      (flet ((grown (old size initial)
               (let ((new (make-array size :initial-element initial)))
                 (replace new old)
                 new)))
        (setf (%e-refs engine) (grown (%e-refs engine) size nil)
              (%e-spans engine) (grown (%e-spans engine) size nil)
              (%e-states engine) (grown (%e-states engine) (1+ size) nil))))))

(defun sync (engine lines upto)
  "Bring the cached states of ENGINE up to the start of line UPTO."
  (let* ((count (length lines))
         (upto (min upto count))
         (valid (%e-valid engine))
         (scanner (%e-scanner engine)))
    (declare (type fixnum count upto valid))
    (when (> valid count)
      ;; The document got shorter. Let go of the lines that are gone.
      (fill (%e-refs engine) nil :start count :end valid)
      (fill (%e-spans engine) nil :start count :end valid)
      (setf valid count
            (%e-structure engine) nil))
    (let* ((refs (%e-refs engine))
           (changed (loop for i from 0 below (min valid upto)
                          unless (eq (svref refs i) (aref lines i))
                            return i)))
      (when changed
        (setf valid changed
              (%e-structure engine) nil)))
    (when (< valid upto)
      (ensure-capacity engine upto)
      (let ((refs (%e-refs engine)) (states (%e-states engine)) (spans (%e-spans engine)))
        (loop for i from valid below upto
              do (let ((line (aref lines i)))
                   (setf (svref states (1+ i))
                         (funcall scanner (simple-line line) (svref states i) nil nil)
                         (svref refs i) line
                         (svref spans i) nil))))
      (setf valid upto
            (%e-structure engine) nil))
    (setf (%e-valid engine) valid)
    nil))

(defun buffer-spans (buffer start end offset)
  "The runs of BUFFER between START and END that are not plain, as spans
with columns counted from OFFSET."
  (declare (type paint-buffer buffer) (type fixnum start end offset))
  (let ((spans '()) (i start))
    (declare (type fixnum i))
    (loop while (< i end)
          do (let ((id (aref buffer i)) (from i))
               (loop do (incf i)
                     while (and (< i end) (= (aref buffer i) id)))
               (unless (zerop id)
                 (push (list (- from offset) (- i offset) (svref *kind-names* id)) spans))))
    (nreverse spans)))

(defun pure-line-spans (engine lines index)
  "The spans of line INDEX from the Lisp scanner, through the cache."
  (sync engine lines index)
  (let* ((line (aref lines index))
         (current (and (< index (%e-valid engine)) (eq (svref (%e-refs engine) index) line)))
         (cached (and current (svref (%e-spans engine) index))))
    (cond ((eq cached :none) nil)
          (cached)
          (t
           (unless current
             ;; A new or edited line: what follows it is no longer known.
             (setf (%e-valid engine) index
                   (%e-structure engine) nil))
           (ensure-capacity engine (1+ index))
           (let* ((text (simple-line line))
                  (n (length text))
                  (buffer (%e-buffer engine)))
             (when (< (length buffer) n)
               (setf buffer (make-array (max n (* 2 (length buffer)))
                                        :element-type '(unsigned-byte 8))
                     (%e-buffer engine) buffer))
             (fill buffer 0 :end n)
             (let ((next (funcall (%e-scanner engine) text (svref (%e-states engine) index)
                                  buffer nil))
                   (spans (buffer-spans buffer 0 n 0)))
               (unless current
                 (setf (svref (%e-states engine) (1+ index)) next
                       (svref (%e-refs engine) index) line
                       (%e-valid engine) (1+ index)))
               (setf (svref (%e-spans engine) index) (or spans :none))
               spans))))))

(defun syntax-fill-spans (spans length)
  "Return SPANS with a :PLAIN span added over every gap, so that the result
covers columns 0 to LENGTH without a break. SPANS is not modified."
  (let ((result '()) (position 0))
    (dolist (span spans)
      (destructuring-bind (start end kind) span
        (when (> start position)
          (push (list position start :plain) result))
        (push (list start end kind) result)
        (setf position (max position end))))
    (when (< position length)
      (push (list position length :plain) result))
    (nreverse result)))

(defun line-spans (engine lines index)
  (cond ((null (%e-scanner engine)) nil)
        ((and (eq (%e-backend engine) :tree-sitter) (ts-refresh engine lines))
         (let ((start (aref (%e-ts-starts engine) index)))
           (buffer-spans (%e-ts-kinds engine) start (+ start (length (aref lines index)))
                         start)))
        (t (pure-line-spans engine lines index))))

(defun syntax-highlight-line (engine lines line-index &key fill)
  "Return the highlight spans of line LINE-INDEX of LINES.
LINES is the whole document, a vector (or list) of strings without line ends.
Each span is a list (START-COLUMN END-COLUMN KIND): columns count characters
from 0, the end is exclusive, the spans are in order and never overlap, and
KIND is one of *TOKEN-KINDS*. Text that no span covers is plain; with FILL
true the gaps are returned as :PLAIN spans too. The list is fresh. A
LINE-INDEX outside the document gives NIL.

Constructs that span lines (block comments, strings, fenced code, here
documents) are followed from the top of the document. The engine caches that
work and notices an edit when a line is replaced by another string object,
which is what the Generix editor does. After changing a line string in place,
call SYNTAX-INVALIDATE."
  (check-type engine syntax-engine)
  (let ((lines (lines-vector lines)))
    (when (and (integerp line-index) (<= 0 line-index) (< line-index (length lines)))
      (sb-thread:with-mutex ((%e-lock engine))
        (let ((spans (line-spans engine lines line-index)))
          (if fill
              (syntax-fill-spans spans (length (aref lines line-index)))
              (copy-tree spans)))))))

(defun syntax-highlight-range (engine lines start-line end-line &key fill)
  "Return the spans of lines START-LINE up to but not including END-LINE, as a
list with one span list per line. The range is cut to the document. See
SYNTAX-HIGHLIGHT-LINE for the span format and for FILL."
  (check-type engine syntax-engine)
  (let* ((lines (lines-vector lines))
         (start (max 0 start-line))
         (end (min end-line (length lines))))
    (sb-thread:with-mutex ((%e-lock engine))
      (loop for index from start below end
            collect (let ((spans (line-spans engine lines index)))
                      (if fill
                          (syntax-fill-spans spans (length (aref lines index)))
                          (copy-tree spans)))))))

(defun syntax-invalidate (engine &optional (from-line 0))
  "Forget what ENGINE cached about line FROM-LINE and every line after it.
Needed only after a line string was modified in place: a line that was
replaced by a new string is noticed without help."
  (check-type engine syntax-engine)
  (sb-thread:with-mutex ((%e-lock engine))
    (let ((from (max 0 from-line)))
      (when (< from (%e-valid engine))
        (fill (%e-spans engine) nil :start from :end (%e-valid engine))
        (fill (%e-refs engine) nil :start from :end (%e-valid engine))
        (setf (%e-valid engine) from))
      (setf (%e-structure engine) nil
            (%e-ts-refs engine) nil)))
  nil)

;;; ---------------------------------------------------------------------------
;;; Outline and folds
;;; ---------------------------------------------------------------------------

(defun outline-entry (name kind line column depth)
  (list :name name :kind kind :line line :col column :depth depth))

(defun tidy-folds (folds)
  "Sort fold ranges and keep the widest of those that start on one line."
  (let ((sorted (sort (remove-if-not (lambda (fold) (< (car fold) (cdr fold))) folds)
                      (lambda (a b)
                        (or (< (car a) (car b))
                            (and (= (car a) (car b)) (> (cdr a) (cdr b)))))))
        (result '()))
    (dolist (fold sorted)
      (unless (and result (= (car (first result)) (car fold)))
        (push fold result)))
    (nreverse result)))

(defun c-qualified-name (line start end)
  "The name at START to END with the scope names before it: Class::name."
  (declare (type simple-string line) (type fixnum start end))
  (let ((from start))
    (loop while (and (>= from 3) (char= (schar line (1- from)) #\:)
                     (char= (schar line (- from 2)) #\:)
                     (ident-char-p (schar line (- from 3))))
          do (let ((scope (position-if-not #'ident-char-p line :end (- from 2) :from-end t)))
               (setf from (if scope (1+ scope) 0))))
    (subseq line from end)))

(defun c-structure (lines)
  (let ((outline '()) (folds '()) (index 0) (line "")
        (stack '())                     ; (kind line typedef-continues)
        (conditionals '())
        (paren 0) (function nil) (function-closed nil) (function-locked nil)
        (aggregate nil) (aggregate-name nil) (want-tag nil) (assigned nil)
        (typedef nil) (typedef-name nil) (typedef-pointer nil) (extern nil)
        (last-punct nil) (after-operator nil))
    (declare (type simple-string line) (type fixnum paren))
    (labels ((recognising ()
               ;; Definitions count at the top level and inside namespaces,
               ;; classes and extern blocks, not inside function bodies.
               (every (lambda (entry) (eq (first entry) :open)) stack))
             (reset ()
               (setf paren 0 function nil function-closed nil function-locked nil
                     aggregate nil aggregate-name nil want-tag nil assigned nil
                     typedef nil typedef-name nil typedef-pointer nil extern nil
                     last-punct nil after-operator nil))
             (emit (name kind where column)
               (push (outline-entry name kind where column (length stack)) outline))
             (word (start end kind)
               (let ((text (subseq line start end)))
                 (cond
                   ((eq kind :keyword)
                    (let ((tag (cdr (assoc text *c-tag-keywords* :test #'string=))))
                      (cond ((string= text "typedef")
                             (when (and (zerop paren) (recognising))
                               (setf typedef t)))
                            (tag
                             (when (zerop paren)
                               ;; enum class Name is still an enumeration.
                               (unless (and (eq aggregate :enum) (member tag '(:class :struct)))
                                 (setf aggregate tag))
                               (setf aggregate-name nil want-tag t)))
                            ((string= text "extern") (setf extern t))
                            ((string= text "operator") (setf after-operator t)))))
                   (t
                    (when (and want-tag (not (eq kind :function)))
                      (setf aggregate-name (list text index start)))
                    (setf want-tag nil)
                    (when (and (eq kind :function) (zerop paren) (not assigned)
                               (not function-locked) (recognising)
                               ;; int f(void) __attribute__((x)) and NORETURN(x)
                               ;; after the parameters are not the name.
                               (not (and function-closed
                                         (or (string-at-p text 0 "__")
                                             (c-constant-name-p text)))))
                      (setf function (list (c-qualified-name line start end) index start)
                            function-closed nil))
                    (when typedef
                      (cond ((zerop paren) (setf typedef-name (list text index start)))
                            ((and (= paren 1) (null typedef-pointer) (eql last-punct #\*))
                             (setf typedef-pointer (list text index start)))))))
                 (setf last-punct nil)))
             (punct (start end)
               (let ((ch (schar line start)) (single (= end (1+ start))))
                 (cond
                   ((not single))
                   ((char= ch #\()
                    (incf paren)
                    (setf after-operator nil))
                   ((char= ch #\))
                    (when (plusp paren) (decf paren))
                    (when (and (zerop paren) function)
                      (setf function-closed t)))
                   ((char= ch #\{)
                    (if (plusp paren)
                        ;; A lambda or a compound literal among arguments.
                        (push (list :inline index nil) stack)
                        (let ((entry
                                (cond ((and function function-closed (not assigned)
                                            (recognising))
                                       (destructuring-bind (name where column) function
                                         (emit name :function where column))
                                       (list :closed index nil))
                                      ((and aggregate (not assigned) (recognising))
                                       (when aggregate-name
                                         (destructuring-bind (name where column) aggregate-name
                                           (emit name aggregate where column)))
                                       (list (if (eq aggregate :enum) :closed :open)
                                             index typedef))
                                      ((and extern (recognising)) (list :open index nil))
                                      (t (list :closed index nil)))))
                          (reset)
                          (push entry stack))))
                   ((char= ch #\})
                    (let ((entry (pop stack)))
                      (when entry
                        (push (cons (second entry) index) folds)
                        (unless (eq (first entry) :inline)
                          (reset)
                          (when (third entry) (setf typedef t))))))
                   ((char= ch #\;)
                    (when (zerop paren)
                      (when (and typedef (recognising))
                        (let ((name (or typedef-pointer typedef-name)))
                          (when name
                            (destructuring-bind (text where column) name
                              (emit text :typedef where column)))))
                      (reset)))
                   ((char= ch #\=)
                    (when (and (zerop paren) (not after-operator))
                      (setf assigned t function nil)))
                   ((char= ch #\:)
                    ;; A constructor's initialiser list: its calls are not names.
                    (when (and function function-closed (zerop paren))
                      (setf function-locked t))))
                 (setf last-punct (and single ch))))
             (sink (event start end data)
               (case event
                 (:word (word start end data))
                 (:punct (punct start end))
                 (:macro (emit (subseq line start end) :macro index start))
                 (:pp-open (push index conditionals))
                 (:pp-close
                  (let ((open (pop conditionals)))
                    (when open (push (cons open index) folds)))))))
      (let ((state :start) (region nil))
        (dotimes (i (length lines))
          (setf index i
                line (simple-line (aref lines i)))
          (let ((next (scan-c line state nil #'sink)))
            (cond ((and (eq next :comment) (not (eq state :comment))) (setf region i))
                  ((and (eq state :comment) (not (eq next :comment)) region)
                   (push (cons region i) folds)
                   (setf region nil)))
            (setf state next)))))
    (values (nreverse outline) (tidy-folds folds))))

(defun section-folds (headers count blank-p)
  "Fold from each header to the line before the next header of its level or
above. HEADERS is a list of (LINE LEVEL) in order; trailing blank lines stay
outside the fold."
  (loop for (header . following) on headers
        for (line level) = header
        for next = (find-if (lambda (other) (<= (second other) level)) following)
        for end = (let ((end (1- (if next (first next) count))))
                    (loop while (and (> end line) (funcall blank-p end))
                          do (decf end))
                    end)
        when (> end line)
          collect (cons line end)))

(defun markdown-structure (lines)
  (let ((outline '()) (folds '()) (headers '()) (index 0) (line "") (region nil)
        (state :start))
    (declare (type simple-string line))
    (flet ((sink (event start end level)
             (when (eq event :heading)
               (push (list index level) headers)
               (push (outline-entry (subseq line start end) :heading index start (1- level))
                     outline)))
           (block-state-p (state) (or (consp state) (eq state :frontmatter))))
      (dotimes (i (length lines))
        (setf index i
              line (simple-line (aref lines i)))
        (let ((next (scan-markdown line state nil #'sink)))
          (cond ((and (block-state-p next) (not (block-state-p state))) (setf region i))
                ((and (block-state-p state) (not (block-state-p next)) region)
                 (push (cons region i) folds)
                 (setf region nil)))
          (setf state next))))
    (values (nreverse outline)
            (tidy-folds
             (append folds
                     (section-folds (nreverse headers) (length lines)
                                    (lambda (i)
                                      (every #'ws-char-p (the string (aref lines i))))))))))

(defun shell-structure (lines)
  (let ((outline '()) (folds '()) (stack '()) (index 0) (line "") (region nil) (state :start))
    (declare (type simple-string line))
    (flet ((sink (event start end data)
             (declare (ignore data))
             (case event
               (:function
                (push (outline-entry (subseq line start end) :function index start
                                     (length stack))
                      outline))
               (:open (push index stack))
               (:close
                (let ((open (pop stack)))
                  (when open (push (cons open index) folds)))))))
      (dotimes (i (length lines))
        (setf index i
              line (simple-line (aref lines i)))
        (let ((next (scan-shell line state nil #'sink)))
          (cond ((and (consp next) (not (consp state))) (setf region i))
                ((and (consp state) (not (consp next)) region)
                 (push (cons region i) folds)
                 (setf region nil)))
          (setf state next))))
    (values (nreverse outline) (tidy-folds folds))))

(defun toml-structure (lines)
  (let ((outline '()) (folds '()) (headers '()) (stack '()) (index 0) (line "")
        (region nil) (state :start))
    (declare (type simple-string line))
    (flet ((sink (event start end data)
             (declare (ignore data))
             (case event
               (:section
                (let* ((name (string-trim " 	" (subseq line start end)))
                       (depth 0) (quote nil))
                  (loop for ch across name
                        do (cond (quote (when (char= ch quote) (setf quote nil)))
                                 ((or (char= ch #\") (char= ch #\')) (setf quote ch))
                                 ((char= ch #\.) (incf depth))))
                  (push (list index 1) headers)
                  (push (outline-entry name :section index
                                       (or (position-if-not #'ws-char-p line :start start)
                                           start)
                                       depth)
                        outline)))
               (:open (push index stack))
               (:close
                (let ((open (pop stack)))
                  (when open (push (cons open index) folds)))))))
      (dotimes (i (length lines))
        (setf index i
              line (simple-line (aref lines i)))
        (let ((next (scan-toml line state nil #'sink)))
          (cond ((and (consp next) (not (consp state))) (setf region i))
                ((and (consp state) (not (consp next)) region)
                 (push (cons region i) folds)
                 (setf region nil)))
          (setf state next))))
    (values (nreverse outline)
            (tidy-folds
             (append folds
                     (section-folds (nreverse headers) (length lines)
                                    (lambda (i)
                                      (every #'ws-char-p (the string (aref lines i))))))))))

(defun json-structure (lines)
  (let ((outline '()) (folds '()) (stack '()) (index 0) (line "") (state :start))
    (declare (type simple-string line))
    (flet ((sink (event start end data)
             (declare (ignore data))
             (case event
               (:key
                ;; The keys of the top two levels: deeper ones are too many.
                (when (<= 1 (length stack) 2)
                  (push (outline-entry (subseq line start end) :key index start
                                       (1- (length stack)))
                        outline)))
               (:open (push index stack))
               (:close
                (let ((open (pop stack)))
                  (when open (push (cons open index) folds)))))))
      (dotimes (i (length lines))
        (setf index i
              line (simple-line (aref lines i)))
        (setf state (scan-json line state nil #'sink))))
    (values (nreverse outline) (tidy-folds folds))))

(defun lisp-structure (lines)
  (let ((outline '()) (folds '()) (stack '()) (index 0) (line "") (region nil) (state :start))
    (declare (type simple-string line))
    (flet ((sink (event start end data)
             (case event
               (:open (push (list index nil) stack))
               (:close
                (let ((entry (pop stack)))
                  ;; Top-level forms and defining forms fold.
                  (when (and entry (or (null stack) (second entry)))
                    (push (cons (first entry) index) folds))))
               ((:def :def-list :def-setf)
                ;; The name of (defstruct (name ...)) and of (defun (setf name))
                ;; sits one list deeper than the form it names.
                (let ((form (if (eq event :def) (first stack) (second stack)))
                      (name (subseq line start end)))
                  (when form (setf (second form) t))
                  (push (outline-entry (if (eq event :def-setf)
                                           (format nil "(setf ~A)" name)
                                           name)
                                       data index start
                                       (max 0 (- (length stack) (if (eq event :def) 1 2))))
                        outline))))))
      (dotimes (i (length lines))
        (setf index i
              line (simple-line (aref lines i)))
        (let ((next (scan-lisp line state nil #'sink)))
          (cond ((and (integerp next) (not (integerp state))) (setf region i))
                ((and (integerp state) (not (integerp next)) region)
                 (push (cons region i) folds)
                 (setf region nil)))
          (setf state next))))
    (values (nreverse outline) (tidy-folds folds))))

(defun document-structure (engine lines)
  "The outline and the fold ranges of LINES, through the cache of ENGINE."
  (let ((count (length lines)))
    (when (%e-scanner engine)
      (sync engine lines count)
      (let ((cached (%e-structure engine)))
        (if (and cached (= (first cached) count))
            (values (second cached) (third cached))
            (multiple-value-bind (outline folds)
                (ecase (%e-language engine)
                  (:lisp (lisp-structure lines))
                  (:c (c-structure lines))
                  (:markdown (markdown-structure lines))
                  (:shell (shell-structure lines))
                  (:toml (toml-structure lines))
                  (:json (json-structure lines)))
              (setf (%e-structure engine) (list count outline folds))
              (values outline folds)))))))

(defun syntax-document-outline (engine lines)
  "Return the definitions and sections of the document LINES, in order.
Each entry is a plist (:NAME string :KIND keyword :LINE n :COL n :DEPTH n).
:LINE and :COL are where the name is written, both from 0. :DEPTH is how many
enclosing forms, blocks or heading levels the entry sits inside.

The kinds are, by language:
  Lisp      the defining form: :DEFUN :DEFMACRO :DEFGENERIC :DEFMETHOD
            :DEFCLASS :DEFSTRUCT :DEFTYPE :DEFVAR :DEFPARAMETER :DEFCONSTANT
            :DEFPACKAGE :DEFINE-CONDITION ..., or :DEFINITION for a defining
            form that is not a standard one
  C         :FUNCTION (definitions, not prototypes) :STRUCT :UNION :ENUM
            :CLASS :NAMESPACE :TYPEDEF :MACRO
  Markdown  :HEADING, with the level less one as the depth
  Shell     :FUNCTION
  TOML      :SECTION, with the number of dots in the name as the depth
  JSON      :KEY, for the keys of the two outermost levels
The result is always made by the Lisp scanners and is a fresh list."
  (check-type engine syntax-engine)
  (let ((lines (lines-vector lines)))
    (sb-thread:with-mutex ((%e-lock engine))
      (copy-tree (values (document-structure engine lines))))))

(defun syntax-fold-ranges (engine lines)
  "Return the foldable blocks of the document LINES as a list of
(START-LINE . END-LINE), both from 0 and inclusive, ordered by start line.
A block always spans at least two lines, and at most one block starts on any
line.

What folds: Lisp top-level forms, defining forms and block comments; C brace
blocks, block comments and #if groups; Markdown heading sections, fenced code
and front matter; shell brace groups, if/for/while/case blocks and here
documents; TOML tables, multi-line arrays and strings; JSON objects and
arrays. The result is a fresh list."
  (check-type engine syntax-engine)
  (let ((lines (lines-vector lines)))
    (sb-thread:with-mutex ((%e-lock engine))
      (copy-tree (nth-value 1 (document-structure engine lines))))))

;;; ---------------------------------------------------------------------------
;;; Tree-sitter: the optional shim, c/ts_shim.c
;;; ---------------------------------------------------------------------------

(defvar *treesitter-grammar-directories* nil
  "A list of directories to search for grammar libraries, or NIL for the
default list that TREESITTER-GRAMMAR-DIRECTORIES returns.")

(defparameter *treesitter-languages* '(:c :shell :toml :json :lisp)
  "The languages an engine made with the :AUTO backend highlights through
tree-sitter when a grammar and its highlights.scm are installed. Markdown is
left out: its grammar needs a second, injected grammar for inline markup,
which the shim does not run, so the Lisp scanner does better.")

(defparameter *treesitter-max-bytes* (* 2 1024 1024)
  "Documents with more UTF-8 bytes than this are highlighted by the Lisp
scanners even in a tree-sitter engine: every edit parses the whole text.")

(defconstant +ts-shim-abi+ 1
  "The interface revision of c/ts_shim.c this file is written for.")

(defparameter *ts-functions*
  '("generix_ts_abi" "generix_ts_version" "generix_ts_min_version" "generix_ts_last_error"
    "generix_ts_kind_count" "generix_ts_kind_name" "generix_ts_load_grammar"
    "generix_ts_language_version" "generix_ts_parser_new" "generix_ts_parser_free"
    "generix_ts_parser_set_language" "generix_ts_parser_parse_utf8" "generix_ts_tree_free"
    "generix_ts_query_new" "generix_ts_query_free" "generix_ts_query_run"
    "generix_ts_query_highlights"))

(defparameter *ts-language-names*
  '((:c . "c") (:lisp . "commonlisp") (:shell . "bash") (:toml . "toml") (:json . "json")
    (:markdown . "markdown"))
  "The name grammars use for each language: tree_sitter_NAME, libtree-sitter-NAME.so.")

(defparameter *source-directory*
  ;; Read when the file is compiled: a fasl may be loaded from a cache.
  (let ((file '#.(or *compile-file-truename* *load-truename*)))
    (and file (make-pathname :name nil :type nil :version nil :defaults file)))
  "The directory of this source file.")

(defvar *ts-lock* (sb-thread:make-mutex :name "Tree-sitter"))
(defvar *ts-library* nil "The truename of the loaded shim, or NIL.")
(defvar *ts-rejected* nil "The (truename . write-date) of a shim that would not load.")
(defvar *ts-addresses* (make-hash-table :test 'equal))
(defvar *ts-grammars* (make-hash-table :test 'eq) "Language to grammar, or :NONE.")
(defvar *ts-error* nil "The last failure on the Lisp side, a string.")

(defstruct (grammar (:conc-name %g-))
  language path pointer query query-source)

(defun ts-address (name)
  (or (gethash name *ts-addresses*)
      (error "The tree-sitter library is not loaded (~A)." name)))

(defmacro ts-call (name result &rest arguments)
  "Call the shim function NAME. ARGUMENTS are (ALIEN-TYPE FORM) pairs."
  `(sb-alien:alien-funcall
    (sb-alien:sap-alien (sb-sys:int-sap (ts-address ,name))
                        (function ,result ,@(mapcar #'first arguments)))
    ,@(mapcar #'second arguments)))

(declaim (inline null-sap-p))
(defun null-sap-p (sap)
  (zerop (sb-sys:sap-int sap)))

(defun ts-shim-error ()
  (let ((message (ts-call "generix_ts_last_error" sb-alien:c-string)))
    (if (and message (plusp (length message))) message "unknown error")))

(defun native-directory (namestring)
  (sb-ext:parse-native-namestring namestring nil *default-pathname-defaults* :as-directory t))

(defun ts-library-candidates ()
  (remove nil
          (list (let ((env (sb-ext:posix-getenv "GENERIX_TS_LIB")))
                  (and env (plusp (length env)) (sb-ext:parse-native-namestring env)))
                (merge-pathnames "build/libgenerix_ts.so")
                (and *source-directory*
                     (merge-pathnames "../build/libgenerix_ts.so" *source-directory*)))))

(defun ts-verify-library ()
  "Signal an error unless the loaded shim is the one this file was written for."
  (let ((abi (ts-call "generix_ts_abi" (sb-alien:unsigned 32))))
    (unless (= abi +ts-shim-abi+)
      (error "The tree-sitter shim has interface revision ~D, not ~D." abi +ts-shim-abi+)))
  (let ((count (ts-call "generix_ts_kind_count" (sb-alien:unsigned 32))))
    (unless (= count (length *kind-names*))
      (error "The tree-sitter shim knows ~D token kinds, not ~D." count (length *kind-names*)))
    (dotimes (id count)
      (let ((name (ts-call "generix_ts_kind_name" sb-alien:c-string ((sb-alien:unsigned 32) id))))
        (unless (string-equal name (symbol-name (svref *kind-names* id)))
          (error "The tree-sitter shim calls token kind ~D ~S, not ~(~A~)."
                 id name (svref *kind-names* id)))))))

(defun ts-try-library (path)
  (let* ((truename (ignore-errors (probe-file path)))
         (stamp (and truename (cons truename (ignore-errors (file-write-date truename))))))
    (when (and truename (not (equal stamp *ts-rejected*)))
      (handler-case
          (let ((addresses (make-hash-table :test 'equal)))
            (sb-alien:load-shared-object truename :dont-save t)
            (dolist (name *ts-functions*)
              (setf (gethash name addresses)
                    (or (sb-sys:find-dynamic-foreign-symbol-address name)
                        (error "~A does not define ~A."
                               (sb-ext:native-namestring truename) name))))
            (setf *ts-addresses* addresses)
            (ts-verify-library)
            (setf *ts-error* nil
                  *ts-rejected* nil
                  *ts-library* truename))
        (error (condition)
          (setf *ts-addresses* (make-hash-table :test 'equal)
                *ts-rejected* stamp
                *ts-error* (princ-to-string condition))
          (ignore-errors (sb-alien:unload-shared-object truename))
          nil)))))

(defun load-treesitter-library (&optional path)
  "Load the tree-sitter shim and return its truename, or NIL when it is not
built or cannot be used. Nothing else is needed to use tree-sitter: engines
call this themselves, and calling it again costs nothing once it worked.

Without PATH the shim is looked for in the GENERIX_TS_LIB environment
variable, in build/libgenerix_ts.so under the current directory and in the
build directory next to this file's own. A missing library is not an error:
highlighting then uses the Lisp scanners. TREESITTER-LAST-ERROR says why a
library that exists was refused."
  (sb-thread:with-recursive-lock (*ts-lock*)
    (or *ts-library*
        (some #'ts-try-library (if path (list path) (ts-library-candidates))))))

(defun treesitter-available-p ()
  "True when the tree-sitter shim is loaded, loading it if it can be found.
This says nothing about grammars: see FIND-TREESITTER-GRAMMAR."
  (and (load-treesitter-library) t))

(defun treesitter-version ()
  "Return the newest and the oldest grammar ABI version the tree-sitter
runtime accepts, as two values, or NIL when the shim is not available."
  (sb-thread:with-recursive-lock (*ts-lock*)
    (when (load-treesitter-library)
      (values (ts-call "generix_ts_version" (sb-alien:unsigned 32))
              (ts-call "generix_ts_min_version" (sb-alien:unsigned 32))))))

(defun treesitter-last-error ()
  "Return a string describing the last tree-sitter failure (a library that
would not load, a grammar that was refused, a query that did not compile),
or NIL when nothing failed."
  *ts-error*)

(defun treesitter-grammar-directories ()
  "Return the directories searched for grammar libraries, in order.
*TREESITTER-GRAMMAR-DIRECTORIES* when it is set. Otherwise the directories in
the GENERIX_TS_GRAMMAR_DIR environment variable (separated by colons), then
generix/grammars/ in the user's data directory (~/.local/share), then
/usr/lib/tree-sitter/ and /usr/local/lib/tree-sitter/, then the system
library directories, where only files named libtree-sitter-NAME.so count."
  (or *treesitter-grammar-directories*
      (let ((directories '())
            (env (sb-ext:posix-getenv "GENERIX_TS_GRAMMAR_DIR"))
            (data (sb-ext:posix-getenv "XDG_DATA_HOME")))
        (when env
          (let ((start 0))
            (loop
              (let ((colon (position #\: env :start start)))
                (when (> (or colon (length env)) start)
                  (push (native-directory (subseq env start colon)) directories))
                (unless colon (return))
                (setf start (1+ colon))))))
        (push (if (and data (plusp (length data)))
                  (merge-pathnames "generix/grammars/" (native-directory data))
                  (merge-pathnames ".local/share/generix/grammars/" (user-homedir-pathname)))
              directories)
        (dolist (directory '("/usr/lib/tree-sitter/" "/usr/local/lib/tree-sitter/"
                             "/usr/lib/" "/usr/lib64/" "/usr/local/lib/"))
          (push (native-directory directory) directories))
        (nreverse directories))))

(defun grammar-symbol (name)
  (concatenate 'string "tree_sitter_" (substitute #\_ #\- name)))

(defun find-treesitter-grammar (language)
  "Search the grammar directories for the grammar library of LANGUAGE.
Returns its pathname and the name of its entry symbol (tree_sitter_NAME), or
NIL when none is installed. The file may be called libtree-sitter-NAME.so,
tree-sitter-NAME.so, libtree_sitter_NAME.so or NAME.so, where NAME is c,
commonlisp, bash, toml, json or markdown.

An engine also needs the grammar's highlight query. It is read from
queries/NAME/highlights.scm, NAME/highlights.scm or NAME-highlights.scm in
the directory of the library, from ../queries/NAME/highlights.scm beside it,
from generix/queries/NAME/highlights.scm in the user's data directory, or
from /usr/share/tree-sitter/queries/NAME/highlights.scm. Predicates in the
query (#eq? #match? #any-of? #contains? #lua-match? and their not- and any-
forms) are honoured; a pattern with any other predicate is ignored."
  (let ((name (cdr (assoc language *ts-language-names*))))
    (when name
      (dolist (directory (treesitter-grammar-directories))
        (let* ((last (car (last (pathname-directory directory))))
               (system (member last '("lib" "lib64") :test #'equal)))
          (dolist (file (if system
                            (list (format nil "libtree-sitter-~A.so" name))
                            (list (format nil "libtree-sitter-~A.so" name)
                                  (format nil "tree-sitter-~A.so" name)
                                  (format nil "libtree_sitter_~A.so" (substitute #\_ #\- name))
                                  (format nil "~A.so" name))))
            ;; The path as it was found, not its truename: the highlight
            ;; query is looked for beside a link, not beside its target.
            (let ((candidate (merge-pathnames (sb-ext:parse-native-namestring file) directory)))
              (when (ignore-errors (probe-file candidate))
                (return-from find-treesitter-grammar
                  (values candidate (grammar-symbol name)))))))))))

(defun load-treesitter-grammar (path symbol-name)
  "Open the grammar library PATH and call its entry SYMBOL-NAME.
Returns the language as a foreign pointer, or NIL when the shim is not
available, the file or the symbol is missing, or the grammar was made for an
ABI the runtime does not accept. TREESITTER-LAST-ERROR then says which."
  (sb-thread:with-recursive-lock (*ts-lock*)
    (when (load-treesitter-library)
      (let ((pointer (ts-call "generix_ts_load_grammar" sb-sys:system-area-pointer
                              ((sb-alien:c-string :external-format :utf-8)
                               (etypecase path
                                 (string path)
                                 (pathname (sb-ext:native-namestring path))))
                              ((sb-alien:c-string :external-format :utf-8) symbol-name))))
        (cond ((null-sap-p pointer)
               (setf *ts-error* (ts-shim-error))
               nil)
              (t pointer))))))

(defun read-text-file (path)
  "The contents of the UTF-8 file PATH, or NIL when it cannot be read or is
larger than a megabyte."
  (ignore-errors
   (with-open-file (stream path :external-format :utf-8)
     (when (<= (file-length stream) (* 1024 1024))
       (let* ((text (make-string (file-length stream)))
              (end (read-sequence text stream)))
         (subseq text 0 end))))))

(defun grammar-query-source (language path)
  "The highlight query for the grammar at PATH: the highlights.scm installed
with it. Returns the text and the file it came from, or NIL."
  (let* ((name (cdr (assoc language *ts-language-names*)))
         (directory (make-pathname :name nil :type nil :version nil :defaults path))
         (data (sb-ext:posix-getenv "XDG_DATA_HOME"))
         (candidates
           (list (merge-pathnames (format nil "queries/~A/highlights.scm" name) directory)
                 (merge-pathnames (format nil "~A/highlights.scm" name) directory)
                 (merge-pathnames (format nil "~A-highlights.scm" name) directory)
                 (merge-pathnames (format nil "../queries/~A/highlights.scm" name) directory)
                 (merge-pathnames (format nil "generix/queries/~A/highlights.scm" name)
                                  (if (and data (plusp (length data)))
                                      (native-directory data)
                                      (merge-pathnames ".local/share/"
                                                       (user-homedir-pathname))))
                 (format nil "/usr/share/tree-sitter/queries/~A/highlights.scm" name)
                 (format nil "/usr/local/share/tree-sitter/queries/~A/highlights.scm" name))))
    (dolist (candidate candidates)
      (let* ((found (ignore-errors (probe-file candidate)))
             (text (and found (read-text-file found))))
        (when text
          (return-from grammar-query-source (values text found)))))
    nil))

(defun open-grammar (language)
  "Load the grammar of LANGUAGE and compile its highlight query. Returns a
GRAMMAR, or NIL with the reason in *TS-ERROR*."
  (multiple-value-bind (path symbol) (find-treesitter-grammar language)
    (when path
      (let ((pointer (load-treesitter-grammar path symbol)))
        (when pointer
          (multiple-value-bind (source origin) (grammar-query-source language path)
            (cond
              ((null source)
               (setf *ts-error* (format nil "No highlights.scm was found for ~A."
                                        (sb-ext:native-namestring path)))
               nil)
              (t
               (let ((query (ts-call "generix_ts_query_new" sb-sys:system-area-pointer
                                     (sb-sys:system-area-pointer pointer)
                                     ((sb-alien:c-string :external-format :utf-8) source)
                                     ((sb-alien:unsigned 32)
                                      (length (sb-ext:string-to-octets
                                               source :external-format :utf-8))))))
                 (cond ((null-sap-p query)
                        (setf *ts-error* (format nil "~A (~A)" (ts-shim-error) origin))
                        nil)
                       (t (make-grammar :language language :path path :pointer pointer
                                        :query query :query-source origin))))))))))))

(defun language-grammar (language)
  "The loaded grammar of LANGUAGE, or NIL. The answer is remembered until
RESET-TREESITTER-GRAMMARS."
  (sb-thread:with-recursive-lock (*ts-lock*)
    (when (load-treesitter-library)
      (multiple-value-bind (cached found) (gethash language *ts-grammars*)
        (cond ((grammar-p cached) cached)
              (found nil)
              (t (let ((grammar (open-grammar language)))
                   (setf (gethash language *ts-grammars*) (or grammar :none))
                   grammar)))))))

(defun reset-treesitter-grammars ()
  "Forget which grammars were found or missing, so that the next engine looks
again. Call it after installing a grammar. Engines that already highlight
through tree-sitter fall back to the Lisp scanners."
  (sb-thread:with-recursive-lock (*ts-lock*)
    (loop for grammar being the hash-values of *ts-grammars*
          do (when (and (grammar-p grammar) (%g-query grammar))
               (ts-call "generix_ts_query_free" sb-alien:void
                        (sb-sys:system-area-pointer (%g-query grammar)))
               (setf (%g-query grammar) nil)))
    (clrhash *ts-grammars*))
  nil)

(declaim (inline utf8-size))
(defun utf8-size (code)
  (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))

(defun utf8-fill (sap lines map)
  "Write LINES to SAP as UTF-8, each followed by a newline. MAP, when given,
receives the character offset of every byte."
  (let ((byte 0) (offset 0))
    (declare (type fixnum byte offset))
    (flet ((put (octet)
             (setf (sb-sys:sap-ref-8 sap byte) octet)
             (when map (setf (aref map byte) offset))
             (incf byte)))
      (declare (inline put))
      (dotimes (i (length lines))
        (let ((line (aref lines i)))
          (dotimes (j (length line))
            (let ((code (char-code (char line j))))
              (when (<= #xD800 code #xDFFF)
                (setf code #xFFFD))     ; a lone surrogate has no UTF-8 form
              (cond ((< code #x80) (put code))
                    ((< code #x800)
                     (put (logior #xC0 (ash code -6)))
                     (put (logior #x80 (logand code #x3F))))
                    ((< code #x10000)
                     (put (logior #xE0 (ash code -12)))
                     (put (logior #x80 (logand (ash code -6) #x3F)))
                     (put (logior #x80 (logand code #x3F))))
                    (t
                     (put (logior #xF0 (ash code -18)))
                     (put (logior #x80 (logand (ash code -12) #x3F)))
                     (put (logior #x80 (logand (ash code -6) #x3F)))
                     (put (logior #x80 (logand code #x3F))))))
            (incf offset))
          (put 10)
          (incf offset))))
    (when map (setf (aref map byte) offset))
    byte))

(defun ts-apply-records (sap total map kinds)
  "Paint the TOTAL (start end kind) records at SAP into KINDS. Records that
start together are painted widest first, so that the narrower one and, on the
same node, the later pattern wins."
  (let ((order (make-array total :element-type 'fixnum))
        (sorted t) (previous 0)
        (limit (length kinds)))
    (flet ((start (record) (sb-sys:sap-ref-32 sap (* 12 record)))
           (end (record) (sb-sys:sap-ref-32 sap (+ 4 (* 12 record))))
           (offset (byte)
             (if map (aref map (min byte (1- (length map)))) byte)))
      (dotimes (j total)
        (setf (aref order j) j)
        (when (< (start j) previous) (setf sorted nil))
        (setf previous (start j)))
      (if sorted
          (let ((a 0))
            (loop while (< a total)
                  do (let ((b (1+ a)) (first (start (aref order a))))
                       (loop while (and (< b total) (= (start (aref order b)) first))
                             do (incf b))
                       (loop for x from (1+ a) below b
                             do (let ((item (aref order x)) (y (1- x)))
                                  (loop while (and (>= y a) (< (end (aref order y)) (end item)))
                                        do (setf (aref order (1+ y)) (aref order y))
                                           (decf y))
                                  (setf (aref order (1+ y)) item)))
                       (setf a b))))
          (setf order (stable-sort order
                                   (lambda (x y)
                                     (or (< (start x) (start y))
                                         (and (= (start x) (start y)) (> (end x) (end y))))))))
      (dotimes (j total)
        (let* ((record (aref order j))
               (kind (sb-sys:sap-ref-32 sap (+ 8 (* 12 record))))
               (a (offset (start record)))
               (b (min limit (offset (end record)))))
          (when (and (< kind (length *kind-names*)) (< a b))
            (fill kinds kind :start a :end b)))))))

(defun ts-paint (grammar lines byte-count char-count kinds)
  "Parse LINES with GRAMMAR and paint its highlights into KINDS."
  (let ((query (%g-query grammar)))
    (unless query
      (error "The grammar for ~S was released." (%g-language grammar)))
    (let* ((text (sb-alien:make-alien (sb-alien:unsigned 8) (max 1 byte-count)))
           (map (and (/= byte-count char-count)
                     (make-array (1+ byte-count) :element-type '(unsigned-byte 32))))
           (parser nil) (tree nil) (records nil))
      (unwind-protect
           (progn
             (utf8-fill (sb-alien:alien-sap text) lines map)
             (setf parser (ts-call "generix_ts_parser_new" sb-sys:system-area-pointer))
             (when (null-sap-p parser)
               (setf parser nil)
               (error "No tree-sitter parser could be made."))
             (when (zerop (ts-call "generix_ts_parser_set_language" sb-alien:int
                                   (sb-sys:system-area-pointer parser)
                                   (sb-sys:system-area-pointer (%g-pointer grammar))))
               (error "~A" (ts-shim-error)))
             (setf tree (ts-call "generix_ts_parser_parse_utf8" sb-sys:system-area-pointer
                                 (sb-sys:system-area-pointer parser)
                                 (sb-sys:system-area-pointer (sb-alien:alien-sap text))
                                 ((sb-alien:unsigned 32) byte-count)))
             (when (null-sap-p tree)
               (setf tree nil)
               (error "~A" (ts-shim-error)))
             (let ((capacity (max 1024 (floor byte-count 3))))
               (loop
                 (setf records (sb-alien:make-alien (sb-alien:unsigned 32) (* 3 capacity)))
                 (let ((total (ts-call "generix_ts_query_run" (sb-alien:signed 32)
                                       (sb-sys:system-area-pointer query)
                                       (sb-sys:system-area-pointer tree)
                                       ((sb-alien:unsigned 32) 0)
                                       ((sb-alien:unsigned 32) 0)
                                       (sb-sys:system-area-pointer
                                        (sb-alien:alien-sap records))
                                       ((sb-alien:unsigned 32) capacity))))
                   (when (minusp total)
                     (error "~A" (ts-shim-error)))
                   (when (<= total capacity)
                     (ts-apply-records (sb-alien:alien-sap records) total map kinds)
                     (return))
                   (sb-alien:free-alien records)
                   (setf records nil
                         capacity total)))))
        (when records (sb-alien:free-alien records))
        (when tree
          (ts-call "generix_ts_tree_free" sb-alien:void (sb-sys:system-area-pointer tree)))
        (when parser
          (ts-call "generix_ts_parser_free" sb-alien:void (sb-sys:system-area-pointer parser)))
        (sb-alien:free-alien text)))))

(defun ts-refresh (engine lines)
  "Make the tree-sitter highlights of ENGINE describe LINES. Returns false
when the Lisp scanner should be used instead."
  (let ((count (length lines)) (refs (%e-ts-refs engine)))
    (if (and refs (= (length refs) count)
             (loop for i from 0 below count
                   always (eq (svref refs i) (aref lines i))))
        ;; Nothing changed. No kinds means the text was too long to parse.
        (and (%e-ts-kinds engine) t)
        (let ((starts (make-array (1+ count) :element-type 'fixnum))
              (snapshot (make-array count))
              (char-count 0) (byte-count 0))
          (declare (type fixnum char-count byte-count))
          (dotimes (i count)
            (let ((line (aref lines i)))
              (setf (aref starts i) char-count
                    (svref snapshot i) line)
              (incf char-count (1+ (length line)))
              (incf byte-count (1+ (loop for ch across (the string line)
                                         sum (utf8-size (char-code ch)) of-type fixnum)))))
          (setf (aref starts count) char-count)
          (handler-case
              (let ((kinds (and (<= byte-count *treesitter-max-bytes*)
                                (make-array char-count :element-type '(unsigned-byte 8)
                                                       :initial-element 0))))
                (when (and kinds (plusp count))
                  (sb-thread:with-recursive-lock (*ts-lock*)
                    (ts-paint (%e-grammar engine) lines byte-count char-count kinds)))
                (setf (%e-ts-kinds engine) kinds
                      (%e-ts-starts engine) starts
                      (%e-ts-refs engine) snapshot)
                (and kinds t))
            (error (condition)
              ;; Do not try again on every redraw.
              (setf *ts-error* (princ-to-string condition)
                    (%e-backend engine) :pure
                    (%e-grammar engine) nil
                    (%e-ts-refs engine) nil
                    (%e-ts-kinds engine) nil)
              nil))))))

(defun make-syntax-engine (language &key (backend :auto))
  "Make a syntax engine for LANGUAGE, one of *LANGUAGES* (anything else is
treated as :PLAIN). Keep one engine per buffer.

BACKEND chooses how lines are highlighted:
  :AUTO         tree-sitter when the shim is built, LANGUAGE is one of
                *TREESITTER-LANGUAGES* and its grammar is installed with a
                highlight query; the Lisp scanners otherwise
  :PURE         always the Lisp scanners
  :TREE-SITTER  tree-sitter for any language with an installed grammar; the
                Lisp scanners when there is none
SYNTAX-ENGINE-BACKEND tells which one the engine got. A missing library or
grammar is never an error."
  (check-type backend (member :auto :pure :tree-sitter))
  (let* ((language (if (member language *languages*) language :plain))
         (engine (%make-syntax-engine :language language :scanner (scanner-for language))))
    (when (and (not (eq language :plain))
               (or (eq backend :tree-sitter)
                   (and (eq backend :auto) (member language *treesitter-languages*))))
      (let ((grammar (ignore-errors (language-grammar language))))
        (when grammar
          (setf (%e-grammar engine) grammar
                (%e-backend engine) :tree-sitter))))
    engine))
