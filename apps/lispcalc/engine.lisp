;;;; LispCalc arithmetic.  Loadable on its own, without a desktop or a HAL.
(defpackage #:generix.lispcalc.engine
  (:use #:cl)
  (:export #:calc-eval #:factorial #:convert-unit #:rpn-step #:register-op
           #:calc-entry #:make-calc-entry #:calc-entry-expression #:calc-entry-value
           #:calc-entry-exact #:calc-entry-approximation #:number-text
           #:calc-button #:define-calc-button #:calc-buttons #:calc-button-name
           #:calc-button-arity #:apply-calc-button #:*buttons-changed*))

;; Unqualified definitions on the formula line live here, away from desktop code.
(defpackage #:generix.lispcalc.user
  (:use #:cl)
  (:import-from #:generix.lispcalc.engine #:define-calc-button #:factorial #:convert-unit))

(in-package #:generix.lispcalc.engine)

(defun number-text (value)
  "A round-trippable Lisp literal, independent of the listener's printer settings."
  (check-type value number)
  (with-standard-io-syntax (write-to-string value)))

(defun approximation (value)
  (handler-case
      (flet ((decimal (x) (format nil "~,12G" (float x 1d0))))
        (string-trim " "
                     (if (complexp value)
                         (format nil "~A ~A ~A i"
                                 (string-trim " " (decimal (realpart value)))
                                 (if (minusp (imagpart value)) "-" "+")
                                 (string-trim " " (decimal (abs (imagpart value)))))
                         (decimal value))))
    ;; Huge integers are still useful even outside double-float's range.
    (arithmetic-error () nil)))

(defstruct (calc-entry (:constructor %make-entry (expression value exact approximation)))
  expression value exact approximation)

(defun make-calc-entry (expression value)
  (%make-entry expression value (number-text value) (approximation value)))

(defun factorial (n)
  (check-type n (integer 0 *))
  (loop with product = 1 for i from 2 to n do (setf product (* product i))
        finally (return product)))

(defun exact-sqrt (x)
  (when (rationalp x)
    (let ((a (isqrt (abs (numerator x)))) (b (isqrt (denominator x))))
      (when (= (* a a) (* (abs x) b b))
        (return-from exact-sqrt (if (minusp x) (complex 0 (/ a b)) (/ a b))))))
  (sqrt (if (rationalp x) (float x 1d0) x)))

;;; Units are converted through one base per family. Periods use seconds.
(defun convert-unit (value from to)
  "Convert between two units in the same family. Unit names are string designators."
  (let ((from (string-upcase from)) (to (string-upcase to)))
    (flet ((scale (units)
             (let ((a (assoc from units :test #'equal)) (b (assoc to units :test #'equal)))
               (when (and a b)
                 (return-from convert-unit (* value (/ (cdr a) (cdr b)))))))
           (period-p (u) (member u '("MS" "US" "HZ") :test #'equal))
           (temperature-p (u) (member u '("C" "F" "K") :test #'equal)))
      (scale '(("KIB" . 1) ("MIB" . 1024) ("GIB" . 1048576)))
      (scale `(("DEG" . ,(/ pi 180)) ("RAD" . 1)))
      (cond ((and (period-p from) (period-p to))
             (let ((seconds (cond ((equal from "HZ") (/ value))
                                  ((equal from "MS") (/ value 1000))
                                  (t (/ value 1000000)))))
               (cond ((equal to "HZ") (/ seconds))
                     ((equal to "MS") (* seconds 1000))
                     (t (* seconds 1000000)))))
            ((and (temperature-p from) (temperature-p to))
             (let ((c (cond ((equal from "F") (* 5/9 (- value 32)))
                            ((equal from "K") (- value 27315/100))
                            (t value))))
               (cond ((equal to "F") (+ (* 9/5 c) 32))
                     ((equal to "K") (+ c 27315/100))
                     (t c))))
            (t (error "Incompatible units ~A and ~A" from to))))))

;;; The register always contains an unsigned word. Mask before right shifts
;;; as well as after writes, including when the source is a negative bignum.
(defun register-op (value width op &optional (arg 1) (position 0))
  "ARG is a bit index, mask, shift count, or LDB byte size. POSITION counts from bit 0."
  (check-type width (member 32 64))
  (check-type value integer)
  (check-type arg integer)
  (let* ((word (byte width 0)) (x (ldb word value)))
    (when (and (member op '(:<< :>> :rol)) (minusp arg))
      (error "Shift count must be nonnegative"))
    (ldb word
         (ecase op
           (:load x)
           (:toggle (unless (< -1 arg width) (error "Bit outside register"))
                    (logxor x (ash 1 arg)))
           (:and (logand x arg)) (:or (logior x arg)) (:xor (logxor x arg))
           (:not (lognot x))
           (:<< (ash x (min width arg))) (:>> (ash x (- (min width arg))))
           (:rol (let ((n (mod arg width)))
                   (logior (ash x n) (ash x (- n width)))))
           (:ldb (unless (and (typep position '(integer 0 *)) (plusp arg)
                              (<= (+ arg position) width))
                   (error "Byte must fit inside ~D bits" width))
                 (ldb (byte arg position) x))))))

;;; Live keys are replaced by name. Publish a new list so readers can keep
;;; using the previous snapshot until the UI thread installs the new keys.
(defstruct (calc-button (:constructor %button (name function arity))) name function arity)
(defvar *buttons* nil)
(defvar *buttons-changed* nil)

(defun calc-buttons () (copy-list *buttons*))

(defun define-calc-button (name function &optional (arity 1))
  "Register a numeric function, e.g. (define-calc-button \"sq\" (lambda (x) (* x x))).
In RPN the rightmost argument is X. A repeated name replaces the key."
  (check-type arity (integer 0 *))
  (let* ((label (string name))
         (button (%button label (coerce function 'function) arity)))
    (when (zerop (length label)) (error "Give the button a name"))
    (setf *buttons* (cons button (remove label *buttons* :key #'calc-button-name :test #'string-equal)))
    (when *buttons-changed* (funcall *buttons-changed*))
    button))

(defun apply-calc-button (button &rest args)
  (unless (= (length args) (calc-button-arity button))
    (error "~A needs ~D arguments" (calc-button-name button) (calc-button-arity button)))
  (let ((value (apply (calc-button-function button) args)))
    (check-type value number)
    value))

(defun rpn-step (stack op &optional value)
  "Return a new X-first stack. The display shows the first four levels.
No input is consumed on an arithmetic error or underflow."
  (flet ((need (n)
           (when (< (length stack) n) (error "~A needs ~D stack levels" op n))))
    (cond
      ((calc-button-p op)
       (let ((n (calc-button-arity op)))
         (need n)
         (cons (apply #'apply-calc-button op (reverse (subseq stack 0 n))) (nthcdr n stack))))
      ((eq op :clear) nil)
      ((eq op :push) (check-type value number) (cons value stack))
      (t
       (need 1)
       (let ((x (first stack)) (y (second stack)))
         (case op
           (:drop (rest stack))
           ((:dup :enter) (cons x stack))
           (:swap (need 2) (list* y x (cddr stack)))
           (:roll (need 2) (append (rest stack) (list x)))
           ((:sqrt :sin :cos :tan :factorial :negate :reciprocal)
            (cons (funcall (ecase op
                             (:sqrt #'exact-sqrt) (:sin #'sin) (:cos #'cos) (:tan #'tan)
                             (:factorial #'factorial) (:negate #'-) (:reciprocal #'/)) x)
                  (rest stack)))
           (otherwise
            (need 2)
            (cons (funcall (ecase op (:+ #'+) (:- #'-) (:* #'*) (:/ #'/) (:^ #'expt)) y x)
                  (cddr stack)))))))))

;;; Parse infix into a form before executing anything. Failure to parse can
;;; then fall back to a prefix Lisp form without running a function twice.
(defparameter +space+ '(#\Space #\Tab #\Newline #\Return))

(defun parse-infix (text answer)
  (let ((i 0) (end (length text)))
    (labels ((fail () (return-from parse-infix nil))
             (peek () (when (< i end) (char text i)))
             (skip () (loop while (member (peek) +space+) do (incf i)))
             (take (ch) (skip) (when (eql (peek) ch) (incf i) t))
             (digits (&optional (base 10))
               (loop while (and (peek) (digit-char-p (peek) base)) do (incf i)))
             (literal ()
               (let ((start i))
                 (cond
                   ((take #\#)
                    (unless (peek) (fail))
                    (case (char-upcase (prog1 (peek) (incf i)))
                      (#\X (digits 16)) (#\B (digits 2)) (#\O (digits 8))
                      (#\C (unless (take #\() (fail))
                           (setf i (1+ (or (position #\) text :start i) (fail)))))
                      (t (fail))))
                   (t (digits)
                      (when (eql (peek) #\.) (incf i) (digits))
                      (when (and (peek) (find (peek) "eEdDfFsSlL"))
                        (incf i)
                        (when (and (peek) (find (peek) "+-")) (incf i))
                        (digits))))
                 (let ((n (read-from-string text nil nil :start start :end i)))
                   (unless (numberp n) (fail))
                   n)))
             (identifier ()
               (let ((start i))
                 (loop while (and (peek) (or (alphanumericp (peek)) (eql (peek) #\_)))
                       do (incf i))
                 (let ((name (string-upcase (subseq text start i))))
                   (cond ((take #\()
                          (let ((args (unless (take #\))
                                        (prog1 (loop collect (sum) while (take #\,))
                                          (unless (take #\)) (fail)))))
                                (key (find name *buttons* :key #'calc-button-name :test #'string-equal)))
                            (cond (key `(apply-calc-button ',key ,@args))
                                  ((equal name "SQRT") (cons 'exact-sqrt args))
                                  (t (let ((fn (find-symbol name *package*)))
                                       (unless (and fn (fboundp fn)) (fail))
                                       (cons fn args))))))
                         ((equal name "PI") pi) ((equal name "I") #C(0 1))
                         ((equal name "ANS") answer)
                         (t (fail))))))
             (atom-expr ()
               (skip)
               (cond ((take #\() (prog1 (sum) (unless (take #\)) (fail))))
                     ((null (peek)) (fail))
                     ((alpha-char-p (peek)) (identifier))
                     ((or (digit-char-p (peek)) (find (peek) ".#")) (literal))
                     (t (fail))))
             (power ()
               (let ((x (atom-expr)))
                 (loop while (take #\!) do (setf x `(factorial ,x)))
                 (if (take #\^) `(expt ,x ,(unary)) x)))
             (unary ()
               (cond ((take #\-) `(- ,(unary))) ((take #\+) (unary)) (t (power))))
             (product ()
               (loop with x = (unary)
                     do (cond ((take #\*) (setf x `(* ,x ,(unary))))
                              ((take #\/) (setf x `(/ ,x ,(unary))))
                              (t (return x)))))
             (sum ()
               (loop with x = (product)
                     do (cond ((take #\+) (setf x `(+ ,x ,(product))))
                              ((take #\-) (setf x `(- ,x ,(product))))
                              (t (return x))))))
      (let ((form (sum)))
        (skip)
        (when (= i end) form)))))

(defun read-form (text)
  (multiple-value-bind (form end) (read-from-string text)
    (when (position-if-not (lambda (ch) (member ch +space+)) text :start end)
      (error "Enter one expression at a time"))
    form))

(defun expression-form (text answer)
  ;; (- 7 -3) is valid prefix subtraction and could also parse as -7 - 3.
  ;; Prefer the Lisp reading for a spaced operator with numeric arguments.
  (when (and (> (length text) 3) (char= (char text 0) #\()
             (find (char text 1) "+-") (member (char text 2) +space+))
    (let ((form (ignore-errors (read-form text))))
      (when (and (consp form) (every #'numberp (rest form)))
        (return-from expression-form form))))
  (or (parse-infix text answer)
      (and (char= #\( (char text 0)) (read-form text))
      (error "Check the expression or use a Lisp form")))

(defun calc-eval (input &optional (answer 0))
  "Evaluate infix notation or one trusted Common Lisp form in LISPCALC.USER.
A fixed-arity DEFUN both defines the function and installs a live key."
  (with-standard-io-syntax
    (let* ((*package* (find-package :generix.lispcalc.user))
           (*read-eval* nil)
           (text (string-trim +space+ input)))
      (when (zerop (length text)) (error "Enter an expression"))
      (let ((form (expression-form text answer)))
        (if (and (consp form) (eq 'defun (first form)))
            (let ((name (second form)) (args (third form)))
              (unless (and (symbolp name) (eq (symbol-package name) *package*)
                           (listp args) (every #'symbolp args)
                           (not (intersection args lambda-list-keywords)))
                (error "Use a local function name and fixed arguments"))
              (eval form)
              (define-calc-button (string-downcase name) name (length args)))
            (let ((result (eval form)))
              (check-type result (or number calc-button))
              result))))))
