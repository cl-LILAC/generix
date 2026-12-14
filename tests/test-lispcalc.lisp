;;;; make test-lispcalc
;;;; For the arithmetic suite alone, set GENERIX_LISPCALC_ENGINE_ONLY=1
;;;; and run sbcl --noinform --non-interactive --load tests/test-lispcalc.lisp.
(in-package #:cl-user)
(require :asdf)
(defparameter *engine-only* (equal "1" (uiop:getenv "GENERIX_LISPCALC_ENGINE_ONLY")))
(if *engine-only*
    (load "apps/lispcalc/engine.lisp")
    (progn
      (asdf:load-asd (truename "generix.asd"))
      (asdf:load-system "generix/lispcalc")))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.lispcalc-engine-tests
  (:use #:cl #:generix.lispcalc.engine #:generix.test-helpers))
(in-package #:generix.lispcalc-engine-tests)

(defmacro rejects (&body forms)
  `(handler-case (progn ,@forms nil) (error () t)))

(with-checks ("LispCalc arithmetic")
  (run-check "Rational division stays exact" (eql 1/2 (calc-eval "1/3 + 1/6")))
  (run-check "Grouping and multiplication precede addition"
    (eql 15 (calc-eval "2 + 3 * (4 + 1/3)")))
  (run-check "A leading parenthesis need not start a Lisp form"
    (eql 14 (calc-eval "(2 + 5) * 2")))
  (run-check "Powers associate right and bind before unary minus"
    (and (= -512 (calc-eval "-2^3^2")) (= 1/8 (calc-eval "2^-3"))))
  (run-check "Factorial is postfix and arbitrary precision"
    (and (= 720 (calc-eval "(2*3)!"))
         (= (calc-eval "100!") (reduce #'* (loop for i from 1 to 100 collect i)))))
  (run-check "sin(pi/4) uses double precision"
    (< (abs (- (calc-eval "sin(pi/4)") (sqrt 0.5d0))) 1d-14))
  (run-check "Infix calls, literals and the previous answer"
    (= 514 (calc-eval "expt(2, 9) + Ans + 1e-1 * 10" 1)))
  (run-check "Lisp rational and bignum results"
    (and (eql 1/2 (calc-eval "(+ 1/3 1/6)"))
         (= (ash 1 128) (calc-eval "(expt 2 128)"))))
  (run-check "Prefix subtraction and grouped unary negation"
    (and (= 10 (calc-eval "(- 7 -3)")) (= -10 (calc-eval "(-7 - 3)"))))
  (run-check "Nested Lisp evaluation with lexically bound variables"
    (= 15 (calc-eval "(let ((x 3)) (+ (* x x) 6))")))
  (run-check "Complex literals, infix imaginary unit and exact roots"
    (and (eql #C(0 1) (calc-eval "sqrt(-1)"))
         (= -1 (calc-eval "#C(0 1) * i"))
         (= #C(3 4) (calc-eval "(complex 3 4)"))
         (eql 2/3 (calc-eval "sqrt(4/9)"))))
  (run-check "Lisp radix literals in infix"
    (= 265 (calc-eval "#xFF + #o7 + #b11")))
  (run-check "Reject trailing junk, extra forms, reader eval and nonnumeric results"
    (and (rejects (calc-eval "4+2x"))
         (rejects (calc-eval "(+ 1 2) (+ 3 4)"))
         (rejects (calc-eval "(+ #.(+ 1 2) 3)"))
         (rejects (calc-eval "(list 1 2)"))))
  (run-check "Numeric errors are signalled"
    (and (rejects (calc-eval "1/0")) (rejects (calc-eval "(-1)!"))))
  (run-check "Exact printer round trips outside the double range"
    (let* ((*print-base* 16) (n (expt 2 2048)) (e (make-calc-entry "2^2048" n)))
      (and (= n (parse-integer (calc-entry-exact e) :radix 10))
           (= n (calc-entry-value e)))))
  (run-check "Exact tape literals can be evaluated again without losing precision"
    (loop for x in (list 1/7 (ash 1 180) #C(2/3 -4/5) pi)
          always (eql x (calc-eval (number-text x)))))
  (run-check "Tape stores exact and approximate ratio text"
    (let ((e (make-calc-entry "1/3" 1/3)))
      (and (equal "1/3" (calc-entry-exact e)) (search "0.333" (calc-entry-approximation e)))))
  (let ((s '(2 3 4 5)))
    (run-check "RPN push lifts without losing T" (equal '(7 2 3 4 5) (rpn-step s :push 7)))
    (run-check "Enter, duplicate, drop and swap"
      (and (equal '(2 2 3 4 5) (rpn-step s :enter))
           (equal s (rpn-step (rpn-step s :dup) :drop))
           (equal '(3 2 4 5) (rpn-step s :swap))))
    (run-check "Roll and clear" (and (equal '(3 4 5 2) (rpn-step s :roll)) (null (rpn-step s :clear))))
    (run-check "Y op X respects operand order and exactness"
      (and (equal '(3/2 4 5) (rpn-step s :/)) (equal '(1 4 5) (rpn-step s :-))
           (equal '(9 4 5) (rpn-step s :^))))
    (run-check "Stack errors preserve the original operands"
      (and (rejects (rpn-step '(3) :+)) (rejects (rpn-step '(0 7) :/)) (equal s '(2 3 4 5)))))
  (run-check "Word load and bit toggles"
    (and (= #xffffffff (register-op -1 32 :load))
         (= (ash 1 63) (register-op 0 64 :toggle 63))
         (= 0 (register-op 1 32 :toggle 0))))
  (run-check "Logical shifts and rotate wrap at word width"
    (and (= 0 (register-op #x80000000 32 :<<))
         (= #x7fffffff (register-op -1 32 :>>))
         (= 3 (register-op #x80000001 32 :rol))
         (= 2 (register-op (ash 1 63) 64 :rol 66))))
  (run-check "Boolean masks affect only the register"
    (and (= #x0A (register-op #xAA 32 :and #x0F)) (= 15 (register-op 5 32 :or 10))
         (= 9 (register-op 12 32 :xor 5)) (= #xffffff00 (register-op 255 32 :not))))
  (run-check "Bitfield slicing and invalid bit ranges"
    (and (= #xBE (register-op #xDEADBEEF 32 :ldb 8 8))
         (rejects (register-op 1 32 :toggle 32)) (rejects (register-op 1 64 :ldb 9 56))))
  (run-check "Degrees and radians"
    (and (< (abs (- pi (convert-unit 180 :deg :rad))) 1d-12)
         (< (abs (- 90 (convert-unit (/ pi 2) :rad :deg))) 1d-12)))
  (run-check "Binary data sizes"
    (and (= 1024 (convert-unit 1 "MiB" "KiB")) (= 1/1024 (convert-unit 1 :mib :gib))))
  (run-check "Periods and frequency"
    (and (= 1/2 (convert-unit 500 :us :ms)) (= 60 (convert-unit 50/3 :ms :hz))
         (= 125 (convert-unit 8000 :hz :us))))
  (run-check "Exact temperature offsets and incompatible units"
    (and (= 32 (convert-unit 0 :c :f)) (= 100 (convert-unit 212 :f :c))
         (= 0 (convert-unit 27315/100 :k :c)) (rejects (convert-unit 1 :c :ms))))
  (let ((generix.lispcalc.engine::*buttons* nil) (*buttons-changed* nil))
    (run-check "Register, replace and apply a custom function"
      (define-calc-button "quad" (lambda (x) (* x x)))
      (define-calc-button "QUAD" (lambda (x) (* x 4)))
      (and (= 1 (length (calc-buttons))) (= 12 (calc-eval "quad(3)"))
           (= 16 (apply-calc-button (first (calc-buttons)) 4))))
    (run-check "DEFUN installs an infix, Lisp and RPN formula"
      (let ((key (calc-eval "(defun delta (y x) (- y x))")))
        (and (= 2 (calc-button-arity key)) (= 4 (calc-eval "delta(7,3)"))
             (= 4 (calc-eval "(delta 7 3)")) (equal '(4) (rpn-step '(3 7) key)))))))

(when cl-user::*engine-only* (sb-ext:exit :code 0))

(defpackage #:generix.lispcalc-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:calc #:generix.lispcalc) (#:agent #:generix.agentic)
                    (#:menu #:generix.desktop-menu)))
(in-package #:generix.lispcalc-tests)

(defun pump (s &optional (steps 4))
  (dotimes (i steps) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (png w h) (capture-session-png s path)
    (run-check path (and (= w 1360) (= h 800) (probe-file png)))))

(defun check-idle (s root)
  (generix.notifications:dismiss-notification :all)
  (pump s 16)
  (sb-ext:gc :full t)
  (when (fboundp 'sb-impl::run-pending-finalizers)
    (funcall 'sb-impl::run-pending-finalizers))
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (let ((paints (ui-paint-count root)) (uploads (ui-upload-count root))
        (before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (run-check (format nil "4096 idle session steps allocated ~D B" bytes)
        (and (zerop bytes) (= paints (ui-paint-count root)) (= uploads (ui-upload-count root)))))))

(defun find-id (node id)
  (if (eql id (ui-id node)) node
      (and (typep node 'ui-container)
           (loop for child in (ui-children node) thereis (find-id child id)))))

(defun desktop-tests (s)
  (let ((item (menu:find-desktop-menu-item :lispcalc)))
    (run-check "Applications menu opens LispCalc"
      (and item (menu:desktop-menu-item-invoke item (session-engine s)))))
  (pump s 6)
  (let* ((eng (session-engine s)) (win (first (session-native-windows s)))
         (app (native-window-app win)) (root (ui-app-root app))
         (input (calc::calc-input app)) (paper (calc::paper app)))
    (labels ((key (ks) (window-handle-key win eng 0 ks 0 1))
             (type-in (text) (loop for ch across text do (key (char-code ch))))
             (submit (text) (type-in text) (key #xff0d))
             (click (node &optional (button 272))
               (pump s 2)
               (let* ((node (if (typep node 'ui-node) node (find-id root node)))
                      (entry (window-entry win))
                      (x (+ (ui-x node) 6)) (y (+ (ui-y node) 8))
                      (sx (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)))
                      (sy (+ y (surface-entry-y entry) (generix.ui::root-origin-y root))))
                 (assert (eq node (ui-hit-test root x y)) () "Control ~S is obscured" (ui-id node))
                 (window-handle-pointer-button win eng sx sy button 1 0)
                 (window-handle-pointer-button win eng sx sy button 0 0))
               (pump s 2)))
      (run-check "Default algebraic mode with input focus and a collapsed drawer"
        (and (typep app 'calc:lispcalc-app) (not (calc:calc-rpn-p app))
             (not (calc:calc-bits-p app)) (eq input (ui-focused-node root))))
      (type-in "1/3 + 1/9") (key #xff08) (type-in "6") (click :enter)
      (let* ((first (first (ui-children paper))) (entry (ui-object first)))
        (run-check "The row is a typed presentation of an exact ratio"
          (and (typep first 'ui-presentation-chip)
               (eq 'calc:calc-entry (ui-ptype first)) (eq 'calc:calc-entry (present-object entry))
               (eq entry (first (calc:calc-tape app))) (eql 1/2 (calc:calc-entry-value entry))
               (eq :calc-entry (agent:packet-kind (agent:serialize-for-agent entry)))))
        (click :float)
        (click first)
        (run-check "Float mode leaves the literal used for recall intact"
          (and (calc::float-mode-p app) (equal "1/2" (ui-value input))))
        (key #xff1b)
        (click :float))
      (submit "2 + 3 * (4 + 1/3)")
      (run-check "Algebraic precedence from the keyboard" (= 15 (calc:calc-value app)))
      (submit "(expt 2 128)")
      (run-check "Raw Lisp input on the same line" (= (expt 2 128) (calc:calc-value app)))
      (submit "sqrt(-1)")
      (run-check "Complex calculation" (= #C(0 1) (calc:calc-value app)))
      (submit "sin(pi/4)")
      (submit "(defun sq (x) (* x x))")
      (let* ((band (first (ui-children (calc::user-keys app))))
             (button (first (ui-children band))))
        (pump s)
        (run-check "The queued refresh preserves the active function key"
          (eq root (ui-root-of button)))
        (run-check "Live function key has presentation and agent context"
          (and (eq 'calc:calc-button (present-object (ui-object button)))
               (eq :calc-button (agent:packet-kind (agent:serialize-for-agent (ui-object button))))))
        (type-in "3/2") (click button)
        (run-check "Live button computes on a pending operand" (eql 9/4 (calc:calc-value app))))
      (type-in "180") (click :convert)
      (run-check "Unit controls convert degrees to radians" (< (abs (- pi (calc:calc-value app))) 1d-12))
      (submit "(+ 1/3 1/6)")
      (capture s "build/lispcalc-algebraic.png")
      (key #x72)
      (run-check "R toggles to RPN with the last answer in X"
        (and (calc:calc-rpn-p app) (eql 1/2 (first (calc:calc-stack app)))))
      (click :clear)
      (submit "7") (submit "12") (submit "2") (click :/)
      (run-check "RPN division uses Y / X" (equal '(6 7) (calc:calc-stack app)))
      (type-in "3") (key #x2b) (click :dup) (click :swap)
      (run-check "Keyboard RPN operator accepts a pending X" (equal '(9 9 7) (calc:calc-stack app)))
      (type-in "0") (click :/)
      (run-check "Division failure retains the stack and editable operand"
        (and (equal '(9 9 7) (calc:calc-stack app)) (equal "0" (ui-value input))))
      (key #xff1b)
      (key #x62)
      (run-check "B opens a 32-bit drawer" (and (calc:calc-bits-p app) (= 32 (calc:calc-width app))))
      (submit "#xDEADBEEF")
      (click :ldb)
      (run-check "LDB extracts the low byte" (= #xEF (calc:calc-value app)))
      (click :<<) (click :and)
      (run-check "Shift and mask operands" (= #xDE (calc:calc-value app)))
      (click :width) (click 63) (click :rol)
      (run-check "Interactive 64-bit grid, carry wrap and linked readouts"
        (let ((lines (ui-children (calc::radix-well app))))
          (and (= 64 (calc:calc-width app)) (= #x1bd (calc:calc-value app))
               (= 5 (length lines)) (equal "00000000000001BD" (ui-label-text (first lines)))
               (equal "445" (ui-label-text (second lines))) (ui-value (find-id root 0)))))
      (submit "#xC0DE0040DEADBEEF") (click 12)
      (run-check "All four labeled stack levels and auto-scrolling tape"
        (and (= #xC0DE0040DEADAEEF (calc:calc-value app))
             (equal '("T:" "Z:" "Y:" "X:")
                    (mapcar #'calc::line-tag (ui-children (calc::display-well app))))
             (plusp (ui-scroll-y (calc::tape-scroll app)))))
      (capture s "build/lispcalc-rpn-bits.png")
      (check-idle s root)
      (click :bits) (click :rpn)
      (key #xff09)
      (run-check "Tab returns focus and supports a leading R in a function name"
        (submit "round(2.7)") (and (= 3 (calc:calc-value app)) (eq input (ui-focused-node root))))
      (submit "1/2")
      (let ((row (car (last (ui-children paper)))))
        (click row 274)
        (run-check "Middle-click inserts a literal in the Workbench REPL"
          (let* ((wb (native-window-app (session-workbench-win s)))
                 (field (ui-focused-node (ui-app-root wb))))
            (and (eq :repl (generix.workbench:workbench-mode wb))
                 (eq :shell-input (ui-id field)) (equal "1/2" (ui-value field)))))
        (click row 273)
        (run-check "Right-click opens Object Inspector on the same entry"
          (eq (ui-object row)
              (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))))))

(with-checks ("LispCalc desktop")
  (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
    (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
  (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1360 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect (desktop-tests s) (destroy-desktop-session s))))
