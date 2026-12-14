;;;; LispCalc — paper tape, RPN and register tools on the retained Motif UI.
(defpackage #:generix.lispcalc
  (:use #:cl #:generix.lispcalc.engine #:generix.protocol #:generix.ui
        #:generix.canvas #:generix.theme)
  (:local-nicknames (#:win #:generix.windows) (#:session #:generix.session)
                    (#:agent #:generix.agentic))
  (:export #:lispcalc #:open-lispcalc #:lispcalc-app #:calc-tape #:calc-stack
           #:calc-rpn-p #:calc-bits-p #:calc-width #:calc-value #:calc-submit
           #:calc-eval #:factorial #:convert-unit #:rpn-step #:register-op
           #:calc-entry #:make-calc-entry #:calc-entry-expression #:calc-entry-value
           #:calc-entry-exact #:calc-entry-approximation #:splice-calc-entry
           #:inspect-calc-entry #:calc-button #:define-calc-button #:calc-buttons
           #:calc-button-name #:calc-button-arity #:apply-calc-button))
(in-package #:generix.lispcalc)

;;; Presentations keep the actual number, even with Float selected.
(define-presentation-type calc-entry (presentation-object)
  "An expression and its numeric result on the LispCalc tape.")

(defmethod present-object ((entry calc-entry))
  (values 'calc-entry (format nil "~A = ~A" (calc-entry-expression entry) (calc-entry-exact entry))))

(defmethod inspect-object ((entry calc-entry) (body generix.apps::item-list))
  (generix.apps::show-rows body
    (list (format nil "Expression   ~A" (calc-entry-expression entry))
          (format nil "Result       ~A" (calc-entry-exact entry))
          (format nil "Float        ~A" (or (calc-entry-approximation entry) "Out of range"))
          (format nil "Lisp type    ~S" (type-of (calc-entry-value entry))))))

(defmethod agent:serialize-for-agent ((entry calc-entry) &key (detail-level :standard))
  (agent:make-context-packet
   :calc-entry (calc-entry-expression entry)
   :fields (agent:context-fields "Result" (calc-entry-exact entry)
                                 "Float" (calc-entry-approximation entry)
                                 "Type" (unless (eq detail-level :brief)
                                          (type-of (calc-entry-value entry))))))

(define-presentation-type calc-button (presentation-object)
  "A live function key in LispCalc.")

(defmethod present-object ((key calc-button))
  (values 'calc-button (format nil "~A (~D args)" (calc-button-name key) (calc-button-arity key))))

(defmethod agent:serialize-for-agent ((key calc-button) &key (detail-level :standard))
  (declare (ignore detail-level))
  (agent:make-context-packet :calc-button (calc-button-name key)
                             :fields (agent:context-fields "Arity" (calc-button-arity key))))

(define-command inspect-calc-entry ((entry calc-entry)) ()
  "Open the Object Inspector on this calculation."
  (invoke-command 'open-inspector nil)
  (invoke-command 'inspect-anything entry))

(define-command splice-calc-entry ((entry calc-entry)) ()
  "Insert an exact number at the Workbench REPL cursor without submitting it."
  (let ((win (invoke-command 'generix.workbench:open-workbench-shell nil)))
    (when win
      (let* ((app (win:native-window-app win))
             (model (generix.workbench::shell-model app))
             (field (generix.shell::shell-field model)))
        (generix.ui::text-replace field (calc-entry-exact entry))
        (setf (generix.shell:shell-app-input-buffer model) (ui-value field))
        (ui-focus (ui-app-root app) field)
        win))))

;;; Layout helpers. Keep the key matrix uniform even when the labels change.
(defun row (&rest children)
  (make-instance 'ui-hstack :gap 3 :padding 0 :children children))

(defun caption (text &optional (font :ui-bold))
  (make-instance 'ui-label :text text :font font))

(defun field (id &optional (initial "") (weight 1))
  (let ((input (make-instance 'ui-text-input :id id :min-h 26 :weight weight :value initial)))
    (generix.ui::text-move input (length initial) nil)
    input))

(defclass key-cap (ui-button) ())
(defmethod ui-measure ((key key-cap) w h)
  (declare (ignore w h))
  (values 0 26))

(defmethod ui-render ((key key-cap) canvas theme root)
  (let* ((down (generix.ui::pressed-p key))
         (active (or (ui-value key) (eq key (ui-hovered-node root))))
         (ramp (if active (theme-active-ramp theme) (theme-chrome-ramp theme)))
         (x (ui-draw-x key root)) (y (ui-draw-y key root)) (w (ui-w key)) (h (ui-h key))
         (label (ui-label-text key)) (width (measure-text label :font :mono-bold))
         (offset (if down 1 0)))
    (generix.ui::paint-bevel canvas x y w h (bevel-ramp-base ramp)
                             (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                             :sunken-p (or down (ui-value key)))
    (canvas-draw-text canvas label (+ x offset (max 2 (floor (- w width) 2)))
                      (+ y offset (floor (- h 15) 2)) (bevel-ramp-fg ramp) :font :mono-bold)))

(defun key-cap (text action &key id (weight 1) active (min-w 0))
  (make-instance 'key-cap :id id :text text :value active :min-w min-w :weight weight
                 :action (lambda (key) (declare (ignore key)) (funcall action))))

;;; LCD lines are prepared only when a value changes. Long exact results
;;; remain available in full via the tape's horizontal scrollbar.
(defclass lcd-line (ui-node)
  ((tag :initarg :tag :reader line-tag)
   (font :initarg :font :reader line-font)
   (role :initarg :role :reader line-role)))

(defun line (tag text &optional (role :well) (font :mono) (height 20))
  (make-instance 'lcd-line :tag tag :text text :role role :font font :min-h height :weight 1))

(defmethod ui-render ((n lcd-line) c theme root)
  (let* ((x (ui-draw-x n root)) (y (ui-draw-y n root)) (w (ui-w n))
         (font (line-font n)) (text (ui-label-text n))
         (size (measure-text text :font font))
         (pos (+ x (max 45 (- w 4 size)))))
    (canvas-draw-text c (line-tag n) (+ x 3) (+ y (floor (- (ui-h n) 14) 2))
                      (theme-muted-fg theme) :font :mono-small)
    (canvas-draw-text c text pos (+ y (floor (- (ui-h n) (ui-min-h n)) 2))
                      (theme-role-color theme (line-role n)) :font font)
    (when (> (+ pos size) (+ x w))
      ;; Never silently show a prefix of a large number as the result.
      (canvas-fill-rect c (+ x w -24) y 24 (ui-h n) (theme-well-base theme))
      (canvas-draw-text c "..." (+ x w -23) (+ y (floor (- (ui-h n) 14) 2))
                        (theme-warn-fg theme) :font :mono-small))))

(defun well (&optional (weight 0))
  (make-instance 'ui-vstack :padding 6 :gap 1 :well-p t :weight weight))

(defclass tape-row (ui-presentation-chip)
  ((stamp :initarg :stamp :reader tape-stamp)
   (decimal :initarg :decimal :reader tape-decimal)))

(defmethod ui-measure ((n tape-row) w h)
  (declare (ignore w h))
  (values (+ 28 (max (measure-text (tape-stamp n) :font :mono-small)
                     (measure-text (ui-label-text n) :font :mono-bold)
                     (if (tape-decimal n) (measure-text (tape-decimal n) :font :mono-small) 0)))
          (if (tape-decimal n) 65 48)))

(defmethod ui-render ((n tape-row) c theme root)
  (let ((x (ui-draw-x n root)) (y (ui-draw-y n root)))
    (when (or (eq n (ui-hovered-node root)) (generix.ui::pressed-p n))
      (canvas-fill-rect c x y (ui-w n) (ui-h n) (theme-cur-line-bg theme)))
    (canvas-draw-text c (tape-stamp n) (+ x 7) (+ y 4) (theme-syn-kw theme) :font :mono-small)
    (canvas-draw-text c (ui-label-text n) (+ x 14) (+ y 21) (theme-well-fg theme) :font :mono-bold)
    (when (tape-decimal n)
      (canvas-draw-text c (tape-decimal n) (+ x 14) (+ y 41) (theme-ok-fg theme) :font :mono-small))
    (canvas-fill-rect c (+ x 6) (+ y (ui-h n) -1) (max 0 (- (ui-w n) 12)) 1
                      (theme-gutter-bg theme))))

(defmethod ui-pointer-action ((n tape-row) (button (eql 272))) (values :recall "Recall exact value"))
(defmethod ui-pointer-action ((n tape-row) (button (eql 274))) (values :splice "Splice into Workbench REPL"))
(defmethod ui-pointer-action ((n tape-row) (button (eql 273))) (values :inspect "Inspect calculation"))
(defmethod ui-handle-pointer ((n tape-row) phase x y button mods)
  (cond ((and (eq phase :press) (= button 274)) (splice-calc-entry (ui-object n)) t)
        ((and (eq phase :press) (= button 273)) (inspect-calc-entry (ui-object n)) t)
        (t (call-next-method))))

(defclass tape-view (ui-scroll-view) ())
(defmethod ui-measure ((n tape-view) w h)
  (declare (ignore w h))
  (values 0 90))

(defclass lispcalc-app (ui-window-app)
  ((stack :initform nil :accessor calc-stack)
   (rpn :initform nil :accessor calc-rpn-p)
   (float :initform nil :accessor float-mode-p)
   (literal :initform nil :accessor literal-input-p)
   (width :initform 32 :accessor calc-width)
   (input :initform (field :input "" 5) :reader calc-input)
   (display :initform (well 1) :reader display-well)
   (status :initform (caption "" :mono-small) :reader status-line)
   (rpn-key :reader rpn-key)
   (bits-key :reader bits-key)
   (float-key :reader float-key)
   (stack-keys :reader stack-keys)
   (enter-key :reader enter-key)
   (installed-buttons :initform nil :accessor installed-buttons)
   (user-keys :initform (make-instance 'ui-vstack :visible-p nil :padding 0 :gap 3) :reader user-keys)
   (drawer :reader drawer)
   (word-key :reader word-key)
   (radix :initform (well 1) :reader radix-well)
   (bits :initform (make-instance 'ui-vstack :padding 0 :gap 4 :weight 2) :reader bit-grid)
   (mask :initform (field :mask "#xFF") :reader mask-input)
   (count :initform (field :count "1") :reader count-field)
   (size :initform (field :size "8") :reader size-field)
   (position :initform (field :position "0") :reader position-field)
   (paper :initform (make-instance 'ui-vstack :well-p t :padding 3 :gap 1) :reader paper)
   (scroll :reader tape-scroll)
   (count-label :initform (caption "0 entries" :mono-small) :reader count-label))
  (:default-initargs :title "LispCalc"))

(defun calc-bits-p (app) (ui-visible-p (drawer app)))
(defun calc-value (app) (or (first (calc-stack app)) 0))
(defun calc-tape (app) (mapcar #'ui-object (ui-children (paper app))))

(defun focus-input (app)
  (ui-focus (ui-app-root app) (calc-input app)))

(defun set-input (app text)
  (let ((field (calc-input app)))
    (setf (ui-value field) text)
    (generix.ui::text-move field (length text) nil)
    (focus-input app)))

(defun append-entry (app expression value)
  (let* ((entry (make-calc-entry expression value))
         (n (1+ (length (ui-children (paper app)))))
         (exact (calc-entry-exact entry))
         (approx (and (not (integerp value)) (calc-entry-approximation entry))))
    (ui-attach (paper app)
               (make-instance 'tape-row :object entry :ptype 'calc-entry
                              :stamp (format nil "~3,'0D   ~A" n expression)
                              :text (format nil "=  ~A" exact)
                              :decimal (when approx (format nil "≈  ~A" approx))
                              :action (lambda (row)
                                        (set-input app (calc-entry-exact (ui-object row))))))
    (setf (ui-label-text (count-label app)) (format nil "~D entr~:@P" n)
          (ui-scroll-x (tape-scroll app)) 0
          (ui-scroll-y (tape-scroll app)) most-positive-fixnum)
    entry))

;;; The current value is always X. In algebraic mode a result replaces X.
;;; RPN pushes lift the stack. Register edits replace X without lifting.
(defun display-number (app value)
  (let ((entry (make-calc-entry "" value)))
    (if (float-mode-p app)
        (or (calc-entry-approximation entry) (calc-entry-exact entry))
        (calc-entry-exact entry))))

(defun refresh-display (app)
  (let* ((stack (calc-stack app)) (x (calc-value app))
         (display (display-well app)) (floating (float-mode-p app)))
    (ui-rebuild-children
     display
     (if (calc-rpn-p app)
         (loop for index downfrom 3 for tag in '("T:" "Z:" "Y:" "X:")
               for value = (nth index stack)
               collect (line tag (if value (display-number app value) "—")
                             (if (zerop index) :ok :well)
                             (if (zerop index) '(:mono-bold . 18) :mono)
                             (if (zerop index) 24 19)))
         (let ((entry (make-calc-entry "" x)))
           (list (line "ANS" (or (and floating (calc-entry-approximation entry))
                                 (calc-entry-exact entry)) :ok '(:mono-bold . 22) 29)
                 (line (if floating "LISP" "FLOAT")
                       (if floating (calc-entry-exact entry)
                           (or (calc-entry-approximation entry) "Out of range"))
                       :num :mono-small 17)))))
    (when (calc-bits-p app)
      (let* ((width (calc-width app)) (word (and (integerp x) (register-op x width :load)))
             (bin (and word (format nil "~V,'0B" width word))))
        (ui-rebuild-children
         (radix-well app)
         (if word
             (list* (line "HEX" (format nil "~V,'0X" (/ width 4) word) :ok '(:mono-bold . 17) 23)
                    (line "DEC" (format nil "~D" word))
                    (line "OCT" (format nil "~O" word) :num)
                    (line "BIN" (subseq bin 0 32) :kw)
                    (when (= width 64) (list (line "" (subseq bin 32) :kw))))
             (list (line "X" "Enter an integer" :warn))))
        (dolist (band (ui-children (bit-grid app)))
          (dolist (key (rest (ui-children band)))
            (let ((on (and word (logbitp (ui-id key) word))))
              (setf (ui-label-text key) (cond ((null word) "-") (on "1") (t "0"))
                    (ui-value key) on))))))))

(defun hint (app &optional message)
  (setf (ui-label-text (status-line app))
        (or message
            (if (calc-rpn-p app)
                "Enter pushes   /   Tab for a literal   /   Esc clears input"
                "2 + 3 * 4   /   (expt 2 128)   /   Trusted Lisp"))))

(defmacro with-feedback ((app) &body body)
  `(handler-case (generix.isolation:with-bounded-interactive-evaluation ,@body)
     (error (problem) (hint ,app (princ-to-string problem)) nil)))

(defun finish-operation (app next expression)
  (when (and expression next) (append-entry app expression (first next)))
  (setf (calc-stack app) next (literal-input-p app) nil)
  (set-input app "")
  (refresh-display app)
  (hint app)
  (first next))

(defun pending-input (app)
  (let ((s (ui-value (calc-input app))))
    (unless (zerop (length s)) s)))

(defun operand-stack (app)
  "Keep a pending operand provisional until the operation has succeeded."
  (let ((text (pending-input app)) (stack (calc-stack app)))
    (if text
        (rpn-step (if (calc-rpn-p app) stack (rest stack)) :push (calc-eval text (calc-value app)))
        stack)))

(defun operate (app op)
  (with-feedback (app)
    (let* ((stack (unless (eq op :clear) (operand-stack app)))
           (next (rpn-step stack op))
           (arity (cond ((typep op 'calc-button) (calc-button-arity op))
                        ((member op '(:+ :- :* :/ :^)) 2)
                        (t 1)))
           (name (if (typep op 'calc-button) (calc-button-name op) (symbol-name op))))
      (finish-operation
       app next
       (unless (member op '(:drop :clear :swap :roll))
         (format nil "~A(~{~A~^, ~})" name
                 (mapcar #'number-text (reverse (subseq stack 0 arity)))))))))

(declaim (ftype function refresh-user-keys clear-calc-input))
(defun calc-submit (app &optional (text (pending-input app)))
  "Submit an expression, retaining the input and stack on error."
  (with-feedback (app)
    (cond
      (text
       (let ((value (calc-eval text (calc-value app))))
         (cond ((typep value 'calc-button)
                (refresh-user-keys app)
                (clear-calc-input app)
                (hint app (format nil "Installed ~A" (calc-button-name value)))
                value)
               (t (finish-operation app (cons value (if (calc-rpn-p app) (calc-stack app)
                                                        (rest (calc-stack app)))) text)))))
      ((calc-rpn-p app) (operate app :enter))
      (t (focus-input app)))))

(defun clear-calc-input (app)
  (setf (literal-input-p app) nil)
  (set-input app "")
  (hint app))

(defun toggle-rpn (app)
  (let ((on (not (calc-rpn-p app))))
    (setf (calc-rpn-p app) on (ui-value (rpn-key app)) on
          (ui-visible-p (stack-keys app)) on
          (ui-label-text (enter-key app)) (if on "Enter" "=")
          (literal-input-p app) nil)
    (refresh-display app)
    (focus-input app)
    (hint app)))

(defun toggle-bits (app)
  (let ((on (not (calc-bits-p app))))
    (setf (ui-visible-p (drawer app)) on (ui-value (bits-key app)) on)
    (refresh-display app)
    (focus-input app)))

(defun toggle-float (app)
  (let ((on (not (float-mode-p app))))
    (setf (float-mode-p app) on (ui-value (float-key app)) on
          (ui-label-text (float-key app)) (if on "Float" "Exact"))
    (refresh-display app)
    (focus-input app)))

;;; Keyboard and pointer input share the same text editing operations.
(defun insert-token (app token)
  (focus-input app)
  (generix.ui::text-replace (calc-input app) token))

(defun binary-key (app op)
  (if (calc-rpn-p app)
      (operate app op)
      (progn
        (when (and (not (pending-input app)) (calc-stack app))
          (insert-token app "Ans"))
        (insert-token app (symbol-name op)))))

(defun function-key (app op)
  (cond ((calc-rpn-p app) (operate app op))
        ((eq op :factorial) (insert-token app (if (pending-input app) "!" "Ans!")))
        ((eq op :negate)
         (let ((text (pending-input app)))
           (set-input app (if text (format nil "-(~A)" text) "-"))))
        ((eq op :reciprocal) (operate app op))
        (t (insert-token app (format nil "~(~A~)(" op)))))

(defun backspace (app)
  (focus-input app)
  (ui-handle-key (calc-input app) 0 #xff08 0 1))

(defmethod win:app-handle-key :around ((app lispcalc-app) win eng kc ks mods state)
  (when (and (= state 1) (zerop (logand mods #x4c)))
    (let ((focus (ui-focused-node (ui-app-root app))) (text (pending-input app)))
      (cond
        ((= ks #xff09)
         (setf (literal-input-p app) t)
         (focus-input app)
         (hint app "Literal input   /   Enter to evaluate"))
        ((= ks #xff1b) (clear-calc-input app))
        ((and (typep focus 'ui-text-input) (not (eq focus (calc-input app))))
         (if (member ks '(#xff0d #xff8d)) (focus-input app)
             (return-from win:app-handle-key (call-next-method))))
        ((member ks '(#xff0d #xff8d)) (calc-submit app))
        ((and (not text) (not (literal-input-p app)) (= ks #x72)) (toggle-rpn app))
        ((and (not text) (not (literal-input-p app)) (= ks #x62)) (toggle-bits app))
        ((and (calc-rpn-p app) (not (literal-input-p app))
              (or (null text) (not (find #\( text)))
              (member ks '(43 45 42 47 94)))
         (binary-key app (case ks (43 :+) (45 :-) (42 :*) (47 :/) (94 :^))))
        (t
         (when (or (<= #x20 ks #x7e) (= ks #xff08))
           (focus-input app)
           (when (and (null text) (not (calc-rpn-p app)) (calc-stack app)
                      (not (literal-input-p app)) (member ks '(43 42 47 94 33)))
             (insert-token app "Ans")))
         (return-from win:app-handle-key (call-next-method))))
      (return-from win:app-handle-key t)))
  (call-next-method))

;;; Programmer drawer. All operands and masks are evaluated on an explicit
;;; action, never by rendering, hovering or polling.
(defun integer-field (field)
  (with-standard-io-syntax
    (let ((*read-eval* nil) (text (string-trim " " (ui-value field))))
      (multiple-value-bind (n end) (read-from-string text)
        (unless (and (integerp n) (= end (length text))) (error "Expected an integer mask or count"))
        n))))

(defun edit-word (app op &optional index)
  (with-feedback (app)
    (let* ((stack (operand-stack app))
           (width (calc-width app))
           (x (register-op (or (first stack) 0) width :load))
           (arg (case op
                  (:toggle index) ((:<< :>> :rol) (integer-field (count-field app)))
                  ((:and :or :xor) (integer-field (mask-input app)))
                  (:ldb (integer-field (size-field app)))))
           (pos (if (eq op :ldb) (integer-field (position-field app)) 0))
           (result (register-op x width op (or arg 1) pos)))
      (finish-operation app (cons result (rest stack))
                        (format nil "#x~X  ~A~@[ ~A~]~@[ at ~D~]" x op
                                (if (member op '(:and :or :xor)) (format nil "#x~X" arg) arg)
                                (when (eq op :ldb) pos))))))

(defun bit-key (app i)
  (key-cap "0" (lambda () (edit-word app :toggle i)) :id i))

(defun build-bits (app)
  (let ((width (calc-width app)))
    (setf (ui-label-text (word-key app)) (format nil "~D bit" width))
    (ui-rebuild-children
     (bit-grid app)
     (loop for high downfrom (1- width) downto 0 by 16
           collect (make-instance 'ui-hstack :weight 1 :padding 0 :gap 2
                                  :children (cons (caption (format nil "~2,'0D" high) :mono-small)
                                                  (loop for i downfrom high above (- high 16)
                                                        collect (bit-key app i))))))))

(defun make-drawer (app)
  (flet ((op (op)
           (key-cap (symbol-name op) (lambda () (edit-word app op)) :id op)))
    (setf (slot-value app 'word-key)
          (key-cap "32 bit" (lambda ()
                              (setf (calc-width app) (if (= 32 (calc-width app)) 64 32))
                              (build-bits app)
                              (refresh-display app)
                              (focus-input app))
                   :id :width :min-w 72))
    (build-bits app)
    (make-instance 'ui-vstack :id :register :min-w 356 :padding 8 :gap 6 :weight 2
                   :visible-p nil :raised-p t
                   :children
                   (list (row (caption "Register") (word-key app) (op :load))
                         (radix-well app)
                         (caption "Bit index at left   /   MSB first" :mono-small)
                         (bit-grid app)
                         (make-instance 'ui-divider)
                         (row (caption "Shift") (count-field app) (op :<<) (op :>>) (op :rol))
                         (row (caption "Mask") (mask-input app))
                         (row (op :and) (op :or) (op :xor) (op :not))
                         (make-instance 'ui-divider)
                         (row (caption "Size") (size-field app)
                              (caption "Pos") (position-field app) (op :ldb))))))

;;; Unit selectors cycle within a family. The conversion key shows the
;;; direction, so every pair is reachable without editing the Lisp form.
(defun unit-bar (app)
  (let* ((families '(("Angle" "deg" "rad") ("Data" "KiB" "MiB" "GiB")
                     ("Time" "ms" "us" "Hz") ("Temp" "C" "F" "K")))
         (family 0) (from 0) (to 1) group source target)
    (labels ((units () (rest (nth family families)))
             (refresh ()
               (setf (ui-label-text group) (first (nth family families))
                     (ui-label-text source) (nth from (units))
                     (ui-label-text target) (nth to (units)))
               (focus-input app))
             (apply-unit ()
               (with-feedback (app)
                 (let* ((stack (operand-stack app)) (value (or (first stack) 0))
                        (a (nth from (units))) (b (nth to (units))))
                   (finish-operation app (cons (convert-unit value a b) (rest stack))
                                     (format nil "~A ~A -> ~A" (number-text value) a b))))))
      (setf group (key-cap "Angle" (lambda ()
                                     (setf family (mod (1+ family) (length families)) from 0 to 1)
                                     (refresh)) :id :unit-family)
            source (key-cap "deg" (lambda ()
                                    (setf from (mod (1+ from) (length (units))))
                                    (when (= from to) (setf to (mod (1+ to) (length (units)))))
                                    (refresh)) :id :from)
            target (key-cap "rad" (lambda ()
                                    (setf to (mod (1+ to) (length (units))))
                                    (when (= from to) (setf from (mod (1+ from) (length (units)))))
                                    (refresh)) :id :to))
      (row group source (caption "→") target (key-cap "Convert" #'apply-unit :id :convert)))))

(defun live-key (app button)
  (let ((key (key-cap (calc-button-name button)
                      (lambda ()
                        (if (and (not (calc-rpn-p app)) (> (calc-button-arity button) 1))
                            (progn
                              (set-input app (format nil "~A(~A," (calc-button-name button)
                                                     (or (pending-input app) "Ans")))
                              (hint app "Enter the remaining arguments and close the parenthesis"))
                            (operate app button))))))
    (setf (ui-object key) button (ui-ptype key) 'calc-button)
    key))

(defun refresh-user-keys (app)
  (let ((buttons (calc-buttons)) (keys (user-keys app)))
    ;; Local DEFUN updates immediately. Its later mailbox notification must
    ;; preserve the same widgets, including any key currently held down.
    (unless (equal buttons (installed-buttons app))
      (ui-rebuild-children
       keys (loop for tail on buttons by #'cddddr
                  collect (apply #'row (loop for button in tail repeat 4
                                             collect (live-key app button)))))
      (setf (installed-buttons app) buttons
            (ui-visible-p keys) (not (null buttons))))))

(defun refresh-live-calculators ()
  (let ((s session:*active-session*))
    (when s
      (dolist (win (session:session-native-windows s))
        (let ((app (win:native-window-app win)))
          (when (typep app 'lispcalc-app) (refresh-user-keys app)))))))

;; A Workbench evaluator thread may register a key. Rebuild the widgets
;; on the desktop thread instead of watching the registry every frame.
(setf *buttons-changed* (lambda () (agent:post-to-desktop 'refresh-live-calculators)))

(defun keypad (app)
  (labels ((token (s) (key-cap s (lambda () (insert-token app s))))
           (fn (label op) (key-cap label (lambda () (function-key app op)) :id op))
           (binary (op) (key-cap (symbol-name op) (lambda () (binary-key app op)) :id op))
           (band (&rest keys)
             (make-instance 'ui-hstack :padding 0 :gap 4 :min-h 34 :weight 1 :children keys)))
    (setf (slot-value app 'enter-key)
          (key-cap "=" (lambda () (calc-submit app)) :id :enter :active t :weight 2))
    (make-instance 'ui-vstack :gap 4 :padding 0 :weight 5
                   :children
                   (list (band (fn "sin" :sin) (fn "cos" :cos) (fn "tan" :tan)
                               (fn "sqrt" :sqrt) (fn "x!" :factorial) (binary :^))
                         (band (token "7") (token "8") (token "9") (binary :/) (token "(") (token ")"))
                         (band (token "4") (token "5") (token "6") (binary :*) (token "pi") (token "i"))
                         (band (token "1") (token "2") (token "3") (binary :-)
                               (token "Ans") (fn "1/x" :reciprocal))
                         (band (token "0") (token ".") (fn "+/-" :negate) (binary :+) (enter-key app))))))

(defun make-deck (app)
  (flet ((stack-key (name op) (key-cap name (lambda () (operate app op)) :id op)))
    (setf (slot-value app 'rpn-key) (key-cap "RPN" (lambda () (toggle-rpn app)) :id :rpn)
          (slot-value app 'bits-key) (key-cap "Bits" (lambda () (toggle-bits app)) :id :bits)
          (slot-value app 'float-key) (key-cap "Exact" (lambda () (toggle-float app)) :id :float)
          (slot-value app 'stack-keys) (row (stack-key "x<>y" :swap) (stack-key "Drop" :drop)
                                           (stack-key "Dup" :dup) (stack-key "Roll" :roll)
                                           (stack-key "Clear" :clear))
          (ui-visible-p (stack-keys app)) nil)
    (make-instance
     'ui-vstack :raised-p t :padding 8 :gap 6 :min-w 348 :weight 3
     :children
     (list (row (caption "LispCalc") (rpn-key app) (float-key app) (bits-key app))
           (display-well app)
           (row (calc-input app) (key-cap "Back" (lambda () (backspace app)) :min-w 34)
                (key-cap "CE" (lambda () (clear-calc-input app)) :min-w 18))
           (stack-keys app)
           (keypad app)
           (unit-bar app)
           (row (key-cap "Define key" (lambda ()
                                        (set-input app "(defun sq (x) (* x x))")
                                        (hint app "Edit this definition and press Enter")) :id :define)
                (caption "r  RPN    b  Bits    Tab  Input" :mono-small))
           (user-keys app)))))

(defun make-paper (app)
  (setf (slot-value app 'scroll)
        (make-instance 'tape-view :id :tape :weight 1 :children (list (paper app))))
  (make-instance 'ui-vstack :raised-p t :min-w 285 :weight 4 :gap 5 :padding 7
                 :children
                 (list (row (caption "Paper tape") (count-label app)
                            (key-cap "Clear" (lambda ()
                                               (ui-rebuild-children (paper app) nil)
                                               (setf (ui-label-text (count-label app)) "0 entries")
                                               (focus-input app)) :id :clear-tape :min-w 52))
                       (tape-scroll app)
                       (caption "Recall  /  Middle → REPL  /  Right → Inspect" :mono-small))))

(defmethod initialize-instance :after ((app lispcalc-app) &key)
  (setf (slot-value app 'drawer) (make-drawer app))
  (let* ((columns (row (make-deck app) (drawer app) (make-paper app)))
         (outer (make-instance 'ui-scroll-view :weight 1 :children (list columns))))
    (ui-attach (ui-app-root app)
               (make-instance 'ui-vstack :padding 5 :gap 2
                              :children (list outer (status-line app)))))
  (refresh-user-keys app)
  (refresh-display app)
  (hint app)
  (focus-input app))

(define-application lispcalc (:title "LispCalc" :default-activity :dev)
  "Algebraic and Lisp expressions, an RPN stack, live registers and a presentation tape."
  (make-instance 'lispcalc-app))

(define-command open-lispcalc ((object presentation-object)) ()
  "Open LispCalc, optionally seeded with a number or a paper tape entry."
  (let ((s session:*active-session*))
    (when s
      (let ((win (win:launch-application 'lispcalc (session:session-engine s))))
        (push win (session:session-native-windows s))
        (when (or (numberp object) (typep object 'calc-entry))
          (set-input (win:native-window-app win)
                     (if (numberp object) (number-text object) (calc-entry-exact object))))
        win))))
