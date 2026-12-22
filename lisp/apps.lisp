(in-package #:generix.apps)

(eval-when (:load-toplevel :execute)
  ;; Reloading definitions only replaces methods with identical specializers.
  ;; Retire the built-in context methods and two no-op keyboard handlers on the
  ;; first upgrade. Third-party inspection methods stay installed.
  (when (and (find-class 'object-inspector-app nil)
             (not (subtypep 'object-inspector-app 'ui-window-app)))
    (flet ((retire (generic specializers)
             (let ((method (find-method generic nil specializers nil)))
               (when method (remove-method generic method)))))
      (dolist (name '(null motif-theme surface-entry setting-descriptor protocol-descriptor
                      application-descriptor command-descriptor keymap-descriptor sbcl-worker worker-eval-result))
        (retire #'inspect-object (list (find-class name) (find-class t))))
      (dolist (name '(object-inspector-app document-examiner-app))
        (retire #'app-handle-key (cons (find-class name) (make-list 6 :initial-element (find-class t))))))))

;; The optional IRC module loads after the session and the core apps.
(define-command open-irc ((object presentation-object)) ()
  "Open or focus IRC messaging, starting in the offline workshop."
  (declare (ignore object))
  (uiop:symbol-call :generix.irc :open-irc))

;;; Desktop applications refresh their live data on a dirty paint. Rows keep
;;; their identity across paints, including the press and release of a button.
(defclass desktop-ui-app (ui-window-app)
  ((engine :accessor app-engine)))

(defmethod app-render :before ((app desktop-ui-app) context)
  (setf (app-engine app) (slot-value context 'generix.windows::engine)))

(defclass item-list (ui-vstack)
  ((model :initform nil :accessor list-model))
  (:default-initargs :padding 2 :gap 2))

(defclass item-chip (ui-presentation-chip)
  ((operation :initarg :operation :reader chip-operation)))

(defun chip-app (chip)
  (native-window-app (generix.ui::root-window (ui-root-of chip))))

(defun perform-chip-operation (chip)
  (let ((op (chip-operation chip)) (obj (ui-object chip)))
    (etypecase op
      (function (funcall op chip))
      (symbol (invoke-command op obj))
      (cons (apply #'invoke-command (first op) obj (rest op))))))

(defun item (text object type &optional action)
  (list text object type action))

(defclass transcript-label (ui-label)
  ((role :initarg :role :reader label-role)))

(defmethod ui-render ((node transcript-label) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root)))
    (canvas-fill-rect canvas x y (ui-w node) (ui-h node) (theme-well-base theme))
    (canvas-draw-text canvas (ui-label-text node) (+ x 5) (+ y 4)
                      (theme-semantic-fg theme
                                         (ecase (label-role node)
                                           (:input :fg)
                                           (:error :err)
                                           (:result :ok))
                                         :surface :well)
                      :font :mono)))

(defmethod ui-measure ((node transcript-label) w h)
  (values (+ 10 (measure-text (ui-label-text node) :font :mono)) 24))

(defun row-widget (row)
  (cond ((stringp row) (make-instance 'ui-label :text row))
        ((keywordp (first row))
         (make-instance 'transcript-label :role (first row) :text (second row)))
        (t (destructuring-bind (text object type action) row
             (make-instance 'item-chip :label text :object object :ptype type :operation action
                            :action (and action #'perform-chip-operation))))))

(defun same-row-p (a b)
  ;; Presented values may be cyclic or EQUAL but distinct objects.
  (cond ((stringp a) (and (stringp b) (string= a b)))
        ((not (consp b)) nil)
        ((keywordp (first a)) (and (eq (first a) (first b)) (string= (second a) (second b))))
        (t (and (stringp (first b)) (string= (first a) (first b)) (eql (second a) (second b))
                (eq (third a) (third b)) (equal (fourth a) (fourth b))))))

(defun show-rows (body rows)
  (unless (and (= (length rows) (length (list-model body)))
               (every #'same-row-p rows (list-model body)))
    (ui-rebuild-children body (mapcar #'row-widget rows))
    (setf (list-model body) rows))
  body)

(defclass list-viewport (ui-scroll-view) ()
  (:default-initargs :weight 1))

(defmethod ui-measure ((view list-viewport) w h)
  ;; Reserve the prompt/footer even with an arbitrarily long document.
  (values 48 40))

(defmethod present-object ((object null))
  (values 'presentation-object "NIL"))

;;; Listener

(defclass presentation-listener-app (desktop-ui-app)
  ((input-buffer :initform "" :accessor listener-app-input-buffer)
   (history :initform nil :accessor listener-app-history)
   (last-action :initform "Click CL-USER> to type, or click any pill to inspect/splice."
                :accessor listener-app-last-action)
   (focused-p :initform nil :accessor listener-app-focused-p)
   (splice-table :initform (make-hash-table :test #'eql) :accessor listener-app-splice-table)
   (next-splice-id :initform 0 :accessor %listener-next-splice-id)
   (field :initform (make-instance 'ui-text-input :weight 1) :reader listener-field)
   (body :initform (make-instance 'item-list) :reader listener-body)
   (status :initform (make-instance 'ui-label) :reader listener-status)))

(defmethod app-title ((app presentation-listener-app)) "Presentation Listener")

(defun listener-app-push-history (app input output-label &key objects error-p)
  (push (make-listener-entry :input input :output-label output-label :objects objects :error-p error-p)
        (listener-app-history app))
  (when (> (length (listener-app-history app)) 20)
    (setf (listener-app-history app) (subseq (listener-app-history app) 0 20))))

(defparameter *listener-splice-table-limit* 128
  "Maximum number of spliced objects retained in LISTENER-APP-SPLICE-TABLE.")

(defun %trim-listener-splice-table (table latest-id &optional (limit *listener-splice-table-limit*))
  (when (and (integerp limit) (> limit 0) (> (hash-table-count table) limit))
    (let ((oldest (- latest-id limit)))
      (when (plusp oldest)
        (remhash oldest table)))
    (when (> (hash-table-count table) limit)
      (let ((keys nil))
        (maphash (lambda (k v)
                   (declare (ignore v))
                   (when (integerp k) (push k keys)))
                 table)
        (setf keys (sort keys #'<))
        (loop for k in keys
              repeat (- (hash-table-count table) limit)
              do (remhash k table))))))

(defun listener-app-splice-object (app obj label)
  (let ((sid (incf (%listener-next-splice-id app)))
        (table (listener-app-splice-table app)))
    (setf (gethash sid table) obj)
    (%trim-listener-splice-table table sid)
    (setf (listener-app-input-buffer app)
          (concatenate 'string (listener-app-input-buffer app) (format nil "(%obj ~D)" sid))
          (listener-app-last-action app) (format nil "Spliced ~A as (%obj ~D)" label sid))
    sid))

(defun sync-listener-field (app)
  (let ((field (listener-field app)) (text (listener-app-input-buffer app)))
    (unless (eq text (ui-value field))
      (setf (ui-value field) text)
      (ui-text-set-caret field (length text) nil))))

(defmethod (setf listener-app-input-buffer) :after (value (app presentation-listener-app))
  (sync-listener-field app))
(defmethod (setf listener-app-history) :after (value (app presentation-listener-app))
  (ui-invalidate (listener-body app)))
(defmethod (setf listener-app-last-action) :after (value (app presentation-listener-app))
  (setf (ui-label-text (listener-status app)) value))
(defmethod (setf listener-app-focused-p) :after (focused (app presentation-listener-app))
  (let ((root (ui-app-root app)) (field (listener-field app)))
    (cond (focused (ui-focus root field))
          ((eq field (ui-focused-node root)) (ui-focus root nil)))))

(defun submit-listener (node)
  (invoke-command 'eval-listener (chip-app node)))

(defmethod shared-initialize :after ((app presentation-listener-app) slots &key)
  (when (or (eq slots t) (member 'field slots))
    (let ((field (listener-field app)))
      (setf (ui-action field) #'submit-listener
            (ui-label-text (listener-status app)) (listener-app-last-action app))
      (ui-attach (ui-app-root app)
        (make-instance 'ui-vstack :children
          (list (make-instance 'ui-hstack :padding 0 :children
                  (list (make-instance 'ui-label :text "CL-USER>") field
                        (make-instance 'ui-button :text "Eval" :action #'submit-listener)))
                (make-instance 'list-viewport :children (list (listener-body app)))
                (listener-status app))))
      (sync-listener-field app)
      (when (listener-app-focused-p app) (ui-focus (ui-app-root app) field)))))

(defun listener-choose (app object label)
  (cond ((and (listener-app-focused-p app) (plusp (length (listener-app-input-buffer app))))
         (listener-app-splice-object app object label))
        ((typep object 'surface-entry) (invoke-command 'focus-window object))
        (t (invoke-command 'inspect-anything object))))

(defun choose-listener-chip (node)
  (listener-choose (chip-app node) (ui-object node) (ui-label-text node)))

(defmethod app-render ((app presentation-listener-app) context)
  (let* ((engine (app-engine app))
         (history (listener-app-history app))
         (rows
           (append
            (loop for entry in history repeat 3
                  collect (list :input (format nil "> ~A" (listener-entry-input entry)))
                  append (or (loop for (obj type label) in (listener-entry-objects entry)
                                   collect (item label obj type #'choose-listener-chip))
                             (list (list (if (listener-entry-error-p entry) :error :result)
                                         (listener-entry-output-label entry)))))
            (list (format nil "Active windows  [~S]" (engine-active-activity engine)))
            (loop for entry in (engine-list-active-surfaces engine)
                  collect (item (format nil "~A   ~A   ~D x ~D~@[   ~A~]"
                                        (surface-entry-title entry) (surface-entry-kind entry)
                                        (surface-entry-width entry) (surface-entry-height entry)
                                        (and (surface-entry-floating-p entry) "FLOAT"))
                                entry 'desktop-window #'choose-listener-chip)))))
    (show-rows (listener-body app) rows))
  (call-next-method))

(defmethod app-handle-click ((app presentation-listener-app) win eng box)
  (listener-choose app (presentation-box-object box) (presentation-box-label box)))

(defmethod app-pointer-motion :after ((app desktop-ui-app) win eng x y)
  (let* ((node (ui-hovered-node (ui-app-root app)))
         (id (if (and node (eq (ui-ptype node) 'desktop-window) (typep (ui-object node) 'surface-entry))
                 (surface-entry-id (ui-object node)) +hal-handle-null+)))
    (unless (= id (engine-highlighted-surface-id eng))
      (setf (engine-highlighted-surface-id eng) id)
      (engine-mark-dirty eng))))

(defmethod app-pointer-button :after ((app presentation-listener-app) win eng x y button state mods)
  (when (and (= button 272) (= state 1) (eq (ui-focused-node (ui-app-root app)) (listener-field app)))
    (setf (listener-app-focused-p app) t)
    (backend-set-input-grab (engine-backend eng) +hal-grab-keyboard+)))

(defmethod app-handle-key ((app presentation-listener-app) win eng kc ks mods state)
  (cond ((and (= state +hal-key-pressed+) (= ks #xff1b) (listener-app-focused-p app))
         (setf (listener-app-focused-p app) nil)
         (backend-set-input-grab (engine-backend eng) +hal-grab-none+) t)
        ((listener-app-focused-p app)
         (let* ((field (listener-field app)) (generix.ui::*input-engine* eng)
                (handled (ui-handle-key field kc ks mods state)))
           (when handled (setf (listener-app-input-buffer app) (ui-value field)))
           handled))
        (t (let ((handled (call-next-method)))
             (when (eq (ui-focused-node (ui-app-root app)) (listener-field app))
               (setf (listener-app-focused-p app) t)
               (backend-set-input-grab (engine-backend eng) +hal-grab-keyboard+))
             handled))))

(define-application presentation-listener
    (:title "Presentation Listener" :default-activity :dev)
  "Interactive Genera-style Common Lisp Listener with typed presentations and splicing."
  (make-instance 'presentation-listener-app))

;;; Open Genera Mouse-Documentation pointer action descriptions for core desktop objects
(defmethod describe-pointer-actions ((obj surface-entry))
  (values (format nil "#<~A ~S ~Dx~D>"
                  (if (eq (surface-entry-kind obj) :native) "NATIVE-WIN" "WAYLAND-WIN")
                  (surface-entry-title obj) (surface-entry-width obj) (surface-entry-height obj))
          "Focus Window / Drag if Floating"
          "Splice Window into Listener"
          "Inspect / Toggle Float"))

(defmethod describe-pointer-actions ((obj command-descriptor))
  (values (format nil "#<COMMAND ~A>" (command-name obj))
          "Inspect Command"
          "Splice into Listener"
          "Edit Command Source"))

(defmethod describe-pointer-actions ((obj setting-descriptor))
  (values (format nil "#<SETTING ~S = ~S>" (setting-name obj) (setting-display-value obj))
          "Inspect / Adjust Setting"
          "Splice into Listener"
          "Reset / Edit Source"))

(defmethod describe-pointer-actions ((obj sbcl-worker))
  (values (format nil "#<SBCL-WORKER ~S pid=~D ~S>"
                  (worker-name obj) (worker-pid obj) (worker-status obj))
          "Inspect Sandbox Worker"
          "Splice Worker into Listener"
          "Kill / Respawn Worker"))


;;; Object Inspector. Built-in inspection methods describe a live list of
;;; widgets. An extension can specialize the second argument on UI-VSTACK.

(defun edit-source-item (obj)
  (item "[EDIT SOURCE]" obj 'presentation-object 'edit-source))

(defun descriptor-actions (obj)
  ;; A minimal generix/core image has the Examiner, but no external book.
  (cons (edit-source-item obj)
        (when (find-command 'open-handbook)
          (list (item "[FIND IN HANDBOOK]" obj 'presentation-object 'open-handbook)))))

(defmethod render-inspection (obj (body item-list))
  (let ((*print-circle* t) (*print-length* 12) (*print-level* 4))
    (show-rows body
      (list* (format nil "Type   ~S" (type-of obj)) (format nil "Value   ~S" obj)
             (when (typep obj 'standard-object)
               (loop for slot in (sb-mop:class-slots (class-of obj))
                     for name = (sb-mop:slot-definition-name slot)
                     collect (if (slot-boundp obj name)
                                 (let ((value (slot-value obj name)))
                                   (item (format nil "~A   ~S" name value) value 'presentation-object))
                                 (format nil "~A   <unbound>" name))))))))

(defmethod render-inspection ((obj null) (body item-list))
  (show-rows body '("Type   NULL" "Value   NIL")))

(defun activate-inspected-theme (node)
  (setf (setting-value :active-theme :by :inspector) (theme-name (ui-object node))))

(defmethod render-inspection ((obj motif-theme) (body item-list))
  (let ((cr (theme-chrome-ramp obj)) (ar (theme-active-ramp obj)))
    (show-rows body
      (list (format nil "Theme   ~S" (theme-name obj)) (theme-documentation obj)
            (format nil "Active #x~8,'0X   Chrome #x~8,'0X" (theme-active-base obj) (theme-chrome-base obj))
            (format nil "Backdrop #x~8,'0X (~S)   Well #x~8,'0X"
                    (theme-backdrop-base obj) (theme-backdrop-pattern obj) (theme-well-base obj))
            (format nil "Chrome hi #x~8,'0X   lo #x~8,'0X   Active hi #x~8,'0X"
                    (bevel-ramp-hi cr) (bevel-ramp-lo cr) (bevel-ramp-hi ar))
            (item "[ACTIVATE THEME]" obj 'presentation-object #'activate-inspected-theme)
            (edit-source-item obj)))))

(defmethod render-inspection ((obj surface-entry) (body item-list))
  (show-rows body
    (list (format nil "~A   ~A" (surface-entry-kind obj) (surface-entry-title obj))
          (format nil "Handle #x~X   App ID ~S" (surface-entry-id obj) (surface-entry-app-id obj))
          (format nil "Activity ~S   ~A   (~D, ~D)   ~D x ~D"
                  (surface-entry-activity obj)
                  (if (surface-entry-floating-p obj) (format nil "Floating z=~D" (surface-entry-z-order obj)) "Tiled")
                  (surface-entry-x obj) (surface-entry-y obj) (surface-entry-width obj) (surface-entry-height obj))
          (item (if (surface-entry-floating-p obj) "[TILE]" "[FLOAT]") obj 'desktop-window 'toggle-floating)
          (item "[PROMOTE MASTER]" obj 'desktop-window 'promote-master)
          (item "[MOVE -> :WEB]" obj 'desktop-window '(move-window-to-activity :web))
          (item "[CLOSE]" obj 'desktop-window 'close-window))))

(defun adjust-inspected-gap (node)
  (setf (setting-value :window-gap :by :inspector)
        (max 0 (min 64 (+ (setting-value :window-gap) (if (eq (ui-object node) :gap-inc) 8 -8))))))

(defmethod render-inspection ((obj setting-descriptor) (body item-list))
  (let ((name (setting-name obj)))
    (show-rows body
      (append (list (format nil "Setting   ~S" name)
                    (format nil "Value ~S   Default ~S" (setting-display-value obj) (setting-display-value obj :default-p t))
                    (format nil "Type ~S   Modified by ~S" (setting-value-type obj) (setting-modified-by obj))
                    (setting-documentation obj))
              (when (eq name :window-gap)
                (list (item "[GAP +8]" :gap-inc 'presentation-object #'adjust-inspected-gap)
                      (item "[GAP -8]" :gap-dec 'presentation-object #'adjust-inspected-gap)))
              (descriptor-actions obj)))))

(defmethod render-inspection ((obj protocol-descriptor) (body item-list))
  (show-rows body
    (list* (format nil "Protocol   ~A" (protocol-name obj))
           (format nil "Source   ~A" (protocol-source-location obj))
           (append (descriptor-actions obj)
                   (cons (format nil "Operations (~D)" (length (protocol-operations obj)))
                         (loop for op in (protocol-operations obj)
                               collect (format nil "~A ~S" (getf op :name) (getf op :lambda-list))))))))

(defun launch-inspected-app (node)
  (let* ((host (generix.ui::root-host (ui-root-of node)))
         (engine (or generix.ui::*input-engine* (app-engine (chip-app node))))
         (win (launch-application (application-name (ui-object node)) engine)))
    (when host (pushnew win (generix.session:session-native-windows host)))
    win))

(defmethod render-inspection ((obj application-descriptor) (body item-list))
  (show-rows body
    (list* (format nil "Application   ~A" (application-name obj)) (application-title obj)
          (application-documentation obj)
          (item "[LAUNCH APPLICATION]" obj 'desktop-application #'launch-inspected-app)
          (descriptor-actions obj))))

(defmethod render-inspection ((obj command-descriptor) (body item-list))
  (show-rows body
    (list* (format nil "Command   ~A" (command-name obj))
          (format nil "Keybinding   ~A" (or (command-keybinding-hint obj) "-"))
          (format nil "Arguments   ~S" (command-arg-specs obj)) (command-documentation obj)
          (descriptor-actions obj))))

(defmethod render-inspection ((obj keymap-descriptor) (body item-list))
  (show-rows body
    (list* (format nil "Keymap   ~A (~D bindings)" (keymap-name obj) (hash-table-count (keymap-bindings obj)))
           (keymap-documentation obj)
           (loop for chord being the hash-keys of (keymap-bindings obj) using (hash-value binding)
                 collect (format nil "~18A   ~A~@[ ~S~]" (format-key-chord (car chord) (cdr chord))
                                 (car binding) (cdr binding))))))

(defun kill-inspected-worker (node) (kill-worker (ui-object node)))
(defmethod render-inspection ((obj sbcl-worker) (body item-list))
  (show-rows body
    (list* (format nil "Worker   ~S   PID ~D" (worker-name obj) (worker-pid obj))
           (format nil "Status ~S   Limit ~D MB   Jobs ~D"
                   (worker-status obj) (worker-memory-mb obj) (worker-job-count obj))
           (when (member (worker-status obj) '(:ready :busy))
             (list (item "[KILL WORKER]" obj 'worker-handle #'kill-inspected-worker))))))

(defmethod render-inspection ((obj worker-eval-result) (body item-list))
  (show-rows body
    (list (format nil "Worker result   ~A (~D ms)" (worker-eval-result-worker-name obj)
                  (worker-eval-result-elapsed-ms obj))
          (format nil "Expression   ~A" (worker-eval-result-expr obj))
          (format nil "Value   ~A" (worker-eval-result-value-str obj)))))

(defmethod inspect-object (object (body item-list))
  (render-inspection object body))

(defun publish-inspector-actions (context body root view)
  "Expose visible Inspector chips to existing native presentation consumers."
  (with-slots ((sx generix.windows::screen-x) (sy generix.windows::screen-y)
               (boxes generix.windows::boxes)) context
    (let* ((left (ui-draw-x view root)) (top (ui-draw-y view root))
           (right (+ left (if (typep view 'ui-scroll-view) (generix.ui::viewport-width view) (ui-w view))))
           (bottom (+ top (if (typep view 'ui-scroll-view) (generix.ui::viewport-height view) (ui-h view)))))
      (dolist (child (ui-children body))
        (when (typep child 'ui-presentation-chip)
          (let* ((node child) (x (ui-draw-x node root)) (y (ui-draw-y node root))
                 (x1 (max x left)) (y1 (max y top))
                 (width (- (min right (+ x (ui-w node))) x1))
                 (height (- (min bottom (+ y (ui-h node))) y1)))
            (when (and (plusp width) (plusp height))
              (push (make-presentation-box
                     :x (+ sx x1) :y (+ sy y1) :w width :h height
                     :label (ui-label-text node) :ptype (ui-ptype node) :object (ui-object node)
                     :action-fn (lambda (hit engine)
                                  (declare (ignore hit))
                                  (let ((generix.ui::*input-engine* engine))
                                    (if (ui-action node) (funcall (ui-action node) node)
                                        (invoke-command 'inspect-anything (ui-object node))))))
                    boxes))))))))

(defmethod inspect-object (object context)
  "Present built-in inspection rows to callers using the original drawing context."
  (with-slots ((canvas generix.windows::canvas) (x generix.windows::content-x)
               (y generix.windows::content-y) (w generix.windows::content-w) (h generix.windows::content-h)
               (cursor generix.windows::cursor-y) (win generix.windows::window)) context
    (let* ((body (make-instance 'item-list)) (root (make-instance 'ui-root :children (list body)))
           (start (max cursor y)))
      ;; CALL-NEXT-METHOD from a legacy extension must not redispatch to that
      ;; same extension with a different kind of destination.
      (render-inspection object body)
      (setf (generix.ui::root-window root) win)
      (ui-layout root x start w (max 0 (- (+ y h) start)))
      (ui-render root canvas (active-theme) root)
      (publish-inspector-actions context body root root)
      (setf cursor (+ start (min (ui-h root) (nth-value 1 (ui-measure body w h))))))))

;;; Old extension methods take an unrestricted drawing context. Keep their
;;; drawing and published actions together. A captured button keeps its widget
;;; identity even when the extension publishes fresh boxes during a repaint.
(defclass extension-view (ui-container) ())
(defclass extension-chip (ui-presentation-chip)
  ((box :initarg :box :accessor extension-box)))

(defmethod ui-render ((view extension-view) canvas theme root)
  ;; The external method paints its own controls as part of INSPECT-OBJECT.
  nil)

(defun invoke-extension-action (node)
  (let ((action (presentation-box-action-fn (extension-box node))))
    (if action (funcall action nil (app-engine (chip-app node)))
        (invoke-command 'inspect-anything (ui-object node)))))

(defun sync-extension-actions (view boxes context)
  (with-slots ((sx generix.windows::screen-x) (sy generix.windows::screen-y)
               (cx generix.windows::content-x) (cy generix.windows::content-y)) context
    (let ((old (ui-children view)))
      (let ((nodes
              (loop for box in boxes for prior = (pop old)
                    for obj = (presentation-box-object box) for label = (presentation-box-label box)
                    for type = (presentation-box-ptype box)
                    for node = (if (and prior (eql obj (ui-object prior)) (equal label (ui-label-text prior))
                                        (eq type (ui-ptype prior)))
                                   prior
                                   (make-instance 'extension-chip :object obj :label label :ptype type
                                                  :action #'invoke-extension-action))
                    do (setf (extension-box node) box)
                       (ui-layout node (- (presentation-box-x box) sx cx) (- (presentation-box-y box) sy cy)
                                  (presentation-box-w box) (presentation-box-h box))
                    collect node)))
        (unless (equal nodes (ui-children view)) (ui-rebuild-children view nodes))))))

(defmethod ui-layout ((view extension-view) x y w h)
  ;; The extension owns child geometry. Only the viewport bounds follow the host.
  nil)

(defun inspection-method (object body)
  (find-if (lambda (method) (null (method-qualifiers method)))
           (compute-applicable-methods #'inspect-object (list object body))))

(defclass object-inspector-app (desktop-ui-app)
  ((target :initform nil :accessor inspector-app-target)
   (target-type :initform nil :accessor inspector-app-target-type)
   (chosen :initform nil :accessor inspector-chosen-p)
   (installed-method :initform nil :accessor installed-inspection-method)
   (body :initform (make-instance 'item-list) :reader inspector-body)
   (layout :initform nil :accessor inspector-layout)
   (revision :initform -1 :accessor shelf-revision)
   (expanded :initform nil :accessor shelf-expanded)
   (selection :initform nil :accessor shelf-selection)
   (failure :initform nil :accessor shelf-failure)
   (view :initform (make-instance 'list-viewport) :reader inspector-view)
   (extension :initform (make-instance 'extension-view) :reader inspector-extension)))

(defmethod app-title ((app object-inspector-app))
  (if (and (slot-boundp app 'engine) (guarded-hook-tripped-p (engine-layout-hook (app-engine app))))
      "Fault Recovery Inspector" "Object Inspector"))

(defmethod shared-initialize :after ((app object-inspector-app) slots &key)
  (when (or (eq slots t) (member 'body slots))
    (setf (inspector-chosen-p app) (or (inspector-app-target app) (inspector-app-target-type app)))
    (ui-attach (inspector-view app) (inspector-body app))
    (ui-attach (ui-app-root app) (inspector-view app))))

(defmethod (setf inspector-app-target) :after (value (app object-inspector-app))
  (setf (shelf-selection app) nil (shelf-failure app) nil)
  (setf (installed-inspection-method app) nil (inspector-chosen-p app) t (ui-scroll-y (inspector-view app)) 0)
  (ui-invalidate (ui-app-root app)))

(defclass shelf-panel (ui-vstack) ())

(defmethod ui-measure ((panel shelf-panel) w h)
  (declare (ignore h))
  (values (min 280 (max 148 (floor w 3))) 48))

(defstruct preview-group anchor)

(defun shelf-rows (app shelf)
  ;; Use the oldest preview as the anchor so adding previews to a group
  ;; doesn't close it. Only one folder is expanded at a time.
  (let ((pins (generix.shelf:shelf-items shelf :pins))
        (recent (generix.shelf:shelf-items shelf :recent))
        (expanded (shelf-expanded app))
        (rows nil))
    (when (and expanded (or (not (member expanded recent))
                            (not (generix.shelf:item-folder expanded))))
      (setf (shelf-expanded app) nil))
    (labels ((add-entry (item)
               (push (list item (or (generix.shelf:item-color item) (generix.shelf:item-kind item))
                           (generix.shelf:item-label item)) rows)))
      (push (list :pins "PIN" (format nil "Pinned (~D)" (length pins))) rows)
      (mapc #'add-entry pins)
      (push (list :recent "NOW" (format nil "Recent (~D)" (length recent))) rows)
      (loop while recent
            for folder = (generix.shelf:item-folder (first recent))
            do (if (null folder)
                   (add-entry (pop recent))
                   (let* ((batch (loop while (and recent (equal folder (generix.shelf:item-folder (first recent))))
                                       collect (pop recent)))
                          (anchor (car (last batch)))
                          (open (eq expanded anchor))
                          (path (string-right-trim "/" folder))
                          (name (if (zerop (length path)) "/"
                                    (subseq path (1+ (or (position #\/ path :from-end t) -1))))))
                     (if (null (cdr batch))
                         (add-entry anchor)
                         (progn
                           (push (list (make-preview-group :anchor anchor) (if open "[-]" "[+]")
                                       (format nil "~D  ~A/" (length batch) name)) rows)
                           (when open (mapc #'add-entry batch)))))))
      (nreverse rows))))

(defun paint-shelf-cell (canvas theme x y w h cell column row selected)
  (declare (ignore row selected))
  (when (and (zerop column) (integerp cell))
    (canvas-fill-rect canvas (+ x 6) (+ y 4) (- w 12) (- h 8) cell)
    (canvas-stroke-rect canvas (+ x 6) (+ y 4) (- w 12) (- h 8) 1 (theme-well-fg theme))
    t))

(defun shelf-table (app)
  (ui-find-node (inspector-layout app) :shelf-table))

(defun select-shelf-entry (app entry)
  ;; Following a row is a preview within this Inspector, never a new event.
  (when (generix.shelf:item-p entry)
    (multiple-value-bind (obj failure) (generix.shelf:resolve-item entry)
      (setf (inspector-app-target app) obj
            (inspector-app-target-type app) (when obj (or (present-object obj) 'presentation-object))
            (shelf-selection app) entry
            (shelf-failure app) failure))))

(defun activate-shelf-row (app table entry)
  (cond ((preview-group-p entry)
         (let ((anchor (preview-group-anchor entry)))
           (setf (shelf-expanded app) (unless (eq anchor (shelf-expanded app)) anchor)
                 (shelf-revision app) -1)
           (ui-focus (ui-app-root app) table)
           (ui-invalidate (ui-app-root app))))
        ((generix.shelf:item-p entry)
         (generix.shelf:show-actions generix.session:*active-session* entry))))

(defun forget-shelf-selection (app)
  (when (shelf-selection app)
    (setf (inspector-app-target app) nil (inspector-app-target-type app) nil
          (inspector-chosen-p app) nil (list-model (inspector-body app)) nil)
    (ui-rebuild-children (inspector-body app) nil)))

(defun shelf-consent-panel ()
  (let ((panel (ui-col :visible-p nil :id :shelf-warning :padding 5 :gap 4 :well-p t)))
    (ui-attach panel
               (make-instance 'ui-wrapped-label
                 :text "Keep text copied in external apps until lock? Unmarked passwords and other secrets can appear in Recent. Pause stops new entries. Clear Recent removes existing ones."))
    (ui-attach panel
               (ui-row :gap 4
                 (ui-btn "Enable until lock"
                         (lambda ()
                           (setf (ui-visible-p panel) nil)
                           (generix.shelf:set-external-history generix.session:*active-session* t))
                         :id :shelf-enable-external)
                 (ui-btn "Cancel" (lambda () (setf (ui-visible-p panel) nil))
                         :id :shelf-cancel-external)))
    panel))

(defun shelf-history-controls (warning)
  (ui-row :gap 3
    (ui-btn "Pause"
            (lambda () (invoke-command 'generix.session:toggle-shelf-history nil))
            :id :shelf-pause :hint "Pause or resume all automatic additions to Recent")
    (ui-btn "External..."
            (lambda ()
              (let ((session generix.session:*active-session*))
                (if (generix.shelf:external-p session)
                    (generix.shelf:set-external-history session nil)
                    (setf (ui-visible-p warning) (not (ui-visible-p warning))))))
            :id :shelf-external :hint "Review external clipboard history or turn it off")))

(defun sync-shelf-controls (layout session)
  (let ((paused (generix.shelf:paused-p session)) (enabled (generix.shelf:external-p session)))
    (setf (ui-label-text (ui-find-node layout :shelf-pause)) (if paused "Resume" "Pause")
          (ui-label-text (ui-find-node layout :shelf-external)) (if enabled "External on" "External...")
          (ui-enabled-p (ui-find-node layout :shelf-external)) (or enabled (not paused)))
    (when (or paused enabled)
      (setf (ui-visible-p (ui-find-node layout :shelf-warning)) nil))))

(defun refresh-shelf (app shelf)
  (unless (= (shelf-revision app) (generix.shelf:shelf-generation shelf))
    (sync-shelf-controls (inspector-layout app) generix.session:*active-session*)
    (let* ((table (shelf-table app))
           (old (ui-value table))
           (rows (shelf-rows app shelf)))
      (when (and (shelf-selection app) (not (assoc (shelf-selection app) rows)))
        (forget-shelf-selection app))
      (setf (ui-rows table) rows
            (ui-value table)
            (if (preview-group-p old)
                (caar (member-if (lambda (row)
                                   (and (preview-group-p (car row))
                                        (eq (preview-group-anchor (car row)) (preview-group-anchor old))))
                                 rows))
                (car (assoc old rows)))
            (shelf-revision app) (generix.shelf:shelf-generation shelf)))))

(defun remove-shelf-selection (app)
  (let ((entry (ui-value (shelf-table app))))
    (when (generix.shelf:item-p entry)
      (generix.shelf:remove-item generix.session:*active-session* entry))))

(defun pin-inspector-target (app)
  (when (shelf-selection app)
    ;; A selected path might have disappeared or changed since the last paint.
    (multiple-value-bind (obj failure) (generix.shelf:resolve-item (shelf-selection app))
      (unless obj
        (setf (shelf-failure app) failure)
        (ui-invalidate (ui-app-root app))
        (return-from pin-inspector-target nil))))
  (when (and (inspector-chosen-p app) (not (shelf-failure app)))
    (generix.shelf:pin-object (inspector-app-target app))))

(defun make-inspector-layout (app)
  (let* ((table (make-instance 'ui-table :id :shelf-table :fit-viewport-p t :virtualize-p nil
                               :column-widths #(50 68) :cell-renderer #'paint-shelf-cell
                               :action (lambda (table) (select-shelf-entry app (ui-value table)))
                               :on-row-activate (lambda (table entry col)
                                                  (declare (ignore col))
                                                  (activate-shelf-row app table entry))))
         (warning (shelf-consent-panel))
         (panel (make-instance 'shelf-panel :id :shelf-panel :well-p t :padding 3 :gap 3
                               :children
                               (list (ui-lbl "OBJECT SHELF  /  SESSION" :font :mono-small)
                                     (shelf-history-controls warning)
                                     (make-instance 'list-viewport :children (list table))
                                     (ui-row :gap 3
                                       (ui-btn "Remove" (lambda () (remove-shelf-selection app))
                                               :hint "Forget the selected entry (Delete)")
                                       (ui-btn "Clear Recent"
                                               (lambda () (generix.shelf:clear-recent generix.session:*active-session*))
                                               :id :shelf-clear
                                               :hint "Keep pinned objects only"))))))
    (ui-col :gap 2
      (ui-toolbar
       (ui-btn "Shelf" (lambda ()
                         (setf (ui-visible-p panel) (not (ui-visible-p panel)))
                         (setf (ui-visible-p warning) nil)
                         (when (ui-visible-p panel) (ui-focus (ui-app-root app) table)))
               :id :toggle-shelf :active-fn (lambda () (ui-visible-p panel)) :hint "Show or hide the Object Shelf")
       (ui-btn "Pin to Shelf" (lambda () (pin-inspector-target app))
               :id :pin-shelf :hint "Keep the inspected object for this session")
       (ui-btn "Find..." (lambda () (invoke-command 'generix.session:open-object-shelf nil))
               :hint "Search this Shelf in Meta-Run (Super+Shift+V)"))
      warning
      (ui-row :weight 1 :gap 4 :id :inspector-panes panel (inspector-view app)))))

(defun prepare-inspector-layout (app tripped)
  (let ((session generix.session:*active-session*))
    (when (and session (not tripped))
      (unless (inspector-layout app)
        (ui-detach (inspector-view app))
        (setf (inspector-layout app) (make-inspector-layout app)))
      (refresh-shelf app (generix.shelf:session-shelf session)))))

(defmethod app-handle-key ((app object-inspector-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app)) (focus (ui-focused-node root))
         (table (and focus (ui-find-node root :shelf-table :active-only t))))
    (when (and table (= state 1) (zerop mods)
               (or (eq focus table) (eq (ui-parent focus) table)))
      (case ks
        (#xffff (remove-shelf-selection app) (return-from app-handle-key t))
        (#xff0d (activate-shelf-row app table (ui-value table)) (return-from app-handle-key t)))))
  (call-next-method))

(defun inspector-welcome (body)
  (show-rows body
    (list "No object selected." "Right-click a presentation or use Super+? to probe a window."
          (format nil "~D protocols   ~D apps   ~D commands   ~D settings   ~D keymaps   ~D themes"
                  (length (list-protocols)) (length (list-applications)) (length (list-commands))
                  (length (list-settings)) (length (list-keymaps)) (length (list-themes))))))

(defmethod app-render ((app object-inspector-app) context)
  (prepare-inspector-layout app (guarded-hook-tripped-p (engine-layout-hook (app-engine app))))
  (let* ((body (inspector-body app)) (object (inspector-app-target app))
         (hook (engine-layout-hook (app-engine app))) (tripped (guarded-hook-tripped-p hook))
         (method (and (not tripped) (inspector-chosen-p app) (inspection-method object body)))
         (destination (and method (second (sb-mop:method-specializers method))))
         (legacy (eq destination (find-class t)))
         (root (ui-app-root app)) (view (if legacy (inspector-extension app) (inspector-view app))))
    (let ((layout (unless (or legacy tripped) (inspector-layout app))))
      (when (and layout (eq (ui-parent view) root))
        (ui-attach (ui-find-node layout :inspector-panes) view))
      (unless (eq (or layout view) (first (ui-children root)))
        (ui-rebuild-children root (list (or layout view)))
        (when (and layout (not (ui-focused-node root)))
          (ui-focus root (shelf-table app))))
      (when layout
        (let ((pin (ui-find-node layout :pin-shelf))
              (enabled (and (inspector-chosen-p app) (not (shelf-failure app)))))
          (unless (eq enabled (ui-enabled-p pin))
            (setf (ui-enabled-p pin) enabled)))))
    (cond (tripped
           (show-rows body
             (list "Circuit breaker tripped. Restored last good layout."
                   (format nil "Hook ~S   Faults ~D" (guarded-hook-name hook) (guarded-hook-fault-count hook))
                   (format nil "Error   ~A" (guarded-hook-last-condition-message hook))
                   (edit-source-item hook) (item "[RESET-HOOK]" hook 'presentation-object 'reset-layout-hook))))
          ((shelf-failure app) (show-rows body (list (shelf-failure app) "Remove this entry or review its source.")))
          ((not (inspector-chosen-p app)) (inspector-welcome body))
          ((eq destination (find-class 'item-list)) (inspect-object object body))
          ((and (not legacy) (not (eq method (installed-inspection-method app))))
           ;; A retained third-party inspector owns its children until the next
           ;; selection or method redefinition. It can update them in place.
           (ui-rebuild-children body nil)
           (setf (list-model body) nil)
           (inspect-object object body)))
    (setf (installed-inspection-method app) method)
    (call-next-method)
    (if legacy
        (with-slots ((boxes generix.windows::boxes)) context
          (let ((frame-boxes boxes))
            (inspect-object object context)
            (sync-extension-actions view (reverse (ldiff boxes frame-boxes)) context)))
        (publish-inspector-actions context body root view))))

(define-application object-inspector
    (:title "Object Inspector" :default-activity :dev)
  "Live CLOS/struct Object Inspector and automatic Fault Recovery Inspector."
  (make-instance 'object-inspector-app))

;;; Document Examiner

(defparameter *examiner-sections* '(:protocols :apps :settings :commands :keymaps :workers))

(defclass examiner-tabs (ui-tab-view)
  ((app :initarg :app :reader tabs-app)))

(defclass document-examiner-app (desktop-ui-app)
  ((section :initform :protocols :accessor examiner-app-section)
   (tabs :accessor examiner-tabs)))

(defmethod app-title ((app document-examiner-app)) "Document Examiner")

(defmethod (setf ui-selected-index) :after (index (tabs examiner-tabs))
  (let ((section (nth index *examiner-sections*)) (app (tabs-app tabs)))
    (unless (eq section (examiner-app-section app)) (setf (examiner-app-section app) section))))

(defmethod (setf examiner-app-section) :after (section (app document-examiner-app))
  (let ((index (position section *examiner-sections*)) (tabs (examiner-tabs app)))
    (when (and index (/= index (ui-selected-index tabs))) (setf (ui-selected-index tabs) index))))

(defmethod shared-initialize :after ((app document-examiner-app) slots &key)
  (when (or (eq slots t) (member 'tabs slots))
    (let ((tabs (make-instance 'examiner-tabs :app app :titles '("Protocols" "Apps" "Settings" "Commands" "Keymaps" "Workers")
                               :selected-index (or (position (examiner-app-section app) *examiner-sections*) 0)
                               :children (loop repeat (length *examiner-sections*)
                                               collect (make-instance 'list-viewport :children (list (make-instance 'item-list)))))))
      (setf (examiner-tabs app) tabs)
      (ui-attach (ui-app-root app) tabs))))

(defun examiner-items (section)
  (ecase section
    (:protocols (loop for p in (list-protocols) collect
                  (item (format nil "~A (~D generics)" (protocol-name p) (length (protocol-operations p)))
                        p 'desktop-protocol 'inspect-anything)))
    (:apps (loop for app in (list-applications) collect
             (item (format nil "~A   ~A   [~S]" (application-name app) (application-title app)
                           (application-default-activity app)) app 'desktop-application 'inspect-anything)))
    (:settings (loop for s in (list-settings) collect
                 (item (format nil "~S = ~S   (by ~S)" (setting-name s) (setting-display-value s)
                               (setting-modified-by s)) s 'desktop-setting 'inspect-anything)))
    (:commands (loop for c in (list-commands) collect
                 (item (format nil "~A (~A)   ~A" (command-name c) (or (command-keybinding-hint c) "-")
                               (command-documentation c)) c 'desktop-command 'inspect-anything)))
    (:keymaps (loop for km in (list-keymaps) collect
                (item (format nil "~A (~D bindings)" (keymap-name km) (hash-table-count (keymap-bindings km)))
                      km 'presentation-object 'inspect-anything)))
    (:workers (or (loop for w in (list-workers) collect
                    (item (format nil "~S   PID ~D   ~D MB   ~A   ~D jobs" (worker-name w) (worker-pid w)
                                  (worker-memory-mb w) (worker-status w) (worker-job-count w))
                          w 'worker-handle 'inspect-anything))
                  (list "No active Layer 2 SBCL workers.")))))

(defmethod app-render ((app document-examiner-app) context)
  (let ((view (first (ui-active-children (examiner-tabs app)))))
    (show-rows (first (ui-children view)) (examiner-items (examiner-app-section app))))
  (call-next-method))

(defmethod app-handle-click ((app document-examiner-app) win eng box)
  (invoke-command 'inspect-anything (presentation-box-object box)))

(define-application document-examiner
    (:title "Document Examiner" :default-activity :dev)
  "Genera-style live hypertext Document Examiner for protocols, apps, settings, commands, and workers."
  (make-instance 'document-examiner-app))

;;; 4. Slim 28px Top Genera Status & Activity Bar
;;; ---------------------------------------------------------------------------

(defvar *top-bar-hit-boxes* nil
  "Screen-space presentation hit boxes published by the most recent RENDER-TOP-STATUS-BAR paint.")

(defun render-top-status-bar (canvas engine &key (display-name "") (probe-p nil) (segment-text "") (widget-width 0)
                                                 on-switch-activity on-cycle-layout on-toggle-probe)
  "Render the optional slim 24px Motif top status strip (used when :chrome-mode = :front-panel+top-strip)."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (hook (engine-layout-hook engine))
         (tripped (guarded-hook-tripped-p hook))
         (all-wins (engine-list-all-active-surfaces engine))
         (cur-act (engine-active-activity engine))
         (boxes '())
         (x 8))
    (flet ((rec (lx ly bw bh obj ptype lbl fn)
             (push (make-presentation-box :x lx :y ly :w bw :h bh
                                          :object obj :ptype ptype :label lbl :action-fn fn)
                   boxes)))
      (paint-bevel canvas 0 0 w h
                   (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                   :bevel 2 :hairline-p nil)
      (canvas-fill-rect canvas 0 (1- h) w 1 (theme-hairline th))
      ;; Brand
      (let* ((brand "GENERIX")
             (bw (+ (measure-text brand :font :ui-bold) 12)))
        (paint-bevel canvas x 3 bw (- h 6)
                     (bevel-ramp-base ar) (bevel-ramp-hi ar) (bevel-ramp-lo ar)
                     :bevel 1)
        (canvas-draw-text canvas brand (+ x 6) 5 (bevel-ramp-fg ar) :font :ui-bold)
        (incf x (+ bw 8)))

      ;; Clickable Activity buttons
      (dolist (act (engine-activities engine))
        (let* ((cnt (count act all-wins :key #'surface-entry-activity))
               (active-p (eq act cur-act))
               (lbl (format nil "~S (~D)" act cnt))
               (bw (+ (measure-text lbl :font :mono-small) 12))
               (r (if active-p ar cr)))
          (paint-bevel canvas x 3 bw (- h 6)
                       (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                       :bevel 1 :sunken-p active-p)
          (canvas-draw-text canvas lbl (+ x 6) 6 (bevel-ramp-fg r) :font :mono-small)
          (let ((target-act act))
            (rec x 3 bw (- h 6) target-act 'desktop-activity lbl
                 (lambda (hh e)
                   (declare (ignore hh e))
                   (if on-switch-activity
                       (funcall on-switch-activity target-act)
                       (invoke-command 'switch-activity target-act)))))
          (incf x (+ bw 5))))

      ;; Clickable Layout Mode button
      (incf x 4)
      (let* ((mlbl (format nil "[~A]" (engine-layout-mode engine)))
             (mw (+ (measure-text mlbl :font :mono-small) 10)))
        (paint-bevel canvas x 3 mw (- h 6)
                     (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                     :bevel 1)
        (canvas-draw-text canvas mlbl (+ x 5) 6 (bevel-ramp-fg cr) :font :mono-small)
        (rec x 3 mw (- h 6) (engine-layout-mode engine) 'presentation-object mlbl
             (lambda (hh e)
               (declare (ignore hh e))
               (if on-cycle-layout
                   (funcall on-cycle-layout)
                   (invoke-command 'switch-layout-mode :cycle))))
        (incf x (+ mw 5)))

      ;; Clickable [PROBE] toggle
      (let* ((plbl (if probe-p "[PROBE:ON]" "[PROBE]"))
             (pw (+ (measure-text plbl :font :mono-small) 10))
             (r (if probe-p ar cr)))
        (paint-bevel canvas x 3 pw (- h 6)
                     (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                     :bevel 1 :sunken-p probe-p)
        (canvas-draw-text canvas plbl (+ x 5) 6 (bevel-ramp-fg r) :font :mono-small)
        (rec x 3 pw (- h 6) :probe 'presentation-object plbl
             (lambda (hh e)
               (declare (ignore hh e))
               (if on-toggle-probe
                   (funcall on-toggle-probe)
                   (invoke-command 'toggle-probe-mode nil))))
        (incf x pw))

      ;; Right-aligned recessed Tier 1 telemetry well
      (let* ((start (+ x widget-width 8))
             (telemetry (format nil "~A | GC:~DB  ARENA:~DB  HOOK:~A" display-name
                                (engine-last-gc-bytes engine) (engine-last-arena-bytes engine)
                                (if tripped "FAULT" "OK")))
             (combined (concatenate 'string telemetry segment-text))
             (stat (if (and (plusp (length segment-text))
                            (> (+ start 22 (measure-text combined :font :mono-small)) w))
                       (string-left-trim " |" segment-text) combined))
             (sw (+ (measure-text stat :font :mono-small) 14))
             (sx (max start (- w sw 8))))
        (paint-bevel canvas sx 3 sw (- h 6)
                     (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                     :bevel 1 :sunken-p t :sheen-p nil)
        (canvas-draw-text canvas stat (+ sx 7) 6
                          (theme-semantic-fg th (if tripped :err :ok) :surface :well)
                          :font :mono-small)))
    (setf *top-bar-hit-boxes* (nreverse boxes))))
