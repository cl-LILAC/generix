(in-package #:generix.ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ui-node-tooltip ui-tooltip show-tooltip hide-tooltip
            *ui-tooltip-show-fn* *ui-tooltip-hide-fn*)))

(define-protocol ui-widget-protocol
  "Retained widget protocol. Geometry and input use content-local integer pixels."
  (:generic ui-measure (node width height) "Return preferred width and height.")
  (:generic ui-layout (node x y w h) "Assign bounds and arrange children.")
  (:generic ui-render (node canvas theme root) "Paint the visible node.")
  (:generic ui-hit-test (node x y) "Return the deepest eligible target at the point.")
  (:generic ui-handle-pointer (node phase x y button mods)
   "Return handled-p and optionally the requesting capture node. PHASE includes :cancel.")
  (:generic ui-handle-key (node kc ks mods state) "Return true when consumed.")
  (:generic ui-handle-scroll (node dx dy discrete) "Return true if the offset changed.")
  (:generic ui-mouse-doc (node) "Return object label and left, middle, right actions."))

(defclass ui-node ()
  ((parent :initform nil :reader ui-parent)
   (id :initarg :id :initform nil :reader ui-id)
   (x :initform 0 :reader ui-x) (y :initform 0 :reader ui-y)
   (w :initform 0 :reader ui-w) (h :initform 0 :reader ui-h)
   (min-w :initarg :min-w :initform 0 :accessor ui-min-w)
   (min-h :initarg :min-h :initform 0 :accessor ui-min-h)
   (weight :initarg :weight :initform 0 :accessor ui-weight)
   (visible :initarg :visible-p :initform t :accessor ui-visible-p)
   (enabled :initarg :enabled-p :initform t :accessor ui-enabled-p)
   (focusable :initarg :focusable-p :initform nil :accessor ui-focusable-p)
   ;; An unbound slot is the presentation sentinel; every Lisp value is legal.
   (object :initarg :object :writer (setf ui-object))
   (ptype :initarg :ptype :initform nil :accessor ui-ptype)
   (label :initarg :label :initarg :text :initform "" :accessor ui-label-text)
   (tooltip :initarg :tooltip :initform nil :accessor ui-node-tooltip)
   ;; Per-layout-pass ui-measure memoization slots (0 B allocation, O(1) lookup).
   (measure-pass :initform 0)
   (measure-avail-w :initform 0)
   (measure-avail-h :initform 0)
   (measure-w :initform 0)
   (measure-h :initform 0)))

(defun ui-object-bound-p (node) (slot-boundp node 'object))
(defun ui-object (node) (if (ui-object-bound-p node) (slot-value node 'object) node))

(defgeneric ui-tooltip (node)
  (:documentation "Return a tooltip spec for NODE: NIL, a string, or a plist (:title ... :body ... :shortcut ... :accent ...)."))
(defmethod ui-tooltip ((node ui-node)) (ui-node-tooltip node))
(defmethod ui-tooltip ((node t)) nil)

(defvar *ui-tooltip-show-fn* nil
  "Callback (fn spec x y owner) installed by generix.litho-overlays to render imperative toolkit tooltips.")
(defvar *ui-tooltip-hide-fn* nil
  "Callback (fn &optional owner) installed by generix.litho-overlays to hide toolkit tooltips.")

(defun show-tooltip (spec x y &key owner)
  "Display a crisp toolkit tooltip SPEC (string or plist) immediately at logical screen (X, Y)."
  (when *ui-tooltip-show-fn*
    (funcall *ui-tooltip-show-fn* spec x y owner)))

(defun hide-tooltip (&optional owner)
  "Dismiss the active toolkit tooltip (or only if owned by OWNER when non-NIL)."
  (when *ui-tooltip-hide-fn*
    (funcall *ui-tooltip-hide-fn* owner)))

(defclass ui-container (ui-node)
  ((children :initform nil :reader ui-children)
   (children-tail :initform nil)))
(defclass ui-root (ui-container)
  ((window :initform nil :accessor root-window)
   (host :initform nil :accessor root-host)
   (focused :initform nil :accessor ui-focused-node)
   (hovered :initform nil :accessor ui-hovered-node)
   (origin-x :initform 0 :accessor root-origin-x)
   (origin-y :initform 0 :accessor root-origin-y)
   (layout-theme :initform nil :accessor root-layout-theme)
   (layout-dirty :initform t :accessor root-layout-dirty-p)
   (layout-count :initform 0 :accessor ui-layout-count)
   (paint-count :initform 0 :accessor ui-paint-count)
   (upload-count :initform 0 :accessor ui-upload-count)))
(defclass ui-window-app ()
  ((root :initarg :root :initform (make-instance 'ui-root) :reader ui-app-root)
   (title :initarg :title :initform "Generix" :reader app-title)))

(defgeneric host-repair-input (host root))
(defgeneric host-presentation-action (host node action))
(defgeneric host-open-presentation-menu (host node sx sy)
  (:documentation "Request HOST to open the Presentation Action Menu for presentation chip NODE at screen coordinates (SX, SY)."))
(defmethod host-open-presentation-menu ((host t) node sx sy)
  (declare (ignore host node sx sy))
  nil)
(defgeneric ui-active-children (node))
(defmethod ui-active-children ((node ui-node)) nil)
(defmethod ui-active-children ((node ui-container)) (ui-children node))

(defun ui-root-of (node)
  (loop for n = node then (ui-parent n) while n
        when (typep n 'ui-root) return n))

(defun eligible-p (node root)
  (and node (ui-enabled-p node) (ui-visible-p node)
       (or (eq node root)
           (let ((parent (ui-parent node)))
             (and parent (member node (ui-active-children parent))
                  (eligible-p parent root))))))

(defvar *layout-pass-id* nil)
(defvar *next-layout-pass-id* 0)

(defun next-layout-pass-id ()
  (let ((id (if (< *next-layout-pass-id* most-positive-fixnum)
                (1+ *next-layout-pass-id*)
                1)))
    (setf *next-layout-pass-id* id)))

(defun invalidate-measure-cache (node)
  (when *layout-pass-id*
    (loop for n = node then (ui-parent n) while n
          do (setf (slot-value n 'measure-pass) 0))))

(defun ui-invalidate (node &key layout (top 0) bottom)
  "Schedule a repaint of NODE, optionally limited to the half-open band
[TOP, BOTTOM) in logical pixels relative to NODE. Layout changes always
invalidate the whole window."
  (when layout (invalidate-measure-cache node))
  (let ((root (ui-root-of node)))
    (when root
      (when layout (setf (root-layout-dirty-p root) t))
      (let ((win (root-window root)))
        (when win
          (if (root-layout-dirty-p root)
              (setf (native-window-dirty-p win) t)
              (let ((end (if bottom (min bottom (ui-h node)) (ui-h node))))
                (generix.windows::invalidate-content-rect
                 win (max 0 (ui-x node)) (max 0 (+ (ui-y node) (max 0 top)))
                 (min (ui-w root) (+ (ui-x node) (ui-w node)))
                 (min (ui-h root) (+ (ui-y node) end)))))))))
  node)

(defun repair-root (root)
  (when root
    (unless (eligible-p (ui-focused-node root) root)
      (setf (ui-focused-node root) nil))
    (unless (eligible-p (ui-hovered-node root) root)
      (setf (ui-hovered-node root) nil))
    (when (root-host root) (host-repair-input (root-host root) root))
    (ui-invalidate root :layout t)))

(defun copy-children-list (children)
  (if (null children)
      (values nil nil)
      (let* ((head (cons (car children) nil))
             (tail head))
        (dolist (child (cdr children) (values head tail))
          (let ((cell (cons child nil)))
            (setf (cdr tail) cell
                  tail cell))))))

(defun ui-detach (node)
  (let ((parent (ui-parent node)) (root (ui-root-of node)))
    (when parent
      (setf (slot-value parent 'children) (remove node (ui-children parent) :test #'eq :count 1)
            (slot-value parent 'children-tail) nil
            (slot-value node 'parent) nil)
      (invalidate-measure-cache parent)
      (repair-root root)))
  node)

(defun check-child (parent child)
  (check-type parent ui-container)
  (check-type child ui-node)
  (when (or (typep child 'ui-root)
            (loop for n = parent then (ui-parent n) while n thereis (eq n child)))
    (error "Invalid widget parentage for ~S" child)))

(defun ui-attach (parent child)
  (check-child parent child)
  (unless (eq parent (ui-parent child))
    (ui-detach child)
    (let ((cell (list child))
          (kids (ui-children parent)))
      (if (null kids)
          (setf (slot-value parent 'children) cell
                (slot-value parent 'children-tail) cell)
          (let ((tail (slot-value parent 'children-tail)))
            (unless (and (consp tail) (null (cdr tail)))
              (setf tail (last kids)))
            (setf (cdr tail) cell
                  (slot-value parent 'children-tail) cell)))
      (setf (slot-value child 'parent) parent))
    (invalidate-measure-cache parent)
    (ui-invalidate parent :layout t))
  child)

(defun ui-rebuild-children (parent children)
  (check-type parent ui-container)
  (cond
    ((null children)
     (dolist (old (ui-children parent))
       (setf (slot-value old 'parent) nil))
     (setf (slot-value parent 'children) nil
           (slot-value parent 'children-tail) nil))
    ((null (nthcdr 16 children))
     ;; Small child lists avoid hash-table allocation while preserving atomicity.
     (loop for tail on children
           for child = (car tail) do
             (check-child parent child)
             (when (member child (cdr tail) :test #'eq)
               (error "Duplicate widget in ~S" parent)))
     (dolist (old (ui-children parent))
       (unless (member old children :test #'eq)
         (setf (slot-value old 'parent) nil)))
     (dolist (child children)
       (let ((old-parent (ui-parent child)))
         (unless (eq old-parent parent)
           (when old-parent (ui-detach child))
           (setf (slot-value child 'parent) parent))))
     (multiple-value-bind (head tail) (copy-children-list children)
       (setf (slot-value parent 'children) head
             (slot-value parent 'children-tail) tail)))
    (t
     ;; Large child lists run in O(N + M + D) using an eq hash table.
     (let ((seen (make-hash-table :test #'eq :size (length children))))
       (loop for n = parent then (ui-parent n) while n
             do (setf (gethash n seen) :ancestor))
       (dolist (child children)
         (check-type child ui-node)
         (let ((tag (gethash child seen)))
           (when (or (typep child 'ui-root) (eq tag :ancestor))
             (error "Invalid widget parentage for ~S" child))
           (when (eq tag :child)
             (error "Duplicate widget in ~S" parent))
           (setf (gethash child seen) :child)))
       (dolist (old (ui-children parent))
         (unless (eq (gethash old seen) :child)
           (setf (slot-value old 'parent) nil)))
       (dolist (child children)
         (let ((old-parent (ui-parent child)))
           (unless (eq old-parent parent)
             (when old-parent (ui-detach child))
             (setf (slot-value child 'parent) parent))))
       (multiple-value-bind (head tail) (copy-children-list children)
         (setf (slot-value parent 'children) head
               (slot-value parent 'children-tail) tail)))))
  (invalidate-measure-cache parent)
  (repair-root (ui-root-of parent))
  parent)

(defmethod initialize-instance :after ((node ui-container) &key children)
  (ui-rebuild-children node children))

(defun ui-focus (root node)
  (when (and (or (null node) (and (ui-focusable-p node) (eligible-p node root)))
             (not (eq node (ui-focused-node root))))
    (when (ui-focused-node root) (ui-invalidate (ui-focused-node root)))
    (setf (ui-focused-node root) node)
    (when (root-host root) (host-repair-input (root-host root) root))
    (when node (ui-invalidate node)))
  (ui-focused-node root))

(defmacro invalidate-setters (class layout &rest names)
  `(progn ,@(loop for name in names collect
              `(defmethod (setf ,name) :after (value (node ,class))
                 (declare (ignore value)) (ui-invalidate node :layout ,layout)))))
(invalidate-setters ui-node t ui-min-w ui-min-h ui-weight ui-label-text)
(invalidate-setters ui-node nil ui-object ui-ptype)
(defmethod (setf ui-visible-p) :after (value (node ui-node))
  (declare (ignore value))
  (invalidate-measure-cache node)
  (repair-root (ui-root-of node)))
(defmethod (setf ui-enabled-p) :after (value (node ui-node))
  (declare (ignore value))
  (repair-root (ui-root-of node)))
(defmethod (setf ui-focusable-p) :after (value (node ui-node))
  (let ((root (ui-root-of node)))
    (when (and root (not value) (eq node (ui-focused-node root))) (ui-focus root nil))))

(defmethod ui-measure ((node ui-node) width height) (values (ui-min-w node) (ui-min-h node)))
(defmethod ui-measure ((node ui-container) width height)
  (let ((mw 0) (mh 0))
    (dolist (child (ui-active-children node))
      (when (ui-visible-p child)
        (multiple-value-bind (cw ch) (ui-measure child width height)
          (setf mw (max mw cw) mh (max mh ch)))))
    (values mw mh)))
(defmethod ui-measure :around ((node ui-node) width height)
  (let ((pass *layout-pass-id*))
    (if (and pass
             (eql pass (slot-value node 'measure-pass))
             (eql width (slot-value node 'measure-avail-w))
             (eql height (slot-value node 'measure-avail-h)))
        (values (slot-value node 'measure-w) (slot-value node 'measure-h))
        (multiple-value-bind (w h) (call-next-method)
          (let ((mw (max w (ui-min-w node)))
                (mh (max h (ui-min-h node))))
            (when pass
              (setf (slot-value node 'measure-pass) pass
                    (slot-value node 'measure-avail-w) width
                    (slot-value node 'measure-avail-h) height
                    (slot-value node 'measure-w) mw
                    (slot-value node 'measure-h) mh))
            (values mw mh))))))
(defmethod ui-layout :before ((node ui-node) x y w h)
  (setf (slot-value node 'x) x (slot-value node 'y) y
        (slot-value node 'w) (max 0 w) (slot-value node 'h) (max 0 h)))
(defmethod ui-layout ((node ui-node) x y w h) nil)
(defmethod ui-layout ((node ui-container) x y w h)
  (dolist (child (ui-active-children node)) (ui-layout child x y w h)))

(defun translate-ui-subtree (node dx dy)
  "Shift NODE and all of its descendants' layout coordinates by (DX, DY) with 0 B allocation."
  (unless (and (zerop dx) (zerop dy))
    (incf (slot-value node 'x) dx)
    (incf (slot-value node 'y) dy)
    (when (typep node 'ui-container)
      (dolist (child (ui-children node))
        (translate-ui-subtree child dx dy)))))

(defgeneric ui-sync-viewport (node vx vy vw vh)
  (:documentation "Notify NODE that its visible clip viewport in content-local coordinates is (VX, VY, VW, VH)."))
(defmethod ui-sync-viewport ((node ui-node) vx vy vw vh)
  (declare (ignore vx vy vw vh))
  nil)
(defmethod ui-sync-viewport ((node ui-container) vx vy vw vh)
  (dolist (child (ui-active-children node))
    (when (ui-visible-p child)
      (ui-sync-viewport child vx vy vw vh))))

(defun ui-draw-x (node root) (+ (root-origin-x root) (ui-x node)))
(defun ui-draw-y (node root) (+ (root-origin-y root) (ui-y node)))
(defun contains-point-p (node x y)
  (and (<= (ui-x node) x) (< x (+ (ui-x node) (ui-w node)))
       (<= (ui-y node) y) (< y (+ (ui-y node) (ui-h node)))))

(defvar *chrome-symbol-cache* nil
  "Small lock-free alist of (package name . symbol) entries for zero-alloc chrome lookup.")

(defun chrome-function (package name)
  "Resolve optional chrome services at use time so they can be loaded or redefined live."
  (let ((sym (dolist (entry *chrome-symbol-cache*)
               (when (and (or (eq (car entry) package)
                              (and (stringp package) (stringp (car entry))
                                   (string= (car entry) package)))
                          (string= (cadr entry) name))
                 (return (cddr entry))))))
    (unless sym
      (let ((pkg (find-package package)))
        (when pkg
          (setf sym (find-symbol name pkg))
          (when sym
            (push (list* package name sym) *chrome-symbol-cache*)))))
    (when (and sym (fboundp sym)) (symbol-function sym))))

(defmacro resolve-chrome-fn (package name)
  "Cache the resolved symbol per call site while still fetching its live SYMBOL-FUNCTION."
  `(let* ((cell (load-time-value (cons nil nil)))
          (sym (car cell)))
     (unless sym
       (let ((pkg (find-package ,package)))
         (when pkg
           (setf sym (find-symbol ,name pkg))
           (when sym (setf (car cell) sym)))))
     (when (and sym (fboundp sym)) (symbol-function sym))))

(defun chrome-finish ()
  (let ((fn (resolve-chrome-fn :generix.theme "THEME-CHROME-FINISH")))
    (if fn (funcall fn) :jewel-hybrid)))

(defvar *ui-well-context-p* nil
  "Bound to T while painting descendants inside a sunken well container (:well-p t) so labels default to theme-well-fg.")

(defun paint-bevel (canvas x y w h base hi lo &key (bevel 2) sunken-p (hairline-p t) (sheen-p t) accent-top-rgba)
  "Draw a bevelled panel honoring THEME-CHROME-FINISH (:jewel-hybrid, :sgi-machined, or :flat-motif).
When ACCENT-TOP-RGBA is non-NIL and height permits, paints a 2px luminous top jewel strip."
  (theme-paint-bevel canvas x y w h base hi lo
                     :bevel bevel :sunken-p sunken-p
                     :hairline-p hairline-p :sheen-p sheen-p
                     :accent-top-rgba accent-top-rgba))

(defun draw-icon (canvas id x y size)
  "Draw registered 16x16/24x24 icon ID at (X, Y) if loaded; returns T when painted."
  (let ((fn (and id (resolve-chrome-fn :generix.icons "CANVAS-DRAW-ICON"))))
    (when fn (funcall fn canvas id x y :size size) t)))

(defun play-sound (kind)
  "Play optional tactile UI sound cue KIND (e.g. :click, :swap, :boot) without failing if audio is absent."
  (let ((fn (resolve-chrome-fn :generix.sound "PLAY-UI-SOUND")))
    (when fn (funcall fn kind))))

(defun ui-play-sound (kind)
  "Play optional tactile UI sound cue KIND (public alias for PLAY-SOUND)."
  (play-sound kind))

(defun ui-repair-root (root)
  "Repair focus and hover pointers on ROOT after visibility or child-tree changes."
  (repair-root root))

(defun ui-find-node (node id &key active-only)
  "Depth-first search from NODE returning the first descendant whose UI-ID is EQL/EQUAL to ID."
  (when node
    (if (equal (ui-id node) id)
        node
        (when (typep node 'ui-container)
          (dolist (child (if active-only (ui-active-children node) (ui-children node)))
            (let ((hit (ui-find-node child id :active-only active-only)))
              (when hit (return hit))))))))

(defun draw-reticle (canvas x y w h color)
  "Draw crisp Genera-style corner focus brackets around (X, Y, W, H) in COLOR.
In Chroma Lithograph themes, draws a clean 2px rectangular outline instead of corner brackets."
  (let ((th (active-theme)))
    (when (and th (litho-theme-p th))
      (let ((stroke (min 2 (floor w 2) (floor h 2))))
        (when (plusp stroke)
          (canvas-stroke-rect canvas x y w h stroke color)))
      (return-from draw-reticle nil)))
  (let ((fn (resolve-chrome-fn :generix.canvas "CANVAS-DRAW-CORNER-RETICLE"))
        (arm (min 6 (floor w 2) (floor h 2))))
    (when (plusp arm)
      (if fn (funcall fn canvas x y w h color :arm arm :thickness (min 2 arm))
          (let ((stroke (min 2 arm)))
            (dolist (right '(nil t))
              (dolist (bottom '(nil t))
                (canvas-fill-rect canvas (if right (+ x w (- arm)) x)
                                  (if bottom (+ y h (- stroke)) y) arm stroke color)
                (canvas-fill-rect canvas (if right (+ x w (- stroke)) x)
                                  (if bottom (+ y h (- arm)) y) stroke arm color))))))))

;; Use the canvas clip stack with stack-allocated bounds for widget tree paints.
(defmacro with-widget-clip ((canvas x y w h) &body body)
  "Execute BODY with CANVAS clipped to the intersection of its current clip and (X, Y, W, H) with 0 B heap allocation."
  (let ((c (gensym "CANVAS")) (cx (gensym "X")) (cy (gensym "Y"))
        (left (gensym)) (top (gensym)) (right (gensym)) (bottom (gensym))
        (bounds (gensym)) (entry (gensym)) (stack (gensym)))
    `(let ((,c ,canvas) (,cx ,x) (,cy ,y))
       (multiple-value-bind (,left ,top ,right ,bottom) (generix.canvas::%clip-bounds ,c)
         (setf ,right (min ,right (+ ,cx ,w)) ,bottom (min ,bottom (+ ,cy ,h))
               ,left (max ,left ,cx) ,top (max ,top ,cy))
         (when (and (< ,left ,right) (< ,top ,bottom))
           (let* ((,bounds (list ,left ,top ,right ,bottom)) (,entry (cons ,c ,bounds))
                  (,stack (cons ,entry generix.canvas::*canvas-clips*)))
             (declare (dynamic-extent ,bounds ,entry ,stack))
             (let ((generix.canvas::*canvas-clips* ,stack)) ,@body)))))))

(defgeneric corner-focus-p (node))
(defmethod corner-focus-p ((node ui-node)) nil)

(defvar *window-focused-p* t)
(defmethod ui-render :around ((node ui-node) canvas theme root)
  (when (ui-visible-p node)
    (let ((x (ui-draw-x node root)) (y (ui-draw-y node root)))
      (with-widget-clip (canvas x y (ui-w node) (ui-h node))
        (call-next-method)
        (when (and (eq node (ui-focused-node root)) *window-focused-p*)
          (cond
            ((litho-theme-p theme)
             (let ((stroke (min 2 (floor (ui-w node) 2) (floor (ui-h node) 2))))
               (when (plusp stroke)
                 (canvas-stroke-rect canvas x y (ui-w node) (ui-h node) stroke
                                     (theme-signal-accent theme)))))
            ((or (not (corner-focus-p node)) (eq :flat-motif (chrome-finish)))
             (canvas-stroke-rect canvas x y (ui-w node) (ui-h node) 1
                                 (bevel-ramp-fg (theme-active-ramp theme))))
            (t
             (draw-reticle canvas x y (ui-w node) (ui-h node) (theme-warn-fg theme)))))))))
(defmethod ui-render ((node ui-node) canvas theme root) nil)
(defmethod ui-render ((node ui-container) canvas theme root)
  (dolist (child (ui-active-children node)) (ui-render child canvas theme root)))
(defmethod ui-hit-test :around ((node ui-node) x y)
  (when (and (ui-visible-p node) (ui-enabled-p node) (contains-point-p node x y))
    (call-next-method)))
(defmethod ui-hit-test ((node ui-node) x y) node)
(defmethod ui-hit-test ((node ui-container) x y)
  ;; Reverse paint order gives overlapping siblings a single unambiguous owner.
  ;; Scanning forward and keeping the last hit returns the exact topmost match
  ;; with 0 B allocation and O(1) stack depth regardless of child count.
  (let ((hit nil))
    (dolist (child (ui-active-children node))
      (when (and (ui-visible-p child) (ui-enabled-p child) (contains-point-p child x y))
        (let ((candidate (ui-hit-test child x y)))
          (when candidate (setf hit candidate)))))
    (or hit node)))
(defmethod ui-handle-pointer ((node ui-node) phase x y button mods) nil)
(defmethod ui-handle-key ((node ui-node) kc ks mods state) nil)
(defmethod ui-handle-scroll ((node ui-node) dx dy discrete) nil)
(defgeneric ui-repeatable-key-p (node ks mods))
(defmethod ui-repeatable-key-p ((node t) ks mods) nil)
(defgeneric ui-pointer-action (node button)
  (:documentation "Return the default semantic action and its Front Panel hint."))
(defmethod ui-pointer-action ((node ui-node) button)
  (case button
    (272 (values :focus "Focus"))
    (274 (values :splice "Splice into Listener"))
    (273 (values nil "Super+Right: inspect"))))
(defmethod ui-mouse-doc ((node ui-node))
  (multiple-value-bind (pt label) (present-object (ui-object node))
    (declare (ignore pt))
    (values (if (plusp (length (ui-label-text node))) (ui-label-text node) label)
            (nth-value 1 (ui-pointer-action node 272)) (nth-value 1 (ui-pointer-action node 274))
            (nth-value 1 (ui-pointer-action node 273)))))

(defvar *input-host* nil)
(defvar *captured-target* nil)
(defvar *input-engine* nil)
(defvar *render-engine* nil
  "Bound dynamically to the active TIER1-ENGINE during UI-WINDOW-APP rendering.")

(defun ensure-layout (root w h)
  (when (or (root-layout-dirty-p root) (not (eql (root-layout-theme root) (theme-generation)))
            (/= w (ui-w root)) (/= h (ui-h root)))
    (setf (root-layout-dirty-p root) nil)
    (let ((*layout-pass-id* (next-layout-pass-id)))
      (handler-case (progn (ui-measure root w h) (ui-layout root 0 0 w h))
        (error (c) (setf (root-layout-dirty-p root) t) (error c))))
    (setf (root-layout-theme root) (theme-generation))
    (incf (ui-layout-count root))))

(defun %sync-window-gpu-quad-visibility (win root)
  "Keep embedded Tier 0 GPU-SUB-QUAD visibility synced with widget tree eligibility (0 B GC)."
  (let* ((entry (and win (window-entry win)))
         (quads (and entry (surface-entry-gpu-quads entry))))
    (when quads
      (dolist (q quads)
        (let ((owner (gpu-sub-quad-owner q)))
          (when (typep owner 'ui-node)
            (let ((vis (not (null (eligible-p owner root)))))
              (unless (eq (gpu-sub-quad-visible-p q) vis)
                (setf (gpu-sub-quad-visible-p q) vis)))))))))

(defmethod app-render ((app ui-window-app) pane)
  (let* ((root (ui-app-root app)) (win (pane-ctx-window pane))
         (*render-engine* (pane-ctx-engine pane))
         (*window-focused-p* (= (surface-entry-id (window-entry win))
                                (engine-focused-surface-id (pane-ctx-engine pane)))))
    (pane-header pane (app-title app))
    (setf (root-window root) win (root-origin-x root) (pane-ctx-content-x pane)
          (root-origin-y root) (pane-ctx-content-y pane))
    (ensure-layout root (pane-ctx-content-w pane) (pane-ctx-content-h pane))
    (ui-render root (pane-ctx-canvas pane) (active-theme) root)
    (%sync-window-gpu-quad-visibility win root)
    (incf (ui-paint-count root))))
(defmethod app-content-uploaded ((app ui-window-app)) (incf (ui-upload-count (ui-app-root app))))
(defmethod app-wants-keyboard-grab-p ((app ui-window-app)) t)
(defmethod app-repeat-target ((app ui-window-app)) (ui-focused-node (ui-app-root app)))
(defmethod app-repeatable-key-p ((app ui-window-app) ks mods)
  (ui-repeatable-key-p (app-repeat-target app) ks mods))
(defmethod app-window-closing ((app ui-window-app) win)
  (let ((root (ui-app-root app)))
    (setf (root-window root) nil)
    (repair-root root)
    (setf (root-host root) nil)))

(defun window-point (win sx sy)
  (let* ((root (ui-app-root (native-window-app win))) (entry (window-entry win)))
    (setf (root-window root) win)
    (when *input-host* (setf (root-host root) *input-host*))
    (multiple-value-bind (cx cy cw ch)
        (frame-content-geometry (active-theme) (max 64 (surface-entry-width entry))
                                (max 64 (surface-entry-height entry)))
      (setf (root-origin-x root) cx (root-origin-y root) cy)
      (ensure-layout root cw ch)
      (values (- (floor sx) (surface-entry-x entry) cx)
              (- (floor sy) (surface-entry-y entry) cy)))))

(defun window-node-at (win sx sy)
  (multiple-value-bind (x y) (window-point win sx sy)
    (ui-hit-test (ui-app-root (native-window-app win)) x y)))

(defun set-hover (root target)
  (unless (eq target (ui-hovered-node root))
    (when (ui-hovered-node root) (ui-invalidate (ui-hovered-node root)))
    (setf (ui-hovered-node root) target)
    (when target (ui-invalidate target))))

(defmethod app-pointer-motion ((app ui-window-app) win eng sx sy)
  (multiple-value-bind (x y) (window-point win sx sy)
    (let* ((root (ui-app-root app)) (target (or *captured-target* (ui-hit-test root x y))))
      (set-hover root target)
      (when target (ui-handle-pointer target :motion x y 0 0)))))

(defmethod app-pointer-button ((app ui-window-app) win eng sx sy button state mods)
  ;; Frame/titlebar clicks (e.g. [CLOSE], [FLOAT], [MENU]) sit outside content
  ;; bounds; route them straight to WINDOW-HANDLE-CLICK without touching the
  ;; widget tree so a broken ui-measure/ui-layout/ui-hit-test never blocks closing.
  (unless *captured-target*
    (let ((entry (window-entry win)))
      (multiple-value-bind (cx cy cw ch)
          (frame-content-geometry (active-theme) (max 64 (surface-entry-width entry))
                                  (max 64 (surface-entry-height entry)))
        (let ((lx (- (floor sx) (surface-entry-x entry) cx))
              (ly (- (floor sy) (surface-entry-y entry) cy)))
          (when (or (< lx 0) (< ly 0) (>= lx cw) (>= ly ch))
            (return-from app-pointer-button (call-next-method)))))))
  (multiple-value-bind (x y) (window-point win sx sy)
    (let* ((root (ui-app-root app)) (target (or *captured-target* (ui-hit-test root x y)))
           (phase (if (= state 1) :press :release)))
      (unless target (return-from app-pointer-button (call-next-method)))
      (when (and (= button 272) (= state 1))
        (ui-focus root (loop for n = target then (ui-parent n) while n
                             when (ui-focusable-p n) return n)))
      (loop for n = target then (ui-parent n) while n do
        (multiple-value-bind (handled capture) (ui-handle-pointer n phase x y button mods)
          (when handled (return-from app-pointer-button (values t capture)))))
      (when (and *input-host* (= state 1))
        (cond
          ((= button 274)
           (host-presentation-action *input-host* target (ui-pointer-action target button))
           t)
          ((and (= button 273)
                (zerop (logand mods #x40))
                (eq :action-menu (ui-pointer-action target 273)))
           (host-open-presentation-menu *input-host* target sx sy)
           t))))))

(defun traverse-focus (root backwards)
  (let ((order nil))
    (labels ((visit (n)
               (when (and (ui-visible-p n) (ui-enabled-p n))
                 (when (ui-focusable-p n) (push n order))
                 (mapc #'visit (ui-active-children n)))))
      (visit root))
    (unless backwards (setf order (nreverse order)))
    (when order (ui-focus root (or (second (member (ui-focused-node root) order)) (first order))) t)))

(defmethod app-handle-key ((app ui-window-app) win eng kc ks mods state)
  (let* ((root (ui-app-root app)) (*input-engine* eng))
    (when *input-host* (setf (root-host root) *input-host*))
    (or (loop for n = (or (ui-focused-node root) root) then (ui-parent n) while n
              thereis (ui-handle-key n kc ks mods state))
        (and (= state 1) (member ks '(#xff09 #xfe20)) (zerop (logand mods #x4c))
             (traverse-focus root (or (= ks #xfe20) (logbitp 0 mods)))))))

(defmethod app-handle-click ((app ui-window-app) win eng box) nil)
(defvar *ui-app-widgets* (make-hash-table :test #'eq :weakness :key)
  "Weak-keyed per-ui-window-app widget registry supporting UI-REGISTER-WIDGET and UI-WIDGET.")

(defun ui-register-widget (app id node)
  "Register NODE under ID on ui-window-app APP and return NODE."
  (let ((tbl (or (gethash app *ui-app-widgets*)
                 (setf (gethash app *ui-app-widgets*) (make-hash-table :test #'equal)))))
    (setf (gethash id tbl) node)))

(defun ui-widget (app id)
  "Look up a widget registered under ID on APP, falling back to UI-FIND-NODE on APP's root."
  (let ((tbl (gethash app *ui-app-widgets*)))
    (or (and tbl (gethash id tbl))
        (ui-find-node (ui-app-root app) id))))

(defmethod app-handle-scroll ((app ui-window-app) win eng dx dy discrete)
  (loop for n = (window-node-at win (engine-pointer-x eng) (engine-pointer-y eng))
          then (ui-parent n)
        while n thereis (ui-handle-scroll n dx dy discrete)))
