;;;; Universal Presentation Action Menu — compositor-rendered context menu for
;;;; explicit UI-PRESENTATION-CHIP objects across all native Generix apps.
;;;;
;;;; Built dynamically from (GENERIX.PROTOCOL:FIND-COMMANDS-FOR-TYPE PTYPE) plus
;;;; universal actions (Inspect, Splice into REPL, Copy, Stage for Agent).
;;;; CLOS-only state; 0 B steady-state allocation when closed/idle.

(defpackage #:generix.presentation-menu
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme #:generix.jewel)
  (:export
   #:presentation-menu-item
   #:presentation-menu-item-id
   #:presentation-menu-item-kind
   #:presentation-menu-item-label
   #:presentation-menu-item-shortcut
   #:presentation-menu-item-command
   #:presentation-menu-item-action
   #:presentation-menu-item-enabled-p
   #:presentation-menu-state
   #:make-presentation-menu-state
   #:presentation-menu-open-p
   #:presentation-menu-dirty-p
   #:presentation-menu-object
   #:presentation-menu-object-bound-p
   #:presentation-menu-ptype
   #:presentation-menu-items
   #:presentation-menu-selected-index
   #:presentation-menu-selected-item
   #:presentation-menu-bounds
   #:presentation-menu-item-rect
   #:presentation-menu-applicable-commands
   #:presentation-menu-resolve-ptype
   #:presentation-menu-copy-text
   #:presentation-menu-open-at
   #:presentation-menu-close
   #:presentation-menu-handle-pointer-motion
   #:presentation-menu-handle-button
   #:presentation-menu-handle-key
   #:presentation-menu-render))

(in-package #:generix.presentation-menu)

;;; ---------------------------------------------------------------------------
;;; Geometry constants (match Motif/Litho Desktop Context Menu proportions)
;;; ---------------------------------------------------------------------------

(defconstant +menu-padding+ 5)
(defconstant +menu-header-height+ 24)
(defconstant +menu-row-height+ 24)
(defconstant +menu-separator-height+ 9)
(defconstant +menu-min-width+ 210)
(defconstant +menu-max-width+ 380)
(defconstant +menu-label-inset+ 12)
(defconstant +menu-right-inset+ 12)
(defconstant +menu-shortcut-gap+ 18)
(defconstant +menu-shadow-right+ 8)
(defconstant +menu-shadow-bottom+ 8)
(defconstant +menu-max-commands+ 14)

;;; ---------------------------------------------------------------------------
;;; CLOS Data Model
;;; ---------------------------------------------------------------------------

(defclass presentation-menu-item ()
  ((id        :initarg :id        :initform nil :reader presentation-menu-item-id)
   (kind      :initarg :kind      :initform :universal :reader presentation-menu-item-kind)
   (label     :initarg :label     :initform ""  :reader presentation-menu-item-label)
   (shortcut  :initarg :shortcut  :initform nil :reader presentation-menu-item-shortcut)
   (command   :initarg :command   :initform nil :reader presentation-menu-item-command)
   (key       :initarg :key       :initform nil :reader %item-key)
   (action    :initarg :action    :initform nil :reader presentation-menu-item-action)
   (enabled-p :initarg :enabled-p :initform t   :reader presentation-menu-item-enabled-p))
  (:documentation "One row inside the Presentation Action Menu (:HEADER, :COMMAND, :SEPARATOR, or :UNIVERSAL)."))

(defclass presentation-menu-state ()
  ((open-p         :initform nil :accessor %menu-open-p :reader presentation-menu-open-p)
   (dirty-p        :initform nil :accessor presentation-menu-dirty-p)
   (object         :initform nil :accessor %menu-object :reader presentation-menu-object)
   (object-bound-p :initform nil :accessor %menu-object-bound-p :reader presentation-menu-object-bound-p)
   (ptype          :initform nil :accessor %menu-ptype :reader presentation-menu-ptype)
   (object-label   :initform ""  :accessor %menu-object-label)
   (items          :initform #() :accessor %menu-items :reader presentation-menu-items)
   (tops           :initform #() :accessor %menu-tops)
   (selected       :initform -1  :accessor %menu-selected :reader presentation-menu-selected-index)
   (x              :initform 0   :accessor %menu-x)
   (y              :initform 0   :accessor %menu-y)
   (w              :initform 0   :accessor %menu-w)
   (h              :initform 0   :accessor %menu-h)
   (shortcut-x     :initform 0   :accessor %menu-shortcut-x)
   (on-inspect     :initform nil :accessor %menu-on-inspect)
   (on-splice      :initform nil :accessor %menu-on-splice)
   (on-copy        :initform nil :accessor %menu-on-copy)
   (validate       :initform nil :accessor %menu-validate)
   (on-stage       :initform nil :accessor %menu-on-stage))
  (:documentation "Live CLOS state for the compositor-rendered Presentation Action Menu overlay."))

(dolist (pair '((presentation-menu-item-id . "Return the keyword or command symbol identifying a PRESENTATION-MENU-ITEM.")
                (presentation-menu-item-kind . "Return the row kind (:HEADER, :COMMAND, :SEPARATOR, or :UNIVERSAL).")
                (presentation-menu-item-label . "Return the display label string of a PRESENTATION-MENU-ITEM.")
                (presentation-menu-item-shortcut . "Return the optional keybinding hint string of a PRESENTATION-MENU-ITEM, or NIL.")
                (presentation-menu-item-command . "Return the command symbol invoked by a :COMMAND row, or NIL.")
                (presentation-menu-item-action . "Return the zero-argument action overriding standard dispatch on this row, or NIL.")
                (presentation-menu-item-enabled-p . "Return true when a PRESENTATION-MENU-ITEM is selectable.")
                (presentation-menu-open-p . "Return true when the Presentation Action Menu is currently open (0 B GC).")
                (presentation-menu-dirty-p . "Return or set whether the Presentation Action Menu needs a repaint.")
                (presentation-menu-object . "Return the live CLOS presentation object targeted by the menu.")
                (presentation-menu-object-bound-p . "Return true when PRESENTATION-MENU-OBJECT holds an explicit object (including NIL).")
                (presentation-menu-ptype . "Return the resolved presentation type symbol targeted by the menu.")
                (presentation-menu-items . "Return the vector of PRESENTATION-MENU-ITEM rows currently built in the menu.")
                (presentation-menu-selected-index . "Return the highlighted row index, or -1 when no row is highlighted.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun make-presentation-menu-state ()
  "Construct a fresh closed PRESENTATION-MENU-STATE."
  (make-instance 'presentation-menu-state))

;;; ---------------------------------------------------------------------------
;;; Type Resolution, Command Filtering & Copy Formatting
;;; ---------------------------------------------------------------------------

(defun presentation-menu-resolve-ptype (object &optional declared-ptype)
  "Resolve the most specific presentation type symbol for OBJECT, preferring a
non-root DECLARED-PTYPE or the type returned by PRESENT-OBJECT."
  (let ((inferred (nth-value 0 (present-object object))))
    (cond
      ((and declared-ptype
            (symbolp declared-ptype)
            (not (eq declared-ptype 'presentation-object))
            (not (eq declared-ptype t)))
       declared-ptype)
      ((and inferred (symbolp inferred) (not (eq inferred t)))
       inferred)
      ((and declared-ptype (symbolp declared-ptype))
       declared-ptype)
      (t 'presentation-object))))

(defun %dummy-arg-var-p (var)
  (and (symbolp var)
       (or (string-equal (symbol-name var) "IGNORED")
           (string-equal (symbol-name var) "_")
           (string-equal (symbol-name var) "UNUSED"))))

(defun %command-display-label (cmd-name)
  "Format kebab-case command symbol CMD-NAME into a clean Title Case menu label."
  (let* ((raw (substitute #\Space #\- (string-downcase (symbol-name cmd-name))))
         (out (copy-seq raw))
         (cap-next t))
    (dotimes (i (length out) out)
      (let ((ch (char out i)))
        (cond
          ((char= ch #\Space) (setf cap-next t))
          (cap-next (setf (char out i) (char-upcase ch) cap-next nil)))))))

(defun presentation-menu-applicable-commands (ptype)
  "Return the sorted list of applicable 1-arg specifically-typed COMMAND-DESCRIPTORs
for presentation type PTYPE (excluding dummy-arg and root-type generic commands, which
live in the universal bottom section)."
  (when (and ptype (symbolp ptype) (not (eq ptype 'presentation-object)) (not (eq ptype t)))
    (let ((exact '())
          (inherited '()))
      (dolist (desc (find-commands-for-type ptype))
        (let ((args (command-arg-specs desc)))
          (when (= 1 (length args))
            (let* ((first-arg (first args))
                   (var (getf first-arg :var))
                   (arg-type (getf first-arg :type))
                   (cname (command-name desc)))
              (when (and arg-type
                         (symbolp arg-type)
                         (not (eq arg-type 'presentation-object))
                         (not (eq arg-type t))
                         (not (%dummy-arg-var-p var))
                         (not (member cname '(inspect-anything))))
                (if (eq arg-type ptype)
                    (push desc exact)
                    (push desc inherited)))))))
      (let ((all (append (sort exact #'string< :key (lambda (d) (symbol-name (command-name d))))
                         (sort inherited #'string< :key (lambda (d) (symbol-name (command-name d)))))))
        (if (> (length all) +menu-max-commands+)
            (subseq all 0 +menu-max-commands+)
            all)))))

(defun %agentic-stage-fn ()
  "Resolve GENERIX.AGENTIC:STAGE-FOR-AGENT dynamically when generix/agentic is loaded."
  (let* ((pkg (find-package :generix.agentic))
         (sym (and pkg (find-symbol "STAGE-FOR-AGENT" pkg))))
    (when (and sym (fboundp sym))
      (fdefinition sym))))

(defun presentation-menu-copy-text (object &optional label)
  "Produce a concise, safe plain-text representation of OBJECT for the Copy action."
  (cond
    ((stringp object) object)
    ((pathnamep object) (namestring object))
    ((and (stringp label) (plusp (length label))) label)
    (t
     (multiple-value-bind (pt plabel) (present-object object)
       (declare (ignore pt))
       (if (and (stringp plabel) (plusp (length plabel)))
           plabel
           (let ((*print-length* 16) (*print-level* 4) (*print-pretty* nil))
             (prin1-to-string object)))))))

(defun %build-menu-items (object ptype label)
  "Construct the ordered vector of PRESENTATION-MENU-ITEMs for (OBJECT, PTYPE)."
  (let* ((resolved-label (or (and (stringp label) (plusp (length label)) label)
                             (nth-value 1 (present-object object))
                             (let ((*print-length* 8) (*print-level* 3))
                               (prin1-to-string object))))
         (ptype-tag (string-upcase (symbol-name (or ptype 'presentation-object))))
         (cmds (presentation-menu-applicable-commands ptype))
         (rows '()))
    ;; Non-selectable header strip showing object + presentation type
    (push (make-instance 'presentation-menu-item
                         :id :header :kind :header
                         :label (truncate-text resolved-label 30)
                         :shortcut ptype-tag
                         :enabled-p nil)
          rows)
    ;; 1. Top section: applicable 1-arg typed commands
    (dolist (cd cmds)
      (push (make-instance 'presentation-menu-item
                           :id (command-name cd)
                           :kind :command
                           :label (%command-display-label (command-name cd))
                           :shortcut (command-keybinding-hint cd)
                           :command (command-name cd)
                           :enabled-p t)
            rows))
    ;; 2. Separator (when typed commands exist, or right below header)
    (when cmds
      (push (make-instance 'presentation-menu-item
                           :id :separator :kind :separator :enabled-p nil)
            rows))
    ;; 3. Bottom universal section
    (push (make-instance 'presentation-menu-item
                         :id :inspect :kind :universal :label "Inspect"
                         :shortcut "Super+Right" :enabled-p t)
          rows)
    (push (make-instance 'presentation-menu-item
                         :id :splice :kind :universal :label "Splice into REPL"
                         :shortcut "Middle" :enabled-p t)
          rows)
    (push (make-instance 'presentation-menu-item
                         :id :copy :kind :universal :label "Copy"
                         :enabled-p t)
          rows)
    (when (generix.shelf:describe-item object)
      (push (make-instance 'presentation-menu-item
                           :id :pin :kind :universal :label "Pin to Shelf")
            rows))
    (when (%agentic-stage-fn)
      (push (make-instance 'presentation-menu-item
                           :id :stage :kind :universal :label "Stage for Agent"
                           :enabled-p t)
            rows))
    (coerce (nreverse rows) 'simple-vector)))

(defun %row-height (item)
  (case (presentation-menu-item-kind item)
    (:header +menu-header-height+)
    (:separator +menu-separator-height+)
    (otherwise +menu-row-height+)))

(defun %selectable-p (state index)
  (let ((items (%menu-items state)))
    (and (<= 0 index) (< index (length items))
         (let ((item (aref items index)))
           (and (presentation-menu-item-enabled-p item)
                (member (presentation-menu-item-kind item) '(:command :universal)))))))

(defun %layout-menu (state x y screen-w screen-h screen-x screen-y)
  (let* ((items (%menu-items state))
         (count (length items))
         (tops (make-array count :element-type 'fixnum :initial-element 0))
         (max-label-w 0)
         (max-short-w 0)
         (cy +menu-padding+))
    (dotimes (i count)
      (let* ((item (aref items i))
             (kind (presentation-menu-item-kind item))
             (rh (%row-height item)))
        (setf (aref tops i) cy)
        (incf cy rh)
        (unless (eq kind :separator)
          (let* ((font (if (eq kind :header) :ui-bold :ui))
                 (lw (measure-text (presentation-menu-item-label item) :font font))
                 (sc (presentation-menu-item-shortcut item))
                 (sw (if (and (stringp sc) (plusp (length sc)))
                         (measure-text sc :font :ui-small)
                         0)))
            (setf max-label-w (max max-label-w lw)
                  max-short-w (max max-short-w sw))))))
    (let* ((content-w (+ +menu-padding+ +menu-label-inset+ max-label-w
                         (if (plusp max-short-w) (+ +menu-shortcut-gap+ max-short-w) 0)
                         +menu-right-inset+ +menu-padding+))
           (w (max +menu-min-width+ (min +menu-max-width+ content-w)))
           (h (+ cy +menu-padding+))
           (avail-w (max 1 (- screen-w +menu-shadow-right+)))
           (avail-h (max 1 (- screen-h +menu-shadow-bottom+)))
           (px (max screen-x (min (truncate x) (+ screen-x (max 0 (- avail-w w))))))
           (py (max screen-y (min (truncate y) (+ screen-y (max 0 (- avail-h h))))))
           (sc-x (max (+ +menu-padding+ +menu-label-inset+ 60)
                      (- w +menu-padding+ +menu-right-inset+ max-short-w))))
      (setf (%menu-tops state) tops
            (%menu-x state) px
            (%menu-y state) py
            (%menu-w state) w
            (%menu-h state) h
            (%menu-shortcut-x state) sc-x))))

;;; ---------------------------------------------------------------------------
;;; Lifecycle & Geometry Inspection
;;; ---------------------------------------------------------------------------

(defun presentation-menu-open-at (state x y object ptype &key label actions
                                        (screen-w 1280) (screen-h 720)
                                        (screen-x 0) (screen-y 0)
                                        on-inspect on-splice on-copy on-stage validate)
  "Open the Presentation Action Menu at screen coordinates (X, Y) for live CLOS OBJECT
of presentation type PTYPE, clamped within the active output rectangle.
A nonempty ACTIONS sequence supplies the complete list of PRESENTATION-MENU-ITEMs.
Its first enabled action is selected. An item's :KEY (keysym modifiers) binds a
local shortcut. Its :ACTION thunk runs after the menu closes and VALIDATE succeeds."
  (let* ((resolved-ptype (presentation-menu-resolve-ptype object ptype))
         (resolved-label (or (and (stringp label) (plusp (length label)) label)
                             (nth-value 1 (present-object object))
                             ""))
         (items (if actions (coerce actions 'simple-vector)
                    (%build-menu-items object resolved-ptype resolved-label))))
    (setf (%menu-object state) object
          (%menu-object-bound-p state) t
          (%menu-ptype state) resolved-ptype
          (%menu-object-label state) resolved-label
          (%menu-items state) items
          (%menu-selected state) -1
          (%menu-on-inspect state) on-inspect
          (%menu-on-splice state) on-splice
          (%menu-on-copy state) on-copy
          (%menu-validate state) validate
          (%menu-on-stage state) on-stage
          (%menu-open-p state) t
          (presentation-menu-dirty-p state) t)
    (when actions
      (setf (%menu-selected state)
            (or (loop for i below (length items) when (%selectable-p state i) return i) -1)))
    (%layout-menu state x y screen-w screen-h screen-x screen-y)
    (jewel-sound :open)
    state))

(defun presentation-menu-close (state)
  "Close the Presentation Action Menu and clear live object references. Returns T if it was open."
  (when (%menu-open-p state)
    (setf (%menu-open-p state) nil
          (presentation-menu-dirty-p state) nil
          (%menu-object state) nil
          (%menu-object-bound-p state) nil
          (%menu-ptype state) nil
          (%menu-object-label state) ""
          (%menu-items state) #()
          (%menu-tops state) #()
          (%menu-selected state) -1
          (%menu-on-inspect state) nil
          (%menu-on-splice state) nil
          (%menu-on-copy state) nil
          (%menu-validate state) nil
          (%menu-on-stage state) nil)
    t))

(defun presentation-menu-bounds (state)
  "Return (VALUES X Y W H) covering the open menu plus drop shadow, or NIL when closed."
  (when (%menu-open-p state)
    (values (%menu-x state) (%menu-y state)
            (+ (%menu-w state) +menu-shadow-right+)
            (+ (%menu-h state) +menu-shadow-bottom+))))

(defun presentation-menu-selected-item (state)
  "Return the currently highlighted PRESENTATION-MENU-ITEM, or NIL."
  (let ((idx (%menu-selected state))
        (items (%menu-items state)))
    (when (and (%menu-open-p state) (<= 0 idx) (< idx (length items)))
      (aref items idx))))

(defun presentation-menu-item-rect (state id)
  "Return (VALUES X Y W H) in screen coordinates for the row identified by ID, or NIL."
  (when (%menu-open-p state)
    (let* ((items (%menu-items state))
           (tops (%menu-tops state))
           (idx (position id items :key #'presentation-menu-item-id :test #'equal)))
      (when idx
        (values (+ (%menu-x state) +menu-padding+)
                (+ (%menu-y state) (aref tops idx))
                (- (%menu-w state) (* 2 +menu-padding+))
                (%row-height (aref items idx)))))))

;;; ---------------------------------------------------------------------------
;;; Input Handling (Mouse + Keyboard)
;;; ---------------------------------------------------------------------------

(defun %point-in-menu-p (state x y)
  (and (<= (%menu-x state) x) (< x (+ (%menu-x state) (%menu-w state)))
       (<= (%menu-y state) y) (< y (+ (%menu-y state) (%menu-h state)))))

(defun %row-at-y (state y)
  (let* ((local (- y (%menu-y state)))
         (items (%menu-items state))
         (tops (%menu-tops state)))
    (dotimes (i (length items) -1)
      (let ((top (aref tops i))
            (rh (%row-height (aref items i))))
        (when (and (<= top local) (< local (+ top rh)))
          (return (if (%selectable-p state i) i -1)))))))

(defun %step-row (state from delta)
  (let* ((items (%menu-items state))
         (count (length items)))
    (when (plusp count)
      (let ((start (if (< from 0)
                       (if (plusp delta) -1 count)
                       from)))
        (loop repeat count
              for idx = (mod (+ start delta) count) then (mod (+ idx delta) count)
              when (%selectable-p state idx)
                return idx)))))

(defun %invoke-menu-item (state item)
  "Close the menu first, then execute ITEM on the targeted presentation object."
  (let ((obj (%menu-object state))
        (ptype (%menu-ptype state))
        (label (%menu-object-label state))
        (on-inspect (%menu-on-inspect state))
        (on-splice (%menu-on-splice state))
        (on-copy (%menu-on-copy state))
        (validate (%menu-validate state))
        (on-stage (%menu-on-stage state))
        (kind (presentation-menu-item-kind item))
        (id (presentation-menu-item-id item))
        (cmd (presentation-menu-item-command item)))
    (presentation-menu-close state)
    (jewel-sound :click)
    (when (and validate (not (funcall validate))) (return-from %invoke-menu-item nil))
    (when (presentation-menu-item-action item)
      (return-from %invoke-menu-item (funcall (presentation-menu-item-action item))))
    (case kind
      (:command
       (when (and cmd (find-command cmd))
         (invoke-command cmd obj)))
      (:universal
       (ecase id
         (:inspect
          (if on-inspect
              (funcall on-inspect obj ptype label)
              (when (find-command 'inspect-anything)
                (invoke-command 'inspect-anything obj))))
         (:splice
          (when on-splice
            (funcall on-splice obj ptype label)))
         (:copy
          (let ((text (presentation-menu-copy-text obj label)))
            (if on-copy
                (funcall on-copy text obj ptype label)
                text)))
         (:pin (generix.shelf:pin-object obj))
         (:stage
          (cond
            (on-stage (funcall on-stage obj ptype label))
            (t
             (let ((fn (%agentic-stage-fn)))
               (when fn (funcall fn obj)))))))))))

(defun presentation-menu-handle-pointer-motion (state x y)
  "Update row highlight under screen coordinates (X, Y). Returns T if dirty."
  (when (%menu-open-p state)
    (let* ((ix (truncate x))
           (iy (truncate y))
           (next (if (%point-in-menu-p state ix iy) (%row-at-y state iy) -1)))
      (unless (= next (%menu-selected state))
        (setf (%menu-selected state) next
              (presentation-menu-dirty-p state) t)
        t))))

(defun presentation-menu-handle-button (state x y button pressed)
  "Handle a pointer button event at (X, Y). Left-click on a row invokes it and closes;
any press outside the menu dismisses it. Returns :CONSUMED, :DISMISSED, or NIL when closed."
  (cond
    ((not (%menu-open-p state)) nil)
    ((not pressed) :consumed)
    (t
     (let ((ix (truncate x))
           (iy (truncate y)))
       (cond
         ((not (%point-in-menu-p state ix iy))
          (presentation-menu-close state)
          :dismissed)
         ((/= button 272)
          :consumed)
         (t
          (let ((row (%row-at-y state iy)))
            (when (%selectable-p state row)
              (setf (%menu-selected state) row)
              (%invoke-menu-item state (aref (%menu-items state) row))))
          :consumed))))))

(defun %bound-item (state keysym mods)
  (let ((key (if (= keysym #xff8d) #xff0d keysym)))
    (loop for item across (%menu-items state) for i from 0
          for binding = (%item-key item)
          when (and binding (= key (first binding)) (= (logand mods #x4d) (second binding))
                    (%selectable-p state i))
            return item)))

(defun presentation-menu-handle-key (state keysym mods)
  "Handle local item shortcuts and keyboard navigation (j/k/Up/Down, Home/End,
Enter/Space, Esc). Return :CONSUMED, :DISMISSED or NIL for unhandled keys."
  (unless (%menu-open-p state) (return-from presentation-menu-handle-key nil))
  (let ((item (%bound-item state keysym mods)))
    (when item
      (%invoke-menu-item state item)
      (return-from presentation-menu-handle-key :consumed)))
  (cond
    ((logtest mods #x4c) nil)
    (t
     (let ((sel (%menu-selected state)))
       (flet ((select (idx)
                (when (and idx (/= idx sel))
                  (setf (%menu-selected state) idx
                        (presentation-menu-dirty-p state) t))))
         (case keysym
           ((#xff52 #x6b) (select (%step-row state sel -1)) :consumed) ;; Up / k
           ((#xff54 #x6a) (select (%step-row state sel 1))  :consumed) ;; Down / j
           (#xff50        (select (%step-row state -1 1))   :consumed) ;; Home
           (#xff57        (select (%step-row state -1 -1))  :consumed) ;; End
           ((#xff0d #xff8d #x20)
            (if (%selectable-p state sel)
                (%invoke-menu-item state (aref (%menu-items state) sel))
                (select (%step-row state -1 1)))
            :consumed)
           (#xff1b
            (presentation-menu-close state)
            :dismissed)
           (t :consumed)))))))

;;; ---------------------------------------------------------------------------
;;; Rendering (Motif/BeOS/Amiga + Chroma Lithograph, Theme-Token Pure)
;;; ---------------------------------------------------------------------------

(defun presentation-menu-render (state canvas theme &key origin-x origin-y (clear (not origin-x)))
  "Render the open Presentation Action Menu onto CANVAS using active THEME tokens
and THEME-PAINT-BEVEL. Returns T when painted, or NIL with 0 B allocation when closed."
  (when (%menu-open-p state)
    (let* ((ox (or origin-x (%menu-x state)))
           (oy (or origin-y (%menu-y state)))
           (x (- (%menu-x state) ox))
           (y (- (%menu-y state) oy))
           (w (%menu-w state))
           (h (%menu-h state))
           (inner (- w (* 2 +menu-padding+)))
           (chrome (theme-chrome-ramp theme))
           (active (theme-active-ramp theme))
           (litho-p (litho-theme-p theme))
           (accent (if litho-p
                       (theme-presentation-accent theme (or (%menu-ptype state) 'presentation-object))
                       (theme-chrome-accent-fg theme)))
           (items (%menu-items state))
           (tops (%menu-tops state))
           (sel (%menu-selected state)))
      (when clear (canvas-clear canvas 0))
      ;; Panel shadow & chrome slab
      (if litho-p
          (progn
            (canvas-fill-hard-shadow canvas x y w h :offset-x 3 :offset-y 3
                                     :rgba (theme-shadow-rgba theme))
            (canvas-fill-rect canvas x y w h (theme-chrome-base theme))
            (canvas-stroke-rect canvas x y w h 2 (theme-hairline theme)))
          (progn
            (jewel-shadow canvas x y w h :offset-x 3 :offset-y 4 :spread 4)
            (theme-paint-bevel canvas x y w h
                               (bevel-ramp-base chrome)
                               (bevel-ramp-hi chrome)
                               (bevel-ramp-lo chrome)
                               :bevel 2)))
      ;; Rows
      (dotimes (i (length items))
        (let* ((item (aref items i))
               (kind (presentation-menu-item-kind item))
               (row-x (+ x +menu-padding+))
               (row-y (+ y (aref tops i))))
          (case kind
            (:header
             (if litho-p
                 (progn
                   (canvas-fill-rect canvas row-x row-y inner +menu-header-height+ (theme-surface-0 theme))
                   (canvas-fill-rect canvas row-x row-y 3 +menu-header-height+ accent)
                   (canvas-fill-rect canvas row-x (+ row-y +menu-header-height+ -1) inner 1 (theme-rule-muted theme)))
                 (progn
                   (theme-paint-bevel canvas row-x row-y inner +menu-header-height+
                                      (bevel-ramp-sel chrome)
                                      (bevel-ramp-hi chrome)
                                      (bevel-ramp-lo chrome)
                                      :bevel 1 :sunken-p t)
                   (canvas-fill-rect canvas (+ row-x 1) (+ row-y 1) 3 (- +menu-header-height+ 2) accent)))
             (let ((hdr-fg (bevel-ramp-fg chrome))
                   (tag-fg (theme-chrome-muted-fg theme)))
               (canvas-draw-text canvas (presentation-menu-item-label item)
                                 (+ row-x +menu-label-inset+) (+ row-y 4)
                                 hdr-fg :font :ui-bold)
               (when (presentation-menu-item-shortcut item)
                 (canvas-draw-text canvas (presentation-menu-item-shortcut item)
                                   (+ x (%menu-shortcut-x state)) (+ row-y 5)
                                   tag-fg :font :ui-small))))
            (:separator
             (if litho-p
                 (canvas-fill-rect canvas (+ row-x 2) (+ row-y 4) (- inner 4) 1 (theme-rule-muted theme))
                 (canvas-draw-groove canvas (+ row-x 2) (+ row-y 3) (- inner 4)
                                     :hi-rgba (bevel-ramp-hi chrome)
                                     :lo-rgba (bevel-ramp-lo chrome))))
            (otherwise
             (let* ((enabled (presentation-menu-item-enabled-p item))
                    (armed (and enabled (= i sel)))
                    (fg (cond (armed (bevel-ramp-fg active))
                              (enabled (bevel-ramp-fg chrome))
                              (litho-p (theme-disabled-fg theme))
                              (t (theme-chrome-muted-fg theme)))))
               (when armed
                 (if litho-p
                     (progn
                       (canvas-fill-rect canvas row-x row-y inner +menu-row-height+ (bevel-ramp-base active))
                       (canvas-fill-rect canvas row-x row-y 3 +menu-row-height+ (theme-signal-accent theme)))
                     (theme-paint-bevel canvas row-x row-y inner +menu-row-height+
                                        (bevel-ramp-base active)
                                        (bevel-ramp-hi active)
                                        (bevel-ramp-lo active)
                                        :bevel 1)))
               (canvas-draw-text canvas (presentation-menu-item-label item)
                                 (+ row-x +menu-label-inset+) (+ row-y 4)
                                 fg :font (if armed :ui-bold :ui))
               (when (presentation-menu-item-shortcut item)
                 (canvas-draw-text canvas (presentation-menu-item-shortcut item)
                                   (+ x (%menu-shortcut-x state)) (+ row-y 5)
                                   (if armed fg (theme-chrome-muted-fg theme))
                                   :font :ui-small))))))))
    (setf (presentation-menu-dirty-p state) nil)
    t))
