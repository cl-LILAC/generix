;;;; Desktop Context Menu: the cascading popup opened by right-clicking the
;;;; Desktop Backdrop (see docs/UI_GLOSSARY.md).
;;;;
;;;; This file holds the menu tree and a popup model with no session knowledge:
;;;; the host passes pointer and key events in output coordinates and paints the
;;;; result with DESKTOP-MENU-RENDER. A closed menu allocates nothing.
;;;;
;;;; It opens with the Jewel Hybrid chrome services, which the menu, Meta-Run,
;;;; the editor and the Super-Workbench share.

;;; ---------------------------------------------------------------------------
;;; 0. Jewel Hybrid chrome services
;;; ---------------------------------------------------------------------------

;;; Machined bevels, drop shadows, icons, interface sounds and the Front Panel's
;;; lambda light come from files that may not be loaded: the canvas and theme of
;;; a build without them, or a headless test. Each service is looked up by name
;;; when it is used. A missing drawing service falls back to a plain rendering
;;; with the same geometry; a missing icon, sound or light does nothing, and
;;; allocates nothing.
;;;
;;; They are defined here because this is the first file in the load order that
;;; draws with them.

(defpackage #:generix.jewel
  (:use #:cl #:generix.canvas)
  (:export
   #:jewel-function
   #:jewel-flat-p
   #:jewel-bevel
   #:jewel-shadow
   #:jewel-reticle
   #:jewel-icon
   #:jewel-icons-available-p
   #:jewel-icon-known-p
   #:*jewel-icon-ids*
   #:jewel-sound
   #:jewel-pulse-lambda))

(in-package #:generix.jewel)

(defvar generix.session:*active-session*)

(defun jewel-function (package name)
  "The function named NAME in PACKAGE, both strings, or NIL when it is not there."
  (let* ((found (find-package package))
         (symbol (and found (find-symbol name found))))
    (and symbol (fboundp symbol) (symbol-function symbol))))

(defun jewel-flat-p ()
  "True when the setting :UI-CHROME-FINISH asks for plain Motif chrome."
  (let ((finish (jewel-function "GENERIX.THEME" "THEME-CHROME-FINISH")))
    (and finish (eq :flat-motif (funcall finish)))))

(defun jewel-active-litho-theme ()
  "Return the active theme when it is a Chroma Lithograph theme, else NIL (0 B)."
  (let ((active-fn (jewel-function "GENERIX.THEME" "ACTIVE-THEME"))
        (litho-fn (jewel-function "GENERIX.THEME" "LITHO-THEME-P")))
    (when (and active-fn litho-fn)
      (let ((th (funcall active-fn)))
        (when (and th (funcall litho-fn th))
          th)))))

(defconstant +hairline+ #x080a0eff "The dark rule around a machined control.")

(defun lighten (rgba percent)
  (flet ((channel (shift) (min 255 (round (* (ldb (byte 8 shift) rgba) (+ 100 percent)) 100))))
    (logior (ash (channel 24) 24) (ash (channel 16) 16) (ash (channel 8) 8) (ldb (byte 8 0) rgba))))

(defun jewel-bevel (canvas x y w h base hi lo
                    &key (bevel 2) sunken-p (hairline-p t) (sheen-p t) accent-top-rgba)
  "Fill a machined control via GENERIX.THEME:THEME-PAINT-BEVEL: a dark hairline, a
bevel of BEVEL pixels inside it, a face with a soft sheen, and a two pixel stripe
of ACCENT-TOP-RGBA along the top of the face when one is given. Keeps inside X, Y,
W, H and allocates nothing. Falls back when CANVAS-FILL-MACHINED-BEVEL is absent."
  (let ((litho (jewel-active-litho-theme)))
    (when litho
      (when (and (plusp w) (plusp h))
        (canvas-fill-rect canvas x y w h base)
        (when (and hairline-p (> w 1) (> h 1))
          (let* ((hl-fn (jewel-function "GENERIX.THEME" "THEME-HAIRLINE"))
                 (border (if hl-fn (funcall hl-fn litho) +hairline+)))
            (canvas-stroke-rect canvas x y w h 1 border)))
        (when accent-top-rgba
          (let* ((inset (if hairline-p 1 0))
                 (aw (- w (* 2 inset)))
                 (ah (- h (* 2 inset))))
            (when (and (plusp aw) (plusp ah))
              (canvas-fill-rect canvas (+ x inset) (+ y inset) aw (min 2 ah) accent-top-rgba)))))
      (return-from jewel-bevel nil)))
  (when (and (plusp w) (plusp h))
    (if (or (jewel-flat-p)
            (jewel-function "GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL"))
        (generix.theme:theme-paint-bevel canvas x y w h base hi lo
                                         :bevel bevel :sunken-p sunken-p
                                         :hairline-p hairline-p :sheen-p sheen-p
                                         :accent-top-rgba accent-top-rgba)
        (progn
          (when hairline-p
            (canvas-stroke-rect canvas x y w h 1 +hairline+)
            (incf x) (incf y) (decf w 2) (decf h 2))
          (let ((b (max 0 (min bevel (floor w 2) (floor h 2)))))
            (canvas-fill-bevel-rect canvas x y w h base hi lo :bevel b :sunken-p sunken-p)
            (incf x b) (incf y b) (decf w (* 2 b)) (decf h (* 2 b))
            (when (and (plusp w) (plusp h))
              (when sheen-p
                ;; One lighter band stands in for the graded sheen.
                (canvas-fill-rect canvas x (if sunken-p (+ y (- h (floor h 3))) y) w (floor h 3)
                                  (lighten base 5)))
              (when accent-top-rgba
                (canvas-fill-rect canvas x y w (min 2 h) accent-top-rgba))))))))

(defun shade-pixels (canvas x y w h offset-x offset-y spread alpha)
  "Darken what lies around the rectangle X, Y, W, H: ALPHA where the rectangle
moved by the offsets covers, a third of it in a skirt of SPREAD pixels beyond."
  (declare (type fixnum x y w h offset-x offset-y spread) (type (unsigned-byte 8) alpha))
  (let* ((sfp (canvas-scale-fp canvas))
         (hi-p (> sfp +canvas-scale-fp-one+))
         (cx0 (if hi-p (canvas-scale-px x sfp) x))
         (cy0 (if hi-p (canvas-scale-px y sfp) y))
         (cx1 (if hi-p (canvas-scale-px (+ x w) sfp) (+ x w)))
         (cy1 (if hi-p (canvas-scale-px (+ y h) sfp) (+ y h)))
         (sx (if hi-p (canvas-scale-px (+ x offset-x) sfp) (+ x offset-x)))
         (sy (if hi-p (canvas-scale-px (+ y offset-y) sfp) (+ y offset-y)))
         (ex (if hi-p (canvas-scale-px (+ x offset-x w) sfp) (+ sx w)))
         (ey (if hi-p (canvas-scale-px (+ y offset-y h) sfp) (+ sy h)))
         (pspread (if hi-p (canvas-scale-px spread sfp) spread))
         (sap (canvas-sap canvas)) (stride (canvas-pixel-width canvas))
         (skirt (round alpha 3)))
    (declare (type (unsigned-byte 32) sfp)
             (type fixnum cx0 cy0 cx1 cy1 sx sy ex ey pspread stride skirt))
    (multiple-value-bind (left top right bottom)
        (if hi-p
            (generix.canvas::%physical-clip-bounds canvas)
            (generix.canvas::%clip-bounds canvas))
      (declare (type fixnum left top right bottom))
      (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
        (when (and dl generix.canvas::*gpu-ui-drop-shadow-hook*)
          (let ((bx0 (max left (- sx pspread)))
                (by0 (max top (- sy pspread)))
                (bx1 (min right (+ ex pspread)))
                (by1 (min bottom (+ ey pspread))))
            (when (and (< bx0 bx1) (< by0 by1))
              (funcall (the function generix.canvas::*gpu-ui-drop-shadow-hook*)
                       dl (- sx pspread) (- sy pspread)
                       (+ (- ex sx) (* 2 pspread)) (+ (- ey sy) (* 2 pspread))
                       cx0 cy0 cx1 cy1 bx0 by0 bx1 by1 pspread alpha skirt)))
          (return-from shade-pixels nil)))
      (loop for py fixnum from (max top (- sy pspread)) below (min bottom (+ ey pspread)) do
        (loop for px fixnum from (max left (- sx pspread)) below (min right (+ ex pspread))
              unless (and (<= cx0 px) (< px cx1) (<= cy0 py) (< py cy1))
                do (let* ((index (* 4 (+ (* py stride) px)))
                          (pixel (sb-sys:sap-ref-32 sap index))
                          (shade (if (and (<= sx px) (< px ex) (<= sy py) (< py ey)) alpha skirt))
                          (keep (- 255 shade)))
                     (declare (type fixnum index shade keep) (type (unsigned-byte 32) pixel))
                     ;; Black over a premultiplied pixel: every channel is scaled down,
                     ;; and the shade is added to the alpha.
                     (flet ((scaled (shift) (truncate (+ (* (ldb (byte 8 shift) pixel) keep) 127) 255)))
                       (setf (sb-sys:sap-ref-32 sap index)
                             (logior (ash (+ shade (scaled 24)) 24) (ash (scaled 16) 16)
                                     (ash (scaled 8) 8) (scaled 0))))))))))

(defun jewel-shadow (canvas x y w h &key (offset-x 3) (offset-y 4) (spread 4) (alpha 110))
  "Cast the two layer drop shadow of the rectangle X, Y, W, H on what is already
painted around it. Paint the shadow first and the control over it."
  (unless (jewel-flat-p)
    (let ((litho (jewel-active-litho-theme)))
      (cond
        (litho
         (when (and (plusp w) (plusp h))
           (let* ((rgba-fn (jewel-function "GENERIX.THEME" "THEME-SHADOW-RGBA"))
                  (rgba (if rgba-fn (funcall rgba-fn litho) #x161614FF))
                  (hard (jewel-function "GENERIX.CANVAS" "CANVAS-FILL-HARD-SHADOW")))
             (if hard
                 (funcall hard canvas x y w h :offset-x offset-x :offset-y offset-y :rgba rgba)
                 (progn
                   (when (plusp offset-x)
                     (canvas-fill-rect canvas (+ x w) (+ y offset-y) offset-x h rgba))
                   (when (plusp offset-y)
                     (canvas-fill-rect canvas (+ x offset-x) (+ y h) w offset-y rgba)))))))
        (t
         (let ((shadow (jewel-function "GENERIX.CANVAS" "CANVAS-FILL-DROP-SHADOW")))
           (cond (shadow (funcall shadow canvas x y w h :offset-x offset-x :offset-y offset-y
                                  :spread spread :alpha alpha))
                 ((and (plusp w) (plusp h) (plusp alpha))
                  (shade-pixels canvas x y w h offset-x offset-y (max 0 spread) alpha)))))))))

(defun jewel-reticle (canvas x y w h rgba &key (arm 6) (thickness 2))
  "Mark the four corners of the rectangle with brackets: the focus reticle.
In Chroma Lithograph themes, draws a clean 2px rectangular outline instead of corner brackets."
  (when (jewel-active-litho-theme)
    (when (and (plusp w) (plusp h))
      (let ((stroke (min (max 1 thickness) (floor w 2) (floor h 2))))
        (when (plusp stroke)
          (canvas-stroke-rect canvas x y w h stroke rgba))))
    (return-from jewel-reticle nil))
  (unless (jewel-flat-p)
    (let ((reticle (jewel-function "GENERIX.CANVAS" "CANVAS-DRAW-CORNER-RETICLE")))
      (cond (reticle (funcall reticle canvas x y w h rgba :arm arm :thickness thickness))
            ((and (plusp w) (plusp h) (plusp arm) (plusp thickness))
             (let ((aw (min arm w)) (ah (min arm h)) (tw (min thickness w)) (th (min thickness h)))
               (dotimes (bottom 2)
                 (dotimes (right 2)
                   (canvas-fill-rect canvas (if (zerop right) x (+ x (- w aw)))
                                     (if (zerop bottom) y (+ y (- h th))) aw th rgba)
                   (canvas-fill-rect canvas (if (zerop right) x (+ x (- w tw)))
                                     (if (zerop bottom) y (+ y (- h ah))) tw ah rgba)))))))))

(defparameter *jewel-icon-ids*
  '(:lambda :sun :workbench :files :side2 :fleet :displays :notes :settings :lock
    :listener :presentation-listener :inspector :object-inspector
    :docs-examiner :document-examiner :lisp-editor :bar-customizer
    :meta-run :command-palette :run-launcher :process-inspector :activity-monitor
    :ai-quota :nyxt-bridge :firefox-bridge :browser-desk :gbc-studio :image-viewer
    :screenshot-studio :chroma-visual :chroma-visual-studio :calendar :solitaire :mahjong :garden
    :hardware-rack :lispcalc :lispamp :irc :agent-bus
    :llm-chat :llm-studio :diffusion-studio :darkroom :model-lab
    :epoch :service-manager :services :passwords
    :layout :workspaces :theme :reload :quit
    :terminal :lisp-shell :file-browser :display-arranger :switchyard-desk)
  "The names of the bundled icons. Push the name of an icon you add.")

(defun jewel-icon-known-p (id)
  "True when ID names a bundled icon."
  (and (member id *jewel-icon-ids*) t))

(defun jewel-icons-available-p ()
  "True when icons can be drawn in this image."
  (and (jewel-function "GENERIX.ICONS" "CANVAS-DRAW-ICON") t))

(defun jewel-icon (canvas id x y &key (size 16) (alpha 255))
  "Draw the icon named ID with its corner at X, Y. Returns true when icons can be
drawn and ID is not NIL, so a caller knows whether to leave room for it."
  (let ((draw (and id (jewel-function "GENERIX.ICONS" "CANVAS-DRAW-ICON"))))
    (when draw
      (funcall draw canvas id x y :size size :alpha alpha)
      t)))

(defun jewel-sound (kind)
  "Play the interface sound KIND, such as :OPEN, :CLICK or :EVAL. Returns true
when it was played. A sound that fails never disturbs what it accompanies."
  (let ((play (jewel-function "GENERIX.SOUND" "PLAY-UI-SOUND")))
    (when play
      (handler-case (progn (funcall play kind) t)
        (error () nil)))))

(defun jewel-pulse-lambda (&optional (kind :eval))
  "Pulse the lambda light of the active session's Front Panel. Returns true when
there was a panel to pulse."
  (let* ((pulse (jewel-function "GENERIX.FRONT-PANEL" "FRONT-PANEL-PULSE-LAMBDA-LED"))
         (session (and pulse (boundp 'generix.session:*active-session*)
                       generix.session:*active-session*))
         (panel (and session (fboundp 'generix.session:session-front-panel)
                     (funcall 'generix.session:session-front-panel session))))
    (when panel
      (handler-case (progn (funcall pulse panel kind) t)
        (error () nil)))))

;;; ---------------------------------------------------------------------------
;;; The Desktop Context Menu
;;; ---------------------------------------------------------------------------

(defpackage #:generix.desktop-menu
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme #:generix.jewel)
  (:export
   ;; The live menu tree
   #:*desktop-menu*
   #:*desktop-menu-stock-icons*
   #:desktop-menu-item
   #:make-desktop-menu-item
   #:desktop-menu-item-id
   #:desktop-menu-item-label
   #:desktop-menu-item-icon
   #:desktop-menu-item-shortcut
   #:desktop-menu-item-kind
   #:desktop-menu-item-command
   #:desktop-menu-item-argument
   #:desktop-menu-item-action
   #:desktop-menu-item-children
   #:desktop-menu-item-checked
   #:desktop-menu-item-enabled
   #:define-desktop-menu-item
   #:ensure-desktop-menu-item
   #:remove-desktop-menu-item
   #:find-desktop-menu-item
   #:desktop-menu-reset-defaults
   #:desktop-menu-workspace-items
   #:desktop-menu-theme-items
   #:desktop-menu-item-invoke
   ;; The popup
   #:desktop-menu-state
   #:make-desktop-menu-state
   #:desktop-menu-open-at
   #:desktop-menu-close
   #:desktop-menu-open-p
   #:desktop-menu-dirty-p
   #:desktop-menu-bounds
   #:desktop-menu-depth
   #:desktop-menu-panel-rect
   #:desktop-menu-item-rect
   #:desktop-menu-selected-item
   #:desktop-menu-handle-pointer-motion
   #:desktop-menu-handle-button
   #:desktop-menu-handle-key
   #:desktop-menu-render))

(in-package #:generix.desktop-menu)

;;; ---------------------------------------------------------------------------
;;; 1. The menu tree
;;; ---------------------------------------------------------------------------

(defclass desktop-menu-item ()
  ((id :initarg :id :initform nil :reader desktop-menu-item-id)
   (label :initarg :label :initform "" :accessor desktop-menu-item-label)
   (icon :initarg :icon :initform nil :accessor desktop-menu-item-icon
         :documentation "The name of a 16 pixel icon drawn before the label, or NIL.")
   (shortcut :initarg :shortcut :initform nil :accessor desktop-menu-item-shortcut
             :documentation "Key chord shown beside the label, or NIL.")
   (kind :initarg :kind :initform :action :accessor desktop-menu-item-kind
         :documentation ":ACTION, :SUBMENU or :SEPARATOR.")
   (command :initarg :command :initform nil :accessor desktop-menu-item-command
            :documentation "A command name: a symbol, a string matched against command
names, or a list of those of which the first registered one is used.")
   (argument :initarg :argument :initform nil :accessor desktop-menu-item-argument)
   (action :initarg :action :initform nil :accessor desktop-menu-item-action
           :documentation "A function of the engine. It takes precedence over COMMAND.")
   (children :initarg :children :initform nil :accessor desktop-menu-item-children
             :documentation "A list of items, or a function of the engine that returns one.")
   (checked :initarg :checked :initform nil :accessor desktop-menu-item-checked
            :documentation "True, or a function of the engine, to show the item as chosen.")
   (enabled :initarg :enabled :initform t :accessor desktop-menu-item-enabled
            :documentation "False, or a function of the engine, to grey the item out."))
  (:documentation "One entry of the Desktop Context Menu."))

(defmethod print-object ((item desktop-menu-item) stream)
  (print-unreadable-object (item stream :type t)
    (format stream "~S ~S" (desktop-menu-item-id item) (desktop-menu-item-label item))))

(defparameter *desktop-menu-stock-icons*
  '((:meta-run          . :meta-run)
    (:command-palette   . :meta-run)
    (:run-launcher      . :meta-run)
    (:workbench         . :workbench)
    (:terminal          . :terminal)
    (:lisp-shell        . :lisp-shell)
    (:file-browser      . :files)
    (:files             . :files)
    (:side2             . :side2)
    (:calendar          . :calendar)
    (:solitaire         . :solitaire)
    (:mahjong           . :mahjong)
    (:garden            . :garden)
    (:screensaver       . :sun)
    (:weather           . :sun)
    (:relay             . :relay)
    (:handbook          . :docs-examiner)
    (:folio             . :docs-examiner)
    (:irc               . :irc)
    (:diffusion-studio  . :diffusion-studio)
    (:browser-desk      . :nyxt-bridge)
    (:nyxt-bridge       . :nyxt-bridge)
    (:firefox-bridge    . :nyxt-bridge)
    (:lispcalc          . :lispcalc)
    (:lispamp           . :lispamp)
    (:hardware-rack     . :hardware-rack)
    (:microbench        . :hardware-rack)
    (:process-inspector . :process-inspector)
    (:display-arranger  . :displays)
    (:displays          . :displays)
    (:settings          . :settings)
    (:layout            . :layout)
    (:workspaces        . :workspaces)
    (:theme             . :theme)
    (:reload            . :reload)
    (:quit              . :quit)
    (:lock              . :lock)
    (:gbc-studio        . :gbc-studio)
    (:screenshot-studio . :screenshot-studio)
    (:image-viewer      . :image-viewer)
    (:switchyard-desk   . :fleet)
    (:fleet             . :fleet)
    (:ai-quota          . :ai-quota)
    (:bar-customizer    . :bar-customizer)
    (:listener          . :listener)
    (:inspector         . :inspector)
    (:docs-examiner     . :docs-examiner)
    (:lisp-editor       . :lisp-editor)
    (:chroma-visual     . :chroma-visual)
    (:agent-bus         . :agent-bus)
    (:llm-chat          . :llm-chat)
    (:llm-studio        . :llm-chat)
    (:diffusion-studio  . :diffusion-studio)
    (:darkroom          . :diffusion-studio)
    (:model-lab         . :model-lab)
    (:epoch             . :epoch)
    (:service-manager   . :service-manager)
    (:services          . :service-manager)
    (:passwords         . :passwords)
    (:notes             . :notes))
  "Item names and the icons they carry when they are made without :ICON.")

(defun stock-icon (id)
  (cdr (assoc id *desktop-menu-stock-icons* :test #'equal)))

(defun make-desktop-menu-item (&rest initargs &key id children kind (icon nil icon-p)
                               &allow-other-keys)
  "Make an item. An item with :CHILDREN is a submenu unless :KIND says otherwise.
An item made without :ICON takes the icon *DESKTOP-MENU-STOCK-ICONS* gives its
name; pass :ICON NIL for none."
  (declare (ignore icon))
  (apply #'make-instance 'desktop-menu-item
         :kind (or kind (if children :submenu :action))
         (if icon-p initargs (list* :icon (stock-icon id) initargs))))

(defmethod update-instance-for-redefined-class :after
    ((item desktop-menu-item) added discarded plist &key)
  (declare (ignore discarded plist))
  ;; A menu built before a live reload gained its icon slot just now.
  (when (member 'icon added)
    (setf (desktop-menu-item-icon item) (stock-icon (desktop-menu-item-id item)))))

(defvar *desktop-menu* nil
  "The Desktop Context Menu: a list of DESKTOP-MENU-ITEMs. Edit it at any time with
DEFINE-DESKTOP-MENU-ITEM and REMOVE-DESKTOP-MENU-ITEM, or SETF it; the next time the
menu opens it shows the new tree.")

(defun static-children (item)
  (let ((children (desktop-menu-item-children item)))
    (and (listp children) children)))

(defun find-desktop-menu-item (id &optional (menu *desktop-menu*))
  "Return the item named ID and the item that holds it (NIL at the top level).
Items made by a function when a submenu opens are not searched."
  (labels ((walk (items parent)
             (dolist (item items)
               (when (equal id (desktop-menu-item-id item))
                 (return-from find-desktop-menu-item (values item parent)))
               (walk (static-children item) item))))
    (walk menu nil)
    (values nil nil)))

(defun sibling-list (parent)
  (cond ((null parent) *desktop-menu*)
        ((listp (desktop-menu-item-children parent)) (desktop-menu-item-children parent))
        (t (error "The children of ~S are made by a function. Place items in a submenu ~
                   that holds a list." parent))))

(defun (setf sibling-list) (items parent)
  (if parent
      (setf (desktop-menu-item-children parent) items)
      (setf *desktop-menu* items)))

(defun place-item (item parent before after)
  (let* ((items (remove item (sibling-list parent)))
         (anchor (or before after))
         (index (and anchor (position anchor items :key #'desktop-menu-item-id :test #'equal))))
    (when (and anchor (null index))
      (error "No desktop menu item ~S beside which to place ~S" anchor item))
    (setf (sibling-list parent)
          (cond ((null index) (append items (list item)))
                (before (append (subseq items 0 index) (list item) (subseq items index)))
                (t (append (subseq items 0 (1+ index)) (list item) (subseq items (1+ index))))))))

(defun ensure-desktop-menu-item (id &rest options &key (parent nil parent-p) before after
                                 &allow-other-keys)
  "Add the item ID to the menu, or change it where it stands. The other OPTIONS are
the initargs of DESKTOP-MENU-ITEM; an item that exists keeps what they leave out.
:PARENT names the submenu to hold the item, :BEFORE or :AFTER a sibling to stand
beside. A new item goes last. Returns the item."
  (let ((initargs (loop for (key value) on options by #'cddr
                        unless (member key '(:parent :before :after))
                          append (list key value))))
    (multiple-value-bind (item holder) (find-desktop-menu-item id)
      (let ((target (cond (parent-p
                           (and parent
                                (or (find-desktop-menu-item parent)
                                    (error "No desktop menu item ~S to hold ~S" parent id))))
                          (t holder))))
        (when (and target (not (eq item target)) (null (desktop-menu-item-children target)))
          (setf (desktop-menu-item-kind target) :submenu))
        (cond (item
               (apply #'reinitialize-instance item initargs)
               (when (and (getf initargs :children) (not (getf initargs :kind)))
                 (setf (desktop-menu-item-kind item) :submenu))
               (when (or before after (not (eq target holder)))
                 (setf (sibling-list holder) (remove item (sibling-list holder)))
                 (place-item item target before after)))
              (t
               (setf item (apply #'make-desktop-menu-item :id id initargs))
               (place-item item target before after)))
        item))))

(defmacro define-desktop-menu-item (id &rest options)
  "Add or change the Desktop Context Menu item named ID, which is not evaluated.

  (define-desktop-menu-item :files :label \"Files\" :command \"OPEN-FILE-BROWSER\"
                                    :after :terminal)

See ENSURE-DESKTOP-MENU-ITEM for OPTIONS."
  `(ensure-desktop-menu-item ',id ,@options))

(defun remove-desktop-menu-item (id)
  "Take the item named ID out of the menu. Returns the item, or NIL if there is none."
  (multiple-value-bind (item holder) (find-desktop-menu-item id)
    (when item
      (setf (sibling-list holder) (remove item (sibling-list holder)))
      item)))

;;; Commands are looked up by name when an item runs, so this file needs neither
;;; the session nor the applications to be loaded first.

(defun resolve-command (designator)
  (typecase designator
    (null nil)
    (cons (some #'resolve-command designator))
    (string (loop for command in (list-commands)
                  when (string-equal designator (symbol-name (command-name command)))
                    return (command-name command)))
    (symbol (if (find-command designator) designator (resolve-command (symbol-name designator))))))

(defun desktop-menu-item-invoke (item engine)
  "Run ITEM: call its action with ENGINE, or invoke its command with its argument.
Returns true when there was something to run."
  (let ((action (desktop-menu-item-action item)))
    (cond (action (jewel-sound :click) (funcall action engine) t)
          (t (let ((command (resolve-command (desktop-menu-item-command item))))
               (when command
                 (jewel-sound :click)
                 (invoke-command command (desktop-menu-item-argument item))
                 t))))))

(defun pretty-name (keyword)
  (string-capitalize (substitute #\Space #\- (string keyword))))

(defun desktop-menu-workspace-items (engine)
  "The Workspaces submenu: every Activity of ENGINE, then Rename and Next."
  (let* ((keys (and engine (generix.tier1:engine-activities engine)))
         (active (and engine (generix.tier1:engine-active-activity engine)))
         (next (and keys (or (second (member active keys)) (first keys)))))
    (append
     (loop for key in keys for number from 1
           collect (make-desktop-menu-item
                    :id (list :workspace key) :label (pretty-name key)
                    :shortcut (and (<= number 4) (format nil "Super+~D" number))
                    :command "SWITCH-ACTIVITY" :argument key :checked (eq key active)))
     (and keys (list (make-desktop-menu-item :id :workspace-separator :kind :separator)))
     (list (make-desktop-menu-item :id :workspace-rename :label "Rename Current..."
                                   :command "RENAME-CURRENT-ACTIVITY" :enabled (and keys t))
           (make-desktop-menu-item :id :workspace-next :label "Next Workspace"
                                   :command "SWITCH-ACTIVITY" :argument next
                                   :enabled (and next (not (eq next active))))))))

(defun desktop-menu-theme-items (engine)
  "The Theme submenu: every registered theme, with the active one marked."
  (declare (ignore engine))
  (loop with active = (active-theme)
        for theme in (list-themes)
        collect (make-desktop-menu-item
                 :id (list :theme (theme-name theme)) :label (pretty-name (theme-name theme))
                 :command "SWITCH-THEME" :argument (theme-name theme) :checked (eq theme active))))

(defun layout-checked-p (mode)
  (lambda (engine) (and engine (eq mode (generix.tier1:engine-focused-layout-mode engine)))))

(defun default-desktop-menu ()
  (flet ((item (id label &rest initargs)
           (apply #'make-desktop-menu-item :id id :label label initargs)))
    (list
     (item :meta-run "Meta-Run..." :shortcut "Super+Space"
           :command '("OPEN-META-RUN" "OPEN-LAUNCHER"))
     (item :workbench "Generix Super-Workbench" :shortcut "Super+e"
           :command '("TOGGLE-SUPER-WORKBENCH" "OPEN-WORKBENCH"))
     (item :terminal "Terminal" :shortcut "Super+Return" :command "SPAWN-TERMINAL")
     (item :applications "Applications"
           :children (list (item :file-browser "File Browser" :command "OPEN-FILE-BROWSER")
                           (item :calendar "Calendar & Agenda" :command "OPEN-CALENDAR")
                           (item :weather "Weather" :command "OPEN-WEATHER")
                           (item :relay "Generix Relay" :command "OPEN-RELAY")
                           (item :handbook "Handbook" :command "OPEN-HANDBOOK")
                           (item :folio "Folio" :command "OPEN-SMALLWEB")
                           (item :irc "IRC" :command "OPEN-IRC")
                           (item :model-lab "Model Lab" :command "OPEN-MODEL-LAB")
                           (item :llm-chat "LLM Studio" :command "OPEN-LLM-CHAT")
                           (item :diffusion-studio "Diffusion Studio" :command "OPEN-DIFFUSION-STUDIO")
                           (item :side2 "Side2 Mission Control" :shortcut "Super+A"
                                 :command "OPEN-SIDE2-MISSION-CONTROL")
                           (item :browser-desk "Browser Desk" :command "OPEN-NYXT-BRIDGE")
                           (item :display-arranger "Display Arranger"
                                 :command "OPEN-DISPLAY-ARRANGER")
                           (item :screensaver "Screensaver" :command "OPEN-SCREENSAVER")
                           (item :solitaire "Solitaire" :command "OPEN-SOLITAIRE")
                           (item :mahjong "Mahjong Solitaire" :command "OPEN-MAHJONG")
                           (item :garden "The Garden" :command "OPEN-GARDEN")
                           (item :lispcalc "LispCalc" :command "OPEN-LISPCALC")
                           (item :lispamp "LispAmp" :command "OPEN-LISPAMP")
                           (item :hardware-rack "Hardware Rack" :command "OPEN-HARDWARE-RACK")
                           (item :microbench "MicroBench" :command "OPEN-MICROBENCH")
                           (item :epoch "Generix Epoch" :command "OPEN-EPOCH")
                           (item :service-manager "Service Manager"
                                 :command "OPEN-SERVICE-MANAGER")
                           (item :passwords "Passwords"
                                 :command "OPEN-PASSWORDS")
                           (item :process-inspector "Process Inspector"
                                 :command "OPEN-PROCESS-INSPECTOR")
                           (item :settings "Settings Studio" :shortcut "Super+,"
                                 :command "OPEN-SETTINGS")))
     (item :layout "Layout"
           :children (list (item :layout-bsp "BSP" :shortcut "Super+B"
                                 :command "SWITCH-LAYOUT-MODE" :argument :bsp
                                 :checked (layout-checked-p :bsp))
                           (item :layout-tabbed "Tabbed" :shortcut "Super+M"
                                 :command "SWITCH-LAYOUT-MODE" :argument :tabbed
                                 :checked (layout-checked-p :tabbed))
                           (item :layout-floating "Floating" :shortcut "Super+Shift+F"
                                 :command "SWITCH-LAYOUT-MODE" :argument :floating
                                 :checked (layout-checked-p :floating))))
     (item :workspaces "Workspaces" :kind :submenu :children 'desktop-menu-workspace-items)
     (item :theme "Theme" :kind :submenu :children 'desktop-menu-theme-items)
     (item :separator "" :kind :separator)
     (item :reload "Hot-Reload Generix" :shortcut "Super+Shift+R" :command "RELOAD-GENERIX")
     (item :quit "Quit Generix..." :shortcut "Super+Escape" :command "QUIT-SESSION"))))

(defun desktop-menu-reset-defaults ()
  "Replace *DESKTOP-MENU* with the stock menu and return it."
  (setf *desktop-menu* (default-desktop-menu)))

(let ((legacy (find-desktop-menu-item :agent-desk)))
  (when (and legacy (equal (desktop-menu-item-command legacy) "OPEN-AGENTIC-DESK"))
    (remove-desktop-menu-item :agent-desk)))
(let ((workbench (find-desktop-menu-item :workbench)))
  (when (and workbench (equal (desktop-menu-item-shortcut workbench) "Super+`")
             (equal (desktop-menu-item-command workbench) '("TOGGLE-SUPER-WORKBENCH" "OPEN-WORKBENCH")))
    (setf (desktop-menu-item-shortcut workbench) "Super+e")))
(unless *desktop-menu* (desktop-menu-reset-defaults))

;;; ---------------------------------------------------------------------------
;;; 2. The popup model
;;; ---------------------------------------------------------------------------

(defconstant +row-height+ 24)
(defconstant +separator-height+ 8)
(defconstant +padding+ 3 "Pixels between a panel's edge and its rows.")
(defconstant +label-inset+ 22 "Room for the check mark or the icon before a label.")
(defconstant +shortcut-gap+ 24)
(defconstant +arrow-gutter+ 18)
(defconstant +minimum-width+ 150)
(defconstant +overlap+ 3 "How far a submenu panel overlaps the panel that opened it.")
;; A panel's drop shadow falls to its right and below it. The room it takes is
;; part of the panel's rectangle and of the menu's bounds, so that the host's
;; canvas holds it, but not of the panel's face: a press on a shadow is a press
;; off the menu.
(defconstant +shadow-offset-x+ 3)
(defconstant +shadow-offset-y+ 4)
(defconstant +shadow-spread+ 4)
(defconstant +shadow-right+ (+ +shadow-offset-x+ +shadow-spread+))
(defconstant +shadow-bottom+ (+ +shadow-offset-y+ +shadow-spread+))
(defconstant +icon-size+ 16)

(defconstant +flag-enabled+ 1)
(defconstant +flag-checked+ 2)
(defconstant +flag-submenu+ 4)
(defconstant +flag-separator+ 8)

(defstruct (panel (:constructor %make-panel))
  (items #() :type simple-vector)
  (flags #() :type simple-vector)
  (tops #() :type simple-vector)        ; row offsets below the panel's top edge
  ;; The face of the panel. Its shadow lies outside this rectangle.
  (x 0 :type fixnum) (y 0 :type fixnum) (w 0 :type fixnum) (h 0 :type fixnum)
  (selected -1 :type fixnum)
  (shortcut-x 0 :type fixnum))

(defclass desktop-menu-state ()
  ((open :initform nil :accessor state-open)
   (panels :initform nil :accessor state-panels
           :documentation "The open panels, the root first and the deepest submenu last.")
   (engine :initform nil :accessor state-engine)
   (left :initform 0 :accessor state-left) (top :initform 0 :accessor state-top)
   (right :initform 0 :accessor state-right) (bottom :initform 0 :accessor state-bottom)
   (dirty :initform nil :accessor desktop-menu-dirty-p
          :documentation "True when the menu has changed since it was last rendered."))
  (:documentation "One Desktop Context Menu popup: closed, or a cascade of open panels."))

(defun make-desktop-menu-state ()
  (make-instance 'desktop-menu-state))

(defun desktop-menu-open-p (state)
  (state-open state))

(defun desktop-menu-depth (state)
  "The number of open panels: 0 when closed, 1 for the root alone."
  (length (state-panels state)))

(defun truth (designator engine)
  (if (or (functionp designator) (and designator (symbolp designator) (not (eq designator t))
                                      (fboundp designator)))
      (funcall designator engine)
      designator))

(defun item-flags (item engine)
  (let ((kind (desktop-menu-item-kind item)))
    (logior (if (and (not (eq kind :separator)) (truth (desktop-menu-item-enabled item) engine)
                     (or (eq kind :submenu) (desktop-menu-item-action item)
                         (resolve-command (desktop-menu-item-command item))))
                +flag-enabled+ 0)
            (if (truth (desktop-menu-item-checked item) engine) +flag-checked+ 0)
            (if (eq kind :submenu) +flag-submenu+ 0)
            (if (eq kind :separator) +flag-separator+ 0))))

(defun build-panel (source engine)
  "Lay out one panel for the items of SOURCE, a list or a function of ENGINE."
  (let* ((listed (if (listp source) source (funcall source engine)))
         (items (coerce (or (remove nil listed)
                            (list (make-desktop-menu-item :label "(empty)" :enabled nil)))
                        'simple-vector))
         (count (length items))
         (flags (make-array count)) (tops (make-array count))
         (label-width 0) (shortcut-width 0) (y +padding+))
    (dotimes (i count)
      (let* ((item (aref items i)) (flag (item-flags item engine))
             (shortcut (desktop-menu-item-shortcut item)))
        (setf (aref flags i) flag (aref tops i) y)
        (cond ((logtest flag +flag-separator+) (incf y +separator-height+))
              (t (incf y +row-height+)
                 (setf label-width (max label-width
                                        (measure-text (desktop-menu-item-label item) :font :ui)))
                 (when shortcut
                   (setf shortcut-width (max shortcut-width
                                             (measure-text shortcut :font :ui-small))))))))
    (let ((shortcut-x (+ +padding+ +label-inset+ label-width +shortcut-gap+)))
      (%make-panel :items items :flags flags :tops tops :shortcut-x shortcut-x
                   :w (max +minimum-width+
                           (+ shortcut-x shortcut-width +arrow-gutter+ +padding+
                              (if (plusp shortcut-width) 0 (- +shortcut-gap+))))
                   :h (+ y +padding+)))))

(defun row-height (panel index)
  (if (logtest (aref (panel-flags panel) index) +flag-separator+) +separator-height+ +row-height+))

(defun clamp (value low high)
  (max low (min value high)))

(defun clamp-panel-to-screen (state panel x y)
  "Position PANEL at (X, Y), clamped so both its face and drop shadow stay inside STATE's screen bounds."
  (let ((w (+ (panel-w panel) +shadow-right+))
        (h (+ (panel-h panel) +shadow-bottom+)))
    (setf (panel-x panel) (clamp x (state-left state) (max (state-left state) (- (state-right state) w)))
          (panel-y panel) (clamp y (state-top state) (max (state-top state) (- (state-bottom state) h))))))

(defun place-root (state panel x y)
  "Put the panel's corner at the pointer, on the far side of it near an edge."
  (let* ((w (+ (panel-w panel) +shadow-right+))
         (h (+ (panel-h panel) +shadow-bottom+))
         (px (if (> (+ x w) (state-right state)) (- x w) x))
         (py (if (> (+ y h) (state-bottom state)) (- y h) y)))
    (clamp-panel-to-screen state panel px py)))

(defun place-submenu (state panel parent row)
  "Cascade to the right of the parent's row, or to its left and upwards near an edge."
  (let* ((w (+ (panel-w panel) +shadow-right+))
         (h (+ (panel-h panel) +shadow-bottom+))
         (row-y (+ (panel-y parent) (aref (panel-tops parent) row)))
         (x (- (+ (panel-x parent) (panel-w parent)) +overlap+))
         (y (- row-y +padding+)))
    (when (> (+ x w) (state-right state))
      (setf x (+ (- (panel-x parent) (panel-w panel)) +overlap+)))
    (when (> (+ y h) (state-bottom state))
      (setf y (- (+ row-y +row-height+ +padding+) (panel-h panel))))
    (clamp-panel-to-screen state panel x y)))

(defun desktop-menu-close (state)
  "Close the menu. Returns true if it was open."
  (when (state-open state)
    (setf (state-open state) nil (state-panels state) nil (state-engine state) nil
          (desktop-menu-dirty-p state) t)
    t))

(defun desktop-menu-open-at (state x y screen-w screen-h
                             &key engine (screen-x 0) (screen-y 0) (menu *desktop-menu*))
  "Open the menu with its corner at the point X, Y, kept inside the output whose
size is SCREEN-W by SCREEN-H and whose origin is SCREEN-X, SCREEN-Y. ENGINE fills
the Workspaces submenu and is passed to item actions. Returns STATE."
  (desktop-menu-close state)
  (setf (state-left state) (floor screen-x) (state-top state) (floor screen-y)
        (state-right state) (+ (floor screen-x) (floor screen-w))
        (state-bottom state) (+ (floor screen-y) (floor screen-h))
        (state-engine state) engine)
  (let ((panel (build-panel menu engine)))
    (place-root state panel (floor x) (floor y))
    (setf (state-panels state) (list panel) (state-open state) t
          (desktop-menu-dirty-p state) t))
  (jewel-sound :open)
  state)

(defun desktop-menu-bounds (state)
  "The rectangle around every open panel and its shadow as X, Y, width and
height, or NIL when closed."
  (when (state-open state)
    (let ((x0 most-positive-fixnum) (y0 most-positive-fixnum) (x1 0) (y1 0))
      (declare (type fixnum x0 y0 x1 y1))
      (dolist (panel (state-panels state))
        (setf x0 (min x0 (panel-x panel)) y0 (min y0 (panel-y panel))
              x1 (max x1 (+ (panel-x panel) (panel-w panel) +shadow-right+))
              y1 (max y1 (+ (panel-y panel) (panel-h panel) +shadow-bottom+))))
      (values x0 y0 (- x1 x0) (- y1 y0)))))

(defun desktop-menu-panel-rect (state depth)
  "The rectangle of the open panel at DEPTH (0 is the root) with its shadow, or NIL."
  (let ((panel (nth depth (state-panels state))))
    (when panel
      (values (panel-x panel) (panel-y panel)
              (+ (panel-w panel) +shadow-right+) (+ (panel-h panel) +shadow-bottom+)))))

(defun desktop-menu-item-rect (state id)
  "The rectangle of the visible row whose item is named ID, and the depth of its panel."
  (loop for panel in (state-panels state) for depth from 0
        do (let ((index (position id (panel-items panel) :key #'desktop-menu-item-id :test #'equal)))
             (when index
               (return (values (+ (panel-x panel) +padding+)
                               (+ (panel-y panel) (aref (panel-tops panel) index))
                               (- (panel-w panel) (* 2 +padding+)) (row-height panel index)
                               depth))))))

(defun desktop-menu-selected-item (state)
  "The highlighted item of the deepest panel that has one."
  (let ((found nil))
    (dolist (panel (state-panels state) found)
      (when (>= (panel-selected panel) 0)
        (setf found (aref (panel-items panel) (panel-selected panel)))))))

(defun selectable-p (panel index)
  (and (<= 0 index) (< index (length (panel-items panel)))
       (logtest (aref (panel-flags panel) index) +flag-enabled+)))

(defun submenu-p (panel index)
  (and (selectable-p panel index) (logtest (aref (panel-flags panel) index) +flag-submenu+)))

(defun panel-at (state x y)
  "The deepest panel whose face is under the point, and its depth."
  (declare (type fixnum x y))
  (let ((found nil) (found-depth -1) (depth 0))
    (declare (type fixnum found-depth depth))
    (dolist (panel (state-panels state))
      (when (and (<= (panel-x panel) x) (< x (+ (panel-x panel) (panel-w panel)))
                 (<= (panel-y panel) y) (< y (+ (panel-y panel) (panel-h panel))))
        (setf found panel found-depth depth))
      (incf depth))
    (values found found-depth)))

(defun row-at (panel y)
  "The index of the selectable row at Y, or -1."
  (declare (type fixnum y))
  (let ((local (- y (panel-y panel))) (tops (panel-tops panel)))
    (dotimes (i (length tops) -1)
      (let ((top (aref tops i)))
        (declare (type fixnum top))
        (when (and (<= top local) (< local (+ top (row-height panel i))))
          (return (if (selectable-p panel i) i -1)))))))

(defun truncate-panels (state depth)
  "Close every panel deeper than DEPTH. Returns true if one was open."
  (let ((tail (nthcdr depth (state-panels state))))
    (when (cdr tail)
      (setf (cdr tail) nil)
      t)))

(defun open-submenu (state depth)
  "Open the submenu of the selected row of the panel at DEPTH."
  (let* ((parent (nth depth (state-panels state))) (row (panel-selected parent)))
    (truncate-panels state depth)
    (when (submenu-p parent row)
      (let ((panel (build-panel (desktop-menu-item-children (aref (panel-items parent) row))
                                (state-engine state))))
        (place-submenu state panel parent row)
        (setf (state-panels state) (append (state-panels state) (list panel)))
        panel))))

(defun integer-coordinate (value)
  (if (typep value 'fixnum) value (values (floor value))))

(defun desktop-menu-handle-pointer-motion (state x y)
  "Highlight the row under the pointer and open or close submenus to follow it.
Returns true when the menu must be drawn again."
  (when (state-open state)
    (let ((x (integer-coordinate x)) (y (integer-coordinate y)) (changed nil))
      (declare (type fixnum x y))
      (multiple-value-bind (panel depth) (panel-at state x y)
        (cond
          ((null panel)
           ;; Off the menu: drop the highlight of the deepest panel, keep the cascade.
           (let ((deepest (car (last (state-panels state)))))
             (when (>= (panel-selected deepest) 0)
               (setf (panel-selected deepest) -1 changed t))))
          (t
           (let ((row (row-at panel y)) (child (nth (1+ depth) (state-panels state))))
             (cond
               ((= row (panel-selected panel))
                ;; Back on the row that opened a submenu: close what lies beyond it.
                (when child
                  (when (truncate-panels state (1+ depth)) (setf changed t))
                  (when (>= (panel-selected child) 0)
                    (setf (panel-selected child) -1 changed t))))
               ((and (= row -1) child)
                ;; Padding and separators do not disturb an open submenu.
                nil)
               (t
                (setf (panel-selected panel) row changed t)
                (truncate-panels state depth)
                (when (submenu-p panel row) (open-submenu state depth))))))))
      (when changed (setf (desktop-menu-dirty-p state) t))
      changed)))

(defun step-row (panel from delta)
  "The next selectable row after FROM in the direction DELTA, wrapping around."
  (let ((count (length (panel-items panel))))
    (loop repeat count
          for index = (mod (+ from delta) count) then (mod (+ index delta) count)
          when (selectable-p panel index) return index)))

(defun activate-selected (state depth &key select-first)
  "Run the selected leaf of the panel at DEPTH after closing the menu, or open its
submenu. With SELECT-FIRST, as from the keyboard, highlight the submenu's first row."
  (let* ((panel (nth depth (state-panels state))) (row (panel-selected panel)))
    (cond ((not (selectable-p panel row)) nil)
          ((submenu-p panel row)
           (let ((child (or (nth (1+ depth) (state-panels state)) (open-submenu state depth))))
             (when (and select-first child (< (panel-selected child) 0))
               (setf (panel-selected child) (or (step-row child -1 1) -1))))
           (setf (desktop-menu-dirty-p state) t))
          (t (let ((item (aref (panel-items panel) row)) (engine (state-engine state)))
               ;; Close first: the action may open a window or another menu.
               (desktop-menu-close state)
               (desktop-menu-item-invoke item engine))))))

(defun desktop-menu-handle-button (state x y button pressed)
  "Handle a pointer button at X, Y. A left press runs the leaf under the pointer
and closes the menu; a press outside the menu closes it. Returns :CONSUMED,
:DISMISSED when the press closed the menu without running anything, or NIL when
the menu is closed."
  (cond ((not (state-open state)) nil)
        ((not pressed) :consumed)
        (t
         (let ((x (integer-coordinate x)) (y (integer-coordinate y)))
           (multiple-value-bind (panel depth) (panel-at state x y)
             (cond ((null panel) (desktop-menu-close state) :dismissed)
                   ((/= button 272) :consumed)
                   (t (desktop-menu-handle-pointer-motion state x y)
                      (when (= (row-at panel y) (panel-selected panel))
                        (activate-selected state depth))
                      :consumed)))))))

(defun desktop-menu-handle-key (state keysym mods)
  "Handle a key press. Up and Down move the highlight; Right or Return enters a
submenu and Return runs a leaf; Left or Escape leaves a submenu, or closes the
menu from its root. Returns :CONSUMED, :DISMISSED when the key closed the menu,
or NIL when the menu is closed or the key is a Control, Alt or Super chord."
  (cond
    ((not (state-open state)) nil)
    ((logtest mods #x4c) nil)
    (t
     (let* ((panels (state-panels state)) (depth (1- (length panels)))
            (panel (car (last panels))) (selected (panel-selected panel)))
       (flet ((select (index)
                (when (and index (/= index (panel-selected panel)))
                  (setf (panel-selected panel) index (desktop-menu-dirty-p state) t))))
         (case keysym
           (#xff52 (select (step-row panel (if (< selected 0) 0 selected) -1)) :consumed)
           (#xff54 (select (step-row panel selected 1)) :consumed)
           (#xff50 (select (step-row panel -1 1)) :consumed)
           (#xff57 (select (step-row panel 0 -1)) :consumed)
           (#xff53 (when (submenu-p panel selected) (activate-selected state depth :select-first t))
            :consumed)
           ((#xff0d #xff8d #x20)
            (if (< selected 0)
                (select (step-row panel -1 1))
                (activate-selected state depth :select-first t))
            :consumed)
           ((#xff51 #xff1b)
            (cond ((plusp depth)
                   (truncate-panels state (1- depth))
                   (setf (desktop-menu-dirty-p state) t)
                   :consumed)
                  (t (desktop-menu-close state) :dismissed)))
           (t :consumed)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Rendering
;;; ---------------------------------------------------------------------------

(defun render-panel (canvas theme panel x y)
  (let* ((chrome (theme-chrome-ramp theme)) (active (theme-active-ramp theme))
         (litho-p (litho-theme-p theme))
         (w (panel-w panel)) (h (panel-h panel)) (inner (- w (* 2 +padding+)))
         (items (panel-items panel)) (flags (panel-flags panel)) (tops (panel-tops panel)))
    ;; The shadow goes down first, over the backdrop or the panel that opened this one.
    (if litho-p
        (progn
          (canvas-fill-hard-shadow canvas x y w h :offset-x 3 :offset-y 3
                                   :rgba (theme-shadow-rgba theme))
          (canvas-fill-rect canvas x y w h (theme-chrome-base theme))
          (canvas-stroke-rect canvas x y w h 2 (theme-hairline theme)))
        (progn
          (jewel-shadow canvas x y w h :offset-x +shadow-offset-x+ :offset-y +shadow-offset-y+
                                       :spread +shadow-spread+)
          (jewel-bevel canvas x y w h (bevel-ramp-base chrome) (bevel-ramp-hi chrome)
                       (bevel-ramp-lo chrome) :bevel 2)))
    (dotimes (i (length items))
      (let* ((item (aref items i)) (flag (aref flags i))
             (row-x (+ x +padding+)) (row-y (+ y (aref tops i))))
        (cond
          ((logtest flag +flag-separator+)
           (if litho-p
               (canvas-fill-rect canvas (+ row-x 2) (+ row-y 4) (- inner 4) 1 (theme-rule-muted theme))
               (canvas-draw-groove canvas (+ row-x 2) (+ row-y 3) (- inner 4)
                                   :hi-rgba (bevel-ramp-hi chrome) :lo-rgba (bevel-ramp-lo chrome))))
          (t
           (let* ((enabled (logtest flag +flag-enabled+))
                  (armed (and enabled (= i (panel-selected panel))))
                  (fg (cond (armed (bevel-ramp-fg active))
                            (enabled (bevel-ramp-fg chrome))
                            (litho-p (theme-disabled-fg theme))
                            (t (theme-chrome-muted-fg theme)))))
             (when armed
               (if litho-p
                   (progn
                     (canvas-fill-rect canvas row-x row-y inner +row-height+ (bevel-ramp-base active))
                     (canvas-fill-rect canvas row-x row-y 3 +row-height+ (theme-signal-accent theme)))
                   ;; The hover bar: a machined key in the active colours.
                   (jewel-bevel canvas row-x row-y inner +row-height+ (bevel-ramp-base active)
                                (bevel-ramp-hi active) (bevel-ramp-lo active) :bevel 1)))
             (cond
               ((logtest flag +flag-checked+)
                (if litho-p
                    (progn
                      (canvas-fill-rect canvas (+ row-x 6) (+ row-y 7) 10 10
                                        (if armed (bevel-ramp-base active) (theme-surface-2 theme)))
                      (canvas-stroke-rect canvas (+ row-x 6) (+ row-y 7) 10 10 1 fg)
                      (canvas-fill-rect canvas (+ row-x 9) (+ row-y 10) 4 4 fg))
                    ;; The Motif toggle indicator: a small sunken well holding a filled square.
                    (let ((ramp (if armed active chrome)))
                      (jewel-bevel canvas (+ row-x 6) (+ row-y 7) 10 10 (bevel-ramp-sel ramp)
                                   (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                                   :bevel 1 :sunken-p t :hairline-p nil :sheen-p nil)
                      (canvas-fill-rect canvas (+ row-x 9) (+ row-y 10) 4 4 fg))))
               ;; The icon takes the toggle's place: no stock item has both.
               ((desktop-menu-item-icon item)
                (jewel-icon canvas (desktop-menu-item-icon item) (+ row-x 3)
                            (+ row-y (floor (- +row-height+ +icon-size+) 2))
                            :size +icon-size+ :alpha (if enabled 255 110))))
             (canvas-draw-text canvas (desktop-menu-item-label item) (+ row-x +label-inset+)
                               (+ row-y 4) fg :font :ui)
             (when (desktop-menu-item-shortcut item)
               (canvas-draw-text canvas (desktop-menu-item-shortcut item)
                                 (+ x (panel-shortcut-x panel)) (+ row-y 5)
                                 (cond (armed fg) (enabled (theme-chrome-muted-fg theme)) (t fg))
                                 :font :ui-small))
             (when (logtest flag +flag-submenu+)
               (canvas-draw-triangle canvas (- (+ x w) +padding+ 9) (+ row-y 12) 5 :right fg)))))))))

(defun desktop-menu-render (state canvas theme &key origin-x origin-y (clear (not origin-x)))
  "Paint every open panel on CANVAS and mark the menu clean. The canvas shows the
rectangle of DESKTOP-MENU-BOUNDS; pass ORIGIN-X and ORIGIN-Y to paint on a canvas
whose corner is elsewhere, such as one that covers the output. With CLEAR, the
canvas is first made transparent, since the panels do not fill their bounds and
their shadows are translucent.
Returns true when something was painted, and NIL without allocating when closed."
  (when (state-open state)
    (multiple-value-bind (x y) (desktop-menu-bounds state)
      (let ((ox (or origin-x x)) (oy (or origin-y y)))
        (when clear (canvas-clear canvas 0))
        (dolist (panel (state-panels state))
          (render-panel canvas theme panel (- (panel-x panel) ox) (- (panel-y panel) oy)))))
    (setf (desktop-menu-dirty-p state) nil)
    t))
