;;;; Contextual Keymap Cheat-Sheet Overlay (Super+/)
;;;;
;;;; Toggleable compositor overlay showing live-read keybindings from
;;;; GENERIX.PROTOCOL:*KEYMAPS* in a two-column layout:
;;;;   Left column:  Active window / application keymaps (Editor, Workbench, etc.)
;;;;   Right column: Global WM chords (:GLOBAL-WM / *GLOBAL-KEYMAP*)
;;;; Supports instant type-to-filter across chord, command name, and docstring.
;;;; CLOS-only state; 0 B steady-state allocation when closed/idle.

(defpackage #:generix.keymap-overlay
  (:use #:cl #:generix.protocol #:generix.canvas #:generix.theme #:generix.jewel)
  (:export
   #:keymap-binding-row
   #:keymap-row-chord
   #:keymap-row-command
   #:keymap-row-doc
   #:keymap-row-section
   #:keymap-overlay-state
   #:make-keymap-overlay-state
   #:keymap-overlay-open-p
   #:keymap-overlay-dirty-p
   #:keymap-overlay-filter
   #:keymap-overlay-context-title
   #:keymap-overlay-left-rows
   #:keymap-overlay-right-rows
   #:keymap-overlay-filtered-left
   #:keymap-overlay-filtered-right
   #:keymap-overlay-scroll-offset
   #:keymap-overlay-bounds
   #:contextual-keymap-entries
   #:collect-keymap-rows
   #:keymap-overlay-open
   #:keymap-overlay-close
   #:keymap-overlay-set-filter
   #:keymap-overlay-handle-key
   #:keymap-overlay-handle-button
   #:keymap-overlay-handle-scroll
   #:keymap-overlay-render))

(in-package #:generix.keymap-overlay)

;;; ---------------------------------------------------------------------------
;;; Geometry constants
;;; ---------------------------------------------------------------------------

(defconstant +overlay-pad+ 14)
(defconstant +header-h+ 44)
(defconstant +col-header-h+ 26)
(defconstant +footer-h+ 24)
(defconstant +row-h+ 21)
(defconstant +col-gap+ 18)
(defconstant +shadow-pad+ 8)

;;; ---------------------------------------------------------------------------
;;; CLOS Data Model
;;; ---------------------------------------------------------------------------

(defclass keymap-binding-row ()
  ((chord   :initarg :chord   :initform "" :reader keymap-row-chord)
   (command :initarg :command :initform "" :reader keymap-row-command)
   (doc     :initarg :doc     :initform "" :reader keymap-row-doc)
   (section :initarg :section :initform "" :reader keymap-row-section))
  (:documentation "One live-read keybinding entry displayed in the Contextual Keymap Cheat-Sheet."))

(defclass keymap-overlay-state ()
  ((open-p         :initform nil :accessor %ko-open-p :reader keymap-overlay-open-p)
   (dirty-p        :initform nil :accessor keymap-overlay-dirty-p)
   (filter         :initform ""  :accessor %ko-filter :reader keymap-overlay-filter)
   (context-title  :initform "Active Window" :accessor %ko-context-title :reader keymap-overlay-context-title)
   (left-rows      :initform nil :accessor %ko-left-rows :reader keymap-overlay-left-rows)
   (right-rows     :initform nil :accessor %ko-right-rows :reader keymap-overlay-right-rows)
   (filtered-left  :initform nil :accessor %ko-filtered-left :reader keymap-overlay-filtered-left)
   (filtered-right :initform nil :accessor %ko-filtered-right :reader keymap-overlay-filtered-right)
   (scroll-offset  :initform 0   :accessor %ko-scroll :reader keymap-overlay-scroll-offset)
   (x              :initform 0   :accessor %ko-x)
   (y              :initform 0   :accessor %ko-y)
   (w              :initform 0   :accessor %ko-w)
   (h              :initform 0   :accessor %ko-h))
  (:documentation "Live CLOS state for the Super+/ Contextual Keymap Cheat-Sheet overlay."))

(dolist (pair '((keymap-row-chord . "Return the formatted key chord string of a KEYMAP-BINDING-ROW.")
                (keymap-row-command . "Return the command or action name string of a KEYMAP-BINDING-ROW.")
                (keymap-row-doc . "Return the short documentation string of a KEYMAP-BINDING-ROW.")
                (keymap-row-section . "Return the source keymap or section label of a KEYMAP-BINDING-ROW.")
                (keymap-overlay-open-p . "Return true when the Contextual Keymap Cheat-Sheet overlay is open (0 B GC).")
                (keymap-overlay-dirty-p . "Return or set whether the Keymap Cheat-Sheet needs a repaint.")
                (keymap-overlay-filter . "Return the active type-to-filter query string.")
                (keymap-overlay-context-title . "Return the left-column title for the focused window/application.")
                (keymap-overlay-left-rows . "Return all unfiltered contextual (left-column) KEYMAP-BINDING-ROWs.")
                (keymap-overlay-right-rows . "Return all unfiltered global WM (right-column) KEYMAP-BINDING-ROWs.")
                (keymap-overlay-filtered-left . "Return the filtered left-column KEYMAP-BINDING-ROWs matching the current query.")
                (keymap-overlay-filtered-right . "Return the filtered right-column KEYMAP-BINDING-ROWs matching the current query.")
                (keymap-overlay-scroll-offset . "Return the current vertical row scroll offset of the Keymap Cheat-Sheet.")))
  (setf (documentation (car pair) 'function) (cdr pair)))

(defun make-keymap-overlay-state ()
  "Construct a fresh closed KEYMAP-OVERLAY-STATE."
  (make-instance 'keymap-overlay-state))

;;; ---------------------------------------------------------------------------
;;; Live Reading of GENERIX.PROTOCOL:*KEYMAPS* & Contextual Resolution
;;; ---------------------------------------------------------------------------

(defun %first-doc-line (doc)
  (if (and (stringp doc) (plusp (length doc)))
      (let ((nl (position #\Newline doc)))
        (string-trim '(#\Space #\Tab #\Return) (if nl (subseq doc 0 nl) doc)))
      ""))

(defun %command-label-and-doc (cmd arg)
  "Resolve display command label and short docstring for a keymap binding (CMD . ARG)."
  (let* ((cd (and (symbolp cmd) (find-command cmd)))
         (base (cond
                 ((symbolp cmd) (string-downcase (symbol-name cmd)))
                 (t (princ-to-string cmd))))
         (label (if (and arg (not (eq cmd :prefix)))
                    (format nil "~A ~(~S~)" base arg)
                    base))
         (doc (cond
                (cd (%first-doc-line (command-documentation cd)))
                ((keywordp cmd)
                 (string-capitalize (substitute #\Space #\- (string-downcase (symbol-name cmd)))))
                (t ""))))
    (values label doc)))

(defun %format-chord-entry (mods keysym &optional prefix-label)
  (let ((core (cond
                ((eq mods :any)
                 (format-key-chord 0 keysym))
                (t (format-key-chord mods keysym)))))
    (if (and (stringp prefix-label) (plusp (length prefix-label)))
        (format nil "~A ~A" prefix-label core)
        core)))

(defun %uppercase-alias-shadowed-p (bindings mods keysym cmd arg)
  "True when (MODS, KEYSYM) is an uppercase A-Z duplicate whose lowercase twin in BINDINGS
maps to the exact same (CMD . ARG) — avoids cluttering the cheat-sheet with duplicate Shift rows."
  (when (and (integerp mods) (integerp keysym) (<= #x41 keysym #x5A))
    (let ((lower (gethash (cons mods (+ keysym 32)) bindings)))
      (and lower (equal lower (cons cmd arg))))))

(defun collect-keymap-rows (keymap-designator &key prefix-label section (expand-prefixes-p t) (depth 0))
  "Live-read bindings directly from KEYMAP-DESIGNATOR in GENERIX.PROTOCOL:*KEYMAPS*.
Returns a deterministically sorted list of KEYMAP-BINDING-ROWs, collapsing uppercase case-twins
and optionally expanding :PREFIX sub-keymaps."
  (let ((km (if (typep keymap-designator 'keymap-descriptor)
                keymap-designator
                (find-keymap keymap-designator))))
    (when km
      (let ((tbl (keymap-bindings km))
            (sec (or section (string-downcase (symbol-name (keymap-name km)))))
            (rows '()))
        (maphash
         (lambda (chord binding)
           (when (and (consp chord) (consp binding))
             (let ((mods (car chord))
                   (ks (cdr chord))
                   (cmd (car binding))
                   (arg (cdr binding)))
               (unless (%uppercase-alias-shadowed-p tbl mods ks cmd arg)
                 (let ((chord-str (%format-chord-entry mods ks prefix-label)))
                   (cond
                     ((and (eq cmd :prefix) expand-prefixes-p (< depth 2) arg)
                      (dolist (sub (collect-keymap-rows arg :prefix-label chord-str
                                                            :section sec
                                                            :expand-prefixes-p t
                                                            :depth (1+ depth)))
                        (push sub rows)))
                     (t
                      (multiple-value-bind (label doc) (%command-label-and-doc cmd arg)
                        (push (make-instance 'keymap-binding-row
                                             :chord chord-str
                                             :command label
                                             :doc doc
                                             :section sec)
                              rows)))))))))
         tbl)
        (sort rows #'string-lessp :key (lambda (r)
                                         (format nil "~A|~A" (keymap-row-chord r) (keymap-row-command r))))))))

(defun %workbench-mode-rows ()
  "Live-read registered Super-Workbench mode chords when GENERIX.WORKBENCH is loaded."
  (let* ((pkg (find-package :generix.workbench))
         (list-fn (and pkg (find-symbol "LIST-WORKBENCH-MODES" pkg)))
         (chord-fn (and pkg (find-symbol "EXTENSION-KEY-CHORD" pkg)))
         (label-fn (and pkg (find-symbol "EXTENSION-LABEL" pkg)))
         (id-fn (and pkg (find-symbol "EXTENSION-ID" pkg))))
    (when (and list-fn (fboundp list-fn))
      (let ((rows '()))
        (dolist (mode (ignore-errors (funcall (fdefinition list-fn))))
          (let* ((chord (and chord-fn (fboundp chord-fn) (ignore-errors (funcall (fdefinition chord-fn) mode))))
                 (lbl (or (and label-fn (fboundp label-fn) (ignore-errors (funcall (fdefinition label-fn) mode)))
                          (and id-fn (fboundp id-fn) (string-capitalize (symbol-name (funcall (fdefinition id-fn) mode))))
                          "Mode")))
            (when (and (stringp chord) (plusp (length chord)))
              (push (make-instance 'keymap-binding-row
                                   :chord chord
                                   :command (format nil "mode ~A" lbl)
                                   :doc (format nil "Switch Super-Workbench to ~A" lbl)
                                   :section "workbench")
                    rows))))
        (nreverse rows)))))

(defun %universal-window-rows ()
  "Fallback contextual rows advertising universal Generix pointer & inspection interactions."
  (list
   (make-instance 'keymap-binding-row :chord "Right-Click" :command "presentation-actions"
                                      :doc "Open Action Menu on any presentation chip" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Middle-Click" :command "splice-into-repl"
                                      :doc "Splice presentation object into Listener" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Super+Right" :command "inspect-anything"
                                      :doc "Open live Object Inspector directly" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Super+?" :command "toggle-inspection-mode"
                                      :doc "One-shot Visual Probe mode" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Super+Shift+X" :command "toggle-xray-mode"
                                      :doc "Litho Structural X-Ray overlay" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Super+Space" :command "open-meta-run"
                                      :doc "Unified launcher & command matrix" :section "presentations")
   (make-instance 'keymap-binding-row :chord "Super+/" :command "toggle-keymap-cheatsheet"
                                      :doc "Toggle this contextual keymap cheat-sheet" :section "presentations")))

(defun %find-keymap-by-token (token)
  "Find a live keymap in GENERIX.PROTOCOL:*KEYMAPS* matching string/symbol TOKEN."
  (when (and token (or (symbolp token) (stringp token)))
    (let ((needle (string-upcase (if (symbolp token) (symbol-name token) token))))
      (or (find-keymap (intern needle :keyword))
          (find needle (list-keymaps)
                :key (lambda (km) (string-upcase (symbol-name (keymap-name km))))
                :test #'string=)))))

(defgeneric contextual-keymap-entries (target)
  (:documentation "Return (VALUES LEFT-COLUMN-TITLE KEYMAP-BINDING-ROWS) for the active window or application TARGET.
Specialize on any custom application class to publish live app-specific keymap sections in Super+/."))

(defmethod contextual-keymap-entries ((target null))
  (values "Desktop Context" (%universal-window-rows)))

(defmethod contextual-keymap-entries ((target t))
  (let* ((cls-name (symbol-name (class-name (class-of target))))
         (km (or (%find-keymap-by-token cls-name)
                 (and (search "-APP" cls-name)
                      (%find-keymap-by-token (subseq cls-name 0 (search "-APP" cls-name)))))))
    (cond
      ((search "LISP-EDITOR" cls-name)
       (values "Lisp Editor (Normal / Insert / SLIME)"
               (append (collect-keymap-rows :editor-normal :section "editor-normal")
                       (collect-keymap-rows :editor-insert :section "editor-insert"))))
      ((search "WORKBENCH" cls-name)
       (values "Super-Workbench & Editor"
               (append (%workbench-mode-rows)
                       (collect-keymap-rows :editor-ctrl-c :prefix-label "Ctrl+c" :section "slime")
                       (collect-keymap-rows :editor-normal :section "editor-normal" :expand-prefixes-p nil))))
      (km
       (values (format nil "~A Keymap" (string-capitalize (substitute #\Space #\- (symbol-name (keymap-name km)))))
               (collect-keymap-rows km)))
      (t
       (values (format nil "~A" (string-capitalize (substitute #\Space #\- (string-downcase cls-name))))
               (%universal-window-rows))))))

(defun %resolve-context-for-entry (entry)
  "Resolve (VALUES TITLE ROWS) for active SURFACE-ENTRY (native Lisp window or foreign client)."
  (cond
    ((null entry) (contextual-keymap-entries nil))
    (t
     (let* ((peer (and (fboundp 'generix.tier1:surface-entry-peer)
                       (generix.tier1:surface-entry-peer entry)))
            (app (and peer (fboundp 'generix.windows:native-window-live-p)
                      (generix.windows:native-window-live-p peer)
                      (generix.windows:native-window-app peer)))
            (app-id (and (fboundp 'generix.tier1:surface-entry-app-id)
                         (generix.tier1:surface-entry-app-id entry)))
            (title (and (fboundp 'generix.tier1:surface-entry-title)
                        (generix.tier1:surface-entry-title entry))))
       (cond
         (app (contextual-keymap-entries app))
         ((and (stringp app-id) (plusp (length app-id)) (%find-keymap-by-token app-id))
          (let ((km (%find-keymap-by-token app-id)))
            (values (format nil "~A (~A)" (or title app-id) (keymap-name km))
                    (collect-keymap-rows km))))
         (t
          (values (if (and (stringp title) (plusp (length title)))
                      (format nil "Window: ~A" (truncate-text title 28))
                      "Desktop Context")
                  (%universal-window-rows))))))))

;;; ---------------------------------------------------------------------------
;;; Type-to-Filter & Lifecycle
;;; ---------------------------------------------------------------------------

(defun %row-matches-filter-p (row needle)
  (or (zerop (length needle))
      (search needle (keymap-row-chord row) :test #'char-equal)
      (search needle (keymap-row-command row) :test #'char-equal)
      (search needle (keymap-row-doc row) :test #'char-equal)
      (search needle (keymap-row-section row) :test #'char-equal)))

(defun %refilter (state)
  (let ((needle (string-trim '(#\Space #\Tab) (%ko-filter state))))
    (setf (%ko-filtered-left state)
          (remove-if-not (lambda (r) (%row-matches-filter-p r needle)) (%ko-left-rows state))
          (%ko-filtered-right state)
          (remove-if-not (lambda (r) (%row-matches-filter-p r needle)) (%ko-right-rows state))
          (%ko-scroll state) 0
          (keymap-overlay-dirty-p state) t)))

(defun keymap-overlay-set-filter (state text)
  "Update the Keymap Cheat-Sheet's type-to-filter query to TEXT and re-filter both columns."
  (setf (%ko-filter state) (or text ""))
  (%refilter state)
  state)

(defun keymap-overlay-open (state &key focused-entry (screen-w 1280) (screen-h 720)
                                    (screen-x 0) (screen-y 0) (global-keymap :global-wm))
  "Open the Contextual Keymap Cheat-Sheet overlay, live-reading contextual keymaps for
FOCUSED-ENTRY (left column) and GLOBAL-KEYMAP (right column)."
  (multiple-value-bind (ctx-title ctx-rows) (%resolve-context-for-entry focused-entry)
    (let* ((global-rows (collect-keymap-rows global-keymap :section "global"))
           (w (max 640 (min 1080 (- screen-w 48))))
           (h (max 360 (min 580 (- screen-h 96))))
           (x (+ screen-x (max 0 (floor (- screen-w w) 2))))
           (y (+ screen-y (max 16 (floor (- screen-h h) 2)))))
      (setf (%ko-context-title state) ctx-title
            (%ko-left-rows state) ctx-rows
            (%ko-right-rows state) global-rows
            (%ko-filter state) ""
            (%ko-scroll state) 0
            (%ko-x state) x
            (%ko-y state) y
            (%ko-w state) w
            (%ko-h state) h
            (%ko-open-p state) t)
      (%refilter state)
      (jewel-sound :open)
      state)))

(defun keymap-overlay-close (state)
  "Close the Keymap Cheat-Sheet overlay and release row lists. Returns T if it was open."
  (when (%ko-open-p state)
    (setf (%ko-open-p state) nil
          (keymap-overlay-dirty-p state) nil
          (%ko-filter state) ""
          (%ko-left-rows state) nil
          (%ko-right-rows state) nil
          (%ko-filtered-left state) nil
          (%ko-filtered-right state) nil
          (%ko-scroll state) 0)
    t))

(defun keymap-overlay-bounds (state)
  "Return (VALUES X Y W H) covering the open cheat-sheet overlay plus shadow, or NIL when closed."
  (when (%ko-open-p state)
    (values (%ko-x state) (%ko-y state)
            (+ (%ko-w state) +shadow-pad+)
            (+ (%ko-h state) +shadow-pad+))))

(defun %visible-row-capacity (state)
  (let ((body-h (- (%ko-h state) +header-h+ +col-header-h+ +footer-h+ (* 2 +overlay-pad+))))
    (max 1 (floor body-h +row-h+))))

(defun %max-scroll (state)
  (let ((max-rows (max (length (%ko-filtered-left state))
                       (length (%ko-filtered-right state))))
        (cap (%visible-row-capacity state)))
    (max 0 (- max-rows cap))))

;;; ---------------------------------------------------------------------------
;;; Input Handling (Type-to-Filter, Scroll, Super+/ Toggle, Esc & Outside Click)
;;; ---------------------------------------------------------------------------

(defun keymap-overlay-handle-scroll (state delta)
  "Scroll the Keymap Cheat-Sheet by DELTA rows. Returns T when scroll offset changed."
  (when (%ko-open-p state)
    (let* ((old (%ko-scroll state))
           (next (max 0 (min (%max-scroll state) (+ old delta)))))
      (unless (= old next)
        (setf (%ko-scroll state) next
              (keymap-overlay-dirty-p state) t)
        t))))

(defun keymap-overlay-handle-button (state x y button pressed)
  "Dismiss the Keymap Cheat-Sheet when clicking outside its panel. Returns :CONSUMED, :DISMISSED, or NIL."
  (declare (ignore button))
  (cond
    ((not (%ko-open-p state)) nil)
    ((not pressed) :consumed)
    (t
     (let ((ix (truncate x))
           (iy (truncate y)))
       (if (and (<= (%ko-x state) ix) (< ix (+ (%ko-x state) (%ko-w state)))
                (<= (%ko-y state) iy) (< iy (+ (%ko-y state) (%ko-h state))))
           :consumed
           (progn
             (keymap-overlay-close state)
             :dismissed))))))

(defun keymap-overlay-handle-key (state keysym mods)
  "Handle keyboard input while the Keymap Cheat-Sheet is open:
Esc or Super+/ dismisses; printable text filters both columns live; BackSpace/Ctrl+U edits filter;
Up/Down/PgUp/PgDn scrolls. Returns :CONSUMED, :DISMISSED, or NIL when closed."
  (when (%ko-open-p state)
    (let ((ctrl (logbitp 2 mods))
          (super-p (logbitp 6 mods))
          (alt (logbitp 3 mods)))
      (cond
        ;; Esc or Super+/ toggles closed
        ((or (= keysym #xFF1B)
             (and super-p (not ctrl) (not alt) (= keysym #x2F)))
         (keymap-overlay-close state)
         :dismissed)
        ;; Ctrl+U clears filter
        ((and ctrl (member keysym '(#x75 #x55)))
         (keymap-overlay-set-filter state "")
         :consumed)
        ;; BackSpace trims one character from filter
        ((= keysym #xFF08)
         (let ((f (%ko-filter state)))
           (when (plusp (length f))
             (keymap-overlay-set-filter state (subseq f 0 (1- (length f))))))
         :consumed)
        ;; Navigation & paging
        ((or (= keysym #xFF54) (and ctrl (= keysym #x6E)))
         (keymap-overlay-handle-scroll state 1) :consumed)
        ((or (= keysym #xFF52) (and ctrl (= keysym #x70)))
         (keymap-overlay-handle-scroll state -1) :consumed)
        ((= keysym #xFF56)
         (keymap-overlay-handle-scroll state (max 1 (- (%visible-row-capacity state) 2))) :consumed)
        ((= keysym #xFF55)
         (keymap-overlay-handle-scroll state (- (max 1 (- (%visible-row-capacity state) 2)))) :consumed)
        ;; Printable ASCII character appends to filter
        ((and (not ctrl) (not super-p) (not alt) (<= #x20 keysym #x7E))
         (let ((f (%ko-filter state)))
           (when (< (length f) 64)
             (keymap-overlay-set-filter state (concatenate 'string f (string (code-char keysym))))))
         :consumed)
        (t :consumed)))))

;;; ---------------------------------------------------------------------------
;;; Rendering (Two-Column Layout, Theme-Token Pure for Dark, Light & Motif)
;;; ---------------------------------------------------------------------------

(defun %render-column (canvas theme x y w h title rows scroll-offset)
  (let* ((litho-p (litho-theme-p theme))
         (chrome (theme-chrome-ramp theme))
         (well-bg (theme-well-base theme))
         (well-fg (theme-well-fg theme))
         (chord-fg (theme-syn-kw theme))
         (cmd-fg (theme-syn-def theme))
         (doc-fg (theme-muted-fg theme))
         (hdr-fg (bevel-ramp-fg chrome))
         (count-str (format nil "~D" (length rows))))
    ;; Column header strip
    (if litho-p
        (progn
          (canvas-fill-rect canvas x y w +col-header-h+ (theme-surface-0 theme))
          (canvas-fill-rect canvas x y 3 +col-header-h+ (theme-signal-accent theme))
          (canvas-fill-rect canvas x (+ y +col-header-h+ -1) w 1 (theme-hairline theme)))
        (theme-paint-bevel canvas x y w +col-header-h+
                           (bevel-ramp-base chrome)
                           (bevel-ramp-hi chrome)
                           (bevel-ramp-lo chrome)
                           :bevel 1))
    (canvas-draw-text canvas (truncate-text title 48) (+ x 10) (+ y 5) hdr-fg :font :ui-bold)
    (let ((cw (measure-text count-str :font :mono-small)))
      (canvas-draw-text canvas count-str (- (+ x w) cw 10) (+ y 6)
                        (theme-chrome-muted-fg theme) :font :mono-small))
    ;; Column well body
    (let* ((body-y (+ y +col-header-h+))
           (body-h (max 24 (- h +col-header-h+)))
           (cap (max 1 (floor (- body-h 6) +row-h+)))
           (chord-col-w (min 156 (max 108 (floor w 3))))
           (cmd-col-w (min 176 (max 110 (floor w 3)))))
      (if litho-p
          (progn
            (canvas-fill-rect canvas x body-y w body-h well-bg)
            (canvas-stroke-rect canvas x body-y w body-h 1 (theme-rule-muted theme)))
          (theme-paint-bevel canvas x body-y w body-h well-bg
                             (bevel-ramp-hi chrome) (bevel-ramp-lo chrome)
                             :bevel 1 :sunken-p t))
      (if (null rows)
          (canvas-draw-text canvas "No matching keybindings" (+ x 12) (+ body-y 12) doc-fg :font :ui)
          (let ((visible (nthcdr (min scroll-offset (length rows)) rows)))
            (loop for row in visible
                  for i below cap
                  for ry = (+ body-y 4 (* i +row-h+)) do
                    (when (oddp i)
                      (canvas-fill-rect canvas (+ x 2) ry (max 0 (- w 4)) +row-h+ (theme-well-dim-bg theme)))
                    ;; Chord badge/text
                    (with-canvas-clip (canvas (+ x 8) ry (- chord-col-w 8) +row-h+)
                      (canvas-draw-text canvas (keymap-row-chord row) (+ x 8) (+ ry 3)
                                        chord-fg :font :mono-bold))
                    ;; Command name
                    (let ((cx (+ x chord-col-w 4)))
                      (with-canvas-clip (canvas cx ry (- cmd-col-w 6) +row-h+)
                        (canvas-draw-text canvas (keymap-row-command row) cx (+ ry 3)
                                          cmd-fg :font :mono))
                      ;; Short description (remaining width)
                      (let* ((dx (+ cx cmd-col-w 4))
                             (dw (- (+ x w) dx 8)))
                        (when (> dw 48)
                          (with-canvas-clip (canvas dx ry dw +row-h+)
                            (canvas-draw-text canvas (keymap-row-doc row) dx (+ ry 3)
                                              (if (plusp (length (keymap-row-doc row))) doc-fg well-fg)
                                              :font :ui-small)))))))))))

(defun keymap-overlay-render (state canvas theme &key origin-x origin-y (clear (not origin-x)))
  "Render the open Contextual Keymap Cheat-Sheet overlay onto CANVAS using active THEME tokens
and THEME-PAINT-BEVEL. Returns T when painted, or NIL with 0 B allocation when closed."
  (when (%ko-open-p state)
    (let* ((ox (or origin-x (%ko-x state)))
           (oy (or origin-y (%ko-y state)))
           (x (- (%ko-x state) ox))
           (y (- (%ko-y state) oy))
           (w (%ko-w state))
           (h (%ko-h state))
           (litho-p (litho-theme-p theme))
           (chrome (theme-chrome-ramp theme))
           (fg (bevel-ramp-fg chrome))
           (muted (theme-chrome-muted-fg theme)))
      (when clear (canvas-clear canvas 0))
      ;; Outer frame & drop shadow
      (if litho-p
          (progn
            (canvas-fill-hard-shadow canvas x y w h :offset-x 4 :offset-y 4
                                     :rgba (theme-shadow-rgba theme))
            (canvas-fill-rect canvas x y w h (theme-chrome-base theme))
            (canvas-stroke-rect canvas x y w h 2 (theme-hairline theme)))
          (progn
            (jewel-shadow canvas x y w h :offset-x 4 :offset-y 5 :spread 4)
            (theme-paint-bevel canvas x y w h
                               (bevel-ramp-base chrome)
                               (bevel-ramp-hi chrome)
                               (bevel-ramp-lo chrome)
                               :bevel 2)))
      ;; Top header: Title + Live Type-to-Filter box
      (let ((hx (+ x +overlay-pad+))
            (hy (+ y +overlay-pad+))
            (hw (- w (* 2 +overlay-pad+))))
        (canvas-draw-text canvas "KEYMAP CHEAT-SHEET" hx (+ hy 4) fg :font :ui-bold)
        (canvas-draw-text canvas "Super+/" (+ hx 176) (+ hy 5)
                          (if litho-p (theme-signal-accent theme) (theme-chrome-accent-fg theme))
                          :font :mono-bold)
        ;; Filter input well on right half of header
        (let* ((fw (min 340 (max 180 (floor hw 3))))
               (fx (- (+ hx hw) fw))
               (fy (+ hy 1))
               (fh 26)
               (fstr (%ko-filter state)))
          (if litho-p
              (progn
                (canvas-fill-rect canvas fx fy fw fh (theme-well-base theme))
                (canvas-stroke-rect canvas fx fy fw fh 1
                                    (if (plusp (length fstr)) (theme-signal-accent theme) (theme-hairline theme))))
              (theme-paint-bevel canvas fx fy fw fh (theme-well-base theme)
                                 (bevel-ramp-hi chrome) (bevel-ramp-lo chrome)
                                 :bevel 1 :sunken-p t))
          (with-canvas-clip (canvas (+ fx 8) fy (max 0 (- fw 16)) fh)
            (if (plusp (length fstr))
                (canvas-draw-text canvas (format nil "/ ~A_" fstr) (+ fx 8) (+ fy 5)
                                  (theme-well-fg theme) :font :mono)
                (canvas-draw-text canvas "Type to filter chords or commands…" (+ fx 8) (+ fy 5)
                                  (theme-muted-fg theme) :font :ui-small))))
        ;; Hairline / groove beneath header
        (if litho-p
            (canvas-fill-rect canvas hx (+ hy +header-h+ -6) hw 1 (theme-rule-muted theme))
            (canvas-draw-groove canvas hx (+ hy +header-h+ -6) hw
                                :hi-rgba (bevel-ramp-hi chrome) :lo-rgba (bevel-ramp-lo chrome)))
        ;; Two-column body
        (let* ((cols-y (+ hy +header-h+))
               (cols-h (max 60 (- h (* 2 +overlay-pad+) +header-h+ +footer-h+)))
               (col-w (floor (- hw +col-gap+) 2))
               (right-x (+ hx col-w +col-gap+)))
          (%render-column canvas theme hx cols-y col-w cols-h
                          (%ko-context-title state) (%ko-filtered-left state) (%ko-scroll state))
          (%render-column canvas theme right-x cols-y col-w cols-h
                          "Global WM (:global-wm)" (%ko-filtered-right state) (%ko-scroll state)))
        ;; Footer hint strip
        (let ((foot-y (- (+ y h) +overlay-pad+ +footer-h+ -4)))
          (canvas-draw-text canvas
                            "Type: filter   BackSpace / Ctrl+U: clear   Up/Down/PgUp/PgDn: scroll   Super+/ or Esc: close"
                            hx foot-y muted :font :ui-small))))
    (setf (keymap-overlay-dirty-p state) nil)
    t))
