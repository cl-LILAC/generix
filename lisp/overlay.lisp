(in-package #:lisp-de.overlay)

;;; ---------------------------------------------------------------------------
;;; Off-Heap RGBA8 Canvas (Lives completely outside SBCL's GC heap!)
;;; ---------------------------------------------------------------------------

(defstruct (rgba-canvas (:constructor %make-rgba-canvas)
                        (:conc-name canvas-))
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (alien nil)
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer))

(defun make-rgba-canvas (width height)
  (let* ((nbytes (* width height 4))
         (alien (sb-alien:make-alien (sb-alien:unsigned 8) nbytes)))
    (%make-rgba-canvas :width width
                       :height height
                       :alien alien
                       :sap (sb-alien:alien-sap alien))))

(defun destroy-rgba-canvas (canvas)
  (when (canvas-alien canvas)
    (sb-alien:free-alien (canvas-alien canvas))
    (setf (canvas-alien canvas) nil)))

(defun canvas-fill-rect (canvas x y w h rgba)
  (declare (type rgba-canvas canvas)
           (type fixnum x y w h)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let* ((cw (the fixnum (canvas-width canvas)))
         (ch (the fixnum (canvas-height canvas)))
         (sap (canvas-sap canvas))
         (x0 (max 0 x))
         (y0 (max 0 y))
         (x1 (min cw (+ x w)))
         (y1 (min ch (+ y h)))
         (r (ldb (byte 8 24) rgba))
         (g (ldb (byte 8 16) rgba))
         (b (ldb (byte 8 8) rgba))
         (a (ldb (byte 8 0) rgba)))
    (declare (type fixnum cw ch x0 y0 x1 y1))
    (loop for py fixnum from y0 below y1 do
      (let ((row-off (the fixnum (* (the fixnum (* py cw)) 4))))
        (declare (type fixnum row-off))
        (loop for px fixnum from x0 below x1 do
          (let ((off (the fixnum (+ row-off (the fixnum (* px 4))))))
            (setf (sb-sys:sap-ref-8 sap (+ off 0)) r
                  (sb-sys:sap-ref-8 sap (+ off 1)) g
                  (sb-sys:sap-ref-8 sap (+ off 2)) b
                  (sb-sys:sap-ref-8 sap (+ off 3)) a)))))))

(defun canvas-clear (canvas rgba)
  (canvas-fill-rect canvas 0 0 (canvas-width canvas) (canvas-height canvas) rgba))

(defun canvas-stroke-rect (canvas x y w h thickness rgba)
  (canvas-fill-rect canvas x y w thickness rgba)
  (canvas-fill-rect canvas x (+ y (- h thickness)) w thickness rgba)
  (canvas-fill-rect canvas x y thickness h rgba)
  (canvas-fill-rect canvas (+ x (- w thickness)) y thickness h rgba))

;;; ---------------------------------------------------------------------------
;;; Crisp Built-In 8x8 Monospace Bitmap Font (Zero external font deps for Slice 2)
;;; ---------------------------------------------------------------------------

(defparameter *font-8x8*
  (let ((tbl (make-hash-table :test #'eql)))
    (dolist (entry
             '((#\Space #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
               (#\!     #x18 #x18 #x18 #x18 #x18 #x00 #x18 #x00)
               (#\"     #x66 #x66 #x24 #x00 #x00 #x00 #x00 #x00)
               (#\#     #x36 #x7F #x36 #x36 #x7F #x36 #x00 #x00)
               (#\$     #x18 #x3E #x60 #x3C #x06 #x7C #x18 #x00)
               (#\%     #x62 #x64 #x08 #x10 #x26 #x46 #x00 #x00)
               (#\&     #x38 #x44 #x38 #x72 #x4C #x4C #x3A #x00)
               (#\'     #x18 #x18 #x30 #x00 #x00 #x00 #x00 #x00)
               (#\(     #x0C #x18 #x30 #x30 #x30 #x18 #x0C #x00)
               (#\)     #x30 #x18 #x0C #x0C #x0C #x18 #x30 #x00)
               (#\*     #x00 #x66 #x3C #xFF #x3C #x66 #x00 #x00)
               (#\+     #x00 #x18 #x18 #x7E #x18 #x18 #x00 #x00)
               (#\,     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x30)
               (#\-     #x00 #x00 #x00 #x7E #x00 #x00 #x00 #x00)
               (#\.     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x00)
               (#\/     #x02 #x04 #x08 #x10 #x20 #x40 #x00 #x00)
               (#\0     #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00)
               (#\1     #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00)
               (#\2     #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00)
               (#\3     #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00)
               (#\4     #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00)
               (#\5     #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00)
               (#\6     #x1C #x30 #x60 #x7C #x66 #x66 #x3C #x00)
               (#\7     #x7E #x66 #x0C #x18 #x18 #x18 #x18 #x00)
               (#\8     #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00)
               (#\9     #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00)
               (#\:     #x00 #x18 #x18 #x00 #x18 #x18 #x00 #x00)
               (#\;     #x00 #x18 #x18 #x00 #x18 #x18 #x30 #x00)
               (#\<     #x0C #x18 #x30 #x60 #x30 #x18 #x0C #x00)
               (#\=     #x00 #x00 #x7E #x00 #x7E #x00 #x00 #x00)
               (#\>     #x30 #x18 #x0C #x06 #x0C #x18 #x30 #x00)
               (#\?     #x3C #x66 #x06 #x1C #x18 #x00 #x18 #x00)
               (#\@     #x3C #x66 #x6E #x6A #x6E #x60 #x3C #x00)
               (#\A     #x18 #x3C #x66 #x66 #x7E #x66 #x66 #x00)
               (#\B     #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00)
               (#\C     #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00)
               (#\D     #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00)
               (#\E     #x7E #x60 #x60 #x7C #x60 #x60 #x7E #x00)
               (#\F     #x7E #x60 #x60 #x7C #x60 #x60 #x60 #x00)
               (#\G     #x3C #x66 #x60 #x6E #x66 #x66 #x3E #x00)
               (#\H     #x66 #x66 #x66 #x7E #x66 #x66 #x66 #x00)
               (#\I     #x3C #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\J     #x1E #x0C #x0C #x0C #x6C #x6C #x38 #x00)
               (#\K     #x66 #x6C #x78 #x70 #x78 #x6C #x66 #x00)
               (#\L     #x60 #x60 #x60 #x60 #x60 #x60 #x7E #x00)
               (#\M     #x63 #x77 #x7F #x6B #x63 #x63 #x63 #x00)
               (#\N     #x66 #x76 #x7E #x7E #x6E #x66 #x66 #x00)
               (#\O     #x3C #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\P     #x7C #x66 #x66 #x7C #x60 #x60 #x60 #x00)
               (#\Q     #x3C #x66 #x66 #x66 #x6A #x6C #x36 #x00)
               (#\R     #x7C #x66 #x66 #x7C #x6C #x66 #x66 #x00)
               (#\S     #x3C #x66 #x60 #x3C #x06 #x66 #x3C #x00)
               (#\T     #x7E #x18 #x18 #x18 #x18 #x18 #x18 #x00)
               (#\U     #x66 #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\V     #x66 #x66 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\W     #x63 #x63 #x63 #x6B #x7F #x77 #x63 #x00)
               (#\X     #x66 #x66 #x3C #x18 #x3C #x66 #x66 #x00)
               (#\Y     #x66 #x66 #x66 #x3C #x18 #x18 #x18 #x00)
               (#\Z     #x7E #x06 #x0C #x18 #x30 #x60 #x7E #x00)
               (#\[     #x3C #x30 #x30 #x30 #x30 #x30 #x3C #x00)
               (#\\     #x40 #x20 #x10 #x08 #x04 #x02 #x00 #x00)
               (#\]     #x3C #x0C #x0C #x0C #x0C #x0C #x3C #x00)
               (#\^     #x18 #x3C #x66 #x00 #x00 #x00 #x00 #x00)
               (#\_     #x00 #x00 #x00 #x00 #x00 #x00 #x7E #x00)
               (#\{     #x0E #x18 #x18 #x70 #x18 #x18 #x0E #x00)
               (#\|     #x18 #x18 #x18 #x00 #x18 #x18 #x18 #x00)
               (#\}     #x70 #x18 #x18 #x0E #x18 #x18 #x70 #x00)
               (#\~     #x36 #x6C #x00 #x00 #x00 #x00 #x00 #x00)
               (#\a     #x00 #x00 #x3C #x06 #x3E #x66 #x3E #x00)
               (#\b     #x60 #x60 #x7C #x66 #x66 #x66 #x7C #x00)
               (#\c     #x00 #x00 #x3C #x66 #x60 #x66 #x3C #x00)
               (#\d     #x06 #x06 #x3E #x66 #x66 #x66 #x3E #x00)
               (#\e     #x00 #x00 #x3C #x66 #x7E #x60 #x3C #x00)
               (#\f     #x1C #x30 #x7C #x30 #x30 #x30 #x30 #x00)
               (#\g     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x3C)
               (#\h     #x60 #x60 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\i     #x18 #x00 #x38 #x18 #x18 #x18 #x3C #x00)
               (#\j     #x0C #x00 #x1C #x0C #x0C #x0C #x6C #x38)
               (#\k     #x60 #x60 #x66 #x6C #x78 #x6C #x66 #x00)
               (#\l     #x38 #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\m     #x00 #x00 #x66 #x7F #x7F #x6B #x63 #x00)
               (#\n     #x00 #x00 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\o     #x00 #x00 #x3C #x66 #x66 #x66 #x3C #x00)
               (#\p     #x00 #x00 #x7C #x66 #x66 #x7C #x60 #x60)
               (#\q     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x06)
               (#\r     #x00 #x00 #x6E #x70 #x60 #x60 #x60 #x00)
               (#\s     #x00 #x00 #x3E #x60 #x3C #x06 #x7C #x00)
               (#\t     #x30 #x30 #x7C #x30 #x30 #x30 #x1C #x00)
               (#\u     #x00 #x00 #x66 #x66 #x66 #x66 #x3E #x00)
               (#\v     #x00 #x00 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\w     #x00 #x00 #x63 #x6B #x7F #x3E #x36 #x00)
               (#\x     #x00 #x00 #x66 #x3C #x18 #x3C #x66 #x00)
               (#\y     #x00 #x00 #x66 #x66 #x66 #x3E #x06 #x3C)
               (#\z     #x00 #x00 #x7E #x0C #x18 #x30 #x7E #x00)))
      (setf (gethash (car entry) tbl)
            (make-array 8 :element-type '(unsigned-byte 8)
                          :initial-contents (cdr entry))))
    tbl))

(defun canvas-draw-char (canvas ch x y scale rgba)
  (let ((glyph (or (gethash ch *font-8x8*)
                   (gethash (char-upcase ch) *font-8x8*)
                   (gethash #\? *font-8x8*))))
    (dotimes (row 8)
      (let ((bits (aref glyph row)))
        (dotimes (col 8)
          (when (logbitp (- 7 col) bits)
            (canvas-fill-rect canvas
                              (+ x (* col scale))
                              (+ y (* row scale))
                              scale scale rgba)))))))

(defun canvas-draw-text (canvas text x y rgba &key (scale 2))
  (let ((cx x)
        (step (* 8 scale)))
    (loop for ch across text do
      (canvas-draw-char canvas ch cx y scale rgba)
      (incf cx step))
    (- cx x)))

;;; ---------------------------------------------------------------------------
;;; Presentation Bounding Boxes & Interactive HUD State
;;; ---------------------------------------------------------------------------

(defstruct presentation-box
  (x 0 :type fixnum)        ;; Screen-space X
  (y 0 :type fixnum)        ;; Screen-space Y
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (object nil)              ;; Live Lisp object (surface-entry, command-descriptor, etc.)
  (ptype t :type symbol)    ;; Presentation type symbol
  (label "" :type simple-string)
  (action-fn nil))          ;; Optional (LAMBDA (HUD ENGINE)) on click

(defstruct (hud-state (:conc-name hud-))
  (hit-boxes nil :type list)
  (hovered-box nil)
  (inspected-object nil)
  (inspected-type nil :type symbol)
  (last-action "Ready. Hover or click any presentation pill." :type simple-string)
  (dirty-p t :type boolean)
  (draw-cursor-p nil :type boolean))

(defun hud-hit-test (hud sx sy)
  "Return the PRESENTATION-BOX under screen coordinates (SX, SY), or NIL."
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b (hud-hit-boxes hud))
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from hud-hit-test b)))
    nil))

(defun hud-find-box-for-object (hud obj)
  (find obj (hud-hit-boxes hud) :key #'presentation-box-object :test #'eq))

(defun hud-handle-pointer-motion (hud engine sx sy)
  "Update hovered presentation and highlight its live Wayland surface if applicable."
  (let* ((box (hud-hit-test hud sx sy))
         (prev (hud-hovered-box hud))
         (changed (not (eq box prev))))
    (setf (hud-hovered-box hud) box)
    (let ((new-hl (if (and box (eq (presentation-box-ptype box) 'desktop-window)
                           (typep (presentation-box-object box) 'surface-entry))
                      (surface-entry-id (presentation-box-object box))
                      +hal-handle-null+)))
      (when (/= new-hl (engine-highlighted-surface-id engine))
        (setf (engine-highlighted-surface-id engine) new-hl
              changed t)))
    (when (or changed (hud-draw-cursor-p hud))
      (setf (hud-dirty-p hud) t))
    box))

(defun hud-handle-click (hud engine sx sy)
  "Handle left-click at screen coordinates (SX, SY) on any presentation pill."
  (let ((box (hud-hit-test hud sx sy)))
    (when box
      (cond
        ((functionp (presentation-box-action-fn box))
         (funcall (presentation-box-action-fn box) hud engine))
        ((and (eq (presentation-box-ptype box) 'desktop-window)
              (typep (presentation-box-object box) 'surface-entry))
         (let ((entry (presentation-box-object box)))
           (setf (hud-inspected-object hud) entry
                 (hud-inspected-type hud) 'desktop-window
                 (engine-focused-surface-id engine) (surface-entry-id entry)
                 (hud-last-action hud)
                 (format nil "> (INSPECT-WINDOW #<DESKTOP-WINDOW ~X ~S>)"
                         (surface-entry-id entry) (surface-entry-title entry)))
           (backend-focus-surface (engine-backend engine) 0 (surface-entry-id entry)))))
      (setf (hud-dirty-p hud) t))
    box))

(defun %truncate-str (s max-chars)
  (if (> (length s) max-chars)
      (concatenate 'string (subseq s 0 (max 0 (- max-chars 2))) "..")
      s))

;;; ---------------------------------------------------------------------------
;;; Symbolics-Inspired Live Presentation Listener + Object/Fault Inspector HUD
;;; ---------------------------------------------------------------------------

(defun render-genera-hud (canvas engine &key (display-name "") hud)
  "Render the live Lisp Presentation Listener, Object/Fault Inspector, and
Context Discovery bar into off-heap CANVAS. When HUD is provided, records
exact screen-space PRESENTATION-BOX hit targets for hover & click interaction."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (ov-rect (engine-overlay-rect engine))
         (ox (truncate (aref ov-rect 0)))
         (oy (truncate (aref ov-rect 1)))
         (hook (engine-layout-hook engine))
         (tripped (guarded-hook-tripped-p hook))
         (active (engine-list-active-surfaces engine))
         (split-x (truncate (* w 60) 100))
         (hovered-obj (and hud (hud-hovered-box hud)
                           (presentation-box-object (hud-hovered-box hud))))
         (hovered-label (and hud (hud-hovered-box hud)
                             (presentation-box-label (hud-hovered-box hud))))
         (ctx-type (cond
                     ((and hud (hud-hovered-box hud)
                           (presentation-box-ptype (hud-hovered-box hud)))
                      (presentation-box-ptype (hud-hovered-box hud)))
                     ((and hud (hud-inspected-type hud))
                      (hud-inspected-type hud))
                     (t 'desktop-window)))
         (cmds (find-commands-for-type ctx-type))
         (boxes '()))
    (flet ((record-box (lx ly bw bh obj ptype label &optional action-fn)
             (when hud
               (push (make-presentation-box :x (+ ox lx) :y (+ oy ly) :w bw :h bh
                                            :object obj :ptype ptype
                                            :label label :action-fn action-fn)
                     boxes))))
      ;; Background + crisp outer Genera frame (crimson pulse if hook tripped!)
      (canvas-clear canvas #x0E121AF0)
      (canvas-stroke-rect canvas 0 0 w h 2 (if tripped #xF7768EFF #x7AA2F7FF))

      ;; Header bar
      (canvas-fill-rect canvas 2 2 (- w 4) 30 #x1A2233FF)
      (canvas-fill-rect canvas 2 32 (- w 4) 2 #x3B4B6BFF)
      (canvas-draw-text canvas
                        (format nil "LISP-DE // SBCL ~A // ~A // ~A"
                                (lisp-implementation-version)
                                display-name
                                (engine-layout-mode engine))
                        12 10 #xE0E8FFFF :scale 2)

      ;; Right-aligned Tier 1 memory & fault telemetry pill
      (let* ((status-str (format nil "FRAMES:~D GC:~DB ARENA:~DB HOOK:~A"
                                 (engine-frame-count engine)
                                 (engine-last-gc-bytes engine)
                                 (engine-last-arena-bytes engine)
                                 (if tripped "FALLBACK" "OK")))
             (pill-w (+ (* (length status-str) 8) 18))
             (pill-x (max 12 (- w pill-w 10)))
             (pill-col (if tripped #xF7768EFF #x9ECE6AFF)))
        (canvas-fill-rect canvas pill-x 6 pill-w 20 #x111622FF)
        (canvas-stroke-rect canvas pill-x 6 pill-w 20 1 pill-col)
        (canvas-draw-text canvas status-str (+ pill-x 9) 12 pill-col :scale 1))

      ;; Vertical divider between Listener (left) and Object/Fault Inspector (right)
      (canvas-fill-rect canvas split-x 34 2 (- h 68) #x2F3B57FF)

      ;; ---------------- LEFT PANE: Presentation Listener ----------------
      (canvas-draw-text canvas "CL-USER> (list-windows)" 12 42 #x7DCFFFFF :scale 2)
      (let ((py 68)
            (max-w (- split-x 24)))
        (if (null active)
            (canvas-draw-text canvas "  NIL ; no Wayland surfaces mapped" 12 py #x7A849EFF :scale 1)
            (dolist (entry active)
              (let* ((hl-p (or (eq entry hovered-obj)
                               (= (surface-entry-id entry)
                                  (engine-highlighted-surface-id engine))))
                     (foc-p (= (surface-entry-id entry) (engine-focused-surface-id engine)))
                     (raw-lbl (format nil "#<DESKTOP-WINDOW ~X ~S ~Dx~D>"
                                      (surface-entry-id entry)
                                      (surface-entry-title entry)
                                      (surface-entry-width entry)
                                      (surface-entry-height entry)))
                     (label (%truncate-str raw-lbl (max 16 (truncate (- max-w 18) 8))))
                     (box-w (min max-w (+ (* (length label) 8) 18)))
                     (bg-col (cond (hl-p #x322818FF)
                                   (foc-p #x1B2B3EFF)
                                   (t #x192030FF)))
                     (bd-col (cond (hl-p #xE0AF68FF)
                                   (foc-p #x7DCFFFFF)
                                   (t #xBB9AF7FF)))
                     (fg-col (if hl-p #xFFE5B4FF #xE6ECFFFF)))
                (canvas-fill-rect canvas 14 py box-w 24 bg-col)
                (canvas-stroke-rect canvas 14 py box-w 24 (if hl-p 2 1) bd-col)
                (canvas-draw-text canvas label 22 (+ py 8) fg-col :scale 1)
                (record-box 14 py box-w 24 entry 'desktop-window label)
                (incf py 30)))))

      ;; Action echo line at bottom of Listener pane
      (when hud
        (let ((echo (%truncate-str (hud-last-action hud) (max 20 (truncate (- split-x 24) 8)))))
          (canvas-draw-text canvas echo 12 (- h 50) #x9ECE6AFF :scale 1)))

      ;; ---------------- RIGHT PANE: Live Object / Fault Inspector ----------------
      (let ((ix (+ split-x 12))
            (iw (- w split-x 22)))
        (cond
          (tripped
           ;; Automatic Fault Recovery Inspector!
           (canvas-fill-rect canvas (- ix 4) 38 (+ iw 4) (- h 76) #x241219FF)
           (canvas-stroke-rect canvas (- ix 4) 38 (+ iw 4) (- h 76) 1 #xF7768EFF)
           (canvas-draw-text canvas "FAULT RECOVERY INSPECTOR" ix 44 #xF7768EFF :scale 1)
           (canvas-draw-text canvas (format nil "HOOK:     ~S (FAULTS: ~D)"
                                            (guarded-hook-name hook)
                                            (guarded-hook-fault-count hook))
                             ix 60 #xFFD0D8FF :scale 1)
           (canvas-draw-text canvas "ROLLBACK: ACTIVE -> LAST-GOOD" ix 74 #x9ECE6AFF :scale 1)
           (canvas-draw-text canvas
                             (%truncate-str (format nil "ERR: ~A"
                                                    (guarded-hook-last-condition-message hook))
                                            (max 16 (truncate iw 8)))
                             ix 90 #xFFE5B4FF :scale 1)
           ;; Clickable [RESET-HOOK] recovery button
           (let* ((btn-lbl "[RESET-HOOK]")
                  (bw (+ (* (length btn-lbl) 8) 16))
                  (hl (equal hovered-label btn-lbl)))
             (canvas-fill-rect canvas ix 112 bw 22 (if hl #x3A2028FF #x28161EFF))
             (canvas-stroke-rect canvas ix 112 bw 22 1 #xF7768EFF)
             (canvas-draw-text canvas btn-lbl (+ ix 8) 119 #xFFFFFFFF :scale 1)
             (record-box ix 112 bw 22 hook 'presentation-object btn-lbl
                         (lambda (h-st eng)
                           (reset-guarded-hook (engine-layout-hook eng))
                           (setf (hud-last-action h-st) "> (RESET-GUARDED-HOOK :LAYOUT-FRAME)")))))
          ((and hud (typep (hud-inspected-object hud) 'surface-entry))
           ;; Live Object Inspector for a DESKTOP-WINDOW!
           (let ((obj (hud-inspected-object hud)))
             (canvas-draw-text canvas "OBJECT INSPECTOR [DESKTOP-WINDOW]" ix 44 #xBB9AF7FF :scale 1)
             (canvas-draw-text canvas (format nil "HANDLE:  0x~X" (surface-entry-id obj))
                               ix 60 #xE0E8FFFF :scale 1)
             (canvas-draw-text canvas (%truncate-str (format nil "APP-ID:  ~S" (surface-entry-app-id obj))
                                                     (max 16 (truncate iw 8)))
                               ix 74 #xE0E8FFFF :scale 1)
             (canvas-draw-text canvas (%truncate-str (format nil "TITLE:   ~S" (surface-entry-title obj))
                                                     (max 16 (truncate iw 8)))
                               ix 88 #xE0E8FFFF :scale 1)
             (canvas-draw-text canvas (format nil "SIZE:    ~Dx~D   FOCUSED: ~A"
                                              (surface-entry-width obj)
                                              (surface-entry-height obj)
                                              (if (= (surface-entry-id obj)
                                                     (engine-focused-surface-id engine))
                                                  "T" "NIL"))
                               ix 102 #x7DCFFFFF :scale 1)
             ;; Clickable [TOGGLE-LAYOUT] action pill inside inspector
             (let* ((next-mode (if (eq (engine-layout-mode engine) :tiled) :master-stack :tiled))
                    (btn-lbl (format nil "[LAYOUT -> ~A]" next-mode))
                    (bw (+ (* (length btn-lbl) 8) 16))
                    (hl (equal hovered-label btn-lbl)))
               (canvas-fill-rect canvas ix 124 bw 22 (if hl #x2B3854FF #x1C2538FF))
               (canvas-stroke-rect canvas ix 124 bw 22 1 #x7DCFFFFF)
               (canvas-draw-text canvas btn-lbl (+ ix 8) 131 #xE6ECFFFF :scale 1)
               (record-box ix 124 bw 22 next-mode 'presentation-object btn-lbl
                           (lambda (h-st eng)
                             (engine-set-layout-mode eng next-mode)
                             (setf (hud-last-action h-st)
                                   (format nil "> (ENGINE-SET-LAYOUT-MODE ~S)" next-mode)))))))
          (t
           (canvas-draw-text canvas "OBJECT INSPECTOR" ix 44 #x7A849EFF :scale 1)
           (canvas-draw-text canvas "Click any #<DESKTOP-WINDOW> pill" ix 64 #x9AA5CEFF :scale 1)
           (canvas-draw-text canvas "to inspect live CLOS/struct slots." ix 78 #x9AA5CEFF :scale 1)
           (canvas-draw-text canvas (format nil "PROTOCOLS: ~D  COMMANDS: ~D"
                                            (length (list-protocols))
                                            (length (list-commands)))
                             ix 104 #x7DCFFFFF :scale 1))))

      ;; ---------------- BOTTOM BAR: Dynamic Context Discovery ----------------
      (let ((bar-y (- h 32))
            (cx 12))
        (canvas-fill-rect canvas 2 bar-y (- w 4) 30 #x151B28FF)
        (canvas-fill-rect canvas 2 (- bar-y 1) (- w 4) 1 #x3B4B6BFF)
        (let ((prefix (format nil "COMMANDS [~A]: " ctx-type)))
          (canvas-draw-text canvas prefix cx (+ bar-y 11) #xE0AF68FF :scale 1)
          (incf cx (* (length prefix) 8)))
        (dolist (c cmds)
          (let* ((lbl (format nil "[~A (~A)]"
                              (command-name c)
                              (or (command-keybinding-hint c) "-")))
                 (cw (+ (* (length lbl) 8) 10)))
            (when (< (+ cx cw) (- w 8))
              (let ((hl (equal hovered-label lbl)))
                (canvas-fill-rect canvas cx (+ bar-y 5) cw 20 (if hl #x302918FF #x1C2232FF))
                (canvas-stroke-rect canvas cx (+ bar-y 5) cw 20 1 (if hl #xFFE5B4FF #xE0AF68FF))
                (canvas-draw-text canvas lbl (+ cx 5) (+ bar-y 11) #xF0C674FF :scale 1)
                (record-box cx (+ bar-y 5) cw 20 c 'presentation-object lbl
                            (lambda (h-st eng)
                              (let ((target (or (hud-inspected-object h-st)
                                                (first (engine-list-active-surfaces eng)))))
                                (when target
                                  (ignore-errors (invoke-command (command-name c) target))
                                  (setf (hud-last-action h-st)
                                        (format nil "> (~A ~S)" (command-name c)
                                                (if (typep target 'surface-entry)
                                                    (surface-entry-title target)
                                                    target))))))))
              (incf cx (+ cw 8))))))

      ;; Optional crisp pointer crosshair indicator inside HUD (great for headless screenshots!)
      (when (and hud (hud-draw-cursor-p hud))
        (let ((lx (- (truncate (engine-pointer-x engine)) ox))
              (ly (- (truncate (engine-pointer-y engine)) oy)))
          (when (and (>= lx 0) (< lx w) (>= ly 0) (< ly h))
            (canvas-fill-rect canvas (- lx 6) ly 13 2 #xFFFFFFFF)
            (canvas-fill-rect canvas lx (- ly 6) 2 13 #xFFFFFFFF)
            (canvas-fill-rect canvas (- lx 2) (- ly 2) 5 5 #xE0AF68FF))))

      (when hud
        (setf (hud-hit-boxes hud) (nreverse boxes)
              (hud-dirty-p hud) nil)))))
