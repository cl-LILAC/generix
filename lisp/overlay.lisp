(in-package #:lisp-de.overlay)

;;; ---------------------------------------------------------------------------
;;; Optional FreeType2 Anti-Aliased Font Helper (build/liblispde_font.so)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("lispde_font_open" %ft-open)
    sb-sys:system-area-pointer
  (path sb-alien:c-string)
  (px-size sb-alien:int))

(sb-alien:define-alien-routine ("lispde_font_close" %ft-close)
    sb-alien:void
  (font sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("lispde_font_measure_ascii" %ft-measure)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (text sb-alien:c-string))

(sb-alien:define-alien-routine ("lispde_font_draw_ascii" %ft-draw)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (rgba-buf sb-sys:system-area-pointer)
  (buf-w sb-alien:int)
  (buf-h sb-alien:int)
  (x sb-alien:int)
  (y sb-alien:int)
  (rgba-u32 (sb-alien:unsigned 32))
  (text sb-alien:c-string))

(defvar *font-lib-loaded* nil)
(defvar *font-regular* nil)  ;; 13px crisp monospace
(defvar *font-large* nil)    ;; 15px crisp header/prompt monospace

(defparameter *candidate-mono-fonts*
  '("/usr/share/fonts/TTF/Hack-Regular.ttf"
    "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
    "/usr/share/fonts/TTF/MesloLGLNerdFontMono-Regular.ttf"
    "/usr/share/fonts/TTF/JetBrainsMono-Regular.ttf"))

(defun load-font-library (&optional (path "build/liblispde_font.so"))
  (handler-case
      (let ((truename (namestring (truename path))))
        (unless *font-lib-loaded*
          (sb-alien:load-shared-object truename :dont-save t)
          (setf *font-lib-loaded* t))
        t)
    (error () nil)))

(defun ensure-fonts-loaded (&optional (lib-path "build/liblispde_font.so"))
  (when (and (not *font-regular*) (load-font-library lib-path))
    (let ((ttf (find-if #'probe-file *candidate-mono-fonts*)))
      (when ttf
        (let ((f13 (%ft-open ttf 13))
              (f15 (%ft-open ttf 15)))
          (unless (sb-sys:sap= f13 (sb-sys:int-sap 0))
            (setf *font-regular* f13))
          (unless (sb-sys:sap= f15 (sb-sys:int-sap 0))
            (setf *font-large* f15))))))
  (not (null *font-regular*)))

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
;;; Built-In 8x8 Fallback Bitmap Font (Used if FreeType2 is unavailable)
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

(defun %draw-char-bitmap (canvas ch x y scale rgba)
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

(defun %measure-text (text &key (scale 1))
  (let ((font (if (>= scale 2) *font-large* *font-regular*)))
    (if font
        (%ft-measure font text)
        (* (length text) 8 scale))))

(defun canvas-draw-text (canvas text x y rgba &key (scale 1))
  "Draw TEXT using crisp anti-aliased FreeType2 when loaded, falling back to 8x8 bitmap."
  (let ((font (if (>= scale 2) *font-large* *font-regular*)))
    (if font
        (%ft-draw font (canvas-sap canvas)
                  (canvas-width canvas) (canvas-height canvas)
                  x y rgba text)
        (let ((cx x)
              (step (* 8 scale)))
          (loop for ch across text do
            (%draw-char-bitmap canvas ch cx y scale rgba)
            (incf cx step))
          (- cx x)))))

;;; ---------------------------------------------------------------------------
;;; Presentation Bounding Boxes, Listener Scrollback & Interactive HUD State
;;; ---------------------------------------------------------------------------

(defstruct presentation-box
  (x 0 :type fixnum)        ;; Screen-space X
  (y 0 :type fixnum)        ;; Screen-space Y
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (object nil)              ;; Live Lisp object
  (ptype t :type symbol)    ;; Presentation type symbol
  (label "" :type simple-string)
  (action-fn nil))          ;; Optional (LAMBDA (HUD ENGINE)) on click

(defstruct listener-entry
  (input "" :type simple-string)
  (output-label "" :type simple-string)
  (objects nil :type list)  ;; List of (OBJECT PTYPE LABEL) presentation pills
  (error-p nil :type boolean))

(defstruct (hud-state (:conc-name hud-))
  (hit-boxes nil :type list)
  (hovered-box nil)
  (inspected-object nil)
  (inspected-type nil :type symbol)
  (right-tab :inspector :type symbol) ;; :inspector | :docs | :workers
  (probe-mode-p nil :type boolean)
  (listener-focused-p nil :type boolean)
  (input-buffer "" :type simple-string)
  (splice-table (make-hash-table :test #'eql))
  (next-splice-id 0 :type fixnum)
  (history nil :type list)
  (last-action "Ready. Click CL-USER> prompt to type, or click any presentation pill." :type simple-string)
  (dirty-p t :type boolean)
  (draw-cursor-p nil :type boolean))

(defun hud-push-history (hud input output-label &key objects error-p)
  (push (make-listener-entry :input input
                             :output-label output-label
                             :objects objects
                             :error-p error-p)
        (hud-history hud))
  (when (> (length (hud-history hud)) 12)
    (setf (hud-history hud) (subseq (hud-history hud) 0 12)))
  (setf (hud-dirty-p hud) t))

(defun hud-splice-presentation (hud obj label)
  "Splice live Lisp object OBJ into the active Listener input buffer via (%OBJ N)."
  (let ((sid (incf (hud-next-splice-id hud))))
    (setf (gethash sid (hud-splice-table hud)) obj)
    (setf (hud-input-buffer hud)
          (concatenate 'string (hud-input-buffer hud)
                       (format nil "(%obj ~D)" sid))
          (hud-last-action hud) (format nil "Spliced ~A as (%obj ~D)" label sid)
          (hud-dirty-p hud) t)
    sid))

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

(defun hud-find-box-by-label (hud label)
  (find label (hud-hit-boxes hud) :key #'presentation-box-label :test #'string=))

(defun hud-handle-pointer-motion (hud engine sx sy)
  "Update hovered presentation and highlight its live Wayland surface if applicable."
  (let* ((box (hud-hit-test hud sx sy))
         (prev (hud-hovered-box hud))
         (changed (not (eq box prev))))
    (setf (hud-hovered-box hud) box)
    (let ((new-hl
            (cond
              ((and box (eq (presentation-box-ptype box) 'desktop-window)
                    (typep (presentation-box-object box) 'surface-entry))
               (surface-entry-id (presentation-box-object box)))
              ((hud-probe-mode-p hud)
               (let ((surf (engine-surface-at-point engine sx sy)))
                 (if surf (surface-entry-id surf) +hal-handle-null+)))
              (t +hal-handle-null+))))
      (when (/= new-hl (engine-highlighted-surface-id engine))
        (setf (engine-highlighted-surface-id engine) new-hl
              changed t)))
    (when (or changed (hud-draw-cursor-p hud))
      (setf (hud-dirty-p hud) t))
    box))

(defun hud-handle-click (hud engine sx sy)
  "Handle left-click at screen coordinates (SX, SY) on HUD pills or live windows."
  (let ((box (hud-hit-test hud sx sy)))
    (cond
      (box
       (cond
         ;; Actionable UI pill (tabs, buttons, prompt box, context commands)
         ((functionp (presentation-box-action-fn box))
          (funcall (presentation-box-action-fn box) hud engine))
         ;; Splicing mode: Listener focused with partial expression -> splice live object!
         ((and (hud-listener-focused-p hud)
               (> (length (hud-input-buffer hud)) 0)
               (presentation-box-object box))
          (hud-splice-presentation hud
                                   (presentation-box-object box)
                                   (presentation-box-label box)))
         ;; Inspect / focus DESKTOP-WINDOW
         ((and (eq (presentation-box-ptype box) 'desktop-window)
               (typep (presentation-box-object box) 'surface-entry))
          (let ((entry (presentation-box-object box)))
            (setf (hud-inspected-object hud) entry
                  (hud-inspected-type hud) 'desktop-window
                  (hud-right-tab hud) :inspector
                  (engine-focused-surface-id engine) (surface-entry-id entry)
                  (hud-last-action hud)
                  (format nil "> (INSPECT-WINDOW #<DESKTOP-WINDOW ~X ~S>)"
                          (surface-entry-id entry) (surface-entry-title entry)))
            (backend-focus-surface (engine-backend engine) 0 (surface-entry-id entry))))
         ;; Inspect any other presentation object (setting, protocol, worker, result)
         ((presentation-box-object box)
          (setf (hud-inspected-object hud) (presentation-box-object box)
                (hud-inspected-type hud) (presentation-box-ptype box)
                (hud-right-tab hud) :inspector
                (hud-last-action hud)
                (format nil "> (INSPECT ~A)" (presentation-box-label box)))))
       (setf (hud-dirty-p hud) t)
       box)
      ;; Click outside HUD: Visual Probe OR Click-to-Focus on real Wayland window!
      (t
       (let ((surf (engine-surface-at-point engine sx sy)))
         (when surf
           (cond
             ((hud-probe-mode-p hud)
              (setf (hud-probe-mode-p hud) nil
                    (hud-listener-focused-p hud) nil
                    (hud-inspected-object hud) surf
                    (hud-inspected-type hud) 'desktop-window
                    (hud-right-tab hud) :inspector
                    (engine-highlighted-surface-id engine) (surface-entry-id surf)
                    (hud-last-action hud)
                    (format nil "PROBED #<DESKTOP-WINDOW ~X ~S at (~D,~D) ~Dx~D>"
                            (surface-entry-id surf) (surface-entry-title surf)
                            (surface-entry-x surf) (surface-entry-y surf)
                            (surface-entry-width surf) (surface-entry-height surf))
                    (hud-dirty-p hud) t)
              (backend-set-input-grab (engine-backend engine) +hal-grab-none+))
             (t
              (setf (hud-listener-focused-p hud) nil
                    (engine-focused-surface-id engine) (surface-entry-id surf)
                    (hud-dirty-p hud) t)
              (backend-set-input-grab (engine-backend engine) +hal-grab-none+)
              (backend-focus-surface (engine-backend engine) 0 (surface-entry-id surf))))))
       nil))))

(defun %truncate-str (s max-chars)
  (if (> (length s) max-chars)
      (concatenate 'string (subseq s 0 (max 0 (- max-chars 2))) "..")
      s))

;;; ---------------------------------------------------------------------------
;;; Symbolics-Inspired Genera HUD: Listener + Inspector + Doc Examiner + Workers
;;; ---------------------------------------------------------------------------

(defun render-genera-hud (canvas engine &key (display-name "") hud)
  "Render the interactive Presentation Listener (left), tabbed Object Inspector /
Document Examiner / Worker Monitor (right), and Context Discovery bar (bottom)."
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (ov-rect (engine-overlay-rect engine))
         (ox (truncate (aref ov-rect 0)))
         (oy (truncate (aref ov-rect 1)))
         (hook (engine-layout-hook engine))
         (tripped (guarded-hook-tripped-p hook))
         (probe-p (and hud (hud-probe-mode-p hud)))
         (active (engine-list-active-surfaces engine))
         (split-x (truncate (* w 56) 100))
         (right-tab (if tripped :inspector (if hud (hud-right-tab hud) :inspector)))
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
      ;; Outer frame (crimson if hook tripped, amber if Visual Probe active, blue normal)
      (canvas-clear canvas #x0D1119F2)
      (canvas-stroke-rect canvas 0 0 w h 2
                          (cond (tripped #xF7768EFF)
                                (probe-p #xE0AF68FF)
                                (t #x7AA2F7FF)))

      ;; ---------------- HEADER BAR ----------------
      (canvas-fill-rect canvas 2 2 (- w 4) 30 #x171F30FF)
      (canvas-fill-rect canvas 2 32 (- w 4) 2 #x344363FF)
      (canvas-draw-text canvas
                        (format nil "LISP-DE // SBCL ~A // ~A // ~A~A"
                                (lisp-implementation-version)
                                display-name
                                (engine-layout-mode engine)
                                (if probe-p " [PROBE MODE]" ""))
                        12 8 (if probe-p #xE0AF68FF #xE0E8FFFF) :scale 2)

      ;; Right-aligned telemetry pill + [PROBE] button
      (let* ((status-str (format nil "FRAMES:~D  GC:~DB  ARENA:~DB  HOOK:~A"
                                 (engine-frame-count engine)
                                 (engine-last-gc-bytes engine)
                                 (engine-last-arena-bytes engine)
                                 (if tripped "FALLBACK" "OK")))
             (pill-w (+ (%measure-text status-str :scale 1) 18))
             (pill-x (max 12 (- w pill-w 10)))
             (pill-col (if tripped #xF7768EFF #x9ECE6AFF)))
        (canvas-fill-rect canvas pill-x 6 pill-w 20 #x101521FF)
        (canvas-stroke-rect canvas pill-x 6 pill-w 20 1 pill-col)
        (canvas-draw-text canvas status-str (+ pill-x 9) 9 pill-col :scale 1))

      ;; Vertical divider
      (canvas-fill-rect canvas split-x 34 2 (- h 66) #x2C3854FF)

      ;; ---------------- LEFT PANE: Interactive Presentation Listener ----------------
      (let* ((lw (- split-x 24))
             (prompt-focused (and hud (hud-listener-focused-p hud)))
             (prompt-text (format nil "CL-USER> ~A~A"
                                  (if hud (hud-input-buffer hud) "(list-windows)")
                                  (if prompt-focused "_" ""))))
        ;; Clickable prompt box
        (canvas-fill-rect canvas 10 38 (+ lw 4) 24 (if prompt-focused #x1B263BFF #x131926FF))
        (canvas-stroke-rect canvas 10 38 (+ lw 4) 24 1 (if prompt-focused #x7DCFFFFF #x2F3B57FF))
        (canvas-draw-text canvas (%truncate-str prompt-text (max 20 (truncate lw 8)))
                          16 42 #x7DCFFFFF :scale 2)
        (record-box 10 38 (+ lw 4) 24 :listener-prompt 'presentation-object "[PROMPT]"
                    (lambda (h-st eng)
                      (setf (hud-listener-focused-p h-st) t
                            (hud-last-action h-st) "Listener focused. Type expression & press Enter (click pills to splice).")
                      (backend-set-input-grab (engine-backend eng) +hal-grab-keyboard+)))

        ;; Scrollback / Live Presentations
        (let ((py 68)
              (max-y (- h 54)))
          ;; If Listener has evaluated history entries, show recent history first
          (when (and hud (hud-history hud))
            (dolist (entry (subseq (hud-history hud) 0 (min 2 (length (hud-history hud)))))
              (when (< py (- max-y 26))
                (canvas-draw-text canvas
                                  (%truncate-str (format nil "> ~A" (listener-entry-input entry))
                                                 (max 20 (truncate lw 8)))
                                  14 py #x7A849EFF :scale 1)
                (incf py 16)
                (if (listener-entry-objects entry)
                    (let ((px 18))
                      (dolist (obj-spec (listener-entry-objects entry))
                        (destructuring-bind (obj ptype lbl) obj-spec
                          (let* ((hl-p (eq obj hovered-obj))
                                 (tlbl (%truncate-str lbl 38))
                                 (bw (min (- lw 12) (+ (%measure-text tlbl :scale 1) 14))))
                            (when (< (+ px bw) (- split-x 8))
                              (canvas-fill-rect canvas px py bw 20 (if hl-p #x322818FF #x192336FF))
                              (canvas-stroke-rect canvas px py bw 20 1
                                                  (cond (hl-p #xE0AF68FF)
                                                        ((eq ptype 'worker-result) #x9ECE6AFF)
                                                        ((eq ptype 'desktop-setting) #x7DCFFFFF)
                                                        (t #xBB9AF7FF)))
                              (canvas-draw-text canvas tlbl (+ px 7) (+ py 3)
                                                (if hl-p #xFFE5B4FF #xE6ECFFFF) :scale 1)
                              (record-box px py bw 20 obj ptype tlbl)
                              (incf px (+ bw 6))))))
                      (incf py 24))
                    (progn
                      (canvas-draw-text canvas
                                        (%truncate-str (listener-entry-output-label entry)
                                                       (max 20 (truncate lw 8)))
                                        18 py (if (listener-entry-error-p entry) #xF7768EFF #x9ECE6AFF) :scale 1)
                      (incf py 18))))))

          ;; Always render live DESKTOP-WINDOW presentations for instant hover/click access
          (if (null active)
              (when (< py max-y)
                (canvas-draw-text canvas "  NIL ; no Wayland surfaces mapped" 14 py #x7A849EFF :scale 1))
              (dolist (entry active)
                (when (< py (- max-y 18))
                  (let* ((hl-p (or (eq entry hovered-obj)
                                   (= (surface-entry-id entry)
                                      (engine-highlighted-surface-id engine))))
                         (foc-p (= (surface-entry-id entry) (engine-focused-surface-id engine)))
                         (raw-lbl (format nil "#<DESKTOP-WINDOW ~X ~S ~Dx~D>"
                                          (surface-entry-id entry)
                                          (surface-entry-title entry)
                                          (surface-entry-width entry)
                                          (surface-entry-height entry)))
                         (label (%truncate-str raw-lbl (max 20 (truncate (- lw 18) 8))))
                         (box-w (min lw (+ (%measure-text label :scale 1) 18)))
                         (bg-col (cond (hl-p #x322818FF)
                                       (foc-p #x1B2B3EFF)
                                       (t #x192030FF)))
                         (bd-col (cond (hl-p #xE0AF68FF)
                                       (foc-p #x7DCFFFFF)
                                       (t #xBB9AF7FF)))
                         (fg-col (if hl-p #xFFE5B4FF #xE6ECFFFF)))
                    (canvas-fill-rect canvas 14 py box-w 22 bg-col)
                    (canvas-stroke-rect canvas 14 py box-w 22 (if hl-p 2 1) bd-col)
                    (canvas-draw-text canvas label 22 (+ py 4) fg-col :scale 1)
                    (record-box 14 py box-w 22 entry 'desktop-window label)
                    (incf py 26))))))

        ;; Action echo line at bottom of Listener pane
        (when hud
          (let ((echo (%truncate-str (hud-last-action hud) (max 20 (truncate lw 8)))))
            (canvas-draw-text canvas echo 12 (- h 49) #x9ECE6AFF :scale 1))))

      ;; ---------------- RIGHT PANE: Tabs + Inspector / Docs / Workers ----------------
      (let ((ix (+ split-x 10))
            (iw (- w split-x 20)))
        ;; Tab header row: [INSPECTOR] [DOCS] [WORKERS]
        (let ((tx ix))
          (dolist (tab-spec '((:inspector "[INSPECTOR]")
                              (:docs      "[DOCS]")
                              (:workers   "[WORKERS]")))
            (destructuring-bind (tkey tlbl) tab-spec
              (let* ((active-tab (eq right-tab tkey))
                     (hl (equal hovered-label tlbl))
                     (tw (+ (%measure-text tlbl :scale 1) 14)))
                (canvas-fill-rect canvas tx 38 tw 20
                                  (cond (active-tab #x25324EFF) (hl #x202A40FF) (t #x141A28FF)))
                (canvas-stroke-rect canvas tx 38 tw 20 1
                                    (if active-tab #x7DCFFFFF #x344363FF))
                (canvas-draw-text canvas tlbl (+ tx 7) 41
                                  (if active-tab #xFFFFFFFF #x9AA5CEFF) :scale 1)
                (record-box tx 38 tw 20 tkey 'presentation-object tlbl
                            (lambda (h-st eng)
                              (declare (ignore eng))
                              (setf (hud-right-tab h-st) tkey
                                    (hud-last-action h-st) (format nil "Switched right pane -> ~A" tkey))))
                (incf tx (+ tw 6))))))

        ;; Right pane body
        (let ((by 64))
          (cond
            ;; 1) FAULT RECOVERY INSPECTOR (overrides when circuit breaker tripped)
            (tripped
             (canvas-fill-rect canvas (- ix 2) by (+ iw 2) (- h by 36) #x241219FF)
             (canvas-stroke-rect canvas (- ix 2) by (+ iw 2) (- h by 36) 1 #xF7768EFF)
             (canvas-draw-text canvas "FAULT RECOVERY INSPECTOR" (+ ix 4) (+ by 6) #xF7768EFF :scale 1)
             (canvas-draw-text canvas (format nil "HOOK: ~S (FAULTS: ~D)  ROLLBACK: LAST-GOOD"
                                              (guarded-hook-name hook)
                                              (guarded-hook-fault-count hook))
                               (+ ix 4) (+ by 24) #xFFD0D8FF :scale 1)
             (canvas-draw-text canvas
                               (%truncate-str (format nil "ERR: ~A"
                                                      (guarded-hook-last-condition-message hook))
                                              (max 20 (truncate iw 8)))
                               (+ ix 4) (+ by 42) #xFFE5B4FF :scale 1)
             (let* ((btn-lbl "[RESET-HOOK]")
                    (bw (+ (%measure-text btn-lbl :scale 1) 16))
                    (hl (equal hovered-label btn-lbl)))
               (canvas-fill-rect canvas (+ ix 4) (+ by 66) bw 22 (if hl #x3A2028FF #x28161EFF))
               (canvas-stroke-rect canvas (+ ix 4) (+ by 66) bw 22 1 #xF7768EFF)
               (canvas-draw-text canvas btn-lbl (+ ix 12) (+ by 70) #xFFFFFFFF :scale 1)
               (record-box (+ ix 4) (+ by 66) bw 22 hook 'presentation-object btn-lbl
                           (lambda (h-st eng)
                             (reset-guarded-hook (engine-layout-hook eng))
                             (setf (hud-last-action h-st) "> (RESET-GUARDED-HOOK :LAYOUT-FRAME)")))))

            ;; 2) DOCUMENT EXAMINER TAB (Option B)
            ((eq right-tab :docs)
             (let ((dy by))
               (canvas-draw-text canvas "LIVE DOCUMENT EXAMINER" ix dy #xE0AF68FF :scale 1)
               (incf dy 18)
               ;; Protocols
               (dolist (p (list-protocols))
                 (multiple-value-bind (ok missing)
                     (protocol-compliance-report (protocol-name p) 'c-hal-backend)
                   (let* ((lbl (format nil "PROTOCOL ~A (~D ops, ~A)"
                                       (protocol-name p) (length (protocol-operations p))
                                       (if (and ok (null missing)) "100% OK" "PARTIAL")))
                          (bw (min iw (+ (%measure-text lbl :scale 1) 12))))
                     (canvas-fill-rect canvas ix dy bw 18 #x162033FF)
                     (canvas-stroke-rect canvas ix dy bw 18 1 #x7AA2F7FF)
                     (canvas-draw-text canvas (%truncate-str lbl (truncate iw 8)) (+ ix 6) (+ dy 2) #xE0E8FFFF :scale 1)
                     (record-box ix dy bw 18 p 'desktop-protocol lbl)
                     (incf dy 22))))
               ;; Live Settings (clickable to inspect/tweak!)
               (dolist (s (list-settings))
                 (when (< dy (- h 46))
                   (let* ((lbl (format nil "SETTING ~S = ~S (by ~S)"
                                       (setting-name s) (setting-value (setting-name s))
                                       (setting-modified-by s)))
                          (bw (min iw (+ (%measure-text lbl :scale 1) 12))))
                     (canvas-fill-rect canvas ix dy bw 18 #x142228FF)
                     (canvas-stroke-rect canvas ix dy bw 18 1 #x7DCFFFFF)
                     (canvas-draw-text canvas (%truncate-str lbl (truncate iw 8)) (+ ix 6) (+ dy 2) #xC0F0FFFF :scale 1)
                     (record-box ix dy bw 18 s 'desktop-setting lbl)
                     (incf dy 22))))
               ;; Summary footer
               (when (< dy (- h 38))
                 (canvas-draw-text canvas
                                   (format nil "COMMANDS: ~D  PTYPES: ~D  (click any item to inspect)"
                                           (length (list-commands))
                                           (length (list-presentation-types)))
                                   ix dy #x9AA5CEFF :scale 1))))

            ;; 3) WORKERS TAB (Option C: Layer 2 Out-of-Core SBCL Images)
            ((eq right-tab :workers)
             (let ((wy by)
                   (ws (list-workers)))
               (canvas-draw-text canvas "LAYER 2 ISOLATED SBCL WORKERS" ix wy #x9ECE6AFF :scale 1)
               (incf wy 18)
               (if (null ws)
                   (canvas-draw-text canvas "No active worker images. Run (spawn-worker \"bg\") in Listener."
                                     ix wy #x9AA5CEFF :scale 1)
                   (dolist (wk ws)
                     (when (< wy (- h 52))
                       (let* ((st (worker-status wk))
                              (col (case st
                                     (:ready #x9ECE6AFF)
                                     (:busy #xE0AF68FF)
                                     (t #xF7768EFF)))
                              (lbl (format nil "WORKER ~S pid=~D ~DMB ~A jobs=~D"
                                           (worker-name wk) (worker-pid wk)
                                           (worker-memory-mb wk) st (worker-job-count wk)))
                              (kw 54)
                              (bw (max 80 (- iw kw 6))))
                         (canvas-fill-rect canvas ix wy bw 20 #x171E2EFF)
                         (canvas-stroke-rect canvas ix wy bw 20 1 col)
                         (canvas-draw-text canvas (%truncate-str lbl (max 12 (truncate (- bw 10) 8)))
                                           (+ ix 6) (+ wy 3) col :scale 1)
                         (record-box ix wy bw 20 wk 'worker-handle lbl)
                         ;; Clickable [KILL] button when worker is alive
                         (when (member st '(:ready :busy))
                           (let ((kx (+ ix bw 6)))
                             (canvas-fill-rect canvas kx wy kw 20 #x2E161EFF)
                             (canvas-stroke-rect canvas kx wy kw 20 1 #xF7768EFF)
                             (canvas-draw-text canvas "[KILL]" (+ kx 4) (+ wy 3) #xFFD0D8FF :scale 1)
                             (record-box kx wy kw 20 wk 'presentation-object
                                         (format nil "[KILL:~A]" (worker-name wk))
                                         (lambda (h-st eng)
                                           (declare (ignore eng))
                                           (kill-worker wk)
                                           (setf (hud-last-action h-st)
                                                 (format nil "> (KILL-WORKER ~S) -> SIGKILL sent; core untouched"
                                                         (worker-name wk)))))))
                         (incf wy 24)))))))

            ;; 4) OBJECT INSPECTOR TAB
            ((and hud (typep (hud-inspected-object hud) 'surface-entry))
             (let ((obj (hud-inspected-object hud)))
               (canvas-draw-text canvas "OBJECT INSPECTOR [DESKTOP-WINDOW]" ix by #xBB9AF7FF :scale 1)
               (canvas-draw-text canvas (format nil "HANDLE: 0x~X   POS: (~D,~D) ~Dx~D"
                                                (surface-entry-id obj)
                                                (surface-entry-x obj) (surface-entry-y obj)
                                                (surface-entry-width obj) (surface-entry-height obj))
                                 ix (+ by 18) #xE0E8FFFF :scale 1)
               (canvas-draw-text canvas (%truncate-str (format nil "APP-ID: ~S   TITLE: ~S"
                                                               (surface-entry-app-id obj)
                                                               (surface-entry-title obj))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 34) #xE0E8FFFF :scale 1)
               (canvas-draw-text canvas (format nil "FOCUSED: ~A   GAP: ~Dpx"
                                                (if (= (surface-entry-id obj)
                                                       (engine-focused-surface-id engine))
                                                    "T" "NIL")
                                                (truncate (engine-window-gap engine)))
                                 ix (+ by 50) #x7DCFFFFF :scale 1)
               (let* ((next-mode (if (eq (engine-layout-mode engine) :tiled) :master-stack :tiled))
                      (btn-lbl (format nil "[LAYOUT -> ~A]" next-mode))
                      (bw (+ (%measure-text btn-lbl :scale 1) 16))
                      (hl (equal hovered-label btn-lbl)))
                 (canvas-fill-rect canvas ix (+ by 72) bw 22 (if hl #x2B3854FF #x1C2538FF))
                 (canvas-stroke-rect canvas ix (+ by 72) bw 22 1 #x7DCFFFFF)
                 (canvas-draw-text canvas btn-lbl (+ ix 8) (+ by 76) #xE6ECFFFF :scale 1)
                 (record-box ix (+ by 72) bw 22 next-mode 'presentation-object btn-lbl
                             (lambda (h-st eng)
                               (engine-set-layout-mode eng next-mode)
                               (setf (hud-last-action h-st)
                                     (format nil "> (ENGINE-SET-LAYOUT-MODE ~S)" next-mode)))))))

            ((and hud (typep (hud-inspected-object hud) 'setting-descriptor))
             (let* ((s (hud-inspected-object hud))
                    (sname (setting-name s))
                    (val (setting-value sname)))
               (canvas-draw-text canvas (format nil "SETTING INSPECTOR [~S]" sname) ix by #x7DCFFFFF :scale 1)
               (canvas-draw-text canvas (format nil "VALUE: ~S  (DEFAULT: ~S, BY: ~S)"
                                                val (setting-default-value s) (setting-modified-by s))
                                 ix (+ by 18) #xE0E8FFFF :scale 1)
               (canvas-draw-text canvas (%truncate-str (setting-documentation s) (max 16 (truncate iw 8)))
                                 ix (+ by 36) #x9AA5CEFF :scale 1)
               (when (and (integerp val) (eq sname :window-gap))
                 (let ((b1 "[GAP +8]") (b2 "[GAP -8]"))
                   (canvas-fill-rect canvas ix (+ by 60) 80 22 #x1C2538FF)
                   (canvas-stroke-rect canvas ix (+ by 60) 80 22 1 #x7DCFFFFF)
                   (canvas-draw-text canvas b1 (+ ix 8) (+ by 64) #xFFFFFFFF :scale 1)
                   (record-box ix (+ by 60) 80 22 :gap-inc 'presentation-object b1
                               (lambda (h-st eng)
                                 (declare (ignore eng))
                                 (let ((nv (min 64 (+ (setting-value :window-gap) 8))))
                                   (setf (setting-value :window-gap :by :inspector) nv
                                         (hud-last-action h-st) (format nil "> (SETF (SETTING-VALUE :WINDOW-GAP) ~D)" nv)))))
                   (canvas-fill-rect canvas (+ ix 88) (+ by 60) 80 22 #x1C2538FF)
                   (canvas-stroke-rect canvas (+ ix 88) (+ by 60) 80 22 1 #x7DCFFFFF)
                   (canvas-draw-text canvas b2 (+ ix 96) (+ by 64) #xFFFFFFFF :scale 1)
                   (record-box (+ ix 88) (+ by 60) 80 22 :gap-dec 'presentation-object b2
                               (lambda (h-st eng)
                                 (declare (ignore eng))
                                 (let ((nv (max 0 (- (setting-value :window-gap) 8))))
                                   (setf (setting-value :window-gap :by :inspector) nv
                                         (hud-last-action h-st) (format nil "> (SETF (SETTING-VALUE :WINDOW-GAP) ~D)" nv)))))))))

            ((and hud (typep (hud-inspected-object hud) 'protocol-descriptor))
             (let ((p (hud-inspected-object hud)))
               (canvas-draw-text canvas (format nil "PROTOCOL [~A]" (protocol-name p)) ix by #x7AA2F7FF :scale 1)
               (canvas-draw-text canvas (%truncate-str (format nil "SRC: ~A" (protocol-source-location p))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 18) #x9ECE6AFF :scale 1)
               (canvas-draw-text canvas (format nil "OPERATIONS: ~D generics" (length (protocol-operations p)))
                                 ix (+ by 36) #xE0E8FFFF :scale 1)))

            ((and hud (typep (hud-inspected-object hud) 'worker-eval-result))
             (let ((r (hud-inspected-object hud)))
               (canvas-draw-text canvas (format nil "WORKER RESULT [~A] (~Dms)"
                                                (worker-eval-result-worker-name r)
                                                (worker-eval-result-elapsed-ms r))
                                 ix by #x9ECE6AFF :scale 1)
               (canvas-draw-text canvas (%truncate-str (format nil "EXPR: ~A" (worker-eval-result-expr r))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 18) #x9AA5CEFF :scale 1)
               (canvas-draw-text canvas (%truncate-str (format nil "VAL:  ~A" (worker-eval-result-value-str r))
                                                       (max 16 (truncate iw 8)))
                                 ix (+ by 36) #xE0E8FFFF :scale 1)))

            (t
             (canvas-draw-text canvas "OBJECT INSPECTOR" ix by #x7A849EFF :scale 1)
             (canvas-draw-text canvas "Click any pill, or press Super+? to probe any window."
                               ix (+ by 20) #x9AA5CEFF :scale 1)
             (canvas-draw-text canvas (format nil "PROTOCOLS: ~D  COMMANDS: ~D  SETTINGS: ~D  WORKERS: ~D"
                                              (length (list-protocols))
                                              (length (list-commands))
                                              (length (list-settings))
                                              (length (list-workers)))
                               ix (+ by 40) #x7DCFFFFF :scale 1)))))

      ;; ---------------- BOTTOM BAR: Dynamic Context Discovery ----------------
      (let ((bar-y (- h 32))
            (cx 12))
        (canvas-fill-rect canvas 2 bar-y (- w 4) 30 #x141A27FF)
        (canvas-fill-rect canvas 2 (- bar-y 1) (- w 4) 1 #x344363FF)
        (let ((prefix (format nil "COMMANDS [~A]: " ctx-type)))
          (canvas-draw-text canvas prefix cx (+ bar-y 8) #xE0AF68FF :scale 1)
          (incf cx (+ (%measure-text prefix :scale 1) 4)))
        (dolist (c cmds)
          (let* ((lbl (format nil "[~A (~A)]"
                              (command-name c)
                              (or (command-keybinding-hint c) "-")))
                 (cw (+ (%measure-text lbl :scale 1) 12)))
            (when (< (+ cx cw) (- w 8))
              (let ((hl (equal hovered-label lbl)))
                (canvas-fill-rect canvas cx (+ bar-y 5) cw 20 (if hl #x302918FF #x1C2232FF))
                (canvas-stroke-rect canvas cx (+ bar-y 5) cw 20 1 (if hl #xFFE5B4FF #xE0AF68FF))
                (canvas-draw-text canvas lbl (+ cx 6) (+ bar-y 8) #xF0C674FF :scale 1)
                (record-box cx (+ bar-y 5) cw 20 c 'desktop-command lbl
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
              (incf cx (+ cw 6))))))

      ;; Optional crisp pointer crosshair indicator inside HUD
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
