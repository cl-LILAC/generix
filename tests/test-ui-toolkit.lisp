;;;; Run via make test-ui-toolkit. Capture runs in a separate wlroots process.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ui-tests
  (:use #:cl #:generix.ui #:generix.theme #:generix.canvas #:generix.windows
        #:generix.protocol #:generix.tier1 #:generix.hal #:generix.session #:generix.test-helpers))
(in-package #:generix.ui-tests)

(defmacro check (description &body body) `(run-check ,description ,@body))

(defun pixels (canvas)
  (loop for i below (* (canvas-width canvas) (canvas-height canvas))
        collect (sb-sys:sap-ref-32 (canvas-sap canvas) (* i 4))))

(defun clip-tests ()
  (let ((c (make-rgba-canvas 45 30)) (other (make-rgba-canvas 2 2)))
    (unwind-protect
         (progn
           (check "FreeType loaded and the new DSO exports generix_font_draw_clipped"
             (and (ensure-fonts-loaded) (generix.canvas::%clipped-font-available-p)))
           (dolist (path '(:freetype :legacy :bitmap))
             (let ((generix.canvas::*font-regular*
                     (unless (eq path :bitmap) generix.canvas::*font-regular*))
                   (generix.canvas::*clipped-font-available* (eq path :freetype)))
               (flet ((draw ()
                        (canvas-fill-bevel-rect c -3 1 43 24 #x325088aa #x123456ff #x234567ff)
                        (canvas-draw-text c "Generix" 4 1 #xffff8890)))
                 (canvas-clear c #x553322ff)
                 (let ((advance (draw)) (expected (pixels c)))
                   (canvas-clear c #x553322ff)
                   (let ((sentinel (first (pixels c))))
                     (check (format nil "~A nested, partial pixel clip preserves stride, alpha and advance" path)
                       (and (= advance (with-canvas-clip (c -2 6 30 17)
                                         (with-canvas-clip (c 10 0 60 12) (draw))))
                            (loop for y below 30 always
                              (loop for x below 45 for i = (+ (* y 45) x)
                                    always (= (sb-sys:sap-ref-32 (canvas-sap c) (* i 4))
                                              (if (and (<= 10 x 27) (<= 6 y 11))
                                                  (nth i expected) sentinel)))))))))))
           (canvas-clear c 0)
           (catch 'done
             (with-canvas-clip (c 1 1 2 2)
               (canvas-clear other #xffffffff)
               (with-canvas-clip (c 1 1 0 2) (error "empty clip ran"))
               (throw 'done nil)))
           (canvas-clear c #xffffffff)
           (check "clip isolation across canvases and unwind restoration"
             (and (every (lambda (p) (= p #xffffffff)) (pixels c))
                  (every (lambda (p) (= p #xffffffff)) (pixels other)))))
      (destroy-rgba-canvas other) (destroy-rgba-canvas c))))

(sb-alien:define-alien-routine ("generix_font_draw_ascii" test-draw-rgba) sb-alien:int
  (font sb-sys:system-area-pointer) (buf sb-sys:system-area-pointer)
  (w sb-alien:int) (h sb-alien:int) (x sb-alien:int) (y sb-alien:int)
  (color (sb-alien:unsigned 32)) (text (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("generix_font_measure_ascii" measure-octets) sb-alien:int
  (font sb-sys:system-area-pointer) (bytes sb-sys:system-area-pointer))

(defun unicode-tests ()
  (let* ((text "─│┌┐└┘ ⠋⠙⠹⠸ →⇒✓ café") (width 208) (height 28)
         (canvas (make-rgba-canvas width height)) (font generix.canvas::*font-regular*))
    (unwind-protect
         (flet ((draw (s)
                  (canvas-clear canvas 0)
                  (canvas-draw-text canvas s 3 2 #xa05087ff)
                  (pixels canvas)))
           (check "UTF-8 DSO exports fallback registration" (generix.canvas::%unicode-font-available-p))
           (let ((missing (draw (string (code-char #x10ffff)))))
             (dolist (group '("─│┌┐└┘" "⠋⠙⠹⠸" "→⇒✓" "éñç"))
               (let ((glyphs (loop for ch across group collect (draw (string ch)))))
                 (check (format nil "~A has distinct ink for every scalar, including fallback faces" group)
                   (and (= (length group) (length (remove-duplicates glyphs :test #'equal)))
                        (every (lambda (ink) (and (some #'plusp ink) (not (equal ink missing)))) glyphs))))))
           (let ((expected (draw text)) (advance (measure-text text)))
             (canvas-clear canvas 0)
             (check "Unicode BGRA measurement and half-open clip agree with the full rendering"
               (and (= advance (loop for ch across text sum (measure-text (string ch)))
                       (with-canvas-clip (canvas 8 5 104 8)
                         (canvas-draw-text canvas text 3 2 #xa05087ff)))
                    (loop for px in (pixels canvas) for full in expected for i from 0
                          always (= px (if (and (<= 8 (mod i width) 111) (<= 5 (floor i width) 12))
                                           full 0)))))
             (canvas-clear canvas 0)
             (check "Original RGBA ABI draws the same glyphs with red and blue exchanged"
               (and (= advance (test-draw-rgba font (canvas-sap canvas) width height 3 2 #xa05087ff text))
                    (loop for px in (pixels canvas) for bgra in expected
                          always (= px (logior (logand bgra #xff00ff00)
                                               (ash (ldb (byte 8 0) bgra) 16) (ldb (byte 8 16) bgra))))))
             ;; More distinct keys than cache slots, including missing glyphs.
             (measure-text (map 'string #'code-char (loop for cp from #x3000 below #x4500 collect cp)))
             (check "Eviction and reload preserve glyph pixels and advance"
               (and (equal expected (draw text)) (= advance (measure-text text)))))
           (let ((bytes (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(#xf0 #x9f 0))))
             (sb-sys:with-pinned-objects (bytes)
               (check "Truncated UTF-8 recovers at each invalid byte"
                 (= (measure-octets font (sb-sys:vector-sap bytes)) (* 2 (measure-text "�"))))))
           (let ((generix.canvas::*font-fallback-available* nil))
             (check "Legacy DSO receives one replacement per non-ASCII character"
               (and (= (measure-text "a⠋é") (measure-text "a??") (measure-text "a⠋éX" :end 3))
                    (equal (draw "a⠋é") (draw "a??"))))))
      (destroy-rgba-canvas canvas))))

(defun fallback-test ()
  ;; Give the primary a known repertoire and advance independent of distro font versions.
  (uiop:with-temporary-file (:stream out :pathname path :type "bdf")
    (write-line "STARTFONT 2.1
FONT -Generix-Test-Medium-R-Normal--13-130-72-72-C-20-ISO10646-1
SIZE 13 72 72
FONTBOUNDINGBOX 2 13 0 -2
STARTPROPERTIES 5
FONT_ASCENT 11
FONT_DESCENT 2
PIXEL_SIZE 13
CHARSET_REGISTRY \"ISO10646\"
CHARSET_ENCODING \"1\"
ENDPROPERTIES
CHARS 1
STARTCHAR question
ENCODING 63
SWIDTH 154 0
DWIDTH 2 0
BBX 2 1 0 0
BITMAP
C0
ENDCHAR
ENDFONT" out)
    (finish-output out)
    (let* ((primary (generix.canvas::%open-ft-checked (namestring path) 13))
           (fallback (generix.canvas::%find-font-path generix.canvas::*candidate-ui-fonts* '("sans-serif")))
           (reference (generix.canvas::%open-ft-checked fallback 13))
           (canvas (make-rgba-canvas 32 24)))
      (unwind-protect
           (let ((generix.canvas::*font-regular* primary))
             (assert (and primary reference))
             (check "Missing glyph uses the primary replacement before fallback registration"
               (= 2 (measure-text "é")))
             (check "Registering a face replaces a cached miss with its real advance"
               (and (zerop (generix.canvas::%ft-add-fallback primary "/no/such/generix/font.ttf"))
                    (plusp (generix.canvas::%ft-add-fallback primary fallback))
                    (< 2 (measure-text "é"))
                    (= (measure-text "é") (generix.canvas::%ft-measure reference "é"))
                    (= 2 (measure-text "?"))))
             (canvas-clear canvas 0)
             (canvas-draw-text canvas "é" 4 4 #xffffffff)
             (let ((full (pixels canvas)))
               (canvas-clear canvas 0)
               (with-canvas-clip (canvas 5 4 4 16) (canvas-draw-text canvas "é" 4 4 #xffffffff))
               (check "Fallback bitmap obeys the same baseline and pixel clip"
                 (let ((part (pixels canvas)))
                   (and (some #'plusp part) (not (equal part full))
                        (loop for px in part for f in full for i from 0
                              always (= px (if (and (<= 5 (mod i 32) 8) (<= 4 (floor i 32) 19)) f 0))))))))
        (when primary (generix.canvas::%ft-close primary))
        (when reference (generix.canvas::%ft-close reference))
        (destroy-rgba-canvas canvas)))))

(defvar *last-grab* 0)
(defmethod backend-set-input-grab :after ((backend c-hal-backend) mask)
  (setf *last-grab* mask))
(defvar *unwind-motion* nil)
(defvar *activations* 0)
(defun count-activation (node) (declare (ignore node)) (incf *activations*))
(defclass reload-chip (ui-presentation-chip) ())
(defmethod ui-handle-pointer :before ((n reload-chip) phase x y button mods)
  (when (and *unwind-motion* (eq phase :motion)) (throw 'abort-drag :aborted)))

(defun demo (session)
  (let* ((chip (make-instance 'reload-chip :label "NIL   /   Lisp object" :object nil
                                           :primary t :action 'count-activation))
         (field (make-instance 'ui-text-input :value "(describe 'ui-root)"))
         (slider (make-instance 'ui-slider :min 0 :max 100 :value 40))
         (entries (loop for i from 1 to 42 collect
                    (list i (format nil "Result ~2,'0D" i) (format nil "~D" (* i i)))))
         (left (make-instance 'ui-vstack :padding 10 :gap 7 :children
                 (list (make-instance 'ui-label :text "Presentation inspector")
                       chip (make-instance 'ui-divider)
                       (make-instance 'ui-label :text "Listener input") field
                       (make-instance 'ui-label :text "Sample interval") slider
                       (make-instance 'ui-toggle :label "Show history" :value t)
                       (make-instance 'ui-sparkline :samples #(4 22 9 37 19 68 47 93 40 59))
                       (make-instance 'ui-radio-group :options '("Live" "Sandbox") :value "Sandbox"))))
         (scroll (make-instance 'ui-scroll-view :weight 1 :children
                                 (list (make-instance 'ui-table :headers '("Presentation" "Value") :rows entries))))
         (tree (make-instance 'ui-tree :rows '(("UI" "generix.ui" ("node" "ui-node")))))
         (tabs (make-instance 'ui-tab-view :titles '("Results" "System") :children (list scroll tree)))
         (split (make-instance 'ui-split-pane :position 230 :children (list left tabs)))
         (root (make-instance 'ui-root :children (list split)))
         (win (make-native-lisp-window (session-engine session)
                (make-instance 'ui-window-app :root root :title "Generix   /   Presentation Workbench"))))
    (push win (session-native-windows session))
    (invoke-command 'focus-window (window-entry win))
    (dotimes (i 4) (session-step session :timeout-ms 0))
    (values win root split scroll chip field slider tabs tree)))

(defun allocation-gate (name thunk)
  (dotimes (i 64) (funcall thunk))
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (funcall thunk))
    (let ((delta (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "~A: ~D B in 4096 calls" name delta) (zerop delta)))))

(defun chooser-allocation-tests ()
  ;; A quiet session can skip painting. Exercise the three nested text clips directly.
  (let* ((root (make-instance 'ui-root))
         (canvas (make-rgba-canvas 360 30))
         (theme (find-theme :motif-crimson))
         (field (make-instance 'ui-readline-input :value "query"))
         (row (make-instance 'ui-chooser-row :badge "CMD" :label "Search" :detail "Files")))
    (unwind-protect
         (progn
           (ui-layout field 0 0 360 30)
           (ui-layout row 0 0 360 30)
           (allocation-gate "Readline caret render" (lambda () (ui-render field canvas theme root)))
           (allocation-gate "Chooser row render" (lambda () (ui-render row canvas theme root))))
      (destroy-rgba-canvas canvas))))

;; The mock HAL deliberately stores no pixels. Observe the actual upload call
;; on both backends, then independently read back the real compositor output.
(defvar *watched-window* nil)
(defvar *upload* nil)
(defvar *fail-upload* nil)
(defmethod backend-upload-texture :before ((backend c-hal-backend) texture x y w h sap stride)
  (when (and *watched-window* (eql texture (surface-entry-texture-id (window-entry *watched-window*))))
    (setf *upload* (list x y w h (sb-sys:sap-int sap) stride))
    (when *fail-upload* (throw 'failed :failed))))

(defun window-pixels (canvas)
  (let* ((size (* (canvas-width canvas) (canvas-height canvas)))
         (out (make-array size :element-type '(unsigned-byte 32))))
    (dotimes (i size out) (setf (aref out i) (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 i))))))

(defun captured-window (s win)
  (let ((eng (session-engine s)) (entry (window-entry win)))
    (engine-tick eng)
    (multiple-value-bind (rgba width height)
        (backend-capture-rgba (session-backend s) (engine-output-id eng))
      (let* ((x (surface-entry-x entry)) (y (surface-entry-y entry))
             (w (surface-entry-width entry)) (h (surface-entry-height entry))
             (out (make-array (* w h 4) :element-type '(unsigned-byte 8))))
        (assert (and rgba (<= 0 x (- width w)) (<= 0 y (- height h))))
        (dotimes (row h out)
          (let ((start (* 4 (+ x (* width (+ y row))))))
            (replace out rgba :start1 (* 4 row w) :start2 start :end2 (+ start (* 4 w)))))))))

(defun damage-tests (s win root field slider &key readback)
  (let* ((eng (session-engine s)) (canvas (native-window-canvas win))
         (width (canvas-width canvas)) (height (canvas-height canvas))
         (base (sb-sys:sap-int (canvas-sap canvas))) (stride (* 4 width))
         (*watched-window* win) (*upload* nil))
    (labels ((expected (x y w h) (list x y w h (+ base (* 4 x) (* y stride)) stride))
             (upload () (setf *upload* nil) (native-window-sync win eng) *upload*)
             (full-p () (equal *upload* (expected 0 0 width height))))
      (native-window-sync win eng :force t)
      (let ((before (and readback (captured-window s win)))
            (border (sb-sys:sap-ref-32 (canvas-sap canvas) 0)))
        ;; A write outside the dirty rect detects an accidental full paint even
        ;; if the upload arguments and final composited pixels look correct.
        (setf (sb-sys:sap-ref-32 (canvas-sap canvas) 0) (logxor border #xffffff))
        (setf (ui-value slider) (if (= 61 (ui-value slider)) 22 61))
        (check "Single widget uploads its exact sub-SAP and original row stride"
          (and (equal (upload) (expected (ui-draw-x slider root) (ui-draw-y slider root)
                                         (ui-w slider) (ui-h slider)))
               (< (* (ui-w slider) (ui-h slider)) (* width height))
               (= (sb-sys:sap-ref-32 (canvas-sap canvas) 0) (logxor border #xffffff))))
        (setf (sb-sys:sap-ref-32 (canvas-sap canvas) 0) border)
        (let ((partial (window-pixels canvas)) (screen (and readback (captured-window s win))))
          (native-window-sync win eng :force t)
          (check "Partial canvas is byte-identical to a forced full repaint"
            (and (full-p) (equalp partial (window-pixels canvas))))
          (when readback
            (check "Headless wlroots displays changed pixels identical to a full texture upload"
              (and (not (equalp before screen)) (equalp screen (captured-window s win)))))))
      (ui-invalidate field) (ui-invalidate slider)
      (let* ((x (min (ui-draw-x field root) (ui-draw-x slider root)))
             (y (min (ui-draw-y field root) (ui-draw-y slider root)))
             (r (max (+ (ui-draw-x field root) (ui-w field)) (+ (ui-draw-x slider root) (ui-w slider))))
             (b (max (+ (ui-draw-y field root) (ui-h field)) (+ (ui-draw-y slider root) (ui-h slider)))))
        (check "Two invalidations union into one bounding rectangle"
          (equal (upload) (expected x y (- r x) (- b y)))))
      (ui-invalidate slider)
      (ui-invalidate field :layout t)
      (ui-invalidate slider)
      (upload)
      (check "Pending layout damage takes precedence over widget damage" (full-p))
      (ui-invalidate slider)
      (let ((layouts (ui-layout-count root)))
        (set-active-theme (active-theme))
        (upload)
        (check "Theme generation promotes damage and recomputes layout"
          (and (full-p) (> (ui-layout-count root) layouts))))
      (ui-invalidate slider)
      (let ((*fail-upload* t))
        (check "Interrupted partial upload preserves pending damage" (eq :failed (catch 'failed (upload)))))
      (upload)
      (check "Retry repairs the entire backing texture" (full-p))
      (ui-invalidate slider)
      (check "Reload succeeds with a pending sub-rectangle" (invoke-command 'reload-generix nil))
      (upload)
      (check "Reload of an existing window promotes pending damage to a full upload" (full-p))
      (let* ((entry (window-entry win)) (original-width (surface-entry-width entry))
             (old-texture (surface-entry-texture-id entry)) (new-width (+ width 13)))
        (unwind-protect
             (progn
               (ui-invalidate slider)
               (setf (surface-entry-width entry) new-width)
               (upload)
               (check "Resize replaces the texture and uploads all rows from its new canvas"
                 (and (/= old-texture (surface-entry-texture-id entry))
                      (equal *upload* (list 0 0 new-width height
                                            (sb-sys:sap-int (canvas-sap (native-window-canvas win)))
                                            (* new-width 4))))))
          (setf (surface-entry-width entry) original-width)
          (native-window-sync win eng))))))

(defun session-tests (s)
  (multiple-value-bind (win root split scroll chip field slider tabs tree) (demo s)
    (let* ((eng (session-engine s)) (be (session-backend s)) (entry (window-entry win)))
      (labels ((pump () (session-step s :timeout-ms 0))
               (motion (x y)
                 (hal-inject-pointer-motion be (float (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 1f0)
                                               (float (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 1f0))
                 (pump))
               (button (b state &optional (mods 0)) (hal-inject-pointer-button be b state mods) (pump))
               (key (code sym mods state) (hal-inject-key be code sym mods state) (pump))
               (point (node) (motion (+ (ui-x node) 5) (+ (ui-y node) 5))))
        (check "native and foreign window protocol coverage"
          (and (protocol-compliance-report 'window-protocol 'native-lisp-window)
               (protocol-compliance-report 'window-protocol 'foreign-wayland-window)))
        (check "bound NIL and unbound presentation differ"
          (and (ui-object-bound-p chip) (null (ui-object chip))
               (not (ui-object-bound-p field)) (eq field (ui-object field))))
        (point chip) (button 272 1)
        (check "press captures without activation" (and (zerop *activations*) (eq chip (generix.session::capture-target s))))
        (check "capture combines keyboard and pointer grabs" (= *last-grab* (logior +hal-grab-pointer+ +hal-grab-keyboard+)))
        (motion -50 -50) (button 273 0)
        (check "unrelated release leaves original capture" (eq chip (generix.session::capture-target s)))
        (button 272 0)
        (check "outside release cancels activation and clears capture"
          (and (zerop *activations*) (null (generix.session::capture-target s))))
        (check "release restores the native keyboard grab" (= *last-grab* +hal-grab-keyboard+))
        (point chip) (button 272 1)
        (let ((*unwind-motion* t))
          ;; Direct dispatch isolates nonlocal control transfer from the HAL arena.
          (check "nonlocal exit cancels capture"
            (and (eq :aborted (catch 'abort-drag
                                (generix.session::%handle-workspace-input s :pointer-motion 0 0 0 0)))
                 (null (generix.session::capture-target s)))))
        (button 272 0)
        (point chip) (button 272 1) (button 272 0)
        (check "one click, one activation" (= 1 *activations*))
        (key 15 #xff09 0 1) (key 15 #xff09 0 0)
        (check "Tab traverses to text field" (eq field (ui-focused-node root)))
        (key 15 #xfe20 1 1) (key 15 #xfe20 1 0)
        (check "ISO_Left_Tab reverses traversal" (eq chip (ui-focused-node root)))
        (key 28 #xff0d 0 1)
        (check "action keys never arm repeat" (not (generix.session::%session-repeat-active-p s)))
        (key 28 #xff0d 0 0)
        (ui-focus root field)
        ;; Choose visibly different timings. Bound each deadline by the two
        ;; clock reads around the input, without sleeping through either.
        (let* ((delay (find-setting :keyboard-repeat-delay))
               (rate (find-setting :keyboard-repeat-rate))
               (old-delay (setting-value :keyboard-repeat-delay))
               (old-rate (setting-value :keyboard-repeat-rate))
               (delay-owner (setting-modified-by delay))
               (rate-owner (setting-modified-by rate))
               (generix.protocol::*setting-change-hook* nil))
          (unwind-protect
               (progn
                 (setf (setting-value :keyboard-repeat-delay) 1000)
                 (let ((start (get-internal-real-time)))
                   (key 30 #x61 0 1)
                   (check "native repeat honors the initial delay in milliseconds"
                     (<= start (- (generix.session::%session-repeat-next-ts s)
                                  internal-time-units-per-second)
                         (get-internal-real-time))))
                 (setf (setting-value :keyboard-repeat-rate) 10
                       (generix.session::%session-repeat-next-ts s) 0)
                 (let ((start (get-internal-real-time)))
                   (generix.session::%tick-key-repeat s)
                   (check "the next native repeat uses the live rate in Hz"
                     (<= start (- (generix.session::%session-repeat-next-ts s)
                                  (truncate internal-time-units-per-second 10))
                         (get-internal-real-time)))))
            (funcall #'(setf setting-value) old-delay :keyboard-repeat-delay :by delay-owner)
            (funcall #'(setf setting-value) old-rate :keyboard-repeat-rate :by rate-owner)))
        (check "text repeat belongs to exact node and physical key" (and (eq field (generix.session::repeat-target s))
                                                                        (eq win (generix.session::repeat-window s))))
        (key 31 #x61 0 0)
        (check "release of another physical key preserves repeat" (generix.session::%session-repeat-active-p s))
        (ui-focus root chip)
        (check "moving widget focus disarms repeat" (not (generix.session::%session-repeat-active-p s)))
        (point slider) (button 272 1) (motion (+ (ui-w root) 200) -20) (button 272 0)
        (check "drag outside window clamps slider" (= 100 (ui-value slider)))
        (point chip) (button 272 1) (setf (ui-visible-p chip) nil)
        (check "hide clears pointer and keyboard ownership immediately"
          (and (null (generix.session::capture-target s)) (null (ui-focused-node root))))
        (setf (ui-visible-p chip) t) (pump)
        (motion (+ (ui-x split) (ui-sash-position split) 2) 40) (button 272 1)
        (motion 262 40) (button 272 0)
        (check "sash retains grab offset" (= 260 (ui-sash-position split)))
        (multiple-value-bind (extent arrow pos thumb travel range) (generix.ui::scrollbar-geometry scroll :y)
          (declare (ignore arrow travel))
          (motion (+ (ui-x scroll) (ui-w scroll) -5) (+ (ui-y scroll) pos (floor thumb 2)))
          (button 272 1)
          (check "scrollbar thumb owns pointer" (eq scroll (generix.session::capture-target s)))
          (motion (ui-x scroll) (+ (ui-y scroll) extent 100)) (button 272 0)
          (check "thumb drag reaches maximum scroll" (= range (ui-scroll-y scroll))))
        (point scroll)
        (generix.session::%handle-workspace-input s :pointer-axis 0f0 -1f0 -1 0)
        (let ((start (ui-scroll-y scroll)))
          (dotimes (i 4) (generix.session::%handle-workspace-input s :pointer-axis 0f0 -0.25f0 0 0))
          (check "four fractional wheel events yield one pixel" (= (1- start) (ui-scroll-y scroll))))
        (check "scrolled-out row cannot hit through tab header"
          (eq tabs (ui-hit-test root (+ (ui-x tabs) 5) (+ (ui-y tabs) 4))))
        (setf (ui-selected-index tabs) 1) (pump)
        (point (first (ui-children tree))) (button 272 1) (button 272 0)
        (check "tree expansion materializes children" (= 2 (length (ui-children tree))))
        (setf (ui-selected-index tabs) 0) (pump)
        (point chip) (button 272 1) (invoke-command 'switch-activity :web)
        (check "activity switch cancels capture" (null (generix.session::capture-window s)))
        (invoke-command 'switch-activity :dev) (pump)
        (point chip) (button 272 1) (invoke-command 'lock-session nil)
        (check "lock cancels capture" (null (generix.session::capture-window s)))
        (button 272 0) (invoke-command 'unlock-session nil)
        (point chip) (button 274 1) (button 274 0)
        (let ((table (generix.apps:listener-app-splice-table (native-window-app (session-listener-win s)))))
          (check "ordinary middle click splices the actual NIL" (equal '(nil t) (multiple-value-list (gethash 1 table)))))
        (invoke-command 'close-window (window-entry (session-listener-win s))) (pump)
        (point chip) (button 273 1 #x40) (button 273 0 #x40)
        (check "Super+right click opens inspector with NIL target"
          (and (native-window-live-p (session-inspector-win s))
               (null (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))))))
        (invoke-command 'close-window (window-entry (session-inspector-win s))) (pump)
        (point chip) (button 272 1)
        (let ((old-layout (ui-layout-count root)) (sash (ui-sash-position split)) (offset (ui-scroll-y scroll)))
          (eval '(defclass reload-chip (ui-presentation-chip) ((version :initform 2 :reader chip-version))))
          (check "reload-generix succeeds" (invoke-command 'reload-generix nil))
          (sb-ext:gc :full t)
          (pump)
          (check "reload repairs existing instances and transient state"
            (and (= 2 (funcall 'chip-version chip)) (eq chip (ui-focused-node root))
                 (eq root (ui-app-root (native-window-app win)))
                 (= sash (ui-sash-position split)) (= offset (ui-scroll-y scroll))
                 (> (ui-layout-count root) old-layout) (null (generix.session::capture-window s)))))
        (generix.notifications:dismiss-notification :all) (pump)
        (let ((layout (ui-layout-count root)) (paint (ui-paint-count root)) (upload (ui-upload-count root)))
          (allocation-gate "Tier 1 forced layout/commit" (lambda () (engine-tick eng)))
          (let ((frames (engine-frame-count eng)))
            (allocation-gate "whole idle session-step" #'pump)
            (check "no redundant layout, paint, upload or idle commit"
              (and (= layout (ui-layout-count root)) (= paint (ui-paint-count root))
                   (= upload (ui-upload-count root)) (= frames (engine-frame-count eng)))))
          (setf (ui-value slider) 28) (pump) (pump)
          (check "paint-only invalidation repaints and uploads once"
            (and (= layout (ui-layout-count root)) (= (1+ paint) (ui-paint-count root))
                 (= (1+ upload) (ui-upload-count root)))))
        (damage-tests s win root field slider)
        (generix.notifications:dismiss-notification :all) (pump)
        (point chip) (button 272 1)
        (let ((parent (ui-parent chip)))
          (ui-detach chip)
          (check "detaching a captured widget clears ownership immediately"
            (null (generix.session::capture-window s)))
          (ui-attach parent chip))
        (pump) (point chip) (button 272 1) (window-close-request win eng)
        (check "direct header close cancels capture" (null (generix.session::capture-target s)))))))

(defun cross-foreign-window (session win root slider)
  ;; Exercise event-ring routing with an actual mapped client on an isolated wl_display.
  ;; The peer is the in-tree wl_shm client, so this needs no installed terminal or GPU.
  (let* ((eng (session-engine session)) (backend (session-backend session))
         (peer "build/wl-bridge-client")
         (client (progn
                   (assert (probe-file peer) ()
                           "~A is missing. make test-ui-toolkit builds it." peer)
                   (sb-ext:run-program "/usr/bin/env"
                     (list "-u" "DISPLAY" (format nil "WAYLAND_DISPLAY=~A" (backend-display-name backend))
                           peer "UI capture peer")
                     :wait nil :output nil :error nil))))
    (unwind-protect
         (labels ((pump () (dotimes (i 3) (session-step session :timeout-ms 16)))
                  (point (x y) (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0)) (pump))
                  (button (state) (hal-inject-pointer-button backend 272 state 0) (pump)))
           (let ((foreign (loop repeat 150 do (pump)
                                thereis (find :foreign (engine-list-active-surfaces eng) :key #'surface-entry-kind))))
             (assert foreign () "Foreign capture peer failed to map")
             (pump)
             (let ((entry (window-entry win)))
               (point (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x slider) 5)
                      (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y slider) 5)))
             (button 1)
             (check "wlroots input ring starts a slider capture" (eq slider (generix.session::capture-target session)))
             (point (+ (surface-entry-x foreign) (floor (surface-entry-width foreign) 2))
                    (+ (surface-entry-y foreign) (floor (surface-entry-height foreign) 2)))
             (check "capture survives crossing onto the mapped foreign peer"
               (and (eq foreign (engine-surface-at-point eng (engine-pointer-x eng) (engine-pointer-y eng)))
                    (eq slider (generix.session::capture-target session))))
             (button 0)
             (check "release over the foreign peer completes the native drag"
               (null (generix.session::capture-window session)))))
      (when (sb-ext:process-alive-p client) (sb-ext:process-kill client 15))
      (sb-ext:process-wait client)
      (sb-ext:process-close client))))

(defun capture-demo (session)
  (multiple-value-bind (win root split scroll chip field slider) (demo session)
    (declare (ignore split scroll chip))
    (damage-tests session win root field slider :readback t)
    (generix.notifications:dismiss-notification :all)
    (dotimes (i 5) (session-step session :timeout-ms 16) (sleep 0.02))
    (capture-session-png session "build/ui-toolkit-demo.png")
    (cross-foreign-window session win root slider)))

(defun font-discovery-test ()
  (let* ((tmp (uiop:ensure-directory-pathname
               (format nil "/tmp/generix-font-test-~D/" (get-universal-time))))
         (ref-mono (generix.canvas::%find-font-path generix.canvas::*candidate-mono-fonts* '("monospace")))
         (ref-ui   (generix.canvas::%find-font-path generix.canvas::*candidate-ui-fonts* '("sans-serif")))
         (saved-env (uiop:getenv "GENERIX_FONT_DIR")))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "GenerixCADRMono-Regular.ttf" tmp))
           (dolist (pair (list (cons "GenerixCADRMono-Regular.ttf" ref-mono)
                               (cons "GenerixCADRMono-Bold.ttf" ref-mono)
                               (cons "GenerixCADRUI-Regular.ttf" ref-ui)
                               (cons "GenerixCADRUI-Bold.ttf" ref-ui)))
             (uiop:copy-file (cdr pair) (merge-pathnames (car pair) tmp)))
           (setf (uiop:getenv "GENERIX_FONT_DIR") (uiop:native-namestring tmp))
           (check "reload-fonts resolves Generix CADR files from GENERIX_FONT_DIR"
             (and (reload-fonts)
                  (let ((paths (active-font-paths)))
                    (and (search "GenerixCADRMono-Regular.ttf" (or (getf paths :mono) ""))
                         (search "GenerixCADRMono-Bold.ttf" (or (getf paths :mono-bold) ""))
                         (search "GenerixCADRUI-Regular.ttf" (or (getf paths :ui) ""))
                         (search "GenerixCADRUI-Bold.ttf" (or (getf paths :ui-bold) "")))))))
      (setf (uiop:getenv "GENERIX_FONT_DIR") (or saved-env ""))
      (reload-fonts)
      (uiop:delete-directory-tree tmp :validate t :if-does-not-exist :ignore))))

(with-checks ("UI toolkit")
  ;; Reproduce a text capability probe before the first desktop opens.
  (unless generix.canvas::*font-lib-loaded*
    (generix.canvas::%unicode-font-available-p))
  (let* ((capture (uiop:getenvp "GENERIX_UI_CAPTURE"))
         (s (make-workspace-session :library (if capture "build/libhal_wlroots.so" "build/libhal_mock.so")
                                    :headless-p t :nested-p nil :width 760 :height 540
                                    :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (if capture (capture-demo s) (progn (clip-tests) (unicode-tests) (fallback-test) (font-discovery-test) (chooser-allocation-tests) (session-tests s)))
      (destroy-desktop-session s))))
