;;;; Browsing stays beside the output. Page changes must not touch the clock,
;;;; the shader program, or an editor buffer until a patch is actually chosen.
(in-package #:generix.afterimage)

(defclass catalog (ui-node)
  ((app :initarg :app :reader catalog-app)
   (panel :accessor panel)
   (search :accessor query-field)
   (counter :initform (ui-lbl "" :font :mono-small :min-w 38) :reader counter)
   (mode :initform :controls :accessor catalog-mode)
   (group :initform :all :accessor catalog-group)
   (miniature :initform nil :accessor miniature)
   (refresh-at :initform 0 :accessor refresh-at)
   (items :initform #() :accessor items)
   (index :initform 0 :accessor item-index)
   (start :initform 0 :accessor page-start)
   (grab :initform nil :accessor grab)
   (cache :initform (make-hash-table :test #'equal) :reader thumbs))
  (:default-initargs :id :catalog :min-h 96 :weight 1 :focusable-p t))

(defclass catalog-query (ui-text-input)
  ((catalog :initarg :catalog :reader results)))

(defstruct entry kind id key name subtitle role trace)
(declaim (ftype function browse-library filter-entries warm-page stop-mini))

(defun draft-state (app)
  (list (editor-text (graph-editor app)) (draft-source app)
        (link-settings (current-patch app)) (board-layout (board app))))

(defun mark-clean (app)
  (setf (clean-state app) (draft-state app) (pending-confirmation app) nil))

(defun confirm-switch (app action &optional overwrite)
  ;; A second click authorizes only the very same action on the same draft.
  (let* ((state (draft-state app)) (request (list action state)))
    (cond ((or (and (not overwrite) (equal state (clean-state app)))
               (equal request (pending-confirmation app)))
           (setf (pending-confirmation app) nil)
           t)
          (t (setf (pending-confirmation app) request)
             (message-line app
               (if overwrite "That name is taken. Click Save again to replace it or choose a new name."
                   "Unsaved changes. Save first or click the same patch again to discard this draft."))
             nil))))

(defun request-save (app)
  (let ((name (ui-value (patch-name app))))
    (when (or (not (ignore-errors (probe-file (patch-path name))))
              (equal name (loaded-name app))
              (confirm-switch app (list :save name) t))
      (store-draft app))))

(defun set-patch-name (app name)
  (setf (ui-value (patch-name app)) name)
  (ui-text-set-caret (patch-name app) (length name)))

;; The signal names match Corona so one can compare the same patch driving
;; different programs. Each preset opens as ordinary editable source.
(defparameter *studio-presets*
  '(("Corona" "Ribbon of light" nil)
    ("Loom" "Interlaced waves"
     "(let* ((x (* 6.0 (.x xy))) (y (* 7.0 (.y xy)))
            (k (+ (* 2.2 x) (* 1.7 (sin (+ y u-time)))))
            (w (- y (* warp (cos (+ (* 1.6 x) u-time)))))
            (f (sin (+ (* 3.0 w) (* 2.0 (sin k)) (* 0.6 u-time))))
            (d (abs (- f (* radius 2.1))))
            (silk (/ (+ 0.035 (* glow 0.05)) (+ 0.07 d)))
            (c (+ 0.5 (* 0.5 (cos (+ hue w (* 1.3 (sin k)) (vec3 0.1 1.7 3.3)))))))
        (vec4 (+ (vec3 0.022 0.018 0.058) (* c c silk 1.4)) 1.0))")
    ("Meridian" "Polar compass"
     "(let* ((r (length xy)) (a (atan (.y xy) (.x xy)))
            (p (+ (* 12.0 a) (* 4.0 (cos (+ (* 9.0 r) (* u-time 0.6))) warp)))
            (d (- r (+ radius (* 0.07 (cos p)))))
            (rings (cos (- (* 54.0 d) (* u-time 1.5))))
            (v (* glow (+ 0.25 (pow (abs rings) 9.0)) (exp (* -7.0 (abs d)))))
            (ink (+ hue (* 2.0 r) (* 0.7 (sin p))))
            (c (+ (vec3 0.45 0.56 0.6) (* 0.55 (cos (+ ink (vec3 2.4 0.0 4.9)))))))
        (vec4 (+ (vec3 0.01 0.04 0.06) (* c v 1.8)) 1.0))")
    ("Embers" "Moving cells"
     "(let* ((p (* xy 12.0))
            (x (+ (.x p) (* warp (cos (+ (.y p) u-time)))))
            (y (+ (.y p) (* u-time 1.4)))
            (d (length (- (fract (vec2 x y)) 0.5)))
            (twinkle (+ 0.56 (* 0.44 (sin (+ (* 7.0 (floor x)) (* 3.4 (floor y)) u-time)))))
            (l (* glow twinkle (exp (* -9.0 (abs (- d (* radius twinkle)))))))
            (c (+ 0.52 (* 0.48 (cos (+ hue (* 0.35 (.x p)) (vec3 0.0 1.9 3.1)))))))
        (vec4 (+ (vec3 0.033 0.012 0.04) (* c l 2.15)) 1.0))")
    ("Kepler" "Orbital paths"
     "(let* ((r (length xy)) (a (atan (.y xy) (.x xy)))
            (b (+ a (* 0.35 u-time))) (v (cos (+ (* 4.0 b) (* warp (sin (* 3.0 a))))))
            (d (- r (* radius (+ 0.8 (* 0.55 v)))))
            (f (/ 0.006 (+ 0.006 (abs d))))
            (trail (* glow f (+ 1.6 (cos (+ (* 7.0 b) u-time)))))
            (c (+ 0.5 (* 0.5 (cos (+ hue (* 4.0 r) (vec3 3.9 1.8 0.1)))))))
        (vec4 (+ (vec3 0.014 0.013 0.056) (* c trail 2.6)) 1.0))")
    ("Prism" "Folded horizon"
     "(let* ((p (* (abs xy) 6.0))
            (x (.x p)) (y (.y p))
            (q (+ (* x 1.6) (* 0.58 u-time)))
            (d (- y (* 3.0 radius) (* warp (sin q)) (* 0.16 (sin (* 4.0 q)))))
            (l (* glow (exp (* -2.3 (abs d))) (+ 0.67 (* 0.5 (cos (* 31.0 d))))))
            (c (+ 0.5 (* 0.5 (cos (+ hue (* 2.0 d) x (vec3 0.0 4.1 2.0)))))))
        (vec4 (+ (vec3 0.018 0.025 0.045) (* c l 1.9)) 1.0))")))

(defun preset-patch (name)
  (let ((spec (assoc name *picture-presets* :test #'string=)))
    (when spec (return-from preset-patch (build-example spec))))
  (let* ((preset (or (assoc name *studio-presets* :test #'string=) (error "No preset named ~A" name)))
         (body (third preset)))
    (if body
        (compile-patch (corona-graph)
                       (format nil "(define-shader :~(~A~)~%  ~A~%  (let* ((xy (/ (* (- uv 0.5) u-resolution) (min (.x u-resolution) (.y u-resolution)))))~%    ~A))"
                               name (subseq *corona* (search "(:uniforms" *corona*) (search "  (let*" *corona*)) body)
                       *corona-links*)
        (factory-patch))))

(defun open-preset (app name)
  (when (confirm-switch app (list :factory name))
    (install-patch app (preset-patch name) :replace-text t)
    (set-patch-name app name)
    (message-line app (format nil "~A | Change any connection or open GLisp to edit the picture." name))
    t))

(defun restore-factory (app)
  (with-board-errors ((board app)) (open-preset app "Corona")))

(defun start-empty (app)
  (with-board-errors ((board app))
    (when (confirm-switch app :new)
      (install-patch app (empty-patch) :replace-text t)
      (set-patch-name app "Untitled")
      (browse-library app :modules)
      (message-line app "Choose a generator like Plasma. Add Kaleidoscope, then click Controls to play.")
      t)))

;;; Thumbnails are bounded, disposable and never used to load a patch.
;;; Saved files are not executed in order to display a gallery.
(defconstant +thumb-w+ 96)
(defconstant +thumb-h+ 64)

(defun patch-picture (patch)
  (let ((view (make-instance 'display-view :playing-p nil))
        (root (make-instance 'ui-root))
        (canvas (make-rgba-canvas (+ +thumb-w+ 4) (+ +thumb-h+ 4)))
        (out nil))
    (unwind-protect
         (progn
           (configure-view view patch)
           (setf (shader-view-prefer-tier0-p view) nil (shader-view-time view) 1.75f0)
           (loop for pair in (signals view)
                 do (setf (cdr pair) (case (car pair) (:punch .7f0) (:high .5f0) (t .33f0))))
           (ui-attach root view)
           (ui-layout view 0 0 (+ +thumb-w+ 4) (+ +thumb-h+ 4))
           (ui-render view canvas (active-theme) root)
           (when (shader-view-canvas view)
             (setf out (make-rgba-canvas +thumb-w+ +thumb-h+))
             (blit-bgra-canvas-scaled out (shader-view-canvas view) 0 0 +thumb-w+ +thumb-h+))
           out)
      (release-view view)
      (destroy-rgba-canvas canvas))))

(defun thumb-file (name)
  (let ((path (patch-path name)))
    (merge-pathnames (make-pathname :name (pathname-name path) :type "bgra")
                     (merge-pathnames "thumbnails/" (patch-directory)))))

(defun thumb-bytes ()
  (make-array (* +thumb-h+ +thumb-w+ 4) :element-type '(unsigned-byte 8)))

(defun read-thumbnail (name)
  (with-open-file (in (thumb-file name) :if-does-not-exist nil :element-type '(unsigned-byte 8))
    (when (and in (= (file-length in) (* +thumb-h+ +thumb-w+ 4)))
      (let ((bytes (thumb-bytes)))
        (when (= (read-sequence bytes in) (length bytes))
          (let ((out (make-rgba-canvas +thumb-w+ +thumb-h+)))
            (dotimes (i (length bytes) out)
              (setf (sb-sys:sap-ref-8 (canvas-sap out) i) (aref bytes i)))))))))

(defun save-thumbnail (app name)
  (handler-case
      (let* ((lib (library-pane app)) (file (thumb-file name))
             (image (patch-picture (current-patch app))))
        (when image
          (unwind-protect
               (let ((bytes (thumb-bytes)))
                 (dotimes (i (length bytes))
                   (setf (aref bytes i) (sb-sys:sap-ref-8 (canvas-sap image) i)))
                 (ensure-directories-exist file)
                 (uiop:with-temporary-file (:stream out :pathname tmp :directory (uiop:pathname-directory-pathname file)
                                             :element-type '(unsigned-byte 8) :prefix ".picture-" :type "tmp")
                   (write-sequence bytes out)
                   (close out)
                   (uiop:rename-file-overwriting-target tmp file))
                 (when lib
                   (when (> (hash-table-count (thumbs lib)) 48) (close-library app))
                   (let* ((key (cons :saved name)) (old (gethash key (thumbs lib))))
                     (when old (destroy-rgba-canvas old))
                     (setf (gethash key (thumbs lib)) image image nil))
                   (when (eq (catalog-mode lib) :patches) (filter-entries lib))))
            (when image (destroy-rgba-canvas image)))))
    (error (c) (message-line app (format nil "Patch intact. Thumbnail unavailable | ~A" c)))))

(defun close-library (app)
  (let ((lib (library-pane app)))
    (when lib
      (stop-mini lib)
      (maphash (lambda (key thumb) (declare (ignore key)) (when thumb (destroy-rgba-canvas thumb)))
               (thumbs lib))
      (clrhash (thumbs lib)))))

(defparameter *module-hints*
  '((:sine "Slow oscillator" :kw) (:envelope "Attack & release" :num)
    (:smooth "Soften motion" :kw) (:scale "Gain & offset" :ok)
    (:mix "Blend two signals" :def) (:onset "Catch transients" :warn)
    (:offset "Shift level" :str) (:clamp "Limit range" :str)
    (:constant "Fixed value" :accent) (:band "Frequency level" :ok)
    (:fft "Split frequencies" :def) (:audio "Stereo input" :def)))

(defun module-trace (op)
  ;; Draw the response to the same test pulses in each card. Scroll these
  ;; traces on the actual audio clock. They do not start additional readers.
  (let ((v (floats +trace-length+)) (level 0f0))
    (dotimes (i +trace-length+ v)
      (let* ((s (/ (mod i 64) 64f0))
             (peak (if (< s .09) 1f0 0f0))
             (wave (+ .5f0 (* .44f0 (sin (* +tau+ s))))))
        (setf level (+ (* .82f0 level) (* .18f0 peak))
              (aref v i)
              (case op
                (:sine wave) (:constant .45f0) (:envelope (exp (* -4f0 s)))
                (:smooth level) (:mix (* .6f0 (+ wave (* .6f0 level))))
                (:onset peak) (:offset (+ .4f0 (* .55f0 wave))) (:scale (* .6f0 wave))
                (:clamp (clamp-to wave .28f0 .72f0))
                (:fft (if (zerop (mod i 8)) wave .04f0))
                (:band (* wave wave)) (otherwise (+ .5f0 (* wave .4f0 (sin (* 32f0 s)))))))))))

(defun module-entries (app)
  (declare (ignore app))
  (append
   (loop for brush in *brushes* for op = (brush-op brush) for group = (brush-group brush)
         collect (make-entry :id op :key (cons :brush op) :name (brush-name brush) :kind group
                             :subtitle (brush-hint brush) :role (group-role group)))
   (loop for (id name) in *module-types*
         for spec = (assoc id *module-hints*)
         collect (make-entry :id id :name name :kind :signal :subtitle (second spec)
                             :role (third spec) :trace (module-trace id)))))

(defun gallery-entries ()
  (append (loop for path in (uiop:directory-files (patch-directory) "*.sexp")
                for name = (pathname-name path)
                when (ignore-errors (patch-path name))
                  collect (make-entry :id name :key (cons :saved name) :name name :kind :saved
                                      :subtitle "Saved" :role :ok))
          (loop for (name hint) in (append *picture-presets* *studio-presets*)
                collect (make-entry :id name :key (cons :factory name) :name name :kind :factory
                                    :subtitle hint :role :kw))))

(defun page-size (lib)
  (* 2 (clamp-to (floor (ui-h lib) 52) 1 5)))

(defun match-entry (query entry)
  (or (search query (entry-name entry) :test #'char-equal)
      (search query (entry-subtitle entry) :test #'char-equal)
      (search query (symbol-name (entry-kind entry)) :test #'char-equal)))

(defun warm-page (lib)
  (when (member (catalog-mode lib) '(:patches :modules))
    (let ((cache (thumbs lib)))
      (when (> (hash-table-count cache) 48) (close-library (catalog-app lib)))
      (loop for i from (page-start lib) below (min (length (items lib)) (+ (page-start lib) (page-size lib)))
            for entry = (svref (items lib) i) for key = (entry-key entry)
            when (and key (not (nth-value 1 (gethash key cache)))) do
              (setf (gethash key cache)
                    (ignore-errors
                      (case (entry-kind entry)
                        (:saved (read-thumbnail (entry-name entry)))
                        (:factory (patch-picture (preset-patch (entry-name entry))))
                        (t (patch-picture (example-picture (brush-for (entry-id entry))))))))))))

(defun select-result (lib index)
  (let* ((n (length (items lib))) (size (page-size lib))
         (i (clamp-to index 0 (max 0 (1- n)))))
    (setf (refresh-at lib) 0 (item-index lib) i (page-start lib) (* size (floor i size))
          (ui-label-text (counter lib)) (if (zerop n) "0" (format nil "~D/~D" (1+ i) n)))
    (warm-page lib)
    (ui-invalidate lib)))

(defun filter-entries (lib)
  (setf (grab lib) nil (drag-label (board (catalog-app lib))) nil)
  (let* ((text (ui-value (query-field lib)))
         (entries (case (catalog-mode lib)
                    (:modules (module-entries (catalog-app lib)))
                    (:patches (gallery-entries)))))
    (let ((matches (remove-if-not (lambda (e)
                                    (and (or (eq :all (catalog-group lib))
                                             (eq (entry-kind e) (catalog-group lib)))
                                         (match-entry text e)))
                                  entries)))
      ;; An exact name such as Sine beats the word in Warp's subtitle.
      (setf (items lib)
            (coerce (stable-sort matches #'> :key (lambda (e)
                                                     (cond ((string-equal text (entry-name e)) 2)
                                                           ((search text (entry-name e) :test #'char-equal) 1)
                                                           (t 0)))) 'vector)))
    (select-result lib 0)))

(defun page-by (lib direction)
  (let ((start (+ (page-start lib) (* direction (page-size lib)))))
    (when (<= 0 start (1- (length (items lib)))) (select-result lib start))))

(defmethod ui-layout :after ((lib catalog) x y w h)
  (declare (ignore x y w h))
  (let ((size (page-size lib)))
    (unless (= (page-start lib) (* size (floor (item-index lib) size)))
      (select-result lib (item-index lib)))
    (warm-page lib)))

(defun result-at (lib x y)
  (let ((px (- x (ui-x lib))) (py (- y (ui-y lib))))
    (when (and (< -1 px (ui-w lib)) (< -1 py (ui-h lib)))
      (let ((i (+ (page-start lib) (floor (* 2 px) (ui-w lib))
                  (* 2 (floor (* (ash (page-size lib) -1) py) (ui-h lib))))))
        (when (< i (length (items lib))) i)))))

(defun module-drop (lib entry x y)
  (let* ((app (catalog-app lib)) (b (board app)))
    (add-module b (entry-id entry)
                (and x (- (units b (- x (ui-x b) (origin-x b))) (floor +tile-width+ 2)))
                (and y (- (units b (- y (ui-y b) (origin-y b))) (floor +tile-height+ 2))))))

(defun choose-result (lib &optional x y)
  (let* ((app (catalog-app lib)) (b (board app))
         (entry (and (plusp (length (items lib))) (svref (items lib) (item-index lib)))))
    (when entry
      (with-board-errors (b)
        (case (entry-kind entry)
          (:factory (when (open-preset app (entry-name entry)) (browse-library app :controls)))
          (:saved (when (confirm-switch app (list :load (entry-id entry)))
                    (setf (ui-value (saved-names app)) (entry-name entry))
                    (when (load-named app) (browse-library app :controls))))
          (otherwise
           (unless (= 3 (ui-selected-index (deck app))) (switch-tab app 3))
           (when (module-drop lib entry x y)
             (ui-focus (ui-app-root app) b)
             (message-line app (case (entry-kind entry)
                                 (:signal "Drag the right socket to a round input to use this signal.")
                                 (:generator "Now showing this picture. Add an effect or a second generator and a blend.")
                                 (:blend "Connect pictures to A and B. Click Controls to adjust the mix.")
                                 (t "Click Controls to adjust the effect. Edit GLisp opens its source."))))))))))

(defun catalog-key (lib ks)
  (case ks
    ((#xff0d #xff8d) (choose-result lib) t)
    (#xff1b (browse-library (catalog-app lib) :controls) t)
    (#xff52 (select-result lib (- (item-index lib) 2)) t)
    (#xff54 (select-result lib (+ (item-index lib) 2)) t)
    (#xff55 (page-by lib -1) t)
    (#xff56 (page-by lib 1) t)))

(defmethod ui-handle-key ((node catalog-query) kc ks mods state)
  (or (and (= state 1) (catalog-key (results node) ks)) (call-next-method)))

(defmethod ui-handle-key ((lib catalog) kc ks mods state)
  (declare (ignore kc mods))
  (when (= state 1)
    (case ks
      (#xff51 (select-result lib (1- (item-index lib))) t)
      (#xff53 (select-result lib (1+ (item-index lib))) t)
      (t (catalog-key lib ks)))))

(defmethod ui-handle-scroll ((lib catalog) dx dy discrete)
  (declare (ignore dx))
  (page-by lib (if (minusp (if (zerop dy) discrete dy)) -1 1)) t)

(defmethod ui-pointer-action ((lib catalog) (button (eql 272)))
  (if (eq (catalog-mode lib) :modules)
      (values :drag "Click to add or drag onto the canvas")
      (values :select "Open this patch")))

(defmethod ui-handle-pointer ((lib catalog) phase x y button mods)
  (declare (ignore mods))
  (let* ((app (catalog-app lib)) (b (board app))
         (on-board (and (= 3 (ui-selected-index (deck app)))
                        (< -1 (- x (ui-x b)) (ui-w b)) (< -1 (- y (ui-y b)) (ui-h b)))))
    (case phase
      (:press
       (let ((i (result-at lib x y)))
         (when (and (= button 272) i)
           (select-result lib i)
           (setf (grab lib) i)
           (values t lib))))
      (:motion
       (when (and (not (grab lib)) (eq (catalog-mode lib) :modules))
         (let ((i (result-at lib x y)))
           (when (and i (/= i (item-index lib))) (select-result lib i))))
       (when (and (grab lib) (eq (catalog-mode lib) :modules))
         (setf (mouse-x b) (- x (ui-x b)) (mouse-y b) (- y (ui-y b))
               (drag-label b) (and on-board (entry-name (svref (items lib) (grab lib)))))
         (ui-invalidate b))
       t)
      ((:release :cancel)
       (let ((i (grab lib)))
         (setf (grab lib) nil (drag-label b) nil)
         (ui-invalidate b)
         (when (and i (eq phase :release) (= button 272))
           (cond ((and on-board (eq (catalog-mode lib) :modules)) (choose-result lib x y))
                 ((eql i (result-at lib x y)) (choose-result lib)))))
       t))))

(defun draw-entry (lib entry canvas theme x y w h active)
  (let* ((ink (theme-semantic-fg theme (entry-role entry))) (muted (theme-semantic-fg theme :muted))
         (tw (min 80 (floor w 3))) (th (min 49 (- h 12))) (tx (+ x 9 tw 10))
         (preview (gethash (entry-key entry) (thumbs lib))))
    (with-widget-clip (canvas x y w h)
      (canvas-fill-rect canvas x y w h (if active (theme-cur-line-bg theme) (theme-well-dim-bg theme)))
      (canvas-fill-rect canvas (+ x 8) (+ y 5) tw (- h 10) (theme-well-base theme))
      (cond (preview (blit-bgra-canvas-scaled canvas preview (+ x 8) (+ y 5) tw (- h 10)))
            ((entry-trace entry)
             (draw-trace canvas (entry-trace entry) (cursor (scopes (catalog-app lib)))
                         (+ x 11) (+ y (floor (- h th) 2)) (- tw 6) th ink))
            (t (canvas-draw-text canvas "PATCH" (+ x 15) (+ y (floor h 2) -6) ink :font :mono-small)))
      (canvas-draw-text canvas (entry-name entry) tx (+ y (floor h 2) -17) ink :font :mono-bold)
      (canvas-draw-text canvas (entry-subtitle entry) tx (+ y (floor h 2) 1) muted :font :mono-small)
      (when active (canvas-stroke-rect canvas x y w h 1 ink)))))

(defmethod ui-render ((lib catalog) c theme root)
  (let* ((n (page-size lib)) (cols 2) (w (ui-w lib)) (h (ui-h lib))
         (x (ui-draw-x lib root)) (y (ui-draw-y lib root))
         (cw (floor w cols)) (ch (floor h (ash n -1))))
    (canvas-fill-rect c x y w h (theme-well-base theme))
    (if (zerop (length (items lib)))
        (canvas-draw-text c "No matches. Try a shorter name." (+ x 13) (+ y 14)
                          (theme-semantic-fg theme :muted) :font :mono)
        (loop for i from (page-start lib) below (min (length (items lib)) (+ n (page-start lib)))
              for cell from 0
              do (draw-entry lib (svref (items lib) i) c theme
                             (+ x 2 (* (mod cell cols) cw)) (+ y 2 (* (floor cell cols) ch))
                             (- cw 4) (- ch 4) (= i (item-index lib)))))))

(defstruct mini key view root canvas)

(defun stop-mini (lib)
  (let ((mini (miniature lib)))
    (when mini
      (release-view (mini-view mini))
      (destroy-rgba-canvas (mini-canvas mini))
      (setf (miniature lib) nil))))

(defun draw-mini (lib entry target time)
  ;; Only the highlighted visual gets a clock. Never open a saved file
  ;; (including its GLisp or any media source) to animate the browser.
  (unless (and (miniature lib) (equal (mini-key (miniature lib)) (entry-key entry)))
    (stop-mini lib)
    (let ((view (make-instance 'display-view :playing-p nil))
          (root (make-instance 'ui-root)))
      (setf (miniature lib)
            (make-mini :key (entry-key entry) :view view :root root
                       :canvas (make-rgba-canvas (+ +thumb-w+ 4) (+ +thumb-h+ 4))))
      (configure-view view (example-picture (brush-for (entry-id entry))))
      (setf (shader-view-prefer-tier0-p view) nil)
      (ui-attach root view)
      (ui-layout view 0 0 (+ +thumb-w+ 4) (+ +thumb-h+ 4))))
  (let* ((mini (miniature lib)) (view (mini-view mini)))
    (setf (shader-view-time view) time)
    (shader-view-mark-dirty view)
    (ui-render view (mini-canvas mini) (active-theme) (mini-root mini))
    (when (and (shader-view-canvas view) (not (shader-view-last-error view)))
      (blit-bgra-canvas-scaled target (shader-view-canvas view) 0 0 +thumb-w+ +thumb-h+))))

(defun update-library (app)
  (let ((lib (library-pane app)))
    (when (eq (catalog-mode lib) :modules)
      (let ((now (get-internal-real-time)))
        (when (and (not (paused-p app)) (gx.shader-hal:egl-shader-available-p)
                   (> now (refresh-at lib)))
          (setf (refresh-at lib) (+ now (floor internal-time-units-per-second 8)))
          (let* ((i (item-index lib))
                 (entry (and (< i (length (items lib))) (svref (items lib) i)))
                 (target (and entry (brush-for (entry-id entry)) (gethash (entry-key entry) (thumbs lib)))))
            (if target
                (handler-case (draw-mini lib entry target (shader-view-time (preview app)))
                  (error () (stop-mini lib)))
                (stop-mini lib)))))
      (ui-invalidate lib))))


(defun browse-library (app mode)
  (let ((lib (library-pane app)))
    (when lib
      (stop-mini lib)
      (setf (catalog-mode lib) mode
            (ui-selected-index (panel lib)) (if (eq mode :controls) 0 1)
            (pending-confirmation app) nil)
      (unless (eq mode :controls)
        (setf (catalog-group lib) :all)
        (let ((filter (ui-find-node (ui-app-root app) :filter)))
          (when filter (setf (ui-value filter) :all)))
        (when (eq mode :modules) (switch-tab app 3))
        (setf (ui-value (query-field lib)) "")
        (ui-focus (ui-app-root app) (query-field lib))
        (message-line app (if (eq mode :modules)
                              "Search and press Enter. Click or drag a module onto Cables. Page Up/Down for more."
                              "Choose a patch. Saved patches appear first. Esc returns to Controls.")))
      (when (eq mode :controls)
        (ui-focus (ui-app-root app) (case (ui-selected-index (deck app))
                                      (1 (graph-editor app)) (2 (glisp-editor app)) (3 (board app)))))
      (ui-invalidate (ui-app-root app) :layout t))))

(defun make-library-pane (app)
  (let* ((lib (make-instance 'catalog :app app))
         (field (make-instance 'catalog-query :catalog lib :id :search :weight 1 :value ""))
         (browse (make-instance 'ui-vstack :gap 4 :padding 0
                   :children (list (row (ui-lbl "Find") field (counter lib)
                                        (ui-btn "<" (lambda () (page-by lib -1)) :hint "Previous page")
                                        (ui-btn ">" (lambda () (page-by lib 1)) :hint "Next page"))
                                   lib)))
         (controls (make-instance 'ui-vstack :gap 2 :padding 0
                      :children (list (row (ui-lbl "Knob" :font :ui-bold :min-w 62)
                                           (ui-lbl "Base" :weight 1) (ui-lbl "Signal" :min-w 78)
                                           (ui-lbl "Depth" :weight 1) (ui-lbl "Live" :min-w 78))
                                      (make-instance 'ui-scroll-view :weight 1 :min-h 118
                                                     :children (list (controls app)))))))
    (setf (library-pane app) lib (query-field lib) field
          (panel lib) (make-instance 'ui-deck :weight 1 :children (list controls browse)))
    (flet ((tab (caption mode)
             (ui-btn caption (lambda () (browse-library app mode))
                     :active-fn (lambda () (eq mode (catalog-mode lib))))))
      (make-instance 'ui-vstack :weight 4 :padding 0 :gap 4
                     :children (list (row (tab "Controls" :controls) (tab "Modules" :modules)
                                          (tab "Patches" :patches)
                                          (make-instance 'ui-cycle-button :id :filter :value :all
                                            :options '((:all "All modules") (:generator "Generators")
                                                       (:transform "Transforms") (:effect "Effects")
                                                       (:blend "Blends") (:signal "Signals"))
                                            :hint "Filter modules by group | Right-click to go back"
                                            :on-change (lambda (node value)
                                                         (browse-library app :modules)
                                                         (setf (ui-value node) value (catalog-group lib) value)
                                                         (filter-entries lib))))
                                     (panel lib))))))

(defmethod (setf ui-value) :after (value (field catalog-query))
  (declare (ignore value))
  (when (and (slot-boundp field 'catalog) (slot-boundp (results field) 'search))
    (filter-entries (results field))))
