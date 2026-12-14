;;;; Image Viewer & Pixel Loupe ("Generix Image Viewer")
;;;; Fast pan/zoom viewer with directory filmstrip, pixel grid, 9x9 Loupe HUD,
;;;; live #xAARRGGBB color-swatch presentations, and Motif ramp inspection.

(in-package #:generix.image-studio)

(defparameter *supported-image-extensions*
  '("png" "bmp" "ppm" "pgm" "jpg" "jpeg" "webp"))

(defun image-file-p (path)
  (let ((ext (pathname-type path)))
    (and ext (member ext *supported-image-extensions* :test #'string-equal))))

(defun list-directory-images (dir)
  (let ((results nil))
    (ignore-errors
      (sb-ext:map-directory
       (lambda (p)
         (when (and (not (uiop:directory-pathname-p p)) (image-file-p p))
           (push p results)))
       (uiop:ensure-directory-pathname dir)
       :files :as-files :directories nil :classify-symlinks nil))
    (sort results #'string-lessp :key #'file-namestring)))

(defclass image-viewer-app (ui-window-app)
  ((directory :initarg :directory :initform nil :accessor viewer-directory)
   (files :initform nil :accessor viewer-files)
   (current-index :initform -1 :accessor viewer-index)
   (viewport :reader viewer-viewport)
   (filmstrip :reader viewer-filmstrip)
   (info-card :initform (make-instance 'lcd-card :min-h 74) :reader viewer-info-card)
   (swatch-box :initform (make-instance 'swatch-display) :reader viewer-swatch-box)
   (hover-swatch :initform (make-color-swatch 124 38 59 255) :reader viewer-hover-swatch)
   (swatches :initform nil :accessor viewer-swatches)
   (swatch-table :reader viewer-swatch-table)
   (status-label :initform (make-instance 'ui-label :text "") :reader viewer-status-label)
   (loupe-btn :reader viewer-loupe-btn)
   (grid-btn :reader viewer-grid-btn)
   (mode-btn :reader viewer-mode-btn))
  (:default-initargs :title "Image Viewer & Pixel Loupe"))

(defun viewer-update-info (app)
  (let* ((vp (viewer-viewport app))
         (img (viewport-image vp))
         (pct (round (* 100 (viewport-effective-zoom vp)))))
    (setf (lcd-lines (viewer-info-card app))
          (if img
              (list (cons (format nil "~A" (image-name img)) :kw)
                    (cons (format nil "~D x ~D   (~A)" (image-width img) (image-height img)
                                  (string-upcase (symbol-name (image-format img)))) :well)
                    (cons (format nil "Zoom: ~D% (~A)   Mode: ~A"
                                  pct (if (viewport-fit-p vp) "FIT" "FREE")
                                  (string-upcase (symbol-name (viewport-mode vp)))) :num)
                    (cons (format nil "File ~D / ~D"
                                  (if (minusp (viewer-index app)) 0 (1+ (viewer-index app)))
                                  (length (viewer-files app))) :muted))
              (list (cons "No image loaded" :muted)
                    (cons "Open a PNG/BMP/PPM or pass an image" :muted))))
    (setf (ui-label-text (viewer-status-label app))
          (format nil "Zoom ~D%  ·  [h/l prev/next  +/- zoom  0 fit  1/2/8 scale  g grid  p loupe  e pick  c copy hex]"
                  pct))))

(defun viewer-record-swatch (app ix iy r g b a)
  (let ((sw (make-color-swatch r g b a ix iy)))
    (setf (display-swatch (viewer-swatch-box app)) sw)
    (push sw (viewer-swatches app))
    (when (> (length (viewer-swatches app)) 24)
      (setf (viewer-swatches app) (subseq (viewer-swatches app) 0 24)))
    (setf (ui-rows (viewer-swatch-table app))
          (loop for s in (viewer-swatches app)
                collect (list s (swatch-hex s) (format nil "(~D,~D)" (or (swatch-x s) 0) (or (swatch-y s) 0)))))
    (setf (ui-value (viewer-swatch-table app)) sw)
    (setf (ui-label-text (viewer-status-label app))
          (format nil "Picked ~A  (#x~8,'0X) at (~D,~D)" (swatch-hex sw) (swatch-argb32 sw) ix iy))
    sw))

(defun viewer-show-image (app img &key keep-directory)
  (let ((vp (viewer-viewport app)))
    (setf (viewport-image vp) img)
    (viewport-fit vp)
    (when (and img (image-path img) (not keep-directory))
      (let* ((dir (uiop:pathname-directory-pathname (image-path img)))
             (files (list-directory-images dir))
             (idx (or (position (namestring (image-path img)) files :key #'namestring :test #'equal)
                      (position (file-namestring (image-path img)) files :key #'file-namestring :test #'equal)
                      -1)))
        (setf (viewer-directory app) dir
              (viewer-files app) files
              (viewer-index app) idx
              (ui-rows (viewer-filmstrip app))
              (loop for f in files collect (list f (file-namestring f)))
              (ui-value (viewer-filmstrip app)) (when (>= idx 0) (nth idx files)))))
    (viewer-update-info app)
    img))

(defun viewer-open-path (app path &key keep-directory)
  (handler-case
      (let ((img (load-image-file path)))
        (viewer-show-image app img :keep-directory keep-directory))
    (error (e)
      (setf (ui-label-text (viewer-status-label app)) (format nil "Load failed: ~A" e))
      nil)))

(defun viewer-step-file (app delta)
  (let ((files (viewer-files app)))
    (when files
      (let* ((cur (if (minusp (viewer-index app)) 0 (viewer-index app)))
             (next (mod (+ cur delta) (length files)))
             (path (nth next files)))
        (setf (viewer-index app) next
              (ui-value (viewer-filmstrip app)) path)
        (ui-play-sound :click)
        (viewer-open-path app path :keep-directory t)))))

(defun viewer-toggle-loupe (app)
  (let* ((vp (viewer-viewport app))
         (on (not (viewport-loupe-p vp))))
    (setf (viewport-loupe-p vp) on
          (ui-label-text (viewer-loupe-btn app)) (if on "Loupe ON" "Loupe"))
    (ui-play-sound :rocker)
    (viewer-update-info app)))

(defun viewer-toggle-grid (app)
  (let* ((vp (viewer-viewport app))
         (on (not (viewport-grid-p vp))))
    (setf (viewport-grid-p vp) on
          (ui-label-text (viewer-grid-btn app)) (if on "Grid ON" "Grid"))
    (ui-play-sound :rocker)))

(defun viewer-toggle-pick-mode (app)
  (let* ((vp (viewer-viewport app))
         (pick (not (eq (viewport-mode vp) :eyedropper))))
    (setf (viewport-mode vp) (if pick :eyedropper :pan)
          (ui-label-text (viewer-mode-btn app)) (if pick "Mode: Pick" "Mode: Pan"))
    (ui-play-sound :rocker)
    (viewer-update-info app)))

(defun viewer-update-hover-swatch (app ix iy r g b a)
  "Reuse APP's single hover COLOR-SWATCH instance in place instead of consing per hover motion."
  (let ((sw (viewer-hover-swatch app))
        (box (viewer-swatch-box app))
        (nr (logand #xFF r)) (ng (logand #xFF g))
        (nb (logand #xFF b)) (na (logand #xFF a)))
    (unless (and (eq (display-swatch box) sw)
                 (eql (swatch-r sw) nr) (eql (swatch-g sw) ng)
                 (eql (swatch-b sw) nb) (eql (swatch-a sw) na)
                 (eql (swatch-x sw) ix) (eql (swatch-y sw) iy))
      (setf (slot-value sw 'r) nr
            (slot-value sw 'g) ng
            (slot-value sw 'b) nb
            (slot-value sw 'a) na
            (slot-value sw 'x) ix
            (slot-value sw 'y) iy
            (display-swatch box) sw))
    sw))

(defmethod initialize-instance :after ((app image-viewer-app) &key image path directory)
  (let* ((vp (make-instance 'ui-image-viewport :id :viewer-viewport :weight 1 :loupe-p t
                            :on-hover (lambda (v ix iy r g b a)
                                        (declare (ignore v))
                                        (viewer-update-hover-swatch app ix iy r g b a))
                            :on-pick (lambda (v ix iy r g b a)
                                       (declare (ignore v))
                                       (viewer-record-swatch app ix iy r g b a))
                            :on-change (lambda (v reason)
                                         (declare (ignore v reason))
                                         (viewer-update-info app))))
         (strip (make-instance 'ui-table :id :filmstrip :headers '("Directory Images")))
         (sw-tbl (make-instance 'ui-table :id :swatch-history :headers '("Swatch" "Pixel")))
         (loupe-b (action-btn "Loupe ON" (lambda () (viewer-toggle-loupe app))
                              :hint "Toggle 9x9 pixel loupe [p]"
                              :active-fn (lambda () (viewport-loupe-p vp))))
         (grid-b (action-btn "Grid ON" (lambda () (viewer-toggle-grid app))
                             :hint "Toggle pixel grid [g]"
                             :active-fn (lambda () (viewport-grid-p vp))))
         (mode-b (action-btn "Mode: Pan" (lambda () (viewer-toggle-pick-mode app))
                             :hint "Toggle pan / eyedropper mode [e]"
                             :active-fn (lambda () (eq (viewport-mode vp) :eyedropper))))
         (toolbar (make-instance 'ui-hstack :gap 4 :padding 4 :raised-p t
                    :children (list (action-btn "Prev" (lambda () (viewer-step-file app -1)))
                                    (action-btn "Next" (lambda () (viewer-step-file app 1)))
                                    (action-btn "Fit" (lambda () (viewport-fit vp) (ui-play-sound :click)))
                                    (action-btn "1:1" (lambda () (viewport-actual-size vp) (ui-play-sound :click)))
                                    (action-btn "2x" (lambda () (setf (viewport-fit-p vp) nil (viewport-zoom vp) 2.0f0) (viewer-update-info app)))
                                    (action-btn "8x" (lambda () (setf (viewport-fit-p vp) nil (viewport-zoom vp) 8.0f0) (viewer-update-info app)))
                                    (action-btn "+" (lambda () (viewport-zoom-step vp 1.5f0) (ui-play-sound :click)))
                                    (action-btn "-" (lambda () (viewport-zoom-step vp 0.667f0) (ui-play-sound :click)))
                                    grid-b loupe-b mode-b
                                    (action-btn "Inspect" (lambda () (inspect-target (viewport-image vp))))
                                    (action-btn "Splice" (lambda () (splice-target (viewport-image vp)))))))
         (swatch-btns (make-instance 'ui-hstack :gap 4 :padding 2
                        :children (list (action-btn "Copy #HEX"
                                          (lambda ()
                                            (let ((sw (display-swatch (viewer-swatch-box app))))
                                              (copy-swatch-hex sw)
                                              (setf (ui-label-text (viewer-status-label app))
                                                    (format nil "Copied ~A to clipboard" (swatch-hex sw))))))
                                        (action-btn "Splice #x"
                                          (lambda () (splice-swatch-color (display-swatch (viewer-swatch-box app)))))
                                        (action-btn "Motif Ramp"
                                          (lambda () (inspect-motif-ramp (display-swatch (viewer-swatch-box app))))))))
         (right-col (make-instance 'ui-vstack :gap 6 :padding 4 :min-w 240
                      :children (list (viewer-info-card app)
                                      (make-instance 'ui-label :text "Pixel Loupe & Swatch")
                                      (viewer-swatch-box app)
                                      swatch-btns
                                      (make-instance 'ui-label :text "Picked Swatches (click to select)")
                                      (scroller sw-tbl :weight 1 :min-h 100))))
         (mid-right (make-instance 'ui-split-pane :orientation :horizontal :weight 1 :sash-position 820
                      :children (list vp right-col)))
         (main-split (make-instance 'ui-split-pane :orientation :horizontal :weight 1 :sash-position 190
                       :children (list (scroller strip :min-h 100) mid-right)))
         (layout (make-instance 'ui-vstack :gap 4 :padding 4
                   :children (list toolbar main-split (viewer-status-label app)))))
    (setf (slot-value app 'viewport) vp
          (slot-value app 'filmstrip) strip
          (slot-value app 'swatch-table) sw-tbl
          (slot-value app 'loupe-btn) loupe-b
          (slot-value app 'grid-btn) grid-b
          (slot-value app 'mode-btn) mode-b
          (ui-action strip) (lambda (n)
                              (let ((p (ui-value n)))
                                (when p
                                  (setf (viewer-index app) (or (position p (viewer-files app) :test #'equal) 0))
                                  (viewer-open-path app p :keep-directory t))))
          (ui-action sw-tbl) (lambda (n)
                               (let ((sw (ui-value n)))
                                 (when (typep sw 'color-swatch)
                                   (setf (display-swatch (viewer-swatch-box app)) sw)))))
    (ui-attach (ui-app-root app) layout)
    (cond
      (image (viewer-show-image app image))
      (path (viewer-open-path app path))
      (directory
       (let ((files (list-directory-images directory)))
         (setf (viewer-directory app) (uiop:ensure-directory-pathname directory)
               (viewer-files app) files
               (ui-rows strip) (loop for f in files collect (list f (file-namestring f))))
         (if files
             (progn (setf (viewer-index app) 0 (ui-value strip) (first files))
                    (viewer-open-path app (first files) :keep-directory t))
             (viewer-update-info app))))
      (t (viewer-update-info app)))))

(defmethod generix.windows:app-handle-key ((app image-viewer-app) win eng kc ks mods state)
  (when (and (= state 1) (zerop (logand mods #x4c)))
    (let ((vp (viewer-viewport app)))
      (case ks
        ((#x6c #xff53 #x20) (viewer-step-file app 1) (return-from generix.windows:app-handle-key t))
        ((#x68 #xff51 #xff08) (viewer-step-file app -1) (return-from generix.windows:app-handle-key t))
        ((#x2b #x3d) (viewport-zoom-step vp 1.5f0) (ui-play-sound :click) (return-from generix.windows:app-handle-key t))
        (#x2d (viewport-zoom-step vp 0.667f0) (ui-play-sound :click) (return-from generix.windows:app-handle-key t))
        (#x30 (viewport-fit vp) (ui-play-sound :click) (return-from generix.windows:app-handle-key t))
        (#x31 (viewport-actual-size vp) (ui-play-sound :click) (return-from generix.windows:app-handle-key t))
        (#x32 (setf (viewport-fit-p vp) nil (viewport-zoom vp) 2.0f0) (viewer-update-info app) (return-from generix.windows:app-handle-key t))
        (#x34 (setf (viewport-fit-p vp) nil (viewport-zoom vp) 4.0f0) (viewer-update-info app) (return-from generix.windows:app-handle-key t))
        (#x38 (setf (viewport-fit-p vp) nil (viewport-zoom vp) 8.0f0) (viewer-update-info app) (return-from generix.windows:app-handle-key t))
        (#x67 (viewer-toggle-grid app) (return-from generix.windows:app-handle-key t))
        (#x70 (viewer-toggle-loupe app) (return-from generix.windows:app-handle-key t))
        (#x65 (viewer-toggle-pick-mode app) (return-from generix.windows:app-handle-key t))
        (#x63 (let ((sw (display-swatch (viewer-swatch-box app))))
                (copy-swatch-hex sw)
                (setf (ui-label-text (viewer-status-label app)) (format nil "Copied ~A" (swatch-hex sw))))
         (return-from generix.windows:app-handle-key t))
        (#x69 (inspect-target (viewport-image vp)) (return-from generix.windows:app-handle-key t))
        (#x73 (splice-target (viewport-image vp)) (return-from generix.windows:app-handle-key t)))))
  (call-next-method))

(define-application image-viewer (:title "Image Viewer & Pixel Loupe" :default-activity :dev)
  "Fast pan/zoom image viewer with pixel grid, 9x9 loupe, and #xAARRGGBB color-swatch presentations."
  (make-instance 'image-viewer-app))

(defun make-image-viewer-panel (image &key on-pop-out on-status (min-h 240))
  "Build a reusable embedded Image Viewer & Pixel Loupe widget (shared by File Browser
and any other app needing inline image preview with zoom/grid/loupe/eyedropper)."
  (let* ((status-lbl (make-instance 'ui-label :font :mono-small :color-role :well
                                    :text (if image
                                              (format nil "~D x ~D (~A)  ·  FIT"
                                                      (image-width image) (image-height image)
                                                      (string-upcase (symbol-name (image-format image))))
                                              "No image")))
         (vp nil)
         (grid-b nil) (loupe-b nil) (pick-b nil))
    (labels ((refresh-status (&optional pixel-note)
               (when image
                 (setf (ui-label-text status-lbl)
                       (format nil "~Dx~D (~A)  ·  ~D%~@[  ·  ~A~]"
                               (image-width image) (image-height image)
                               (string-upcase (symbol-name (image-format image)))
                               (round (* 100 (viewport-effective-zoom vp)))
                               pixel-note)))))
      (setf vp (make-instance 'ui-image-viewport :id :embedded-image-viewport
                              :image image :fit-p t :grid-p t :loupe-p t
                              :min-w 200 :min-h min-h :weight 1
                              :on-hover (lambda (v ix iy r g b a)
                                          (declare (ignore v a))
                                          (refresh-status (format nil "#~2,'0X~2,'0X~2,'0X (~D,~D)" r g b ix iy)))
                              :on-pick (lambda (v ix iy r g b a)
                                         (declare (ignore v))
                                         (let ((sw (make-color-swatch r g b a ix iy)))
                                           (copy-swatch-hex sw)
                                           (refresh-status (format nil "Copied ~A" (swatch-hex sw)))
                                           (when on-status
                                             (funcall on-status (format nil "Copied ~A (#x~8,'0X)"
                                                                        (swatch-hex sw) (swatch-argb32 sw))))))
                              :on-change (lambda (v reason)
                                           (declare (ignore v reason))
                                           (refresh-status)))
            grid-b (action-btn "Grid" (lambda ()
                                        (setf (viewport-grid-p vp) (not (viewport-grid-p vp)))
                                        (ui-play-sound :rocker))
                               :active-fn (lambda () (viewport-grid-p vp)))
            loupe-b (action-btn "Loupe" (lambda ()
                                          (setf (viewport-loupe-p vp) (not (viewport-loupe-p vp)))
                                          (ui-play-sound :rocker))
                                :active-fn (lambda () (viewport-loupe-p vp)))
            pick-b (action-btn "Pick" (lambda ()
                                        (let ((pick (not (eq (viewport-mode vp) :eyedropper))))
                                          (setf (viewport-mode vp) (if pick :eyedropper :pan)
                                                (ui-label-text pick-b) (if pick "Pick ON" "Pick"))
                                          (ui-play-sound :rocker)))
                               :active-fn (lambda () (eq (viewport-mode vp) :eyedropper))))
      (let* ((controls (remove nil
                               (list (action-btn "Fit" (lambda () (viewport-fit vp) (ui-play-sound :click)))
                                     (action-btn "1:1" (lambda () (viewport-actual-size vp) (ui-play-sound :click)))
                                     (action-btn "+" (lambda () (viewport-zoom-step vp 1.5f0) (ui-play-sound :click)))
                                     (action-btn "-" (lambda () (viewport-zoom-step vp 0.667f0) (ui-play-sound :click)))
                                     grid-b loupe-b pick-b
                                     (when on-pop-out (action-btn "Pop Out" on-pop-out :primary t)))))
             (bar (make-instance 'ui-hstack :gap 3 :padding 3 :raised-p t :children controls))
             (lcd (make-instance 'ui-readout-strip :gap 4 :padding 3 :children (list status-lbl))))
        (values (make-instance 'ui-vstack :gap 3 :padding 0 :weight 1 :children (list bar vp lcd))
                vp)))))

(defun view-image (image-or-path)
  "Open IMAGE-OR-PATH (a GENERIX-IMAGE or pathname) in a native Image Viewer window."
  (let ((s generix.session:*active-session*))
    (when s
      (let* ((win (generix.windows:launch-application 'image-viewer (generix.session:session-engine s)))
             (app (generix.windows:native-window-app win)))
        (push win (generix.session:session-native-windows s))
        (cond ((typep image-or-path 'generix-image) (viewer-show-image app image-or-path))
              ((or (pathnamep image-or-path) (stringp image-or-path))
               (if (uiop:directory-exists-p image-or-path)
                   (let ((files (list-directory-images image-or-path)))
                     (setf (viewer-directory app) (uiop:ensure-directory-pathname image-or-path)
                           (viewer-files app) files
                           (ui-rows (viewer-filmstrip app)) (loop for f in files collect (list f (file-namestring f))))
                     (when files (viewer-open-path app (first files) :keep-directory t)))
                   (viewer-open-path app image-or-path))))
        win))))

(define-command open-image-viewer ((object presentation-object)) ()
  "Open the Image Viewer & Pixel Loupe (accepts a generix-image or pathname)."
  (cond ((typep object 'generix-image) (view-image object))
        ((pathnamep object) (view-image object))
        (t (view-image nil))))

;; Optional File Browser integration when generix.file-browser is loaded
(eval-when (:load-toplevel :execute)
  (let ((pkg (find-package :generix.file-browser)))
    (when pkg
      (let ((sym (find-symbol "FS-IMAGE-FILE" pkg))
            (path-fn (find-symbol "ENTRY-PATH" pkg)))
        (when (and sym path-fn)
          (eval `(define-command view-fs-image ((entry ,sym)) ()
                   "Open this image file in Generix Image Viewer & Pixel Loupe."
                   (view-image (,path-fn entry)))))))))
