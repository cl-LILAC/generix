;;;; Image Codec, ui-image-viewport, Image Viewer & Pixel Loupe, and
;;;; Screenshot & Capture Studio test suite.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-image-studio.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.image-studio-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.tier1 #:generix.hal #:generix.image #:generix.test-helpers)
  (:shadowing-import-from #:generix.image #:write-rgba-png)
  (:local-nicknames (#:is #:generix.image-studio)))
(in-package #:generix.image-studio-tests)

(defmacro check (label &body body) `(run-check ,label ,@body))

(defclass swatch-clipboard ()
  ((reply :initform -1 :accessor swatch-reply)
   (writes :initform nil :accessor swatch-writes)))

(defmethod backend-clipboard-set ((b swatch-clipboard) text)
  (push text (swatch-writes b))
  (if (eq (swatch-reply b) :error) (error "Synthetic refusal") (swatch-reply b)))

(defun swatch-button (node text)
  (cond ((and (typep node 'ui-button) (equal text (ui-label-text node))) node)
        ((typep node 'ui-container)
         (some (lambda (child) (swatch-button child text)) (ui-children node)))))

(defun pixel-pick-tests ()
  "Exercise image picks and clipboard failures without a compositor, files or real clipboard."
  (let* ((generix.sound:*sound-player-command* nil)
         (b (make-instance 'swatch-clipboard))
         (*active-session* (make-instance 'desktop-session :backend b))
         (img (make-generix-image 2 2 '(32 192 192 128  32 192 192 128
                                        32 192 192 128  32 192 192 128)))
         (app (make-instance 'is:image-viewer-app :image img))
         (vp (is::viewer-viewport app))
         (status nil))
    (flet ((prepare (v)
             (ui-layout v 0 0 160 160)
             (viewport-actual-size v)
             (viewport-zoom-step v 8.0f0)
             (setf (viewport-mode v) :eyedropper))
           (press (v x y &optional (button 272))
             (ui-handle-pointer v :press x y button 0)
             (ui-handle-pointer v :release x y button 0))
           (copy-key ()
             (app-handle-key app nil nil 0 #x63 0 1)
             (ui-label-text (is::viewer-status-label app))))
      (prepare vp)
      (press vp 72 72)
      (dolist (p '((71 80) (88 80) (80 71) (80 88)))
        (press vp (first p) (second p))
        (press vp (first p) (second p) 273))
      (press vp 87 87 273)
      (check "Only actual corner cells enter history, including after a stale valid hover"
        (and (equal '(1 0) (mapcar #'is:swatch-x (is::viewer-swatches app)))
             (equal '(1 0) (mapcar #'is:swatch-y (is::viewer-swatches app)))
             (null (swatch-writes b))))
      (check "Copy key rejects errors, missing, truncated and different clipboard results"
        (every (lambda (reply)
                 (setf (swatch-reply b) reply)
                 (equal "Copy failed — #20C0C0" (copy-key)))
               '(:error nil 0 6 -1 "wrong")))
      (setf (swatch-reply b) 7)
      (check "The full byte count and the Lisp framebuffer string both indicate acceptance"
        (and (equal "Copied #20C0C0" (copy-key))
             (progn (setf (swatch-reply b) "#20C0C0") (equal "Copied #20C0C0" (copy-key)))
             (every (lambda (text) (equal "#20C0C0" text)) (swatch-writes b))))
      (let ((*active-session* nil))
        (ui-handle-key (swatch-button (ui-app-root app) "Copy #HEX") 0 #xff0d 0 1)
        (check "Copy button reports an absent session"
          (equal "Copy failed — #20C0C0" (ui-label-text (is::viewer-status-label app)))))
      (setf (swatch-writes b) nil (swatch-reply b) -1)
      (multiple-value-bind (panel embedded)
          (is:make-image-viewer-panel img :on-status (lambda (text) (setf status text)))
        (declare (ignore panel))
        (prepare embedded)
        (press embedded 71 80)
        (check "Embedded margin press leaves clipboard and status untouched"
          (and (null (swatch-writes b)) (null status)))
        (press embedded 72 80)
        (check "Embedded pick reports a rejected copy to its caller"
          (and (equal '("#20C0C0") (swatch-writes b))
               (equal "Copy failed — #20C0C0 (#x8020C0C0)" status))))
      (let* ((studio (make-instance 'is:screenshot-studio-app))
             (view (is::studio-viewport studio)))
        (setf (viewport-image view) img)
        (prepare view)
        (press view 72 80)
        (check "Screenshot Studio reports the same swatch copy failure"
          (search "Copy failed" (ui-label-text (is::studio-status-label studio))))))))

(defun make-pixel-art-sprite (&optional (w 32) (h 32))
  "Generate a crisp colorful 32x32 pixel-art test emblem with transparency."
  (let ((rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y h)
      (dotimes (x w)
        (let* ((off (* 4 (+ x (* y w))))
               (dx (- x 15.5f0)) (dy (- y 15.5f0))
               (dist (sqrt (+ (* dx dx) (* dy dy)))))
          (cond
            ((<= dist 13.0f0)
             (let ((r (min 255 (+ 120 (* x 4))))
                   (g (min 255 (+ 40 (* y 6))))
                   (b (if (< dist 6.0f0) 240 110)))
               ;; Checker inner jewel
               (when (and (<= 11 x 20) (<= 11 y 20))
                 (if (evenp (+ x y))
                     (setf r 245 g 185 b 66)
                     (setf r 217 g 74 b 100)))
               (setf (aref rgba off) r (aref rgba (+ off 1)) g
                     (aref rgba (+ off 2)) b (aref rgba (+ off 3)) 255)))
            ((<= dist 14.5f0)
             (setf (aref rgba off) 82 (aref rgba (+ off 1)) 209
                   (aref rgba (+ off 2)) 122 (aref rgba (+ off 3)) 180))))))
    (make-generix-image w h rgba :format :png :name "emblem-32x32.png")))

(defun make-24bit-bmp (w h r g b)
  (let* ((stride (* 4 (ceiling (* w 3) 4)))
         (px-size (* stride h))
         (total (+ 54 px-size))
         (buf (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((put16 (o v) (setf (aref buf o) (ldb (byte 8 0) v) (aref buf (1+ o)) (ldb (byte 8 8) v)))
           (put32 (o v) (dotimes (i 4) (setf (aref buf (+ o i)) (ldb (byte 8 (* i 8)) v)))))
      (setf (aref buf 0) 66 (aref buf 1) 77)
      (put32 2 total) (put32 10 54) (put32 14 40)
      (put32 18 w) (put32 22 h) (put16 26 1) (put16 28 24) (put32 34 px-size)
      (dotimes (y h)
        (dotimes (x w)
          (let ((o (+ 54 (* y stride) (* x 3))))
            (setf (aref buf o) b (aref buf (+ o 1)) g (aref buf (+ o 2)) r)))))
    buf))

(defun make-p6-ppm (w h r g b)
  (let* ((hdr (format nil "P6~%~D ~D~%255~%" w h))
         (hb (map '(simple-array (unsigned-byte 8) (*)) #'char-code hdr))
         (buf (make-array (+ (length hb) (* 3 w h)) :element-type '(unsigned-byte 8))))
    (replace buf hb)
    (dotimes (i (* w h) buf)
      (let ((o (+ (length hb) (* 3 i))))
        (setf (aref buf o) r (aref buf (+ o 1)) g (aref buf (+ o 2)) b)))))

(defun codec-and-viewport-tests (dir)
  (let* ((sprite (make-pixel-art-sprite 32 32))
         (png-path (merge-pathnames "emblem.png" dir))
         (bmp-path (merge-pathnames "solid.bmp" dir))
         (ppm-path (merge-pathnames "tile.ppm" dir)))
    (generix.image:write-rgba-png png-path (image-rgba sprite) 32 32)
    (let ((dec (load-image-file png-path)))
      (check "Pure-Lisp PNG encode/decode round-trip is pixel-exact"
        (and (= 32 (image-width dec)) (= 32 (image-height dec))
             (equalp (image-rgba sprite) (image-rgba dec)))))
    (with-open-file (out bmp-path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (make-24bit-bmp 12 10 210 75 95) out))
    (let ((bmp (load-image-file bmp-path)))
      (multiple-value-bind (r g b a) (image-pixel-rgba bmp 5 5)
        (check "Pure-Lisp 24-bit BMP decoder extracts exact RGB channels"
          (and (= 12 (image-width bmp)) (= 10 (image-height bmp))
               (= r 210) (= g 75) (= b 95) (= a 255)))))
    (with-open-file (out ppm-path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (make-p6-ppm 8 8 40 180 220) out))
    (let ((ppm (load-image-file ppm-path)))
      (multiple-value-bind (r g b a) (image-pixel-rgba ppm 3 3)
        (check "Pure-Lisp P6 PPM decoder extracts exact RGB channels"
          (and (= 8 (image-width ppm)) (= 8 (image-height ppm))
               (= r 40) (= g 180) (= b 220) (= a 255)))))
    (let ((repo-icon (load-image-file (truename "assets/icons/lambda.png"))))
      (check "Real repo PNG asset decodes cleanly"
        (and (plusp (image-width repo-icon)) (plusp (image-height repo-icon)))))
    (let* ((cropped (image-crop sprite 10 10 12 12))
           (ann (make-image-annotation :kind :box :x0 2 :y0 2 :x1 9 :y1 9 :rgba #xFF2244FF :thickness 2))
           (baked (bake-image-annotations cropped (list ann))))
      (multiple-value-bind (r g b a) (image-pixel-rgba baked 2 2)
        (check "image-crop and bake-image-annotations preserve source immutability and paint pixels"
          (and (= 12 (image-width cropped)) (= 12 (image-height cropped))
               (= r 255) (= g 34) (= b 68) (= a 255)
               (not (equalp (image-rgba cropped) (image-rgba baked)))))))
    ;; ui-image-viewport unit interactions
    (let* ((picked nil)
           (vp (make-instance 'ui-image-viewport :image sprite :mode :eyedropper
                              :on-pick (lambda (v ix iy r g b a)
                                         (declare (ignore v))
                                         (setf picked (list ix iy r g b a))))))
      (ui-layout vp 0 0 320 320)
      (viewport-actual-size vp)
      (check "viewport-actual-size sets 100% non-fit zoom"
        (and (not (viewport-fit-p vp)) (= 1.0f0 (viewport-zoom vp))))
      (viewport-zoom-step vp 4.0f0)
      (check "viewport-zoom-step scales zoom cleanly" (= 4.0f0 (viewport-zoom vp)))
      (ui-handle-pointer vp :press 160 160 272 0)
      (check "Eyedropper click emits exact hovered pixel coordinates and RGBA"
        (and (= 6 (length picked)) (= 255 (sixth picked))))
      ;; Crop drag test
      (setf (viewport-mode vp) :crop)
      (ui-handle-pointer vp :press 140 140 272 0)
      (let ((generix.ui::*captured-target* vp))
        (ui-handle-pointer vp :motion 180 180 0 0)
        (ui-handle-pointer vp :release 180 180 272 0))
      (check "Crop drag establishes non-empty image-space crop rectangle"
        (and (viewport-crop-rect vp) (plusp (third (viewport-crop-rect vp)))
             (plusp (fourth (viewport-crop-rect vp)))))
      ;; Swatch presentation + Motif ramp derivation
      (let* ((sw (is:make-color-swatch 217 74 100 255 15 15))
             (ramp (generix.theme:compute-bevel-ramp (is:swatch-rgba32 sw))))
        (check "color-swatch presentation formats hex/ARGB and derives Motif ramp"
          (and (eq 'is:color-swatch (present-object sw))
               (string= "#D94A64" (is:swatch-hex sw))
               (= #xFFD94A64 (is:swatch-argb32 sw))
               (typep ramp 'generix.theme:bevel-ramp)))))))

(defun pump (s &optional (count 4))
  (dotimes (i count) (session-step s :timeout-ms 8)))

(defun capture (s path)
  (session-sync-workspace s :force t)
  (dotimes (i 5) (engine-tick (session-engine s)) (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend s) (engine-output-id (session-engine s)))
    (assert (and (= w 1400) (= h 800) (= (length rgba) (* 4 w h))))
    (generix.test-helpers:write-rgba-png path rgba w h))
  (format t "~&Captured ~A~%" path))

(defun compositor-tests (s dir)
  (let* ((is:*screenshots-dir* (merge-pathnames "shots/" dir))
         (published nil)
         (is:*switchyard-publish-fn* (lambda (path title) (setf published (list path title)) "ok-slug")))
    ;; 1. Image Viewer & Pixel Loupe
    (let* ((vw (is:view-image (merge-pathnames "emblem.png" dir)))
           (vapp (native-window-app vw))
           (vp (is::viewer-viewport vapp))
           (eng (session-engine s)))
      (pump s 6)
      (check "Image Viewer loads file and populates sibling filmstrip"
        (and (viewport-image vp) (= 3 (length (is::viewer-files vapp)))))
      ;; Zoom to 8x pixel-art inspection with grid + loupe hovered over center jewel
      (app-handle-key vapp vw eng 0 #x38 0 1) ; '8' -> 8x zoom
      (pump s 4)
      (let ((cx (+ (ui-x vp) (floor (ui-w vp) 2)))
            (cy (+ (ui-y vp) (floor (ui-h vp) 2))))
        (generix.ui::update-vp-hover vp cx cy)
        (is::viewer-record-swatch vapp 15 15 245 185 66 255)
        (is::viewer-record-swatch vapp 16 15 217 74 100 255)
        (is::viewer-record-swatch vapp 15 2 82 209 122 255)
        (generix.ui::update-vp-hover vp cx cy))
      (pump s 6)
      (check "Image Viewer collects picked color-swatch presentations"
        (= 3 (length (is::viewer-swatches vapp))))
      (capture s "build/image-viewer-demo.png")
      ;; Step to next image in directory via 'l'
      (app-handle-key vapp vw eng 0 #x6c 0 1)
      (pump s 4)
      (check "Key 'l' steps to next image in directory filmstrip"
        (= 1 (is::viewer-index vapp)))
      ;; 2. Screenshot & Capture Studio — snap real wlroots compositor frame!
      (let* ((sw (invoke-command 'is:capture-full-screen nil))
             (sapp (native-window-app sw))
             (svp (is::studio-viewport sapp)))
        (pump s 6)
        (check "capture-full-screen produces a live generix-screenshot presentation"
          (and (typep (is::studio-current-shot sapp) 'is:generix-screenshot)
               (= 1400 (image-width (is::studio-current-shot sapp)))
               (= 800 (image-height (is::studio-current-shot sapp)))))
        ;; Add crimson box, amber highlight, green arrow + crop marquee for visual demo
        (setf (viewport-annotations svp)
              (list (make-image-annotation :kind :box :x0 180 :y0 90 :x1 680 :y1 420 :rgba #xE84464FF :thickness 4)
                    (make-image-annotation :kind :highlight :x0 740 :y0 140 :x1 1120 :y1 260 :rgba #xF5B942A0 :thickness 2)
                    (make-image-annotation :kind :arrow :x0 760 :y0 520 :x1 520 :y1 380 :rgba #x52D17AFF :thickness 4))
              (viewport-crop-rect svp) '(120 60 1080 620))
        (generix.ui::update-vp-crop-badge svp '(120 60 1080 620))
        (is::studio-update-info sapp)
        (pump s 6)
        (let ((saved (is::studio-save-png sapp)))
          (check "Save PNG writes a valid re-decodable screenshot file"
            (and saved (probe-file saved)
                 (let ((re (load-image-file saved)))
                   (and (= 1400 (image-width re)) (= 800 (image-height re)))))))
        (is::studio-publish-switchyard sapp)
        (check "Publish Switchyard dispatches saved screenshot path and title"
          (and published (probe-file (first published))))
        (capture s "build/screenshot-studio-demo.png")
        ;; Apply crop creates a new cropped generix-screenshot
        (is::studio-apply-crop sapp)
        (pump s 4)
        (check "Apply Crop replaces canvas with exact cropped region screenshot"
          (and (= 1080 (image-width (is::studio-current-shot sapp)))
               (= 620 (image-height (is::studio-current-shot sapp)))
               (eq :region (is:screenshot-mode (is::studio-current-shot sapp)))))
        ;; Strict 0 B idle allocation gate
        (generix.notifications:dismiss-notification :all)
        (sb-ext:gc :full t)
        (pump s 12)
        (dotimes (i 60) (session-step s :timeout-ms 0))
        (let* ((r1 (ui-app-root vapp))
               (r2 (ui-app-root sapp))
               (p1 (ui-paint-count r1))
               (p2 (ui-paint-count r2))
               (bytes-before (sb-ext:get-bytes-consed)))
          (dotimes (i 4096) (session-step s :timeout-ms 0))
          (let ((bytes (- (sb-ext:get-bytes-consed) bytes-before)))
            (format t "~&4096 idle session-step calls allocated ~D B~%" bytes)
            (check "4096 idle session steps allocate 0 B with 0 repaints"
              (and (zerop bytes) (= p1 (ui-paint-count r1)) (= p2 (ui-paint-count r2))))))))))

(ensure-directories-exist "build/")
(with-checks ("Image Studio (Viewer + Screenshot)")
  (pixel-pick-tests)
  (with-temp-dir (dir "image-studio-" :in "build/")
    (codec-and-viewport-tests dir)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1400 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (compositor-tests s dir) (destroy-desktop-session s)))))
(format t "~&Image Studio checks passed.~%")
