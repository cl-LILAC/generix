;;;; Regression tests for Wave 6C: Full HiDPI Backing Support (rgba-canvas,
;;;; Scaled FreeType Fonts, Direct-SAP Callers, Native Windows, Front Panel,
;;;; Top Bar, Foreign SSD Chrome, Overview Partial Upload Wiring, and 0 B Idle on 2x).
;;;;
;;;; Run from repo root after building mock and font shims:
;;;;   make test-perf-hidpi-canvas
;;;;   # or:
;;;;   HOME=/tmp/generix-test-perf-hidpi-canvas sbcl --noinform --non-interactive \
;;;;     --load tests/test-perf-hidpi-canvas.lisp

(require :sb-posix)
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-hidpi-canvas-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.canvas
        #:generix.theme #:generix.windows #:generix.ui #:generix.front-panel
        #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:icons #:generix.icons)
                    (#:img #:generix.image)
                    (#:jewel #:generix.jewel)
                    (#:ov #:generix.overview)))
(in-package #:generix.perf-hidpi-canvas-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; Texture Lifecycle & Upload Spies
;;; ---------------------------------------------------------------------------

(defvar *tex-sizes* nil
  "When bound to a hash-table, maps created texture handle -> (width . height).")

(defvar *tex-destroyed* nil
  "When bound to a hash-table, marks destroyed texture handle -> T.")

(defvar *tex-uploads* nil
  "When bound to T (or a list container cons), records (tex x y w h stride) uploads.")

(defmethod backend-create-texture :around ((backend c-hal-backend) w h)
  (let ((tex (call-next-method)))
    (when *tex-sizes*
      (setf (gethash tex *tex-sizes*) (cons w h)))
    tex))

(defmethod backend-destroy-texture :before ((backend c-hal-backend) tex)
  (when *tex-destroyed*
    (setf (gethash tex *tex-destroyed*) t)))

(defmethod backend-upload-texture :before ((backend c-hal-backend) tex x y w h sap stride)
  (declare (ignore sap))
  (when *tex-uploads*
    (push (list tex x y w h stride) (car *tex-uploads*))))

(defun pump (s &optional (n 4))
  (loop repeat n do (session-step s :timeout-ms 0)))

(defun phys-pixel (canvas px py)
  (let ((pw (canvas-pixel-width canvas)))
    (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ (* py pw) px)))))

(defun region-any-diff-p (canvas px0 py0 px1 py1 bg-u32)
  (let ((pw (canvas-pixel-width canvas))
        (sap (canvas-sap canvas)))
    (loop for py from py0 below py1 do
      (let ((row (* py pw)))
        (loop for px from px0 below px1 do
          (when (/= (sb-sys:sap-ref-32 sap (* 4 (+ row px))) bg-u32)
            (return-from region-any-diff-p t)))))
    nil))

(defun configure-two-heads (backend &key (w1 1920) (h1 1080) (scale1 1.0f0) (en1 t)
                                         (x2 1920) (y2 0) (w2 2160) (h2 3840) (scale2 2.0f0) (en2 t))
  (let* ((probed (backend-probe-outputs backend))
         (heads (copy-tree probed))
         (h-one (first heads))
         (h-two (second heads)))
    (setf (getf h-one :x) 0
          (getf h-one :y) 0
          (getf h-one :width) w1
          (getf h-one :height) h1
          (getf h-one :scale) (float scale1 1.0f0)
          (getf h-one :transform) 0
          (getf h-one :enabled) en1
          (getf h-two :x) x2
          (getf h-two :y) y2
          (getf h-two :width) w2
          (getf h-two :height) h2
          (getf h-two :scale) (float scale2 1.0f0)
          (getf h-two :transform) 0
          (getf h-two :enabled) en2)
    (backend-apply-output-config backend heads)))

;;; ---------------------------------------------------------------------------
;;; 1. 1x & HiDPI Canvas Core Primitives, Fonts, Icons, Blits, and Shadows
;;; ---------------------------------------------------------------------------

(defun clipped-fill-tests ()
  ;; Alternating aligned/unaligned rows and spans on both sides of a
  ;; wide store. Inspect every physical pixel, including the untouched rim.
  (dolist (scale '(65536 81920 98304 131072))
    (let* ((c (make-rgba-canvas 25 9 :scale-fp scale))
           (pw (canvas-pixel-width c))
           (ph (canvas-pixel-height c)))
      (unwind-protect
           (flet ((edge (v) (round (* v scale) 65536)))
             (check (format nil "Clipped fills match scalar pixels at scale ~D" scale)
               (loop for x from -3 to 25 always
                 (loop for w from -1 to 30 always
                   (progn
                     (canvas-clear c #x123456ff)
                     (with-canvas-clip (c 1 2 21 9)
                       (with-canvas-clip (c 2 0 25 7)
                         (canvas-fill-rect c x -1 w 12 #xff804080)))
                     (loop for py below ph always
                       (loop for px below pw always
                         (= (phys-pixel c px py)
                            (if (and (<= (edge (max x 2)) px)
                                     (< px (edge (min 22 (+ x w))))
                                     (<= (edge 2) py) (< py (edge 7)))
                                #x80804020 #xff123456))))))))
             (canvas-clear c #x123456ff)
             (canvas-fill-bevel-rect c 1 1 23 7 nil #xffffffff #x000000ff :bevel 2)
             (check (format nil "Unfilled frame bevel preserves the interior at scale ~D" scale)
               (and (= #xffffffff (phys-pixel c (edge 10) (edge 1)))
                    (= #xff123456 (phys-pixel c (edge 10) (edge 4)))
                    (= #xff000000 (phys-pixel c (edge 10) (edge 7)))))
             (check (format nil "Packed rectangle fills allocate 0 B at scale ~D" scale)
               (let ((before (sb-ext:get-bytes-consed)))
                 (dotimes (i 4096)
                   (canvas-fill-rect c (logand 1 i) 0 23 9 #xff8040ff))
                 (= before (sb-ext:get-bytes-consed)))))
        (destroy-rgba-canvas c)))))

(defun text-range-tests ()
  (ensure-fonts-loaded)
  (dolist (scale '(65536 81920 98304 131072))
    (let ((a (make-rgba-canvas 128 28 :scale-fp scale))
          (b (make-rgba-canvas 128 28 :scale-fp scale)))
      (unwind-protect
           (flet ((draw (canvas text start end)
                    (canvas-clear canvas #x102030FF)
                    (with-canvas-clip (canvas 7 2 100 19)
                      (canvas-draw-text canvas text 1 0 #xFFFFFFFF :start start :end end :font :mono))))
             (check (format nil "Clipped character ranges equal substrings and advances at ~D" scale)
               (loop for text in (list (coerce "abcdeff" 'simple-base-string)
                                       "abcλéff" (make-array 7 :element-type 'character
                                                              :displaced-to "xabcλéffy"
                                                              :displaced-index-offset 1))
                     always (loop for (start end) in '((0 7) (1 6) (2 4) (3 3) (7 7))
                                  for part = (subseq text start end)
                                  always (and (= (draw a text start end) (draw b part 0 (length part))
                                                 (canvas-measure-text a text :start start :end end :font :mono))
                                              (loop for i from 0 below (* (canvas-stride a) (canvas-pixel-height a)) by 4
                                                    always (= (sb-sys:sap-ref-32 (canvas-sap a) i)
                                                              (sb-sys:sap-ref-32 (canvas-sap b) i)))))))
             (check "Invalid spans fail before reaching the font renderer"
               (and (not (ignore-errors (draw a "abc" -1 2)))
                    (not (ignore-errors (draw a "abc" 0 4)))
                    (not (ignore-errors (canvas-measure-text b "abc" :start 2 :end 1))))))
        (destroy-rgba-canvas a)
        (destroy-rgba-canvas b)))))

(defclass custom-frame-theme (generix.theme::motif-theme) ())

(defun frame-coverage-tests ()
  (let ((app (allocate-instance (find-class 'generix.workbench::workbench-app))))
    (check "A custom painter or another app gets the ordinary pane clear"
      (and (not (generix.windows::%app-covers-pane-p app (allocate-instance (find-class 'custom-frame-theme))))
           (not (generix.windows::%app-covers-pane-p (make-instance 'ui-window-app) (active-theme)))))
    (check "Workbench frames replace every pixel in the clip, with and without titlebars"
      (loop for theme in (list-themes) always
        (and (generix.windows::%app-covers-pane-p app theme)
             (loop for scale in '(65536 81920 98304 114688 131072) always
               (let ((a (make-rgba-canvas 139 91 :scale-fp scale))
                     (b (make-rgba-canvas 139 91 :scale-fp scale)))
                 (unwind-protect
                      (loop for generix.theme::*show-window-titlebars* in '(nil t) always
                        (progn
                          (canvas-clear a #x131941ff)
                          (canvas-clear b #x131941ff)
                          (with-canvas-clip (a 0 1 136 90)
                            (canvas-clear a #xff6a55ff)
                            (draw-window-frame theme a 139 91 "A" :focused-p t))
                          (with-canvas-clip (b 0 1 136 90)
                            (draw-window-frame theme b 139 91 "A" :focused-p t))
                          (loop for y below (canvas-pixel-height a) always
                            (loop for x below (canvas-pixel-width a) always
                              (= (phys-pixel a x y) (phys-pixel b x y))))))
                   (destroy-rgba-canvas a)
                   (destroy-rgba-canvas b)))))))))

(defun canvas-primitive-tests ()
  (ensure-fonts-loaded)
  (icons:ensure-default-icons-loaded)
  (let ((meta-before (hash-table-count generix.canvas::*canvas-hidpi-meta*))
        (sap-before (hash-table-count generix.canvas::*canvas-hidpi-by-sap*)))

    ;; A) 1x canvas has 0 meta entries and exact identity dimensions
    (let ((c1 (make-rgba-canvas 64 48))
          (c1-explicit (make-rgba-canvas 64 48 :scale-fp +canvas-scale-fp-one+))
          (c1-clamped (make-rgba-canvas 64 48 :scale-fp 32768)))
      (unwind-protect
           (progn
             (check "1x canvases insert 0 entries into *canvas-hidpi-meta* and report exact identity metrics"
               (and (= meta-before (hash-table-count generix.canvas::*canvas-hidpi-meta*))
                    (= sap-before (hash-table-count generix.canvas::*canvas-hidpi-by-sap*))
                    (= 64 (canvas-width c1) (canvas-pixel-width c1))
                    (= 48 (canvas-height c1) (canvas-pixel-height c1))
                    (= 256 (canvas-stride c1))
                    (= +canvas-scale-fp-one+ (canvas-scale-fp c1)
                       (canvas-scale-fp c1-explicit) (canvas-scale-fp c1-clamped))))
             ;; Bit-identical 1x rendering between default and explicit :scale-fp 65536
             (dolist (c (list c1 c1-explicit))
               (canvas-clear c #x102030FF)
               (canvas-fill-bevel-rect c 4 4 40 24 #x405060FF #x8090A0FF #x101820FF :bevel 2)
               (canvas-fill-machined-bevel c 8 8 28 16 #x334455FF #x778899FF #x112233FF)
               (canvas-draw-text c "Hi" 10 10 #xFFFFFFFF :font :ui)
               (icons:canvas-draw-icon c :lambda 44 6 :size 16))
             (let ((same t))
               (dotimes (i (* 64 48))
                 (unless (= (sb-sys:sap-ref-32 (canvas-sap c1) (* i 4))
                            (sb-sys:sap-ref-32 (canvas-sap c1-explicit) (* i 4)))
                   (setf same nil)
                   (return)))
               (check "1x canvas drawing (rect, bevel, machined, text, icon) is 100% bit-identical"
                 same)))
        (destroy-rgba-canvas c1)
        (destroy-rgba-canvas c1-explicit)
        (destroy-rgba-canvas c1-clamped)))

    ;; B) 2x canvas: logical vs physical dimensions, full physical coverage past 1x bounds, zero leaks
    (let* ((w 120) (h 80)
           (sfp (* 2 +canvas-scale-fp-one+))
           (c2 (make-rgba-canvas w h :scale-fp sfp))
           (bg-rgba #x102030FF)
           (bg32 (generix.canvas::%rgba->premul-argb32 bg-rgba))
           (red-rgba #xE04030FF)
           (red32 (generix.canvas::%rgba->premul-argb32 red-rgba)))
      (unwind-protect
           (progn
             (check "2x canvas reports logical 120x80 and physical 240x160 with stride 960"
               (and (= 120 (canvas-width c2))
                    (= 80 (canvas-height c2))
                    (= 240 (canvas-pixel-width c2))
                    (= 160 (canvas-pixel-height c2))
                    (= 960 (canvas-stride c2))
                    (= sfp (canvas-scale-fp c2))
                    (= (1+ meta-before) (hash-table-count generix.canvas::*canvas-hidpi-meta*))
                    (= (1+ sap-before) (hash-table-count generix.canvas::*canvas-hidpi-by-sap*))))

             ;; canvas-clear + canvas-fill-rect past 1x bounds (logical 70..110, 50..70 -> physical 140..220, 100..140)
             (canvas-clear c2 bg-rgba)
             (canvas-fill-rect c2 70 50 40 20 red-rgba)
             (check "canvas-fill-rect at 2x fills exact physical [140,220)x[100,140) past 1x bounds"
               (and (= bg32 (phys-pixel c2 139 100))
                    (= bg32 (phys-pixel c2 140 99))
                    (= red32 (phys-pixel c2 140 100))
                    (= red32 (phys-pixel c2 219 139))
                    (= bg32 (phys-pixel c2 220 139))
                    (= bg32 (phys-pixel c2 219 140))))

             ;; canvas-fill-bevel-rect + canvas-fill-machined-bevel past 1x bounds
             (canvas-clear c2 bg-rgba)
             (canvas-fill-bevel-rect c2 65 45 44 26 #x445566FF #x99AABBFF #x112233FF :bevel 2)
             (check "canvas-fill-bevel-rect at 2x renders full beveled rect in physical quadrant [130,218)x[90,142)"
               (and (region-any-diff-p c2 130 90 218 142 bg32)
                    (= (generix.canvas::%rgba->premul-argb32 #x99AABBFF) (phys-pixel c2 130 90))
                    (= (generix.canvas::%rgba->premul-argb32 #x112233FF) (phys-pixel c2 217 141))))

             (canvas-clear c2 bg-rgba)
             (canvas-fill-machined-bevel c2 65 45 44 26 #x445566FF #x99AABBFF #x112233FF)
             (check "canvas-fill-machined-bevel at 2x writes sheen gradient into full physical backing"
               (and (region-any-diff-p c2 136 96 210 136 bg32)
                    (/= (phys-pixel c2 160 100) (phys-pixel c2 160 130))))

             ;; canvas-draw-text at 2x: scaled FreeType handle cached & ink rendered past 1x bounds
             (canvas-clear c2 bg-rgba)
             (let* ((adv (canvas-draw-text c2 "HiDPI" 65 48 #xFFFFFFFF :font :ui-bold))
                    (expected-adv (measure-text "HiDPI" :font :ui-bold)))
               (check "canvas-draw-text at 2x renders crisp scaled text past 1x bounds and returns logical advance"
                 (and (region-any-diff-p c2 130 96 236 140 bg32)
                      (plusp adv)
                      (<= (abs (- adv expected-adv)) 4)
                      (or (null generix.canvas::*font-regular*)
                          (plusp (hash-table-count generix.canvas::*scaled-fonts*))))))

             ;; canvas-draw-icon at 2x: renders scaled icon past 1x bounds
             (canvas-clear c2 bg-rgba)
             (icons:canvas-draw-icon c2 :lambda 70 48 :size 24)
             (check "canvas-draw-icon at 2x draws 48x48 physical icon into [140,188)x[96,144)"
               (and (region-any-diff-p c2 140 96 188 144 bg32)
                    (not (region-any-diff-p c2 0 0 136 92 bg32))))

             ;; vp-blit-image at 2x: blits image into full physical rect past 1x bounds
             (canvas-clear c2 bg-rgba)
             (let* ((rgba (make-array (* 4 4 4) :element-type '(unsigned-byte 8) :initial-element #xFF))
                    (test-img (img:make-generix-image 4 4 rgba)))
               (dotimes (i 16)
                 (setf (aref rgba (+ (* i 4) 0)) #x22
                       (aref rgba (+ (* i 4) 1)) #xCC
                       (aref rgba (+ (* i 4) 2)) #x44
                       (aref rgba (+ (* i 4) 3)) #xFF))
               (generix.ui::vp-blit-image c2 test-img 70 50 20 16 0 0 w h)
               (let ((expected #xFF22CC44))
                 (check "vp-blit-image at 2x blits crisp pixels to physical [140,180)x[100,132)"
                   (and (= expected (phys-pixel c2 140 100))
                        (= expected (phys-pixel c2 179 131))
                        (= bg32 (phys-pixel c2 139 100))
                        (= bg32 (phys-pixel c2 180 131))))))

             ;; shade-pixels & canvas-fill-drop-shadow at 2x darken skirt past 1x bounds
             (let ((lit-rgba #xC0C0C0FF))
               (canvas-clear c2 lit-rgba)
               (let ((lit32 (generix.canvas::%rgba->premul-argb32 lit-rgba)))
                 (jewel::shade-pixels c2 70 46 20 16 3 4 4 120)
                 (check "shade-pixels at 2x darkens shadow skirt in physical coords past 1x bounds"
                   (and (= lit32 (phys-pixel c2 150 100))     ;; inside control untouched
                        (/= lit32 (phys-pixel c2 182 108))    ;; right shadow darkened
                        (/= lit32 (phys-pixel c2 156 126))))) ;; bottom shadow darkened
               (canvas-clear c2 lit-rgba)
               (let ((lit32 (generix.canvas::%rgba->premul-argb32 lit-rgba)))
                 (canvas-fill-drop-shadow c2 70 46 20 16 :offset-x 3 :offset-y 4 :spread 4 :alpha 120)
                 (check "canvas-fill-drop-shadow at 2x darkens shadow skirt in physical coords"
                   (and (= lit32 (phys-pixel c2 150 100))
                        (/= lit32 (phys-pixel c2 182 108))
                        (/= lit32 (phys-pixel c2 156 126)))))))
        (destroy-rgba-canvas c2))

      (check "destroy-rgba-canvas cleans up *canvas-hidpi-meta* and *canvas-hidpi-by-sap* with zero leak"
        (and (= meta-before (hash-table-count generix.canvas::*canvas-hidpi-meta*))
             (= sap-before (hash-table-count generix.canvas::*canvas-hidpi-by-sap*)))))

    ;; C) Fractional 1.5x scale: adjacent rects meet with zero seams and zero overlap
    (let* ((c15 (make-rgba-canvas 40 20 :scale-fp 98304))
           (col-a #xAA2222FF)
           (col-b #x22AA22FF)
           (a32 (generix.canvas::%rgba->premul-argb32 col-a))
           (b32 (generix.canvas::%rgba->premul-argb32 col-b)))
      (unwind-protect
           (progn
             (canvas-clear c15 #x000000FF)
             (canvas-fill-rect c15 0 0 3 10 col-a)
             (canvas-fill-rect c15 3 0 3 10 col-b)
             (let ((seam (canvas-scale-px 3 98304))
                   (end-b (canvas-scale-px 6 98304)))
               (check "1.5x adjacent rects [0,3) and [3,6) meet with zero gap and zero overlap"
                 (and (= 60 (canvas-pixel-width c15))
                      (= 30 (canvas-pixel-height c15))
                      (= a32 (phys-pixel c15 (1- seam) 5))
                      (= b32 (phys-pixel c15 seam 5))
                      (= b32 (phys-pixel c15 (1- end-b) 5))))))
        (destroy-rgba-canvas c15)))))

;;; ---------------------------------------------------------------------------
;;; 2. Session HiDPI Wiring: Native Windows, Migration, Partial Upload,
;;;    Front Panel, Top Bar, Foreign SSD Chrome & 0 B Idle on 2x Output
;;; ---------------------------------------------------------------------------

(defun hidpi-session-tests (s)
  (let* ((eng (session-engine s))
         (be (session-backend s))
         (orig-motion (setting-value :ui-motion-profile))
         (orig-chrome (setting-value :chrome-mode))
         (probed (backend-probe-outputs be))
         (id1 (getf (first probed) :id))
         (id2 (getf (second probed) :id)))
    (unwind-protect
         (progn
           (setf (setting-value :ui-motion-profile :by :test) :instant)

           ;; Heterogeneous 2-head setup: Output 1 = 1920x1080@1x, Output 2 = 1080x1920@2x (2160x3840 phys)
           (check "Configure 1x primary + 2x secondary outputs"
             (configure-two-heads be :w1 1920 :h1 1080 :scale1 1.0f0
                                     :x2 1920 :y2 0 :w2 2160 :h2 3840 :scale2 2.0f0))
           (pump s 4)

           ;; A) Native window on 1x -> move to 2x -> partial damage upload -> move back to 1x
           (let* ((win (invoke-command 'open-settings nil))
                  (entry (window-entry win))
                  (o1 (engine-find-output eng id1))
                  (o2 (engine-find-output eng id2)))
             (unwind-protect
                  (progn
                    (pump s 4)
                    (let* ((c1 (native-window-canvas win))
                           (t1 (surface-entry-texture-id entry))
                           (lw1 (surface-entry-width entry))
                           (lh1 (surface-entry-height entry)))
                      (check "Native window on 1x output has 1x canvas and logical-size texture"
                        (and c1
                             (= +canvas-scale-fp-one+ (canvas-scale-fp c1))
                             (= lw1 (canvas-width c1) (canvas-pixel-width c1))
                             (= lh1 (canvas-height c1) (canvas-pixel-height c1))
                             (equal (cons lw1 lh1) (gethash t1 *tex-sizes*))))

                      ;; Move native window to 2x output
                      (engine-move-to-output eng entry o2)
                      (pump s 4)
                      (let* ((c2 (native-window-canvas win))
                             (t2 (surface-entry-texture-id entry))
                             (lw2 (surface-entry-width entry))
                             (lh2 (surface-entry-height entry)))
                        (check "Moving native window to 2x output destroys 1x tex and allocates 2w x 2h texture"
                          (and c2
                               (/= t1 t2)
                               (gethash t1 *tex-destroyed*)
                               (= (* 2 +canvas-scale-fp-one+) (canvas-scale-fp c2))
                               (= lw2 (canvas-width c2))
                               (= lh2 (canvas-height c2))
                               (= (* 2 lw2) (canvas-pixel-width c2))
                               (= (* 2 lh2) (canvas-pixel-height c2))
                               (equal (cons (* 2 lw2) (* 2 lh2)) (gethash t2 *tex-sizes*))))

                        ;; Partial damage upload at 2x uploads exact scaled physical sub-rect & stride
                        (multiple-value-bind (cx cy cw ch)
                            (frame-content-geometry (active-theme) lw2 lh2)
                          (declare (ignore cw ch))
                          (let ((uploads (list nil)))
                            (let ((*tex-uploads* uploads))
                              (generix.windows::invalidate-content-rect win 10 12 40 36)
                              (pump s 2))
                            (let ((hit (find t2 (car uploads) :key #'first)))
                              (check "Partial repaint-native-region on 2x window uploads exact scaled physical sub-rect"
                                (and hit
                                     (= (second hit) (* 2 (+ cx 10)))
                                     (= (third hit) (* 2 (+ cy 12)))
                                     (= (fourth hit) (* 2 30))
                                     (= (fifth hit) (* 2 24))
                                     (= (sixth hit) (* 8 lw2)))))))

                        ;; Move back to 1x output
                        (engine-move-to-output eng entry o1)
                        (pump s 4)
                        (let* ((c3 (native-window-canvas win))
                               (t3 (surface-entry-texture-id entry))
                               (lw3 (surface-entry-width entry))
                               (lh3 (surface-entry-height entry)))
                          (check "Moving native window back to 1x output destroys 2x tex and restores 1x backing"
                            (and c3
                                 (/= t2 t3)
                                 (gethash t2 *tex-destroyed*)
                                 (= +canvas-scale-fp-one+ (canvas-scale-fp c3))
                                 (equal (cons lw3 lh3) (gethash t3 *tex-sizes*))))))))
               (when (native-window-live-p win)
                 (window-close-request win eng))
               (pump s 2)))

           ;; B) Panel output at 2.0x (2560x1600 physical -> 1280x800 logical @ 2.0x)
           (setf (setting-value :chrome-mode :by :test) :front-panel+top-strip)
           (check "Switch primary/panel output to 2.0x HiDPI (2560x1600 physical = 1280x800 logical)"
             (configure-two-heads be :w1 2560 :h1 1600 :scale1 2.0f0
                                     :x2 1280 :y2 0 :w2 1920 :h2 1080 :scale2 1.0f0 :en2 nil))
           (pump s 6)

           (let* ((fp-c (generix.session::%session-front-panel-canvas s))
                  (fp-t (generix.session::%session-front-panel-tex s))
                  (tb-c (session-top-bar-canvas s))
                  (tb-t (generix.session::session-top-bar-tex s)))
             (check "Front Panel on 2x output creates 2560x188 physical texture with logical 1280x94 canvas"
               (and fp-c
                    (= 1280 (canvas-width fp-c))
                    (= 94 (canvas-height fp-c))
                    (= 2560 (canvas-pixel-width fp-c))
                    (= 188 (canvas-pixel-height fp-c))
                    (= (* 2 +canvas-scale-fp-one+) (canvas-scale-fp fp-c))
                    (equal '(2560 . 188) (gethash fp-t *tex-sizes*))))
             (check "Top Bar on 2x output creates 2560x48 physical texture with logical 1280x24 canvas"
               (and tb-c
                    (= 1280 (canvas-width tb-c))
                    (= 24 (canvas-height tb-c))
                    (= 2560 (canvas-pixel-width tb-c))
                    (= 48 (canvas-pixel-height tb-c))
                    (= (* 2 +canvas-scale-fp-one+) (canvas-scale-fp tb-c))
                    (equal '(2560 . 48) (gethash tb-t *tex-sizes*)))))

           ;; C) Foreign SSD chrome frame + Native window + 0 B idle gate on 2x output!
           (let* ((nat-win (invoke-command 'open-settings nil))
                  (fsid (hal-mock-inject-surface-map be "foot" "HiDPI Foreign" 640 400)))
             (unwind-protect
                  (progn
                    (pump s 6)
                    (let* ((fentry (generix.tier1::%find-surface-entry eng fsid))
                           (fc (and fentry (surface-entry-chrome-canvas fentry)))
                           (ftex (and fentry (surface-entry-chrome-texture-id fentry)))
                           (fw (and fentry (surface-entry-chrome-w fentry)))
                           (fh (and fentry (surface-entry-chrome-h fentry))))
                      (check "Foreign SSD frame on 2x output creates physical 2w x 2h chrome texture"
                        (and fentry fc
                             (= (* 2 +canvas-scale-fp-one+) (canvas-scale-fp fc))
                             (= (* 2 fw) (canvas-pixel-width fc))
                             (= (* 2 fh) (canvas-pixel-height fc))
                             (equal (cons (* 2 fw) (* 2 fh)) (gethash ftex *tex-sizes*)))))

                    ;; 0 B idle allocation gate on 2x HiDPI output with active native + foreign + Front Panel + Top Bar!
                    (generix.notifications:dismiss-notification :all)
                    (let ((prev-widget-poll (generix.session::next-widget-poll s)))
                      (unwind-protect
                           (progn
                             (setf (generix.session::next-widget-poll s) most-positive-fixnum)
                             (let ((quota-pkg (find-package :generix.ai-quota)))
                               (when quota-pkg
                                 (let ((sym (find-symbol "*NEXT-CHECK*" quota-pkg)))
                                   (when (and sym (boundp sym))
                                     (setf (symbol-value sym) most-positive-fixnum)))))
                             (let ((sw-pkg (find-package :generix.switchyard-app)))
                               (when sw-pkg
                                 (let ((sym (find-symbol "*NEXT-POLL*" sw-pkg)))
                                   (when (and sym (boundp sym))
                                     (setf (symbol-value sym) most-positive-fixnum)))))
                             (pump s 64)
                             (sb-ext:gc :full t)
                             (sb-impl::run-pending-finalizers)
                             (sb-ext:gc :full t)
                             (let ((f0 (engine-frame-count eng))
                                   (before (sb-ext:get-bytes-consed)))
                               (dotimes (i 4096)
                                 (session-step s :timeout-ms 0))
                               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                                 (check (format nil "4096 idle session-steps on 2x HiDPI output allocate 0 B (~D B)" bytes)
                                   (and (zerop bytes)
                                        (= f0 (engine-frame-count eng)))))))
                        (setf (generix.session::next-widget-poll s) prev-widget-poll))))
               (when (native-window-live-p nat-win)
                 (window-close-request nat-win eng))
               (pump s 2))))
      (setf (setting-value :chrome-mode :by :test) orig-chrome
            (setting-value :ui-motion-profile :by :test) orig-motion))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Wave 6C Full HiDPI Backing Support")
  (clipped-fill-tests)
  (text-range-tests)
  (canvas-primitive-tests)
  (frame-coverage-tests)
  (with-temp-dir (dir "perf-hidpi-canvas-")
    (let ((old-home (uiop:getenv "HOME"))
          (old-xdg (uiop:getenv "XDG_CONFIG_HOME"))
          (old-outs (uiop:getenv "GENERIX_HEADLESS_OUTPUTS"))
          (*tex-sizes* (make-hash-table :test #'eql))
          (*tex-destroyed* (make-hash-table :test #'eql)))
      (unwind-protect
           (progn
             (sb-posix:setenv "HOME" (namestring dir) 1)
             (sb-posix:setenv "XDG_CONFIG_HOME" (namestring (merge-pathnames ".config/" dir)) 1)
             (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "2" 1)
             (let ((s (make-workspace-session :library "build/libhal_mock.so"
                                              :nested-p nil :headless-p t
                                              :width 1920 :height 1080
                                              :launch-listener-p nil
                                              :launch-inspector-p nil)))
               (unwind-protect (hidpi-session-tests s)
                 (destroy-desktop-session s))))
        (if old-home (sb-posix:setenv "HOME" old-home 1) (sb-posix:unsetenv "HOME"))
        (if old-xdg (sb-posix:setenv "XDG_CONFIG_HOME" old-xdg 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))
        (if old-outs (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" old-outs 1)
            (sb-posix:unsetenv "GENERIX_HEADLESS_OUTPUTS"))))))
