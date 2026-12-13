;;;; sbcl --noinform --non-interactive --load tests/test-wave-j1.lisp
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(unless (find-package '#:generix.icons)
  (load (asdf:system-relative-pathname :generix "lisp/icons.lisp")))
(unless (find-package '#:generix.sound)
  (load (asdf:system-relative-pathname :generix "lisp/sound.lisp")))

(defpackage #:generix.wave-j1-tests
  (:use #:cl #:generix.test-helpers #:generix.canvas #:generix.icons #:generix.sound))
(in-package #:generix.wave-j1-tests)

(defun pixel (canvas x y)
  (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y (canvas-width canvas))))))

(defun checksum (canvas)
  (let* ((n (* 4 (canvas-width canvas) (canvas-height canvas)))
         (bytes (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n) (setf (aref bytes i) (sb-sys:sap-ref-8 (canvas-sap canvas) i)))
    (generix.icons::crc32 bytes 0 n)))

(defun allocation-gate (description function)
  (dotimes (i 64) (funcall function))
  (sb-ext:gc :full t)
  (let ((start (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (funcall function))
    (let ((delta (- (sb-ext:get-bytes-consed) start)))
      (record-check description (zerop delta) (format nil "~D B across 4,096 calls" delta)))))

(defun hex-bytes (text)
  (let ((bytes (make-array (/ (length text) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length bytes) bytes)
      (setf (aref bytes i) (parse-integer text :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun decoder-tests ()
  ;; Independent zlib fixtures with long, overlapping matches.
  (dolist (hex '("780173747276717573f7701ca547e9517a941ea547e9517a941ea547e9517a941ea547e9517a941ea547e9517a941ea547e9517a941ea547e9517a941ea547e9114c2726258fa251348a46d15041005b8229bd"
                 "78daedc5090900201000b06ce77b35d4fe1dcc210e068b525b1f33c3b66ddbb66ddbb66ddbb6ed8f5ffb00bce2025b8229bd"))
    (run-check "Fixed/dynamic Huffman decoding and overlapping distance copies"
      (let ((out (generix.icons::inflate-zlib (hex-bytes hex) 9203)))
        (loop for v across out for i from 0 always
          (= v (char-code (if (< i 8000) (char "ABCDEFGH" (mod i 8)) (char "abc" (mod (- i 8000) 3)))))))))
  ;; Stored DEFLATE block, split IDAT, RGB scanlines with filters 0 through 4.
  (with-temp-dir (dir "jewel-icons")
    (let ((file (merge-pathnames "filters.png" dir))
          (generix.icons::*icons* (make-hash-table :test #'equal :synchronized t)))
      (with-open-file (out file :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (hex-bytes "89504e470d0a1a0a0000000d49484452000000030000000508020000000f13c1f50000000d494441547801013200cdff000011223344b10e7aa2000000304944415455667788011f3041333333333333021f1f1f1f1f1f1f1f1f033e474f292929292929041f1f1f1f1f1f1f1f1fe25d0829f712497e0000000049454e44ae426082") out))
      (register-icon-file :test-rgb file)
      (let* ((icon (find-icon :test-rgb)) (dst (make-rgba-canvas 3 5)))
        (unwind-protect
             (run-check "Every RGB filter reconstructs exact opaque pixels"
               (canvas-draw-icon dst icon 0 0)
               (loop for y below 5 always
                 (loop for x below 3 for r = (+ (* 31 y) (* 51 x)) always
                   (= (pixel dst x y) (logior #xff000000 (ash r 16) (ash (+ r 17) 8) (mod (+ r 34) 256))))))
          (destroy-rgba-canvas dst))))))

(defun icon-tests (canvas)
  ;; CRCs of independently decoded BGRA bytes, premultiplied with round-to-nearest.
  (dolist (fixture '((:lambda 24 #xfe27d659) (:sun 24 #x936a2f47) (:workbench 32 #xd3d575aa)
                     (:files 32 #x879b82ef) (:side2 32 #x3f5d0b8d) (:fleet 32 #xe9f7ce20)
                     (:displays 32 #x8eafc12e) (:notes 32 #x113bf895) (:settings 32 #xcb7600bb)
                     (:lock 32 #x67bc6c0f)))
    (destructuring-bind (id size crc) fixture
      (run-check (format nil "~A native dimensions, opaque pixels and reference checksum" id)
        (let ((icon (find-icon id)) (dst (make-rgba-canvas size size)))
          (unwind-protect
               (progn (canvas-clear dst 0)
                      (canvas-draw-icon dst id 0 0)
                      (and (eq icon (find-icon id)) (= size (icon-width icon) (icon-height icon))
                           (= crc (checksum dst))
                           (loop for i below (* size size) thereis
                             (= 255 (sb-sys:sap-ref-8 (canvas-sap dst) (+ 3 (* i 4)))))))
            (destroy-rgba-canvas dst))))))
  (run-check "Unknown icon leaves destination untouched"
    (let ((before (checksum canvas)))
      (and (null (canvas-draw-icon canvas :missing 0 0)) (= before (checksum canvas)))))
  (let ((native (make-rgba-canvas 24 24)))
    (unwind-protect
         (progn
           (canvas-clear native 0)
           (canvas-draw-icon native :sun 0 0)
           (dolist (size '(48 18))
             (run-check (format nil "Nearest-neighbor sampling at ~D px" size)
               (canvas-clear canvas 0)
               (canvas-draw-icon canvas :sun 1 1 :size size)
               (loop for y below size always
                 (loop for x below size always
                   (= (pixel canvas (1+ x) (1+ y))
                      (pixel native (floor (* x 24) size) (floor (* y 24) size)))))))
           (run-check "Negative origin, half-open clipping and global alpha"
             (canvas-clear canvas #xffffffff)
             (with-canvas-clip (canvas 2 2 18 16)
               (canvas-draw-icon canvas :sun -2 -3 :alpha 128))
             (loop for y below 24 always
               (loop for x below 24 for actual = (pixel canvas x y) always
                 (if (and (<= 2 x 19) (<= 2 y 17))
                     (let* ((src (pixel native (+ x 2) (+ y 3)))
                            (white (- 255 (round (* 128 (ldb (byte 8 24) src)) 255))))
                       (and (= 255 (ldb (byte 8 24) actual))
                            (loop for shift in '(0 8 16) always
                              (= (ldb (byte 8 shift) actual)
                                 (+ white (round (* 128 (ldb (byte 8 shift) src)) 255))))))
                     (= actual #xffffffff))))))
      (destroy-rgba-canvas native)))
  (with-canvas-clip (canvas 2 1 18 15)
    (allocation-gate "Cached, clipped, scaled translucent icon blit"
                     (lambda () (canvas-draw-icon canvas :sun 0 0 :size 18 :alpha 192)))))

(defun primitive-tests (c)
  (flet ((bevel () (canvas-fill-machined-bevel c 2 2 20 22 #x808080ff #xffeeeeff #x333344ff
                                                :accent-top-rgba #xd94a64ff))
         (reticle () (canvas-draw-corner-reticle c 2 2 20 22 #xff0000ff))
         (drop-shadow () (canvas-fill-drop-shadow c 2 2 20 22)))
    (canvas-clear c 0) (bevel)
    (run-check "Machined hairline, miter, two-pixel accent and raised sheen"
      (and (= (pixel c 2 3) #xff080a0e) (= (pixel c 3 5) #xffffeeee)
           (= (pixel c 8 5) (pixel c 8 6) #xffd94a64)
           (> (pixel c 8 7) (pixel c 8 17)) (= (pixel c 20 20) #xff333344)))
    (canvas-fill-machined-bevel c 2 2 20 22 #x808080ff #xffeeeeff #x333344ff :sunken-p t)
    (run-check "Sunken bevel swaps light direction and gradient"
      (and (= (pixel c 3 5) #xff333344) (< (pixel c 8 7) (pixel c 8 17))))
    (canvas-clear c 0) (reticle)
    (run-check "Four separate bracket arms surround an untouched center"
      (and (every (lambda (xy) (= (pixel c (first xy) (second xy)) #xffff0000))
                  '((2 7) (7 2) (21 2) (21 7) (2 23) (7 23) (21 23)))
           (zerop (pixel c 12 2)) (zerop (pixel c 12 12))))
    (canvas-clear c #xffffffff) (drop-shadow)
    (run-check "Contact and skirt composite over opaque white"
      (and (= (pixel c 12 12) #xffffffff) (= (pixel c 22 24) #xff919191)
           (= (pixel c 27 28) #xffdadada) (= (pixel c 30 31) #xffffffff)))
    (allocation-gate "Existing Motif bevel"
                     (lambda () (canvas-fill-bevel-rect c 2 2 20 22 #x808080ff #xffeeeeff #x333344ff)))
    (allocation-gate "Machined bevel" #'bevel)
    (allocation-gate "Corner reticle" #'reticle)
    (allocation-gate "Drop shadow" #'drop-shadow)))

(defun le (bytes pos count)
  (loop for i below count sum (ash (aref bytes (+ pos i)) (* i 8))))
(defun tag-at (bytes pos tag)
  (loop for c across tag for i from pos always (= (char-code c) (aref bytes i))))

(defun sound-tests ()
  (dolist (cue '((:click 22) (:rocker 28) (:shade 25) (:unshade 25) (:open 30)
                 (:close 30) (:swap 32) (:eval 35) (:toast 40) (:boot 260)))
    (run-check (format nil "~A cached mono PCM, duration, header sizes and audible samples" (car cue))
      (let* ((buf (synthesize-ui-sound-wav (car cue))) (size (* 2 (round (* 44100 (second cue)) 1000))))
        (and (eq buf (synthesize-ui-sound-wav (car cue))) (= (length buf) (+ 44 size))
             (tag-at buf 0 "RIFF") (= (le buf 4 4) (+ size 36)) (tag-at buf 8 "WAVEfmt ")
             (= (le buf 20 2) (le buf 22 2) 1) (= 44100 (le buf 24 4))
             (= 2 (le buf 32 2)) (= 16 (le buf 34 2)) (tag-at buf 36 "data") (= (le buf 40 4) size)
             (loop for i from 44 below (length buf) by 2 thereis (< 100 (le buf i 2) 32768))))))
  (let ((generix.settings:*auto-save-config-p* nil))
    (allocation-gate "Headless sound gate" (lambda () (play-ui-sound :boot))))
  (let ((previous (generix.protocol:setting-value :ui-sounds))
        (generix.settings:*auto-save-config-p* nil))
    (unwind-protect
         (progn (setf (generix.protocol:setting-value :ui-sounds :by :config) nil)
                (let ((generix.settings:*auto-save-config-p* t))
                  (allocation-gate "Muted live desktop sound gate" (lambda () (play-ui-sound :click)))))
      (setf (generix.protocol:setting-value :ui-sounds :by :config) previous)))
  (run-check "Muted calls never started the playback worker" (null generix.sound::*worker*)))

(with-checks ("Jewel canvas, PNG icons and procedural audio")
  (run-check "All ten bundled icons registered and available" (and (= 10 (length (list-icons))) (ensure-default-icons-loaded)))
  (let ((canvas (make-rgba-canvas 64 64)))
    (unwind-protect (progn (canvas-clear canvas 0) (icon-tests canvas) (primitive-tests canvas))
      (destroy-rgba-canvas canvas)))
  (decoder-tests)
  (run-check "Activity identity colors and default finish"
    (and (equal (mapcar #'generix.theme:theme-jewel-color '(:dev :web :kernel :docs))
                '(#xd94a64ff #x4b9cf5ff #xf5b942ff #x52d17aff))
         (= (generix.theme:theme-jewel-color "Custom") (generix.theme:theme-jewel-color :custom))
         (eq :jewel-hybrid (generix.theme:theme-chrome-finish))))
  (allocation-gate "Chrome finish accessor" #'generix.theme:theme-chrome-finish)
  (let ((initial (generix.theme:theme-chrome-finish))
        (generation (generix.theme:theme-generation)))
    (unwind-protect
         (run-check "Changing the finish invalidates cached chrome"
           (setf (generix.protocol:setting-value :ui-chrome-finish :by :config) :flat-motif)
           (and (eq :flat-motif (generix.theme:theme-chrome-finish))
                (> (generix.theme:theme-generation) generation)))
      (setf (generix.protocol:setting-value :ui-chrome-finish :by :config) initial)))
  (sound-tests))
