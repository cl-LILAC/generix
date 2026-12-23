;;;; Wave J3: the motion engine, the eval spark, and Jewel Hybrid chrome on the
;;;; Desktop Context Menu, Meta-Run and the Super-Workbench.
;;;; Run from the repository root after building the wlroots, font and PTY libraries.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
;; The motion engine joins generix.asd at integration. Until then, load it here.
(unless (find-package '#:generix.motion)
  (load (merge-pathnames "../lisp/motion.lisp" *load-truename*)))

(defpackage #:generix.j3-test
  (:use #:cl #:generix.ui #:generix.protocol #:generix.hal #:generix.windows #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.session #:generix.desktop-menu
        #:generix.motion #:generix.jewel #:generix.test-helpers)
  (:local-nicknames (#:p #:generix.palette) (#:ed #:generix.editor) (#:wb #:generix.workbench)
                    (#:n #:generix.nyxt-bridge)))
(in-package #:generix.j3-test)

(defvar *library* (or (probe-file "build/libgenerix_hal.so") (truename "build/libhal_wlroots.so")))
(defmacro check (name form) `(run-check ,name ,form))

(defun consed (thunk)
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (funcall thunk)
    (- (sb-ext:get-bytes-consed) before)))

(defun near (a b &optional (tolerance 1f-4))
  (< (abs (- a b)) tolerance))

(defun pixel (canvas x y)
  (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y (canvas-width canvas))))))

(defun argb (rgba)
  "The canvas pixel of an opaque RGBA colour."
  (logior #xFF000000 (ash rgba -8)))

(defun channels (pixel)
  (list (ldb (byte 8 16) pixel) (ldb (byte 8 8) pixel) (ldb (byte 8 0) pixel)))

(defun darker-p (shaded plain)
  "True when the pixel SHADED is PLAIN made darker: no channel lighter, and less light in all."
  (let ((a (channels shaded)) (b (channels plain)))
    (and (every #'<= a b) (< (reduce #'+ a) (reduce #'+ b)))))

(defconstant +hairline+ #x080a0eff)

;;; ---------------------------------------------------------------------------
;;; The optional chrome services, as a test sees them
;;; ---------------------------------------------------------------------------

;;; The canvas, icon, sound and Front Panel services that J3 calls by name may or
;;; may not be loaded when this suite runs. A check therefore says what it wants
;;; of each: absent, replaced, or tapped (recorded, then passed on to the real
;;; one if there is one).

(defparameter *services*
  '(("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL") ("GENERIX.CANVAS" "CANVAS-FILL-DROP-SHADOW")
    ("GENERIX.CANVAS" "CANVAS-DRAW-CORNER-RETICLE") ("GENERIX.ICONS" "CANVAS-DRAW-ICON")
    ("GENERIX.SOUND" "PLAY-UI-SOUND") ("GENERIX.FRONT-PANEL" "FRONT-PANEL-PULSE-LAMBDA-LED")))

(defun service-symbol (package name)
  (intern name (or (find-package package) (make-package package :use '(#:cl)))))

(defun call-with-services (specs thunk)
  "SPECS lists (PACKAGE NAME DEFINITION). A DEFINITION of NIL removes the
function, a function replaces it, and (:TAP FUNCTION) calls FUNCTION and then
the function that was there."
  (let ((saved (loop for (package name) in specs
                     for symbol = (service-symbol package name)
                     collect (cons symbol (and (fboundp symbol) (fdefinition symbol))))))
    (unwind-protect
         (progn
           (loop for (nil nil definition) in specs
                 for (symbol . old) in saved
                 do (cond ((functionp definition) (setf (fdefinition symbol) definition))
                          ((consp definition)
                           (let ((tap (second definition)) (old old))
                             (setf (fdefinition symbol)
                                   (lambda (&rest arguments)
                                     (apply tap arguments)
                                     (if old (apply old arguments) t)))))
                          (t (fmakunbound symbol))))
           (funcall thunk))
      (loop for (symbol . old) in saved
            do (if old (setf (fdefinition symbol) old) (fmakunbound symbol))))))

(defmacro with-services ((&rest specs) &body body)
  `(call-with-services (list ,@(loop for (package name definition) in specs
                                     collect `(list ,package ,name ,definition)))
                       (lambda () ,@body)))

(defmacro without-services (&body body)
  "Run BODY with none of the optional services. Only for checks that paint on a
canvas of their own: the rest of the desktop may call these functions directly."
  `(call-with-services (mapcar (lambda (service) (append service (list nil))) *services*)
                       (lambda () ,@body)))

(defun keyword-argument (key arguments &optional default)
  (getf arguments key default))

;;; ---------------------------------------------------------------------------
;;; 1. The motion engine
;;; ---------------------------------------------------------------------------

(defvar *clock* 0)
(defun fake-clock () *clock*)

(defmacro with-fake-clock (&body body)
  `(let ((*clock* 0) (*motion-now-fn* 'fake-clock))
     (motion-clear-all)
     (unwind-protect (progn ,@body) (motion-clear-all))))

(defun samples (profile &optional (count 1000))
  (loop for i from 0 to count collect (motion-eval-curve (/ (float i 1f0) count) profile)))

(defun rising-p (values)
  (loop for (a b) on values while b always (<= a (+ b 1f-6))))

(defun falling-p (values)
  (loop for (a b) on values while b always (>= (+ a 1f-6) b)))

(defun check-curves ()
  (check "Every eased curve is a single float that starts at exactly 0 and ends at exactly 1"
         (loop for profile in '(:snappy :smooth :spring)
               always (and (typep (motion-eval-curve 0.3f0 profile) 'single-float)
                           (= 0f0 (motion-eval-curve 0f0 profile))
                           (= 1f0 (motion-eval-curve 1f0 profile)))))
  (check ":instant is at 1 from the first moment"
         (and (= 1f0 (motion-eval-curve 0f0 :instant)) (= 1f0 (motion-eval-curve 0.5f0 :instant))))
  (check ":snappy is the cubic ease-out and :smooth the quintic"
         (and (near 0.875f0 (motion-eval-curve 0.5f0 :snappy))
              (near 0.96875f0 (motion-eval-curve 0.5f0 :smooth))
              (near (- 1 (expt 0.75 3)) (motion-eval-curve 0.25f0 :snappy))
              (near (- 1 (expt 0.75 5)) (motion-eval-curve 0.25f0 :smooth))))
  (check ":snappy and :smooth rise all the way and never pass 1"
         (loop for profile in '(:snappy :smooth)
               always (let ((values (samples profile)))
                        (and (rising-p values) (<= (reduce #'max values) 1f0)))))
  (let* ((values (samples :spring)) (peak (reduce #'max values)) (at (position peak values))
         (crossing (position-if (lambda (value) (> value 1f0)) values)))
    (check (format nil ":spring overshoots gently in mid-flight: a peak of ~,4F at u = ~,2F"
                   peak (/ at 1000.0))
           (and (< 1.03f0 peak 1.05f0) (< 400 at 900)))
    (check ":spring rises to its peak, then settles to exactly 1 without ringing"
           (and (rising-p (subseq values 0 (1+ at)))
                (falling-p (subseq values at))
                (every (lambda (value) (>= value 1f0)) (subseq values crossing))
                (= 1f0 (car (last values))))))
  (check "The fraction is clamped to 0..1, and integers and ratios are accepted"
         (and (= 0f0 (motion-eval-curve -3f0 :spring)) (= 1f0 (motion-eval-curve 7 :spring))
              (near 0.875f0 (motion-eval-curve 1/2 :snappy))))
  (check "An unknown profile eases like :snappy"
         (= (motion-eval-curve 0.4f0 :snappy) (motion-eval-curve 0.4f0 :no-such-profile)))
  (check "The profiles last 0, 135, 190 and 220 ms"
         (equal '(0 135 190 220)
                (mapcar #'motion-profile-duration '(:instant :snappy :smooth :spring))))
  (check "The setting :ui-motion-profile is :spring by default and takes only the four profiles"
         (and (eq :spring (setting-value :ui-motion-profile))
              (handler-case (progn (setf (setting-value :ui-motion-profile :by :config) :bouncy) nil)
                (error () t))
              (eq :spring (setting-value :ui-motion-profile)))))

(defun check-engine ()
  (check "The pool is a simple vector of sixteen slots made at load time"
         (let ((pool generix.motion::*pool*))
           (and (typep pool 'simple-vector) (= 16 (length pool))
                (every #'generix.motion::motion-slot-p pool))))
  (with-fake-clock
    (check "A started animation holds its origin, is moving and knows its target"
           (and (= 0f0 (motion-start :a 0 100 :profile :snappy))
                (motion-active-p :a) (motion-any-active-p)
                (= 100f0 (motion-target :a)) (= 0f0 (motion-value :a))))
    (setf *clock* 67)
    (check "A step moves it along its curve"
           (and (motion-step-all)
                (near (motion-value :a) (* 100 (motion-eval-curve (/ 67f0 135f0) :snappy)) 1f-3)))
    (setf *clock* 135)
    (check "At its duration it takes exactly its target, stops and stays readable"
           (and (not (motion-step-all)) (= 100f0 (motion-value :a)) (= 100f0 (motion-target :a))
                (not (motion-active-p :a)) (not (motion-any-active-p))))
    (check ":instant arrives at once and never moves"
           (and (= 5f0 (motion-start :i 0 5 :profile :instant)) (= 5f0 (motion-value :i))
                (not (motion-active-p :i))))
    (check "An unknown key reads as the default"
           (and (= 0f0 (motion-value :nobody)) (= 9f0 (motion-value :nobody 9))
                (= 9f0 (motion-target :nobody 9)) (not (motion-active-p :nobody))))
    (check "NIL is not a key: nothing is started and the target comes back"
           (and (= 3f0 (motion-start nil 0 3)) (not (motion-any-active-p)))))
  (with-fake-clock
    (let ((old (setting-value :ui-motion-profile)))
      (unwind-protect
           (progn
             (setf (setting-value :ui-motion-profile :by :config) :smooth)
             (motion-start :s 0 1)
             (check "Without :PROFILE an animation follows the setting, here :smooth for 190 ms"
                    (and (progn (setf *clock* 95) (motion-step-all))
                         (near (motion-value :s) (motion-eval-curve 0.5f0 :smooth))
                         (progn (setf *clock* 189) (motion-step-all))
                         (progn (setf *clock* 190) (not (motion-step-all)))
                         (= 1f0 (motion-value :s))))
             (setf (setting-value :ui-motion-profile :by :config) :instant)
             (check "With the setting at :instant nothing animates"
                    (and (= 1f0 (motion-start :t 0 1)) (not (motion-any-active-p)))))
        (setf (setting-value :ui-motion-profile :by :config) old))))
  (with-fake-clock
    (motion-start :spring 0 100 :profile :spring)
    (let ((values (loop for time from 0 to 220 by 5
                        do (setf *clock* time) (motion-step-all)
                        collect (motion-value :spring))))
      (check (format nil "A sprung value passes its target (a peak of ~,2F for 100) and lands on it exactly"
                     (reduce #'max values))
             (and (< 103f0 (reduce #'max values) 105f0) (= 100f0 (car (last values)))
                  (not (motion-active-p :spring))))))
  (with-fake-clock
    (motion-start :b 0 100 :profile :snappy)
    (setf *clock* 60)
    (motion-step-all)
    (let* ((middle (motion-value :b))
           (returned (motion-start :b 999 0 :profile :snappy)))
      (check "Retargeting in mid-flight starts from where the value is, not from the new origin"
             (and (< 50f0 middle 100f0) (= middle returned) (= middle (motion-value :b))
                  (= 0f0 (motion-target :b)) (motion-active-p :b)))
      (setf *clock* 61)
      (motion-step-all)
      (check "The frame after a retarget is a small step, not a jump"
             (< 0f0 (- middle (motion-value :b)) 5f0))
      (let ((values (loop for time from 61 to 195
                          do (setf *clock* time) (motion-step-all)
                          collect (motion-value :b))))
        (check "It then eases down to the new target and lands on it exactly"
               (and (falling-p values) (= 0f0 (car (last values))) (not (motion-active-p :b)))))))
  (with-fake-clock
    (dotimes (i 16) (motion-start (+ 100 i) 0 1 :profile :smooth :duration-ms (+ 100 i)))
    (check "Sixteen animations run at once"
           (loop for i below 16 always (motion-active-p (+ 100 i))))
    (motion-start :extra 0 1 :profile :smooth :duration-ms 500)
    (check "A seventeenth takes the slot of the one nearest its end"
           (and (motion-active-p :extra) (not (motion-active-p 100)) (= 7f0 (motion-value 100 7))
                (loop for i from 1 below 16 always (motion-active-p (+ 100 i))))))
  (with-fake-clock
    (motion-start :old 0 1 :profile :instant)
    (motion-start :recent 0 2 :profile :instant)
    (dotimes (i 14) (motion-start (+ 200 i) 0 1 :profile :smooth))
    (motion-start :new 0 1 :profile :smooth)
    (check "With no free slot a new animation takes the settled one used longest ago"
           (and (motion-active-p :new) (= -1f0 (motion-value :old -1)) (= 2f0 (motion-value :recent -1))
                (loop for i below 14 always (motion-active-p (+ 200 i))))))
  (with-fake-clock
    (motion-start :c 0 10 :profile :smooth)
    (check "Cancelling with :FINISH puts the value on its target and keeps it readable"
           (and (motion-cancel :c :finish t) (= 10f0 (motion-value :c)) (not (motion-active-p :c))))
    (check "Cancelling forgets the animation; cancelling again finds nothing"
           (and (motion-cancel :c) (= -1f0 (motion-value :c -1)) (null (motion-cancel :c))))
    (motion-start :d 0 1 :profile :smooth)
    (motion-start :e 0 1 :profile :smooth)
    (check "MOTION-CLEAR-ALL forgets every animation"
           (progn (motion-clear-all)
                  (and (not (motion-any-active-p)) (= -1f0 (motion-value :d -1))
                       (not (motion-step-all)))))))

(defun check-engine-allocation ()
  (with-fake-clock
    (motion-start :a 0 100 :profile :spring)
    (motion-start :b 0f0 1f0)
    (let* ((sum 0f0)
           (bytes (consed (lambda ()
                            (dotimes (i 4096)
                              (setf *clock* (* i 3))
                              (when (zerop (mod i 64))
                                ;; Interrupt both: one by the setting's profile, one by name.
                                (motion-start :a 0 (mod i 500))
                                (motion-start :b 0f0 1f0 :profile :smooth :duration-ms 90))
                              (motion-step-all)
                              (incf sum (motion-value :a))
                              (incf sum (motion-value :b 0f0))
                              (motion-target :a)
                              (motion-active-p :b)
                              (motion-any-active-p))))))
      (check (format nil "4,096 rounds of MOTION-STEP-ALL and MOTION-VALUE, with 128 starts and retargets, allocated ~D B"
                     bytes)
             (and (zerop bytes) (plusp sum)))))
  (motion-clear-all)
  (motion-start :real 0 1 :profile :smooth :duration-ms 600000)
  (let ((bytes (consed (lambda ()
                         (dotimes (i 4096)
                           (motion-step-all)
                           (motion-value :real))))))
    (check (format nil "4,096 steps and reads on the real clock allocated ~D B" bytes)
           (and (zerop bytes) (motion-active-p :real))))
  (motion-clear-all)
  (let ((bytes (consed (lambda ()
                         (dotimes (i 4096)
                           (motion-step-all)
                           (motion-any-active-p)
                           (motion-value :real 0f0))))))
    (check (format nil "4,096 steps with nothing to animate allocated ~D B" bytes)
           (zerop bytes))))

;;; ---------------------------------------------------------------------------
;;; 2. The chrome services and their fallbacks
;;; ---------------------------------------------------------------------------

(defmacro with-canvas ((canvas width height) &body body)
  `(let ((,canvas (make-rgba-canvas ,width ,height)))
     (unwind-protect (progn ,@body) (destroy-rgba-canvas ,canvas))))

(defun check-services ()
  (check "JEWEL-FUNCTION finds a function by package and name, and NIL for what is not there"
         (and (eq (jewel-function "GENERIX.CANVAS" "CANVAS-FILL-RECT") #'canvas-fill-rect)
              (null (jewel-function "GENERIX.NO-SUCH-PACKAGE" "ANYTHING"))
              (null (jewel-function "GENERIX.CANVAS" "NO-SUCH-FUNCTION-J3"))))
  (without-services
    (with-canvas (canvas 48 40)
      (canvas-clear canvas #x112233FF)
      (jewel-bevel canvas 4 4 30 20 #x808080FF #xC0C0C0FF #x404040FF
                   :bevel 2 :accent-top-rgba #xFF0000FF)
      (check "Without the canvas service a machined bevel still has its hairline, bevel and face"
             (and (= (argb +hairline+) (pixel canvas 4 4) (pixel canvas 33 23) (pixel canvas 33 4))
                  (= (argb #xC0C0C0FF) (pixel canvas 5 5))
                  (= (argb #x404040FF) (pixel canvas 32 22))
                  (= (argb #x808080FF) (pixel canvas 20 18))))
      (check "It carries the accent stripe and a lighter sheen band, and keeps inside its rectangle"
             (and (= (argb #xFF0000FF) (pixel canvas 7 7) (pixel canvas 30 8))
                  (= (argb #x868686FF) (pixel canvas 20 9))
                  (= (argb #x112233FF) (pixel canvas 3 3) (pixel canvas 34 24) (pixel canvas 20 3))))
      (canvas-clear canvas #x112233FF)
      (jewel-bevel canvas 4 4 30 20 #x808080FF #xC0C0C0FF #x404040FF :sunken-p t :sheen-p nil
                                                                     :hairline-p nil)
      (check "A sunken bevel without hairline or sheen is the plain Motif well"
             (and (= (argb #x404040FF) (pixel canvas 4 4)) (= (argb #xC0C0C0FF) (pixel canvas 33 23))
                  (= (argb #x808080FF) (pixel canvas 20 7) (pixel canvas 20 20)))))
    (with-canvas (canvas 64 48)
      (canvas-clear canvas 0)
      (jewel-shadow canvas 10 10 20 10)
      (check "The fallback drop shadow has two layers on a transparent canvas"
             (and (zerop (pixel canvas 15 15))                    ; under the control: untouched
                  (= #x6E000000 (pixel canvas 31 15))             ; the offset rectangle
                  (= #x25000000 (pixel canvas 35 15))             ; the skirt, a third as strong
                  (= #x6E000000 (pixel canvas 15 22))
                  (= #x25000000 (pixel canvas 15 26))
                  (zerop (pixel canvas 38 15)) (zerop (pixel canvas 15 29))
                  (zerop (pixel canvas 15 8))))
      (canvas-clear canvas #x808080FF)
      (jewel-shadow canvas 10 10 20 10)
      (check "Over an opaque pixel the shadow darkens and leaves the pixel opaque"
             (and (= #xFF494949 (pixel canvas 31 15)) (= (argb #x808080FF) (pixel canvas 15 15))
                  (= #xFF6D6D6D (pixel canvas 35 15))))
      (canvas-clear canvas 0)
      (with-canvas-clip (canvas 0 0 33 48)
        (jewel-shadow canvas 10 10 20 10))
      (check "The shadow keeps inside the canvas clip"
             (and (= #x6E000000 (pixel canvas 31 15)) (zerop (pixel canvas 34 15))))
      (canvas-clear canvas 0)
      (jewel-shadow canvas 40 30 20 10)
      (check "A shadow that runs off the canvas is cut at its edge"
             (and (= #x6E000000 (pixel canvas 62 36)) (= #x25000000 (pixel canvas 63 47))))
      (canvas-clear canvas 0)
      (jewel-reticle canvas 10 10 30 20 #x00FF00FF)
      (check "The fallback reticle brackets the four corners and nothing else"
             (and (= (argb #x00FF00FF) (pixel canvas 10 10) (pixel canvas 15 11) (pixel canvas 11 15)
                     (pixel canvas 39 29) (pixel canvas 34 28) (pixel canvas 38 24)
                     (pixel canvas 39 10) (pixel canvas 10 29))
                  (zerop (pixel canvas 20 10)) (zerop (pixel canvas 10 20)) (zerop (pixel canvas 25 20)))))
    (with-canvas (canvas 16 16)
      (check "Without their services an icon, a sound and the lambda light do nothing"
             (and (null (jewel-icon canvas :files 0 0)) (null (jewel-sound :click))
                  (null (jewel-pulse-lambda)) (not (jewel-icons-available-p))))
      (let ((bytes (consed (lambda ()
                             (dotimes (i 4096)
                               (jewel-sound :click)
                               (jewel-icon canvas :files 0 0)
                               (jewel-pulse-lambda :eval)
                               (jewel-flat-p))))))
        (check (format nil "4,096 rounds of the absent sound, icon and light allocated ~D B" bytes)
               (zerop bytes)))))
  (let ((calls nil))
    (flet ((record (name) (lambda (&rest arguments) (push (cons name (rest arguments)) calls))))
      (with-canvas (canvas 48 40)
        (with-services (("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL" (record :bevel))
                        ("GENERIX.CANVAS" "CANVAS-FILL-DROP-SHADOW" (record :shadow))
                        ("GENERIX.CANVAS" "CANVAS-DRAW-CORNER-RETICLE" (record :reticle))
                        ("GENERIX.ICONS" "CANVAS-DRAW-ICON" (record :icon))
                        ("GENERIX.SOUND" "PLAY-UI-SOUND" (lambda (kind) (push (list :sound kind) calls))))
          (jewel-bevel canvas 1 2 30 20 10 20 30 :bevel 1 :sunken-p t :accent-top-rgba 40)
          (jewel-shadow canvas 1 2 30 20 :offset-x 2 :spread 3)
          (jewel-reticle canvas 1 2 30 20 50)
          (check "With the services loaded, each call goes to its service with the contract's arguments"
                 (and (jewel-icon canvas :files 5 6) (jewel-sound :open) (jewel-icons-available-p)
                      (null (jewel-icon canvas nil 5 6))
                      (equal (reverse calls)
                             '((:bevel 1 2 30 20 10 20 30 :bevel 1 :sunken-p t :hairline-p t :sheen-p t
                                :accent-top-rgba 40)
                               (:shadow 1 2 30 20 :offset-x 2 :offset-y 4 :spread 3 :alpha 110)
                               (:reticle 1 2 30 20 50 :arm 6 :thickness 2)
                               (:icon :files 5 6 :size 16 :alpha 255)
                               (:sound :open)))))
          (setf calls nil)
          (canvas-clear canvas #x112233FF)
          (with-services (("GENERIX.THEME" "THEME-CHROME-FINISH" (lambda () :flat-motif)))
            (jewel-bevel canvas 4 4 30 20 #x808080FF #xC0C0C0FF #x404040FF :accent-top-rgba #xFF0000FF)
            (jewel-shadow canvas 4 4 30 20)
            (jewel-reticle canvas 4 4 30 20 #x00FF00FF)
            (check "The :flat-motif finish keeps the plain Motif bevel: no hairline, shadow or reticle"
                   (and (jewel-flat-p) (null calls)
                        (= (argb #xC0C0C0FF) (pixel canvas 4 4))
                        (= (argb #xFF0000FF) (pixel canvas 10 6))
                        (= (argb #x808080FF) (pixel canvas 20 15))
                        (= (argb #x112233FF) (pixel canvas 36 15)))))
          (with-services (("GENERIX.THEME" "THEME-CHROME-FINISH" (lambda () :jewel-hybrid)))
            (check "Any other finish is machined" (not (jewel-flat-p)))))
        (with-services (("GENERIX.SOUND" "PLAY-UI-SOUND" (lambda (kind) (error "No audio for ~S" kind))))
          (check "A sound that fails is swallowed: the action it accompanies goes on"
                 (null (jewel-sound :click))))))))

;;; ---------------------------------------------------------------------------
;;; 3. The Desktop Context Menu
;;; ---------------------------------------------------------------------------

(defun hover (state id)
  (multiple-value-bind (x y) (desktop-menu-item-rect state id)
    (desktop-menu-handle-pointer-motion state (+ x 6) (+ y 6))))

(defun icon-of (id)
  (desktop-menu-item-icon (find-desktop-menu-item id)))

(defun check-menu-icons ()
  ;; Check the full desktop before resetting to the core menu fixtures.
  (check "Applications launches Conductor and Afterimage alongside The Garden"
         (let ((apps (desktop-menu-item-children (find-desktop-menu-item :applications))))
           (loop for id in '(:conductor :afterimage :garden)
                 for item = (find-desktop-menu-item id)
                 always (and item (= 1 (count item apps))
                             (equal (format nil "OPEN-~A" id) (desktop-menu-item-command item))
                             (generix.desktop-menu::resolve-command (desktop-menu-item-command item))))))
  (desktop-menu-reset-defaults)
  (check "The stock items carry their icons: Workbench, Files, Side2, Displays and Settings"
         (equal '(:workbench :files :side2 :displays :settings)
                (mapcar #'icon-of '(:workbench :file-browser :side2 :display-arranger :settings))))
  (check "Epoch and Service Manager have distinct icons, Applications remains a plain submenu"
         (equal '(:epoch :service-manager nil) (mapcar #'icon-of '(:epoch :service-manager :applications))))
  (unwind-protect
       (progn
         (define-desktop-menu-item :lock :label "Lock Screen" :action #'identity :before :reload)
         (check "An item named :lock takes the lock icon without being told"
                (eq :lock (icon-of :lock)))
         (define-desktop-menu-item :lock :label "Lock Now")
         (check "Redefining an item keeps its icon"
                (and (eq :lock (icon-of :lock))
                     (equal "Lock Now" (desktop-menu-item-label (find-desktop-menu-item :lock)))))
         (define-desktop-menu-item :lock :icon :sun)
         (check "An explicit :ICON replaces it, and :ICON NIL removes it"
                (and (eq :sun (icon-of :lock))
                     (progn (define-desktop-menu-item :lock :icon nil) (null (icon-of :lock)))))
         (check "MAKE-DESKTOP-MENU-ITEM honours :ICON NIL on a stock name and any name's own icon"
                (and (null (desktop-menu-item-icon (make-desktop-menu-item :id :settings :icon nil)))
                     (eq :settings (desktop-menu-item-icon (make-desktop-menu-item :id :settings)))
                     (eq :notes (desktop-menu-item-icon (make-desktop-menu-item :id :j3 :icon :notes))))))
    (desktop-menu-reset-defaults)))

(defun check-menu-geometry ()
  (desktop-menu-reset-defaults)
  (let ((state (make-desktop-menu-state)))
    (desktop-menu-open-at state 300 200 1280 720)
    (multiple-value-bind (x y w h) (desktop-menu-bounds state)
      (multiple-value-bind (ix iy iw) (desktop-menu-item-rect state :meta-run)
        (multiple-value-bind (qx qy qw qh) (desktop-menu-item-rect state :quit)
          (declare (ignore qx qw))
          (check "The bounds hold the root panel and its shadow: 7 px to the right, 8 px below"
                 (and (= x 300) (= y 200) (= ix 303) (= iy 203)
                      (= (+ x w) (+ ix iw 3 7)) (= (+ y h) (+ qy qh 3 8))
                      (equal (list x y w h) (multiple-value-list (desktop-menu-panel-rect state 0))))))
        (check "A press on the shadow is a press off the menu"
               (and (eq :dismissed (desktop-menu-handle-button state (- (+ x w) 2) (+ y 20) 272 t))
                    (not (desktop-menu-open-p state))))))
    (desktop-menu-open-at state 1275 715 1280 720)
    (check "Near the corner of the output the shadow stays on the output too"
           (multiple-value-bind (x y w h) (desktop-menu-bounds state)
             (and (= (+ x w) 1275) (= (+ y h) 715))))
    (desktop-menu-close state)))

(defun check-menu-render ()
  (desktop-menu-reset-defaults)
  (let ((state (make-desktop-menu-state)) (theme (active-theme)))
    (desktop-menu-open-at state 300 200 1280 720)
    ;; The application catalog is taller than the root. Exercise the
    ;; overlapping shadow on the short Layout menu, then test all app icons.
    (hover state :layout)
    (multiple-value-bind (x y w h) (desktop-menu-bounds state)
      (with-canvas (canvas w h)
        (multiple-value-bind (rx ry rw rh) (desktop-menu-panel-rect state 0)
          (declare (ignore rx rw))
          (without-services
            (desktop-menu-render state canvas theme)
            (check "The submenu's shadow falls on the root panel and leaves it opaque"
                   (multiple-value-bind (sx sy sw sh) (desktop-menu-panel-rect state 1)
                     (declare (ignore sw))
                     ;; The column of the root's right bevel that the submenu overlaps:
                     ;; just below the submenu's face, and well above it.
                     (let ((shaded (pixel canvas (- (+ sx 1) x) (- (+ sy sh) y 7)))
                           (plain (pixel canvas (- (+ sx 1) x) (- sy y 5))))
                       (and (< (+ sy sh -7) (+ ry rh -8 -3))
                            (= #xFF000000 (logand #xFF000000 shaded) (logand #xFF000000 plain))
                            (darker-p shaded plain)))))))))
    (hover state :applications)
    (multiple-value-bind (x y w h) (desktop-menu-bounds state)
      (with-canvas (canvas w h)
        (multiple-value-bind (rx ry rw rh) (desktop-menu-panel-rect state 0)
          (multiple-value-bind (ax ay aw ah) (desktop-menu-item-rect state :applications)
            (without-services
              (desktop-menu-render state canvas theme)
              (check "The root panel is a machined frame: a dark hairline around a bevelled slab"
                     (let ((face (pixel canvas (- (+ rx rw) x 12) (- (+ ry rh) y 12))))
                       (and (= (argb +hairline+) (pixel canvas (- rx x) (- ry y))
                               (pixel canvas (- rx x) (- (+ ry 40) y)))
                            (= (argb (bevel-ramp-hi (theme-chrome-ramp theme)))
                               (pixel canvas (- (+ rx 1) x) (- (+ ry 1) y)))
                            (= #xFF000000 (logand #xFF000000 face))
                            (/= face (argb +hairline+)))))
              (check "Its drop shadow lies below it: translucent black, weaker in the skirt"
                     (let ((inner (pixel canvas (- (+ rx 30) x) (- (+ ry rh) y 8)))
                           (skirt (pixel canvas (- (+ rx 30) x) (- (+ ry rh) y 1))))
                       (and (= #x6E000000 inner) (= #x25000000 skirt))))
              (check "The hover bar is a machined key in the active colours"
                     (and (= (argb +hairline+) (pixel canvas (- ax x) (- ay y)))
                          (= (argb (bevel-ramp-hi (theme-active-ramp theme)))
                             (pixel canvas (- (+ ax 1) x) (- (+ ay 1) y)))
                          (= (argb +hairline+) (pixel canvas (- ax x) (- (+ ay ah) y 1))))))
            (let ((bevels nil) (shadows nil) (icons nil))
              (with-services (("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL"
                               (lambda (canvas &rest arguments) (declare (ignore canvas)) (push arguments bevels)))
                              ("GENERIX.CANVAS" "CANVAS-FILL-DROP-SHADOW"
                               (lambda (canvas &rest arguments) (declare (ignore canvas)) (push arguments shadows)))
                              ("GENERIX.ICONS" "CANVAS-DRAW-ICON"
                               (lambda (canvas &rest arguments) (declare (ignore canvas)) (push arguments icons))))
                (desktop-menu-render state canvas theme))
              (multiple-value-bind (sx sy sw sh) (desktop-menu-panel-rect state 1)
                (check "With the canvas service loaded, both frames and the hover bar are drawn by it"
                       (and (= 3 (length bevels))
                            (find (list (- rx x) (- ry y) (- rw 7) (- rh 8)) bevels
                                  :key (lambda (call) (subseq call 0 4)) :test #'equal)
                            (find (list (- sx x) (- sy y) (- sw 7) (- sh 8)) bevels
                                  :key (lambda (call) (subseq call 0 4)) :test #'equal)
                            (let ((bar (find (list (- ax x) (- ay y) aw ah) bevels
                                             :key (lambda (call) (subseq call 0 4)) :test #'equal)))
                              (and bar (= 1 (keyword-argument :bevel (nthcdr 7 bar)))
                                   (= (bevel-ramp-base (theme-active-ramp theme)) (fifth bar))))))
                (check "Each panel casts one two layer shadow, 3 px right and 4 px down with a 4 px skirt"
                       (and (= 2 (length shadows))
                            (every (lambda (call)
                                     (equal '(:offset-x 3 :offset-y 4 :spread 4) (subseq call 4 10)))
                                   shadows)
                            (find (list (- rx x) (- ry y) (- rw 7) (- rh 8)) shadows
                                  :key (lambda (call) (subseq call 0 4)) :test #'equal))))
              (check "With the icon service loaded, the stock icons are drawn at 16 px before their labels"
                     (multiple-value-bind (wx wy) (desktop-menu-item-rect state :workbench)
                       (and (equal (sort (list :meta-run :workbench :terminal :layout :workspaces
                                              :theme :reload :quit :files :calendar :docs-examiner
                                              :sun :relay :docs-examiner :irc :llm-chat :diffusion-studio :side2 :nyxt-bridge
                                              :displays :sun :solitaire :mahjong :garden
                                              :lispcalc :lispamp :hardware-rack :hardware-rack :epoch
                                              :service-manager :passwords :process-inspector :settings) #'string<)
                                   (sort (mapcar #'first icons) #'string<))
                            (every (lambda (call) (= 16 (keyword-argument :size (nthcdr 3 call)))) icons)
                            (equal (list :workbench (- (+ wx 3) x) (- (+ wy 4) y))
                                   (subseq (find :workbench icons :key #'first) 0 3))))))))))
    (desktop-menu-close state)))

(defun check-menu-sounds ()
  (desktop-menu-reset-defaults)
  (let ((state (make-desktop-menu-state)) (sounds nil) (ran 0))
    (unwind-protect
         (with-services (("GENERIX.SOUND" "PLAY-UI-SOUND" (lambda (kind) (push kind sounds))))
           (define-desktop-menu-item :j3-probe :label "J3 Probe" :after :terminal
             :action (lambda (engine) (declare (ignore engine)) (incf ran)))
           (desktop-menu-open-at state 300 200 1280 720)
           (check "Opening the menu plays :open" (equal '(:open) sounds))
           (hover state :j3-probe)
           (desktop-menu-handle-key state #xff54 0)
           (check "Moving the highlight is silent" (equal '(:open) sounds))
           (multiple-value-bind (x y) (desktop-menu-item-rect state :j3-probe)
             (desktop-menu-handle-button state (+ x 6) (+ y 6) 272 t))
           (check "Running an item plays :click, once"
                  (and (= 1 ran) (equal '(:click :open) sounds)))
           (desktop-menu-open-at state 300 200 1280 720)
           (desktop-menu-handle-button state 5 5 272 t)
           (check "Dismissing the menu plays nothing more"
                  (equal '(:open :click :open) sounds)))
      (desktop-menu-reset-defaults))
    (with-canvas (canvas 64 64)
      (let* ((theme (active-theme))
             (bytes (without-services
                      (consed (lambda ()
                                (dotimes (i 4096)
                                  (desktop-menu-open-p state)
                                  (desktop-menu-bounds state)
                                  (desktop-menu-handle-pointer-motion state (mod i 1280) (mod i 720))
                                  (desktop-menu-handle-button state (mod i 1280) 40 272 (evenp i))
                                  (desktop-menu-handle-key state #xff54 0)
                                  (desktop-menu-render state canvas theme)
                                  (desktop-menu-close state)))))))
        (check (format nil "4,096 rounds of input and painting on a closed menu allocated ~D B" bytes)
               (zerop bytes))))))

;;; ---------------------------------------------------------------------------
;;; 4. The eval spark, on a buffer alone
;;; ---------------------------------------------------------------------------

(defvar *spark-clock* 0)
(defun fake-spark-clock () *spark-clock*)

(defmacro with-spark-clock (&body body)
  `(let ((*spark-clock* 1000) (ed:*editor-spark-now-fn* 'fake-spark-clock))
     ,@body))

(defun five-lines ()
  (ed:make-editor-buffer :name "j3-spark" :text (format nil "(defun a ()~%  1)~%~%(defun b ()~%  2)")))

(defun check-spark ()
  (with-spark-clock
    (let ((buf (five-lines)) (sounds nil))
      (check "A buffer starts with no spark"
             (and (not (ed:editor-spark-active-p buf)) (zerop (ed:editor-spark-alpha buf))
                  (null (ed:editor-spark-tick buf))))
      (with-services (("GENERIX.SOUND" "PLAY-UI-SOUND" (lambda (kind) (push kind sounds))))
        (check "Triggering returns the buffer, lights exactly its lines and plays :eval"
               (and (eq buf (ed:editor-trigger-eval-spark buf 1 2))
                    (ed:editor-spark-active-p buf) (equal '(:eval) sounds)
                    (equal '(nil t t nil nil)
                           (loop for line below 5 collect (ed:editor-spark-line-p buf line))))))
      (check "It starts at its peak strength"
             (= ed:*editor-spark-peak* (ed:editor-spark-alpha buf)))
      (let ((strengths (loop for time from 1000 to 1220 by 10
                             do (setf *spark-clock* time)
                             collect (ed:editor-spark-alpha buf))))
        (check "It fades smoothly: never brighter, a quarter of its peak at half time, 0 at 220 ms"
               (and (loop for (a b) on strengths while b always (>= a b))
                    (= (floor ed:*editor-spark-peak* 4) (nth 11 strengths))
                    (zerop (car (last strengths)))
                    (> (length (remove-duplicates strengths)) 12))))
      (setf *spark-clock* 1219)
      (check "It is active to the last millisecond and asks for a frame on each step"
             (and (ed:editor-spark-active-p buf) (ed:editor-spark-tick buf) (ed:editor-spark-tick buf)))
      (setf *spark-clock* 1220)
      (check "After its duration it is over; one more frame is asked for, to wipe it, and then none"
             (and (not (ed:editor-spark-active-p buf)) (zerop (ed:editor-spark-alpha buf))
                  (ed:editor-spark-tick buf) (null (ed:editor-spark-tick buf))
                  (null (ed:editor-spark-tick buf))))
      (ed:editor-trigger-eval-spark buf 4 99 500)
      (check "Lines past the end are clamped, and a duration may be given"
             (and (equal '(nil nil nil nil t) (loop for line below 5 collect (ed:editor-spark-line-p buf line)))
                  (progn (setf *spark-clock* 1700) (ed:editor-spark-active-p buf))
                  (progn (setf *spark-clock* 1720) (not (ed:editor-spark-active-p buf)))))
      (ed:editor-trigger-eval-spark buf 3 1)
      (check "A reversed range is put in order, and one line is a range of its own"
             (and (equal '(nil t t t nil) (loop for line below 5 collect (ed:editor-spark-line-p buf line)))
                  (progn (ed:editor-trigger-eval-spark buf 2)
                         (equal '(nil nil t nil nil)
                                (loop for line below 5 collect (ed:editor-spark-line-p buf line))))))
      (check "The tint lays the spark's gold over a colour by strength and keeps its alpha"
             (and (= #x102030FF (ed:editor-spark-tint #x102030FF 0))
                  (= ed:*editor-spark-rgba* (ed:editor-spark-tint #x102030FF 255))
                  (let ((half (ed:editor-spark-tint #x000000FF 128)))
                    (and (= #xFF (ldb (byte 8 0) half))
                         (< 120 (ldb (byte 8 24) half) 136)
                         (> (ldb (byte 8 24) half) (ldb (byte 8 16) half) (ldb (byte 8 8) half))))))
      (setf *spark-clock* 9000)
      (ed:editor-spark-tick buf)
      (let ((bytes (consed (lambda ()
                             (dotimes (i 4096)
                               (ed:editor-spark-tick buf)
                               (ed:editor-spark-active-p buf)
                               (ed:editor-spark-alpha buf)
                               (ed:editor-spark-line-p buf 2))))))
        (check (format nil "4,096 rounds of asking a buffer with no spark allocated ~D B" bytes)
               (zerop bytes)))
      (ed:editor-trigger-eval-spark buf 0 4 60000)
      (let ((bytes (without-services
                     (consed (lambda ()
                               (dotimes (i 4096)
                                 (setf *spark-clock* (+ 9000 i))
                                 (ed:editor-spark-tick buf)
                                 (ed:editor-spark-alpha buf)
                                 (ed:editor-spark-tint #x102030FF 60)))))))
        (check (format nil "4,096 rounds of reading and tinting an active spark allocated ~D B" bytes)
               (zerop bytes))))))

(defun check-editor-evaluation ()
  "C-c C-c and C-c C-p in the Lisp Editor, with the sandbox worker stubbed out."
  (with-spark-clock
    (let* ((app (make-instance 'ed:lisp-editor-app))
           (buf (ed:editor-current-buffer app))
           (submitted nil)
           (real (fdefinition 'ed::%submit-sandbox)))
      (ed:buffer-replace-text buf (format nil "(defun a ()~%  1)~%~%(+ 40~%   2)"))
      (setf (ed:buffer-cursor-line buf) 3 (ed:buffer-cursor-col buf) 1
            (ed:editor-mode app) :normal)
      (unwind-protect
           (progn
             (setf (fdefinition 'ed::%submit-sandbox)
                   (lambda (app source sync)
                     (declare (ignore sync))
                     (push source submitted)
                     (setf (ed:editor-pending-form app) source)
                     :submitted))
             (check "C-c C-c submits the form at point and lights its two lines"
                    (and (ed:editor-handle-key app nil nil #x63 #x04)
                         (ed:editor-handle-key app nil nil #x63 #x04)
                         (equal (list (format nil "(+ 40~%   2)")) submitted)
                         (ed:editor-spark-active-p buf)
                         (equal '(nil nil nil t t)
                                (loop for line below 5 collect (ed:editor-spark-line-p buf line)))))
             (check "While the spark glows the sandbox poll asks the session for another frame"
                    (eq t (ed:editor-poll-sandbox app)))
             (setf *spark-clock* 2000)
             (check "When it has faded the poll asks once more and then goes quiet"
                    (and (eq t (ed:editor-poll-sandbox app)) (null (ed:editor-poll-sandbox app))
                         (not (ed:editor-spark-active-p buf))))
             (let ((bytes (consed (lambda () (dotimes (i 4096) (ed:editor-poll-sandbox app))))))
               (check (format nil "4,096 polls of an editor with no spark and no worker allocated ~D B" bytes)
                      (zerop bytes)))
             (check "C-c C-k submits the whole buffer and lights every line"
                    (and (ed:editor-handle-key app nil nil #x63 #x04)
                         (ed:editor-handle-key app nil nil #x6b #x04)
                         (equal (ed:buffer-text buf) (first submitted))
                         (every (lambda (line) (ed:editor-spark-line-p buf line)) '(0 1 2 3 4))))
             ;; A sandbox result that matches the pending form, as the worker would return it.
             (setf (ed:buffer-cursor-line buf) 3)
             (ed:editor-handle-key app nil nil #x63 #x04)
             (ed:editor-handle-key app nil nil #x63 #x04)
             (setf *spark-clock* 3000)
             (ed:editor-poll-sandbox app)
             (let ((result (generix.worker:make-worker-eval-result
                            :job-id 7 :worker-name "j3" :expr (ed:editor-pending-form app)
                            :ok-p t :value-str "42")))
               (setf (ed::%editor-pending-job-id app) 7
                     (ed:editor-last-eval-result app) result
                     (ed::%editor-sandbox-state app) :ok))
             (check "C-c C-p promotes the pending form and lights its lines again"
                    (and (not (ed:editor-spark-active-p buf))
                         (ed:editor-handle-key app nil nil #x63 #x04)
                         (ed:editor-handle-key app nil nil #x70 #x04)
                         (eql 42 (ed:editor-last-promoted-object app))
                         (ed:editor-spark-active-p buf)
                         (equal '(nil nil nil t t)
                                (loop for line below 5 collect (ed:editor-spark-line-p buf line)))))
             (setf (ed::%editor-sandbox-state app) :idle
                   *spark-clock* 4000)
             (ed:editor-poll-sandbox app)
             (check "A promotion that is refused lights nothing"
                    (and (null (ed:editor-promote-pending app)) (not (ed:editor-spark-active-p buf))))
             (setf (fdefinition 'ed::%submit-sandbox)
                   (lambda (app source sync) (declare (ignore app source sync)) nil))
             (check "A submission the worker does not take lights nothing"
                    (and (null (ed:editor-sandbox-eval-form app)) (not (ed:editor-spark-active-p buf)))))
        (setf (fdefinition 'ed::%submit-sandbox) real)))))

;;; ---------------------------------------------------------------------------
;;; 5. A headless session: Meta-Run, the Lisp Editor and the Super-Workbench
;;; ---------------------------------------------------------------------------

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 10)))

(defun key (s sym &optional (mods 0))
  (hal-inject-key (session-backend s) 0 sym mods 1)
  (hal-inject-key (session-backend s) 0 sym mods 0)
  (pump s))

(defun repaint (s win)
  (setf (native-window-dirty-p win) t)
  (ui-invalidate (ui-app-root (native-window-app win)) :layout t)
  (pump s 3))

(defun repaint-native (s win)
  (setf (native-window-dirty-p win) t)
  (pump s 3))

(defun wait-for (s predicate &optional (seconds 20))
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop do (pump s 1)
          when (funcall predicate) return t
          when (> (get-internal-real-time) deadline) return nil
          do (sleep 0.005))))

(defun node-rect (node root)
  (list (ui-draw-x node root) (ui-draw-y node root) (ui-w node) (ui-h node)))

(defun find-node (root predicate)
  (or (when (funcall predicate root) root)
      (loop for child in (ui-active-children root) thereis (find-node child predicate))))

(defun call-at (rect calls)
  "The recorded call whose first four arguments are RECT."
  (find rect calls :key (lambda (call) (subseq call 0 4)) :test #'equal))

(defun tap (place)
  "A recorder that pushes a call's arguments after the canvas onto the list in the cell PLACE."
  (lambda (canvas &rest arguments)
    (declare (ignore canvas))
    (push arguments (car place))))

(defun check-meta-run (s)
  (let* ((win (invoke-command 'p:open-meta-run nil))
         (app (native-window-app win)) (root (ui-app-root app)) (theme (active-theme))
         (panel (first (ui-children root)))
         (header (first (ui-children panel)))
         (chips (p::%meta-run-chips app))
         (field (p::chooser-field app))
         (view (p::chooser-view app)))
    (pump s)
    (check "Meta-Run is a machined panel whose first row is the machined header of seven chips"
           (and (typep panel 'p::meta-run-panel) (typep header 'p::meta-run-header)
                (= 7 (length chips)) (equal chips (ui-children header))
                (every (lambda (chip) (eq header (ui-parent chip))) chips)))
    (let ((bevels (list nil)) (shadows (list nil)) (reticles (list nil)))
      (with-services (("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL" (list :tap (tap bevels)))
                      ("GENERIX.CANVAS" "CANVAS-FILL-DROP-SHADOW" (list :tap (tap shadows)))
                      ("GENERIX.CANVAS" "CANVAS-DRAW-CORNER-RETICLE" (list :tap (tap reticles))))
        (repaint s win))
      (let ((bevels (car bevels)) (shadows (car shadows)) (reticles (car reticles))
            (active (bevel-ramp-base (theme-active-ramp theme))))
        (check "The outer panel is a machined bevel over the whole dialog"
               (let ((call (call-at (node-rect panel root) bevels)))
                 (and call (= 2 (keyword-argument :bevel (nthcdr 7 call)))
                      (= (bevel-ramp-base (theme-chrome-ramp theme)) (fifth call)))))
        (check "The header bar is a machined bevel under an accent line in the active colour"
               (let ((call (call-at (node-rect header root) bevels)))
                 (and call (= 1 (keyword-argument :bevel (nthcdr 7 call)))
                      (eql active (keyword-argument :accent-top-rgba (nthcdr 7 call))))))
        (check "Each chip is a machined key; All, the current filter, is held down and lit"
               (let ((calls (mapcar (lambda (chip) (call-at (node-rect chip root) bevels)) chips)))
                 (and (notany #'null calls)
                      (equal '(t nil nil nil nil nil nil)
                             (mapcar (lambda (call) (and (keyword-argument :sunken-p (nthcdr 7 call)) t))
                                     calls))
                      (= active (fifth (first calls)))
                      (= (bevel-ramp-base (theme-chrome-ramp theme)) (fifth (second calls))))))
        (check "The header casts a two layer drop shadow on the panel"
               (let ((call (call-at (node-rect header root) shadows)))
                 (and call (equal '(:offset-x 2 :offset-y 3 :spread 2 :alpha 96) (nthcdr 4 call)))))
        (check "The query box carries the corner focus reticle"
               (let ((call (call-at (node-rect field root) reticles)))
                 (and call (= (theme-warn-fg theme) (fifth call)))))))
    (repaint s win)
    (let ((canvas (native-window-canvas win)))
      (destructuring-bind (px py pw ph) (node-rect panel root)
        (destructuring-bind (hx hy hw hh) (node-rect header root)
          (declare (ignore hw))
          (destructuring-bind (fx fy fw fh) (node-rect field root)
            (check "Painted: a hairline frames the panel and the header bar"
                   (and (= (argb +hairline+) (pixel canvas px py) (pixel canvas (+ px pw -1) (+ py ph -1))
                           (pixel canvas hx hy))))
            (check "Painted: the panel is darker just below the header bar than further down"
                   (let ((shaded (pixel canvas (+ hx 10) (+ hy hh 1)))
                         (plain (pixel canvas (+ hx 10) (- (ui-draw-y view root) 2))))
                     (and (= #xFF000000 (logand #xFF000000 shaded))
                          (darker-p shaded plain))))
            (check "Painted: reticle brackets in the warning colour at the corners of the query box"
                   (and (= (argb (theme-warn-fg theme)) (pixel canvas (+ fx 1) (+ fy 1))
                           (pixel canvas (+ fx fw -2) (+ fy fh -2)) (pixel canvas (+ fx 4) (+ fy 1)))
                        (/= (argb (theme-warn-fg theme)) (pixel canvas (+ fx (floor fw 2)) (+ fy 1)))))))))
    (key s #xff09)
    (check "Tab still moves the filter to Apps, and the Apps chip is now the one held down"
           (and (eq :apps (p:meta-run-category app))
                (let ((bevels (list nil)))
                  (with-services (("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL" (list :tap (tap bevels))))
                    (repaint s win))
                  (equal '(nil t nil nil nil nil nil)
                         (mapcar (lambda (chip)
                                   (let ((call (call-at (node-rect chip root) (car bevels))))
                                     (and call (keyword-argument :sunken-p (nthcdr 7 call)) t)))
                                 chips)))))
    (key s #xff1b)
    (check "Escape closes Meta-Run" (null (p:meta-run-window)))))

(defun check-editor-window (s)
  (let* ((win (progn (invoke-command 'open-editor nil) (generix.session::session-editor-win s)))
         (app (native-window-app win)) (buf (ed:editor-current-buffer app)) (theme (active-theme)))
    (ed:buffer-replace-text buf (format nil "(defun a ()~%  1)~%~%(+ 40~%   2)"))
    (setf (ed:buffer-cursor-line buf) 0 (ed:buffer-cursor-col buf) 0)
    (repaint-native s win)
    (let ((canvas (native-window-canvas win))
          (well (theme-well-base theme)))
      (flet ((row (line)
               (pixel canvas (+ (ed::%editor-viewport-code-x app) 140)
                      (+ (ed::%editor-viewport-code-y app) (* line (ed::%editor-viewport-row-h app)) 8))))
        (check "Before any evaluation the Lisp Editor's lines stand on the plain well"
               (and (= (argb well) (row 1) (row 3) (row 4))
                    (= (argb (theme-cur-line-bg theme)) (row 0))))
        (ed:editor-trigger-eval-spark buf 3 4)
        (pump s 3)
        (check "A spark paints its lines gold at full strength, and only its lines"
               (and (= (argb (ed:editor-spark-tint well ed:*editor-spark-peak*)) (row 3) (row 4))
                    (= (argb well) (row 1))
                    (/= (argb well) (row 3))))
        (incf *spark-clock* 110)
        (pump s 3)
        (check "At half time the session has painted it again, a quarter as strong"
               (= (argb (ed:editor-spark-tint well (floor ed:*editor-spark-peak* 4))) (row 3) (row 4)))
        (incf *spark-clock* 200)
        (pump s 3)
        (check "When it has faded the lines are back on the plain well"
               (and (= (argb well) (row 3) (row 4)) (not (ed:editor-spark-active-p buf))
                    (null (ed:editor-poll-sandbox app))))
        (setf (ed:buffer-cursor-line buf) 3)
        (ed:editor-trigger-eval-spark buf 3 4)
        (pump s 3)
        (check "On the cursor's line the gold is laid over the cursor line's own colour"
               (and (= (argb (ed:editor-spark-tint (theme-cur-line-bg theme) ed:*editor-spark-peak*)) (row 3))
                    (= (argb (ed:editor-spark-tint well ed:*editor-spark-peak*)) (row 4))))
        (incf *spark-clock* 400)
        (pump s 3)))
    win))

(defun check-workbench (s)
  (let* ((win (progn (invoke-command 'open-workbench nil) (session-workbench-win s)))
         (app (native-window-app win)) (root (ui-app-root app)) (theme (active-theme)))
    (pump s)
    (wb:select-mode app :code)
    (pump s)
    (check "The built-in modes have their icons: Code the workbench, Notes the notebook"
           (and (eq :workbench (wb:workbench-mode-icon :code)) (eq :notes (wb:workbench-mode-icon :notes))
                (eq :repl (wb:workbench-mode-icon :repl)) (eq :docs (wb:workbench-mode-icon :docs))
                (null (wb:workbench-mode-icon :no-such-mode-j3))))
    (unwind-protect
         (progn
           (wb:define-workbench-mode :j3-probe :label "Probe" :order 90 :icon :sun)
           (wb:define-workbench-mode :j3-plain :label "Plain" :order 91)
           (push :j3-auto *jewel-icon-ids*)
           (wb:define-workbench-mode :j3-auto :label "Auto" :order 92)
           (pump s)
           (check "A plugin's mode takes the :ICON it is defined with"
                  (eq :sun (wb:workbench-mode-icon :j3-probe)))
           (check "A mode defined without one takes the bundled icon of the same name, if there is one"
                  (and (eq :j3-auto (wb:workbench-mode-icon :j3-auto))
                       (null (wb:workbench-mode-icon :j3-plain))))
           (check "DEFINE-WORKBENCH-MODE refuses an icon that is not a keyword"
                  (handler-case (progn (wb:define-workbench-mode :j3-bad :icon "sun") nil)
                    (error () (null (wb:find-workbench-mode :j3-bad)))))
           (let ((buttons (mapcar (lambda (id) (wb::widget app id))
                                  '(:rail-code :rail-repl :rail-notes :rail-docs :rail-j3-probe
                                    :rail-j3-plain :rail-j3-auto))))
             (check "Every mode has a rail button that carries its icon"
                    (and (every (lambda (button) (typep button 'wb::rail-button)) buttons)
                         (equal '(:workbench :repl :notes :docs :sun nil :j3-auto)
                                (mapcar #'wb::rail-button-icon buttons))))
             (let ((plain-width (ui-w (first buttons))) (icons (list nil)) (bevels (list nil))
                   (bare (with-services (("GENERIX.ICONS" "CANVAS-DRAW-ICON" nil))
                           (list (ui-measure (first buttons) 200 34)
                                 (ui-measure (sixth buttons) 200 34)))))
               (with-services (("GENERIX.ICONS" "CANVAS-DRAW-ICON" (list :tap (tap icons)))
                               ("GENERIX.CANVAS" "CANVAS-FILL-MACHINED-BEVEL" (list :tap (tap bevels))))
                 (repaint s win)
                 (check "Rail width is stable with fallback icons and reserves 20 px only for known icons"
                        (let ((icon (first buttons)) (plain (sixth buttons)))
                          (and (= (ui-measure icon 200 34) (first bare)
                                  (+ 16 20 (generix.canvas:measure-text (ui-label-text icon) :font :ui)))
                               (= (ui-measure plain 200 34) (second bare)
                                  (+ 16 (generix.canvas:measure-text (ui-label-text plain) :font :ui)))))))
               (let ((icons (car icons)) (bevels (car bevels))
                     (header (ui-parent (wb::widget app :actions))))
                 (check "The rail draws each mode's icon at 16 px inside its button"
                        (destructuring-bind (x y w h) (node-rect (first buttons) root)
                          (declare (ignore w))
                          (let ((call (find (list :workbench (+ x 6) (+ y (floor (- h 16) 2))) icons
                                            :key (lambda (call) (subseq call 0 3)) :test #'equal)))
                            (and (subsetp '(:workbench :notes) (mapcar #'first icons))
                                 call (= 16 (keyword-argument :size (nthcdr 3 call)))))))
                 (check "Only the current rail button has the active ramp and mode accent"
                        (let ((call (call-at (node-rect (first buttons) root) bevels))
                              (notes (call-at (node-rect (third buttons) root) bevels)))
                          (and call notes (= 2 (keyword-argument :bevel (nthcdr 7 call)))
                               (eql (wb::mode-accent-rgba :code theme)
                                    (keyword-argument :accent-top-rgba (nthcdr 7 call)))
                               (= (bevel-ramp-base (theme-active-ramp theme)) (fifth call))
                               (= (bevel-ramp-base (theme-chrome-ramp theme)) (fifth notes))
                               (null (keyword-argument :accent-top-rgba (nthcdr 7 notes))))))
                 (check "The Super-Workbench header is one machined bar across the window"
                        (let ((call (call-at (node-rect header root) bevels)))
                          (and (typep header 'wb::workbench-header) call
                               (> (ui-w header) 400)
                               (= 1 (keyword-argument :bevel (nthcdr 7 call))))))
                 (check "The rail still fits its 112 px"
                        (and (= plain-width (ui-w (first buttons)))
                             (every (lambda (button) (<= (ui-w button) 112)) buttons)))))
             ;; App modes can push the three plugin fixtures below the viewport.
             ;; A clipped button should only paint once we scroll it into view.
             (let ((rail (wb::widget app :rail)) (icons (list nil)))
               (wb::reveal-rail-button rail (seventh buttons))
               (with-services (("GENERIX.ICONS" "CANVAS-DRAW-ICON" (list :tap (tap icons))))
                 (repaint s win))
               (check "Scrolling to the plugin modes paints explicit and inferred rail icons"
                      (every (lambda (id)
                               (let ((call (find id (car icons) :key #'first)))
                                 (and call (= 16 (keyword-argument :size (nthcdr 3 call))))))
                             '(:sun :j3-auto)))
               (ui-scroll-to rail :y 0))
             (repaint s win)
             (let ((canvas (native-window-canvas win)))
               (check "Hairlines frame the header and both keys with an accent stripe on Code"
                      (destructuring-bind (hx hy &rest ignored)
                          (node-rect (ui-parent (wb::widget app :actions)) root)
                        (declare (ignore ignored))
                        (destructuring-bind (cx cy &rest ignored) (node-rect (first buttons) root)
                          (declare (ignore ignored))
                          (destructuring-bind (nx ny &rest ignored) (node-rect (third buttons) root)
                            (declare (ignore ignored))
                            (and (= (argb +hairline+) (pixel canvas hx hy) (pixel canvas cx cy)
                                    (pixel canvas nx ny))
                                 (= (argb (wb::mode-accent-rgba :code theme))
                                    (pixel canvas (+ cx 4) (+ cy 3)))
                                 (/= (argb (wb::mode-accent-rgba :notes theme))
                                     (pixel canvas (+ nx 4) (+ ny 3)))))))))
             (wb:select-mode app :docs)
             (repaint s win)
             (check "Selecting Docs moves the accent stripe from Code to Docs"
                    (let ((canvas (native-window-canvas win)))
                      (destructuring-bind (cx cy &rest ignored) (node-rect (first buttons) root)
                        (declare (ignore ignored))
                        (destructuring-bind (dx dy &rest ignored) (node-rect (fourth buttons) root)
                          (declare (ignore ignored))
                          (and (= (argb (wb::mode-accent-rgba :docs theme))
                                  (pixel canvas (+ dx 4) (+ dy 3)))
                               (/= (argb (wb::mode-accent-rgba :code theme))
                                   (pixel canvas (+ cx 4) (+ cy 3))))))))
             (wb:select-mode app :code)))
      (wb:remove-workbench-mode :j3-probe)
      (wb:remove-workbench-mode :j3-plain)
      (wb:remove-workbench-mode :j3-auto)
      (setf *jewel-icon-ids* (remove :j3-auto *jewel-icon-ids*))
      (pump s))
    (check "Removing a plugin's modes takes their rail buttons and their icons away"
           (and (null (wb:find-workbench-mode :j3-probe)) (null (wb:workbench-mode-icon :j3-probe))
                (null (wb:workbench-mode-icon :j3-auto))
                (null (find-node root (lambda (node)
                                        (and (typep node 'wb::rail-button)
                                             (member (ui-label-text node) '("Probe" "Plain" "Auto")
                                                     :test #'equal)))))
                (find-node root (lambda (node)
                                  (and (typep node 'wb::rail-button)
                                       (equal "Editor" (ui-label-text node)))))))

    ;; Evaluation: the spark on the Code view, its sound and the lambda light.
    (let* ((view (wb:workbench-code app))
           (buf (ed:make-editor-buffer :name "j3-eval" :text (format nil "(+ 1 2)~%~%(list 3~% 4)")))
           (sounds nil) (pulses nil) (well (theme-well-base theme)))
      (wb::select-buffer app buf)
      (setf (ed:buffer-cursor-line buf) 2 (ed:buffer-cursor-col buf) 0
            (wb::run-target app) :live)
      (repaint s win)
      (flet ((row (line)
               (pixel (native-window-canvas win) (+ (ui-draw-x view root) wb::+gutter+ 90)
                      (+ (ui-draw-y view root) 3 (* line wb::+row-height+) 10))))
        (check "Before an evaluation the Code view's lines stand on the plain well"
               (and (eq buf (wb:code-buffer view)) (= (argb well) (row 0) (row 3))
                    (= (argb (theme-cur-line-bg theme)) (row 2))))
        (with-services (("GENERIX.SOUND" "PLAY-UI-SOUND" (list :tap (lambda (kind) (push kind sounds))))
                        ("GENERIX.FRONT-PANEL" "FRONT-PANEL-PULSE-LAMBDA-LED"
                         (list :tap (lambda (panel &optional (kind :eval)) (push (list panel kind) pulses)))))
          (check "Evaluating the form at point starts a job and lights the form's two lines"
                 (and (let ((*active-session* s)) (wb:workbench-evaluate app :form))
                      (ed:editor-spark-active-p buf)
                      (equal '(nil nil t t)
                             (loop for line below 4 collect (ed:editor-spark-line-p buf line))))))
        (check "It plays :eval and pulses the Front Panel's lambda light, once each"
               (and (equal '(:eval) (remove :click sounds))
                    (if (session-front-panel s)
                        (equal (list (list (session-front-panel s) :eval)) pulses)
                        (null pulses))))
        (pump s 3)
        (check "The Code view paints the spark: gold over the cursor line and over the well"
               (and (= (argb (ed:editor-spark-tint (theme-cur-line-bg theme) ed:*editor-spark-peak*)) (row 2))
                    (= (argb (ed:editor-spark-tint well ed:*editor-spark-peak*)) (row 3))
                    (= (argb well) (row 0))))
        (check "The live evaluation finishes while the spark still shows"
               (and (wait-for s (lambda () (null (wb::active-job app))))
                    (ed:editor-spark-active-p buf)))
        (incf *spark-clock* 110)
        (pump s 3)
        (check "At half time the Workbench has painted it again, a quarter as strong"
               (= (argb (ed:editor-spark-tint well (floor ed:*editor-spark-peak* 4))) (row 3)))
        (incf *spark-clock* 200)
        (pump s 3)
        (check "When it has faded the lines are back on the plain well"
               (and (= (argb well) (row 3)) (= (argb (theme-cur-line-bg theme)) (row 2))
                    (not (ed:editor-spark-active-p buf))))
        (check "The SLIME chords reach the Workbench's evaluator: C-c C-k lights the whole buffer"
               (and (ed:editor-host-action view :sandbox-eval-buffer nil nil)
                    (every (lambda (line) (ed:editor-spark-line-p buf line)) '(0 1 2 3))
                    (ed:editor-spark-active-p buf)
                    (wait-for s (lambda () (null (wb::active-job app))))))
        (setf (wb::run-target app) :sandbox)
        (incf *spark-clock* 400)
        (pump s 3)
        (ed:buffer-replace-text buf "(setf (get :j3-promoted :value) (* 6 7))")
        (setf (get :j3-promoted :value) nil)
        (check "C-c C-p evaluates the form in the live image, this once, and leaves the target on SANDBOX"
               (and (not (ed:editor-spark-active-p buf))
                    (ed:editor-host-action view :promote-pending nil nil)
                    (eq :sandbox (wb::run-target app))
                    (ed:editor-spark-active-p buf) (ed:editor-spark-line-p buf 0)
                    (wait-for s (lambda () (null (wb::active-job app))))
                    (eql 42 (get :j3-promoted :value))))
        (incf *spark-clock* 400)
        (pump s 3)))
    win))

(defun check-idle (s)
  (dotimes (i 80) (session-step s :timeout-ms 0))
  (sb-ext:gc :full t)
  ;; Garbage from compiling in this image has finalizers. Run them here, so that
  ;; SBCL's finalizer thread does not allocate during the count.
  (when (fboundp 'sb-impl::run-pending-finalizers) (funcall 'sb-impl::run-pending-finalizers))
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "4,096 idle session steps with the Lisp Editor and the Super-Workbench open, their sparks faded, allocated ~D B"
                     bytes)
             (zerop bytes)))))

(with-checks ("Wave J3")
  (check-curves)
  (check-engine)
  (check-engine-allocation)
  (check-services)
  (check-menu-icons)
  (check-menu-geometry)
  (check-menu-render)
  (check-menu-sounds)
  (check-spark)
  (check-editor-evaluation)
  ;; Nothing in this suite may reach a real browser.
  (setf n:*nyxt-transport* (lambda (endpoint operation source)
                             (declare (ignore endpoint operation source))
                             "(\"ok\")")
        n:*nyxt-socket-path* (namestring (merge-pathnames "j3-no-nyxt.socket" (user-homedir-pathname))))
  (let ((s (make-workspace-session :library *library* :headless-p t :nested-p nil :width 1280 :height 720
                                   :launch-inspector-p nil :launch-listener-p nil))
        (real-clock ed:*editor-spark-now-fn*))
    (unwind-protect
         (progn
           (pump s)
           (check-meta-run s)
           ;; The session reads the spark's clock on its own steps, so it is set, not bound.
           (setf *spark-clock* 1000
                 ed:*editor-spark-now-fn* 'fake-spark-clock)
           (check-editor-window s)
           (check-workbench s)
           (setf ed:*editor-spark-now-fn* real-clock)
           (check-idle s))
      (setf ed:*editor-spark-now-fn* real-clock)
      (destroy-desktop-session s))))
