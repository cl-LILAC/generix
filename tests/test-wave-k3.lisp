;;;; Wave K3: the Mission Control overview (lisp/overview.lisp).
;;;;
;;;; Layout packing, the zoom between desktop and stage, pointer and keyboard
;;;; input, the hot corner, the chrome and the allocation-free paths. Everything
;;;; runs against a Tier 1 engine on a stand-in backend: no HAL library, no
;;;; session and no fonts are needed.
(require :asdf)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;; An image that already holds the core keeps it.
(unless (and (find-package '#:generix.tier1)
             (fboundp (find-symbol "MAKE-TIER1-ENGINE" '#:generix.tier1))
             (find-package '#:generix.theme)
             (fboundp (find-symbol "ACTIVE-THEME" '#:generix.theme)))
  (asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
  (asdf:load-system "generix/core"))

;; Until generix.asd lists the overview, load it from here.
(unless (find-package '#:generix.overview)
  (load (merge-pathnames "../lisp/overview.lisp" *load-truename*)))

(defpackage #:generix.k3-test
  (:use #:cl #:generix.test-helpers #:generix.protocol #:generix.hal #:generix.tier1
        #:generix.canvas #:generix.theme #:generix.motion #:generix.sound
        #:generix.overview))
(in-package #:generix.k3-test)

(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; A clock, a backend and scenes
;;; ---------------------------------------------------------------------------

(defvar *now* 1000 "The stand-in clock, in milliseconds.")
(setf *motion-now-fn* (lambda () *now*))

;; No cue may reach a real audio device from a test.
(setf *sound-player-command* nil)

(defclass stub-backend ()
  ((focused :initform nil :accessor stub-focused)
   (closed :initform nil :accessor stub-closed))
  (:documentation "A backend that only records what the engine asks of it."))

(defmethod backend-fbuf-off-ops ((backend stub-backend)) 64)
(defmethod backend-configure-surface ((backend stub-backend) id width height flags)
  (declare (ignore id width height flags))
  nil)
(defmethod backend-focus-surface ((backend stub-backend) seat id)
  (declare (ignore seat))
  (push id (stub-focused backend)))
(defmethod backend-close-surface ((backend stub-backend) id)
  (push id (stub-closed backend)))
(defmethod backend-destroy-texture ((backend stub-backend) id)
  (declare (ignore id))
  nil)

(defconstant +screen-w+ 1280)
(defconstant +screen-h+ 800)

(defvar *engines* nil "Engines to destroy when the run ends.")

(defun make-engine ()
  (let ((engine (make-tier1-engine (make-instance 'stub-backend))))
    (setf (engine-output-width engine) +screen-w+
          (engine-output-height engine) +screen-h+)
    (push engine *engines*)
    engine))

(defvar *next-texture* 500)

(defun add-window (engine title &key (activity :dev) foreign)
  "Register a window. A native one gets a texture, so it has something to show.
The session's window rules stay out of it: they could move or float the window."
  (let ((entry (let ((*window-mapped-hook* nil))
                 (engine-register-native-window engine title :activity activity))))
    (if foreign
        (setf (surface-entry-kind entry) :foreign)
        (setf (surface-entry-texture-id entry) (incf *next-texture*)))
    entry))

(defun make-scene (n)
  "An engine with N native windows in :DEV, and those windows."
  (let ((engine (make-engine)))
    (values engine
            (loop for i below n collect (add-window engine (format nil "Window ~D" i))))))

(defun settle (ov engine &optional (ms 400))
  "Let MS milliseconds pass and step the overview through them."
  (incf *now* ms)
  (overview-step ov engine)
  (overview-step ov engine))

(defun open-settled (ov engine)
  (overview-open ov engine)
  (settle ov engine))

;;; ---------------------------------------------------------------------------
;;; Reading cards
;;; ---------------------------------------------------------------------------

(defun window-cards (ov)
  (loop for i below (overview-window-count ov) collect (overview-window-card ov i)))

(defun card-of (ov entry)
  (find entry (window-cards ov) :key #'overview-window-card-entry))

(defun strip-cards (ov)
  "Every strip card, the New card last."
  (loop for i to (overview-activity-count ov) collect (overview-activity-card ov i)))

(defun strip-card (ov activity)
  (find activity (butlast (strip-cards ov)) :key #'overview-activity-card-activity))

(defun new-card (ov)
  (overview-activity-card ov (overview-activity-count ov)))

(defun rect (reader object) (multiple-value-list (funcall reader object)))

(defun centre (rect)
  (destructuring-bind (x y w h) rect
    (values (+ x (floor w 2)) (+ y (floor h 2)))))

(defun overlap-p (a b)
  (destructuring-bind (ax ay aw ah) a
    (destructuring-bind (bx by bw bh) b
      (and (< ax (+ bx bw)) (< bx (+ ax aw)) (< ay (+ by bh)) (< by (+ ay ah))))))

(defun within-p (inner outer)
  (destructuring-bind (ix iy iw ih) inner
    (destructuring-bind (ox oy ow oh) outer
      (and (<= ox ix) (<= (+ ix iw) (+ ox ow)) (<= oy iy) (<= (+ iy ih) (+ oy oh))))))

(defun no-overlaps-p (rects)
  (loop for (a . rest) on rects
        never (some (lambda (b) (overlap-p a b)) rest)))

(defun proportions-kept-p (card)
  "The miniature has the window's proportions, to the pixel it was rounded to,
and is no larger than the window."
  (destructuring-bind (ox oy ow oh) (rect #'overview-window-card-origin card)
    (declare (ignore ox oy))
    (destructuring-bind (tx ty tw th) (rect #'overview-window-card-target card)
      (declare (ignore tx ty))
      (and (<= tw ow) (<= th oh) (plusp tw) (plusp th)
           (<= (abs (- (* tw oh) (* th ow))) (max ow oh))))))

;;; ---------------------------------------------------------------------------
;;; Input helpers
;;; ---------------------------------------------------------------------------

(defun move-to (ov engine x y)
  (overview-handle-pointer-motion ov engine (float x 1f0) (float y 1f0)))

(defun button (ov engine x y state &rest keys)
  (apply #'overview-handle-pointer-button ov engine (float x 1f0) (float y 1f0) 272 state keys))

(defun click (ov engine x y &rest keys)
  (move-to ov engine x y)
  (apply #'button ov engine x y 1 keys)
  (apply #'button ov engine x y 0 keys))

(defun click-card (ov engine card &rest keys)
  (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
    (apply #'click ov engine x y keys)))

(defun click-strip (ov engine card &rest keys)
  (multiple-value-bind (x y) (centre (rect #'overview-activity-card-rect card))
    (apply #'click ov engine x y keys)))

(defun backdrop-point (ov)
  "A point of the stage that no card covers: the padding of the bottom-left cell."
  (multiple-value-bind (x y w h) (overview-stage-bounds ov)
    (declare (ignore w))
    (values (+ x 2) (+ y h -2))))

(defun key (ov engine keysym &rest keys)
  (apply #'overview-handle-key ov engine keysym 0 1 keys))

;;; ---------------------------------------------------------------------------
;;; The frame packet and the canvas
;;; ---------------------------------------------------------------------------

(defconstant +ops-offset+ 64)
(defconstant +op-size+ 64)

(defvar *fbuf-alien*
  (sb-alien:make-alien (sb-alien:unsigned 8) (+ +ops-offset+ (* +op-size+ 4096))))
(defvar *fbuf* (sb-alien:alien-sap *fbuf-alien*)
  "A frame packet. Kept in a special variable so that passing it on never boxes.")

(defun reset-ops ()
  (setf (sb-sys:sap-ref-32 (the sb-sys:system-area-pointer *fbuf*) 16) 0))

(defun op-count () (sb-sys:sap-ref-32 *fbuf* 16))

(defun op (index)
  "Draw operation INDEX as (kind handle x y w h)."
  (let ((at (+ +ops-offset+ (* index +op-size+))))
    (list (sb-sys:sap-ref-32 *fbuf* at)
          (sb-sys:sap-ref-64 *fbuf* (+ at 8))
          (sb-sys:sap-ref-single *fbuf* (+ at 16))
          (sb-sys:sap-ref-single *fbuf* (+ at 20))
          (sb-sys:sap-ref-single *fbuf* (+ at 24))
          (sb-sys:sap-ref-single *fbuf* (+ at 28)))))

(defun emit (ov engine)
  "Emit the miniatures into an empty packet and return what was written."
  (reset-ops)
  (let ((emitted (overview-emit-live-thumbnails ov engine *fbuf* +ops-offset+)))
    (values (loop for i below (op-count) collect (op i)) emitted)))

(defun floats (list) (mapcar (lambda (value) (float value 1f0)) list))

(defun pixel (canvas x y)
  (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ (* y (canvas-width canvas)) x))))

(defun opaque (rgba)
  "The canvas pixel of the opaque colour RGBA."
  (logior #xFF000000 (ash rgba -8)))

(defun painted-count (canvas)
  (loop for i below (* (canvas-width canvas) (canvas-height canvas))
        count (/= 0 (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 i)))))

(defun consed (thunk)
  "The bytes allocated while THUNK ran."
  (let ((before (sb-ext:get-bytes-consed)))
    (funcall thunk)
    (- (sb-ext:get-bytes-consed) before)))

;;; ---------------------------------------------------------------------------
;;; 1. Layout
;;; ---------------------------------------------------------------------------

(defun check-packing (n)
  (multiple-value-bind (engine entries) (make-scene n)
    (let ((ov (make-overview-state)))
      (motion-clear-all)
      (open-settled ov engine)
      (let* ((cards (window-cards ov))
             (frames (mapcar (lambda (card) (rect #'overview-window-card-frame card)) cards))
             (stage (multiple-value-list (overview-stage-bounds ov))))
        (check (format nil "~D windows give ~D cards" n n)
               (and (= n (overview-window-count ov))
                    (every (lambda (entry) (card-of ov entry)) entries)))
        (check (format nil "~D windows: every card keeps its window's rectangle as origin" n)
               (every (lambda (card)
                        (let ((entry (overview-window-card-entry card)))
                          (equal (rect #'overview-window-card-origin card)
                                 (list (surface-entry-x entry) (surface-entry-y entry)
                                       (surface-entry-width entry) (surface-entry-height entry)))))
                      cards))
        (check (format nil "~D windows: every miniature keeps the window's proportions" n)
               (every #'proportions-kept-p cards))
        (check (format nil "~D windows: no two cards overlap" n) (no-overlaps-p frames))
        (check (format nil "~D windows: every card lies on the stage" n)
               (every (lambda (frame) (within-p frame stage)) frames))
        (check (format nil "~D windows: the miniature and the close button lie in the card" n)
               (every (lambda (card)
                        (let ((frame (rect #'overview-window-card-frame card))
                              (target (rect #'overview-window-card-target card))
                              (close (rect #'overview-window-card-close-rect card)))
                          (and (within-p target frame) (within-p close frame)
                               (not (overlap-p target close)))))
                      cards))
        (check (format nil "~D windows: the stage starts below the strip and ends above the edge" n)
               (equal stage (list 24 (+ 112 16) (- +screen-w+ 48) (- +screen-h+ 112 16 24))))
        (check (format nil "~D windows: the strip has a card per Activity and the New card" n)
               (let ((strip (strip-cards ov)))
                 (and (= 4 (overview-activity-count ov))
                      (equal '(:dev :web :kernel :docs nil)
                             (mapcar #'overview-activity-card-activity strip))
                      (equal '(nil nil nil nil t) (mapcar #'overview-activity-card-new-p strip))
                      (every (lambda (card)
                               (destructuring-bind (x y w h) (rect #'overview-activity-card-rect card)
                                 (declare (ignore x))
                                 (and (= h 86) (= w (if (overview-activity-card-new-p card) 96 152))
                                      (<= 0 y) (<= (+ y h) 112))))
                             strip)
                      (no-overlaps-p (mapcar (lambda (card) (rect #'overview-activity-card-rect card))
                                             strip)))))
        (check (format nil "~D windows: the strip is centred and reads left to right" n)
               (let* ((rects (mapcar (lambda (card) (rect #'overview-activity-card-rect card))
                                     (strip-cards ov)))
                      (left (first (first rects)))
                      (right (+ (first (car (last rects))) (third (car (last rects))))))
                 (and (apply #'< (mapcar #'first rects))
                      (<= (abs (- left (- +screen-w+ right))) 1))))
        (check (format nil "~D windows: the :DEV card counts them and draws a box for each" n)
               (let ((card (strip-card ov :dev)))
                 (and (= n (overview-activity-card-window-count card))
                      (= (min n 8) (overview-activity-card-preview-count card))
                      (search (format nil "(~D)" n) (overview-activity-card-label card))
                      (loop for k below (overview-activity-card-preview-count card)
                            always (within-p (multiple-value-list
                                              (overview-activity-card-preview card k))
                                             (rect #'overview-activity-card-rect card))))))
        (case n
          (0 (check "No windows: the other Activities are empty too"
                    (every (lambda (card) (zerop (overview-activity-card-window-count card)))
                           (strip-cards ov))))
          (1 (check "One window: its card is centred and takes at most 68% of the stage"
                    (destructuring-bind (fx fy fw fh) (first frames)
                      (destructuring-bind (sx sy sw sh) stage
                        (and (<= fw (floor (* sw 68) 100)) (<= fh (floor (* sh 68) 100))
                             (<= (abs (- (+ fx (floor fw 2)) (+ sx (floor sw 2)))) 1)
                             (<= (abs (- (+ fy (floor fh 2)) (+ sy (floor sh 2)))) 1))))))
          (2 (check "Two windows: one row of two"
                    (and (= (second (first frames)) (second (second frames)))
                         (< (first (first frames)) (first (second frames))))))
          (3 (check "Three windows: two above and one centred below"
                    (destructuring-bind (a b c) frames
                      (multiple-value-bind (cx) (centre c)
                        (and (< (+ (second a) (fourth a)) (second c))
                             (< (+ (second b) (fourth b)) (second c))
                             (< (first a) (first b))
                             (<= (abs (- cx (floor +screen-w+ 2))) 1))))))
          (5 (check "Five windows: three above and two below"
                    (let ((rows (remove-duplicates
                                 (mapcar (lambda (frame) (multiple-value-bind (cx cy) (centre frame)
                                                           (declare (ignore cx))
                                                           (floor (- cy 128) 324)))
                                         frames))))
                      (and (equal '(0 1) (sort (copy-list rows) #'<))
                           (= 3 (count-if (lambda (frame) (< (nth-value 1 (centre frame)) 452))
                                          frames)))))))))))

(defun check-odd-shapes ()
  "Windows far from the proportions of the screen, and a strip that must shrink."
  (multiple-value-bind (engine entries) (make-scene 3)
    (let ((ov (make-overview-state)))
      (motion-clear-all)
      (open-settled ov engine)
      (destructuring-bind (wide tall small) entries
        (setf (surface-entry-x wide) 10 (surface-entry-y wide) 20
              (surface-entry-width wide) 1000 (surface-entry-height wide) 120
              (surface-entry-x tall) 700 (surface-entry-y tall) 30
              (surface-entry-width tall) 150 (surface-entry-height tall) 700
              (surface-entry-x small) 300 (surface-entry-y small) 400
              (surface-entry-width small) 90 (surface-entry-height small) 60)
        (check "A change of window geometry makes the next step lay out again"
               (and (overview-step ov engine)
                    (equal '(10 20 1000 120) (rect #'overview-window-card-origin (card-of ov wide)))))
        (check "Wide, tall and small windows all keep their proportions"
               (every #'proportions-kept-p (window-cards ov)))
        (check "A window smaller than its cell is shown at its own size"
               (equal '(90 60) (cddr (rect #'overview-window-card-target (card-of ov small)))))
        (check "Odd shapes still do not overlap and stay on the stage"
               (let ((frames (mapcar (lambda (card) (rect #'overview-window-card-frame card))
                                     (window-cards ov))))
                 (and (no-overlaps-p frames)
                      (every (lambda (frame)
                               (within-p frame (multiple-value-list (overview-stage-bounds ov))))
                             frames))))
        (check "Cards read in the order of the windows on the desktop"
               (equal (list wide tall small)
                      (mapcar #'overview-window-card-entry (window-cards ov)))))
      (check "A narrow output shrinks the whole strip to fit"
             (progn
               (overview-compute-layout ov engine 0 0 600 500)
               (let ((rects (mapcar (lambda (card) (rect #'overview-activity-card-rect card))
                                    (strip-cards ov))))
                 (and (= 5 (length rects))
                      (every (lambda (r) (within-p r '(0 0 600 112))) rects)
                      (< (third (first rects)) 152)
                      (no-overlaps-p rects)))))
      (check "A layout on an output away from the origin moves everything with it"
             (progn
               (overview-compute-layout ov engine 2000 300 +screen-w+ +screen-h+)
               (and (equal (multiple-value-list (overview-stage-bounds ov))
                           (list 2024 (+ 300 128) (- +screen-w+ 48) (- +screen-h+ 152)))
                    (every (lambda (card)
                             (within-p (rect #'overview-activity-card-rect card)
                                       (list 2000 300 +screen-w+ 112)))
                           (strip-cards ov))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Zoom
;;; ---------------------------------------------------------------------------

(defun check-zoom ()
  (let* ((engine (make-engine))
         (native (add-window engine "Native"))
         (foreign (add-window engine "Client" :foreign t))
         (ov (make-overview-state)))
    (motion-clear-all)
    (setf *now* 10000)
    (check "A closed overview is neither active nor visible and emits nothing"
           (and (not (overview-active-p ov)) (not (overview-visible-p ov))
                (null (emit ov engine))
                (null (overview-step ov engine))))
    (check "Opening makes it active, on the engine's Activity, and dirty"
           (and (overview-open ov engine)
                (overview-active-p ov) (overview-visible-p ov) (not (overview-closing-p ov))
                (eq :dev (overview-selected-activity ov))
                (overview-dirty-p ov)
                (engine-scene-dirty-p engine)))
    (check "Opening an open overview does nothing" (null (overview-open ov engine)))
    (let ((native-card (card-of ov native))
          (foreign-card (card-of ov foreign)))
      (overview-step ov engine)
      (multiple-value-bind (ops emitted) (emit ov engine)
        (check "At zoom 0 every miniature lies exactly on its window"
               (and (= 0f0 (overview-zoom)) (= 2 emitted (length ops))
                    (equal (cddr (first ops)) (floats (rect #'overview-window-card-origin native-card)))
                    (equal (cddr (second ops))
                           (floats (rect #'overview-window-card-origin foreign-card)))))
        (check "A native window is a textured quad of its texture, a client a foreign surface"
               (and (equal (list +hal-op-textured-quad+ (surface-entry-texture-id native))
                           (subseq (first ops) 0 2))
                    (equal (list +hal-op-foreign-surface+ (surface-entry-id foreign))
                           (subseq (second ops) 0 2)))))
      (setf *now* 10030)
      (check "A step in mid-flight reports a changed picture" (overview-step ov engine))
      (let ((zoom (overview-zoom))
            (ops (emit ov engine)))
        (check "In mid-flight the zoom is strictly between 0 and 1" (< 0f0 zoom 1f0))
        (check "In mid-flight every miniature is on the line between window and card"
               (and (equal (cddr (first ops))
                           (multiple-value-list (overview-window-card-rect-at native-card zoom)))
                    (equal (cddr (second ops))
                           (multiple-value-list (overview-window-card-rect-at foreign-card zoom)))))
        (check "In mid-flight a miniature is smaller than its window and larger than its card"
               (let ((width (fifth (first ops))))
                 (< (third (rect #'overview-window-card-target native-card))
                    width
                    (third (rect #'overview-window-card-origin native-card))))))
      (setf *now* 10220)
      (overview-step ov engine)
      (let ((ops (emit ov engine)))
        (check "At the end the zoom is exactly 1 and every miniature exactly on its card"
               (and (= 1f0 (overview-zoom))
                    (not (motion-active-p :mission-control))
                    (equal (cddr (first ops)) (floats (rect #'overview-window-card-target native-card)))
                    (equal (cddr (second ops))
                           (floats (rect #'overview-window-card-target foreign-card))))))
      (check "The step after the end still repaints once, then the overview is at rest"
             (progn (overview-step ov engine)
                    (setf (overview-dirty-p ov) nil)
                    (and (null (overview-step ov engine)) (not (overview-dirty-p ov)))))
      ;; A client window with a server-side frame.
      (setf (engine-foreign-inset-x engine) 4
            (engine-foreign-inset-top engine) 24
            (engine-foreign-inset-bottom engine) 4
            (surface-entry-chrome-texture-id foreign) 77)
      (let ((ops (emit ov engine)))
        (check "A framed client is drawn as its frame texture with the client inside it"
               (and (= 3 (length ops))
                    (equal (list +hal-op-textured-quad+ 77) (subseq (second ops) 0 2))
                    (equal (cddr (second ops))
                           (floats (rect #'overview-window-card-target foreign-card)))
                    (= +hal-op-foreign-surface+ (first (third ops)))
                    (destructuring-bind (x y w h) (cddr (third ops))
                      (destructuring-bind (fx fy fw fh) (cddr (second ops))
                        (and (< fx x) (< fy y) (< (+ x w) (+ fx fw)) (< (+ y h) (+ fy fh))))))))
      (setf (engine-foreign-inset-x engine) 0
            (engine-foreign-inset-top engine) 0
            (engine-foreign-inset-bottom engine) 0)
      (setf (surface-entry-texture-id native) 0)
      (check "A native window without a texture is skipped"
             (= 1 (nth-value 1 (emit ov engine))))
      (setf (surface-entry-texture-id native) 501)
      ;; Closing.
      (setf *now* 11000)
      (overview-step ov engine)
      (check "Closing starts the way back and keeps the overview visible"
             (and (overview-close ov engine)
                  (overview-closing-p ov) (overview-active-p ov) (overview-visible-p ov)
                  (null (overview-close ov engine))))
      (setf *now* 11060)
      (check "Half-way shut it is still visible and its miniatures are on their way home"
             (and (overview-step ov engine)
                  (overview-visible-p ov)
                  (< 0f0 (overview-zoom) 1f0)
                  (= 2 (nth-value 1 (emit ov engine)))))
      (setf *now* 11150)
      (check "After 150 ms the step ends it: not active, not closing, nothing held"
             (and (overview-step ov engine)
                  (not (overview-active-p ov)) (not (overview-visible-p ov))
                  (not (overview-closing-p ov))
                  (zerop (overview-dragging-window-id ov))
                  (zerop (overview-window-count ov))
                  (overview-dirty-p ov)
                  (null (emit ov engine))
                  (null (overview-step ov engine)))))
    (check "Toggle opens a closed overview and closes an open one"
           (and (overview-toggle ov engine)
                (overview-active-p ov)
                (progn (settle ov engine) (null (overview-toggle ov engine)))
                (overview-closing-p ov)))
    (check "Opening while it closes turns it around"
           (progn
             (incf *now* 50)
             (overview-step ov engine)
             (and (overview-open ov engine)
                  (not (overview-closing-p ov))
                  (progn (settle ov engine) (= 1f0 (overview-zoom)))
                  (overview-active-p ov))))
    (let ((saved (setting-value :ui-motion-profile)))
      (setf (setting-value :ui-motion-profile :by :config) :instant)
      (unwind-protect
           (check "With motion off, opening and closing take one step each"
                  (progn
                    (overview-close ov engine)
                    (overview-step ov engine)
                    (and (not (overview-active-p ov))
                         (overview-open ov engine)
                         (= 1f0 (overview-zoom)))))
        (setf (setting-value :ui-motion-profile :by :config) saved)))
    (overview-close ov engine)
    (settle ov engine)))

;;; ---------------------------------------------------------------------------
;;; 3. Pointer
;;; ---------------------------------------------------------------------------

(defun pointer-scene ()
  "Three windows in :DEV and one in :WEB."
  (let* ((engine (make-engine))
         (dev (loop for i below 3 collect (add-window engine (format nil "Dev ~D" i))))
         (web (add-window engine "Web 0" :activity :web)))
    (values engine dev web)))

(defun check-pointer ()
  (multiple-value-bind (engine dev web) (pointer-scene)
    (let ((ov (make-overview-state))
          (backend (engine-backend engine)))
      (motion-clear-all)
      (check "A closed overview leaves pointer and keys to the desktop"
             (and (null (move-to ov engine 100 100))
                  (null (button ov engine 100 100 1))
                  (null (key ov engine #xFF1B))))
      (open-settled ov engine)
      ;; Hover.
      (let ((card (card-of ov (second dev))))
        (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
          (setf (overview-dirty-p ov) nil)
          (check "Moving onto a card highlights it and asks for a repaint"
                 (and (move-to ov engine x y)
                      (= (surface-entry-id (second dev)) (overview-hovered-window-id ov))
                      (overview-dirty-p ov)))
          (setf (overview-dirty-p ov) nil)
          (check "Moving within the same card asks for nothing"
                 (progn (move-to ov engine (+ x 3) (+ y 2))
                        (move-to ov engine (- x 5) (+ y 4))
                        (and (not (overview-dirty-p ov))
                             (= (surface-entry-id (second dev)) (overview-hovered-window-id ov)))))
          (check "Moving onto a strip card hovers that Activity and no window"
                 (multiple-value-bind (sx sy) (centre (rect #'overview-activity-card-rect
                                                            (strip-card ov :kernel)))
                   (move-to ov engine sx sy)
                   (and (eq :kernel (overview-hovered-activity ov))
                        (zerop (overview-hovered-window-id ov))
                        (overview-dirty-p ov))))
          (check "The right button is taken and changes nothing"
                 (and (overview-handle-pointer-button ov engine (float x 1f0) (float y 1f0) 273 1)
                      (overview-handle-pointer-button ov engine (float x 1f0) (float y 1f0) 273 0)
                      (overview-active-p ov) (not (overview-closing-p ov))))
          ;; Click on a window card.
          (check "A click on a card focuses its window and starts closing"
                 (and (click-card ov engine card)
                      (= (surface-entry-id (second dev)) (engine-focused-surface-id engine))
                      (overview-closing-p ov) (overview-visible-p ov)))
          (check "While it closes, input goes back to the desktop"
                 (and (null (move-to ov engine x y)) (null (button ov engine x y 1))
                      (null (key ov engine #xFF1B))))))
      (settle ov engine)
      (check "The closing step ends the overview" (not (overview-active-p ov)))
      ;; A foreign window takes the keyboard through the backend.
      (let ((client (add-window engine "Client" :foreign t)))
        (open-settled ov engine)
        (click-card ov engine (card-of ov client))
        (check "Selecting a client window focuses it in the backend too"
               (and (= (surface-entry-id client) (engine-focused-surface-id engine))
                    (equal (list (surface-entry-id client)) (stub-focused backend))))
        (settle ov engine)
        (engine-unregister-window engine (surface-entry-id client)))
      ;; Activity cards.
      (open-settled ov engine)
      (check "The window with the focus starts out highlighted"
             (= (engine-focused-surface-id engine) (overview-hovered-window-id ov)))
      (check "A click on another Activity shows its windows and stays open"
             (and (click-strip ov engine (strip-card ov :web))
                  (eq :web (overview-selected-activity ov))
                  (eq :dev (engine-active-activity engine))
                  (overview-active-p ov) (not (overview-closing-p ov))
                  (= 1 (overview-window-count ov))
                  (card-of ov web)))
      (check "A second click on that Activity goes there and closes"
             (and (click-strip ov engine (strip-card ov :web))
                  (eq :web (engine-active-activity engine))
                  (overview-closing-p ov)))
      (settle ov engine)
      (engine-set-activity engine :dev)
      ;; Drag a window onto another Activity.
      (open-settled ov engine)
      (let* ((entry (first dev))
             (card (card-of ov entry))
             (id (surface-entry-id entry)))
        (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
          (move-to ov engine x y)
          (button ov engine x y 1)
          (check "A press on a card holds it, but is not yet a drag"
                 (and (= id (overview-dragging-window-id ov)) (not (overview-drag-moved-p ov))))
          (move-to ov engine (+ x 5) (+ y 3))
          (check "Five pixels are not a drag" (not (overview-drag-moved-p ov)))
          (move-to ov engine (+ x 20) y)
          (check "Twenty pixels are" (overview-drag-moved-p ov))
          (multiple-value-bind (dx dy) (centre (rect #'overview-activity-card-rect
                                                     (strip-card ov :docs)))
            (move-to ov engine dx dy)
            (check "Over an Activity card the drag has a target"
                   (and (eq :docs (overview-hovered-activity ov))
                        (= id (overview-dragging-window-id ov))
                        (= id (overview-hovered-window-id ov))))
            (multiple-value-bind (ops emitted) (emit ov engine)
              (check "The dragged miniature is drawn last, smaller, under the pointer"
                     (destructuring-bind (kind handle qx qy qw qh) (car (last ops))
                       (declare (ignore kind))
                       (and (= 3 emitted)
                            (= handle (surface-entry-texture-id entry))
                            (< qw (third (rect #'overview-window-card-target card)))
                            (<= (abs (- (+ qx (/ qw 2)) dx)) 1)
                            (<= (abs (- (+ qy (/ qh 2)) dy)) 1)))))
            (button ov engine dx dy 0)
            (check "Dropping it there moves the window to that Activity"
                   (and (eq :docs (surface-entry-activity entry))
                        (zerop (overview-dragging-window-id ov))
                        (not (overview-drag-moved-p ov))
                        (overview-active-p ov) (not (overview-closing-p ov))
                        (= 2 (overview-window-count ov))
                        (null (card-of ov entry))
                        (= 1 (overview-activity-card-window-count (strip-card ov :docs)))
                        (= 2 (overview-activity-card-window-count (strip-card ov :dev)))))))
        ;; A drag that ends on the stage lets go.
        (let ((card (card-of ov (second dev))))
          (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
            (button ov engine x y 1)
            (move-to ov engine (+ x 40) (+ y 40))
            (button ov engine (+ x 40) (+ y 40) 0)
            (check "A drag dropped on the stage moves nothing and selects nothing"
                   (and (eq :dev (surface-entry-activity (second dev)))
                        (zerop (overview-dragging-window-id ov))
                        (overview-active-p ov) (not (overview-closing-p ov))))))
        ;; Backdrop.
        (multiple-value-bind (x y) (backdrop-point ov)
          (check "A click on the empty backdrop closes the overview"
                 (and (click ov engine x y) (overview-closing-p ov))))
        (settle ov engine)
        (engine-move-surface-to-activity engine id :dev))
      ;; Close button.
      (open-settled ov engine)
      (let* ((entry (third dev))
             (card (card-of ov entry))
             (seen nil))
        (multiple-value-bind (x y) (centre (rect #'overview-window-card-close-rect card))
          (check "The close button hands the window to ON-CLOSE-WINDOW and stays open"
                 (and (click ov engine x y :on-close-window (lambda (e) (push e seen)))
                      (equal (list entry) seen)
                      (surface-entry-active-p entry)
                      (overview-active-p ov) (not (overview-closing-p ov))
                      (= 3 (overview-window-count ov))))
          (check "Without a callback it closes the window and packs the rest again"
                 (and (click ov engine x y)
                      (not (surface-entry-active-p entry))
                      (= 2 (overview-window-count ov))
                      (overview-active-p ov) (not (overview-closing-p ov))
                      (no-overlaps-p (mapcar (lambda (c) (rect #'overview-window-card-frame c))
                                             (window-cards ov)))))))
      ;; Callbacks.
      (let ((selected nil) (moved nil))
        (check "ON-SELECT-WINDOW gets the entry instead of the engine focus"
               (let ((before (engine-focused-surface-id engine))
                     (entry (second dev)))
                 (and (click-card ov engine (card-of ov entry)
                                  :on-select-window (lambda (e) (push e selected)))
                      (equal (list entry) selected)
                      (= before (engine-focused-surface-id engine))
                      (overview-closing-p ov))))
        (settle ov engine)
        (open-settled ov engine)
        (let* ((entry (first dev)) (card (card-of ov entry)))
          (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
            (multiple-value-bind (dx dy) (centre (rect #'overview-activity-card-rect
                                                       (strip-card ov :kernel)))
              (button ov engine x y 1)
              (move-to ov engine dx dy)
              (button ov engine dx dy 0 :on-move-window (lambda (e a) (push (list e a) moved)))
              (check "ON-MOVE-WINDOW gets the entry and the Activity instead of the engine"
                     (and (equal (list (list entry :kernel)) moved)
                          (eq :dev (surface-entry-activity entry))))))))
      ;; The New card.
      (check "The New card makes an Activity and shows it"
             (and (click-strip ov engine (new-card ov))
                  (= 5 (length (engine-activities engine)))
                  (eq (car (last (engine-activities engine))) (overview-selected-activity ov))
                  (= 5 (overview-activity-count ov))
                  (zerop (overview-window-count ov))
                  (overview-active-p ov)))
      (check "ON-CREATE-ACTIVITY may make it instead and return its name"
             (and (click-strip ov engine (new-card ov)
                               :on-create-activity
                               (lambda () (activity-name (engine-create-activity engine :lab))))
                  (eq :lab (overview-selected-activity ov))
                  (strip-card ov :lab)))
      (let* ((entry (first dev)))
        (click-strip ov engine (strip-card ov :dev))
        (let ((card (card-of ov entry)))
          (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
            (multiple-value-bind (dx dy) (centre (rect #'overview-activity-card-rect (new-card ov)))
              (button ov engine x y 1)
              (move-to ov engine dx dy)
              (button ov engine dx dy 0)
              (check "A window dropped on the New card moves to a new Activity"
                     (and (= 7 (length (engine-activities engine)))
                          (eq (car (last (engine-activities engine)))
                              (surface-entry-activity entry))
                          (eq :dev (overview-selected-activity ov))))))))
      (overview-close ov engine)
      (settle ov engine))))

;;; ---------------------------------------------------------------------------
;;; 4. Keyboard
;;; ---------------------------------------------------------------------------

(defun check-keyboard ()
  (multiple-value-bind (engine dev web) (pointer-scene)
    (declare (ignorable web))
    (let ((ov (make-overview-state)))
      (motion-clear-all)
      (open-settled ov engine)
      (flet ((highlighted () (position (overview-hovered-window-id ov) (window-cards ov)
                                       :key #'overview-window-card-id)))
        (check "With no window focused nothing is highlighted at first"
               (zerop (overview-hovered-window-id ov)))
        (check "Right highlights the first card, then the next"
               (and (key ov engine #xFF53) (eql 0 (highlighted))
                    (key ov engine #xFF53) (eql 1 (highlighted))))
        (check "Left goes back, and wraps around from the first card"
               (and (key ov engine #xFF51) (eql 0 (highlighted))
                    (key ov engine #xFF51) (eql 2 (highlighted))
                    (key ov engine #xFF53) (eql 0 (highlighted))))
        (check "Down and Up move between the rows"
               (and (key ov engine #xFF54) (eql 2 (highlighted))
                    (key ov engine #xFF54) (eql 2 (highlighted))
                    (key ov engine #xFF52) (eql 0 (highlighted))
                    (key ov engine #xFF52) (eql 0 (highlighted))))
        (check "Tab steps forward, Shift+Tab back"
               (and (key ov engine #xFF09) (eql 1 (highlighted))
                    (overview-handle-key ov engine #xFF09 1 1) (eql 0 (highlighted))
                    (overview-handle-key ov engine #xFE20 1 1) (eql 2 (highlighted))
                    (key ov engine #xFF09) (eql 0 (highlighted))
                    (key ov engine #xFF09) (eql 1 (highlighted))))
        (check "A key release is taken and does nothing"
               (and (overview-handle-key ov engine #xFF53 0 0) (eql 1 (highlighted))))
        (check "A repeating arrow keeps moving"
               (and (overview-handle-key ov engine #xFF53 0 2) (eql 2 (highlighted))
                    (overview-handle-key ov engine #xFF51 0 2) (eql 1 (highlighted))))
        (check "Return goes to the highlighted window and closes"
               (let ((entry (overview-window-card-entry (overview-window-card ov 1))))
                 (and (key ov engine #xFF0D)
                      (= (surface-entry-id entry) (engine-focused-surface-id engine))
                      (overview-closing-p ov)))))
      (settle ov engine)
      (open-settled ov engine)
      (check "2 shows the second Activity, 1 the first, and neither leaves the overview"
             (and (key ov engine #x32) (eq :web (overview-selected-activity ov))
                  (= 1 (overview-window-count ov))
                  (eq :dev (engine-active-activity engine))
                  (key ov engine #x31) (eq :dev (overview-selected-activity ov))
                  (= 3 (overview-window-count ov))
                  (key ov engine #x34) (eq :docs (overview-selected-activity ov))
                  (key ov engine #x39) (eq :docs (overview-selected-activity ov))
                  (overview-active-p ov) (not (overview-closing-p ov))))
      (check "Esc closes and leaves the engine where it was"
             (and (key ov engine #xFF1B)
                  (overview-closing-p ov)
                  (eq :dev (engine-active-activity engine))
                  (eq :dev (overview-selected-activity ov))))
      (settle ov engine)
      (check "After Esc the closing step ends the overview" (not (overview-active-p ov)))
      (open-settled ov engine)
      (check "Plain w does nothing, Super+w closes"
             (and (key ov engine #x77) (not (overview-closing-p ov))
                  (overview-handle-key ov engine #x77 #x40 1) (overview-closing-p ov)))
      (settle ov engine)
      (open-settled ov engine)
      (check "Return with nothing highlighted goes to the Activity on the stage"
             (progn
               (key ov engine #x33)
               (and (eq :kernel (overview-selected-activity ov))
                    (zerop (overview-hovered-window-id ov))
                    (key ov engine #xFF0D)
                    (eq :kernel (engine-active-activity engine))
                    (overview-closing-p ov))))
      (settle ov engine)
      (engine-set-activity engine :dev)
      (open-settled ov engine)
      (let ((seen nil) (picked nil))
        (check "Delete hands the highlighted window to ON-CLOSE-WINDOW"
               (progn
                 (setf (engine-focused-surface-id engine) 0)
                 (key ov engine #xFF1B)
                 (settle ov engine)
                 (open-settled ov engine)
                 (key ov engine #xFF53)
                 (and (key ov engine #xFFFF :on-close-window (lambda (e) (push e seen)))
                      (equal seen (list (overview-window-card-entry (overview-window-card ov 0))))
                      (overview-active-p ov))))
        (check "Return hands the highlighted window to ON-SELECT-WINDOW"
               (and (key ov engine #xFF0D :on-select-window (lambda (e) (push e picked)))
                    (equal picked seen)
                    (overview-closing-p ov))))
      (settle ov engine)
      (check "The scene still has its three :DEV windows" (= 3 (count :dev dev :key #'surface-entry-activity))))))

;;; ---------------------------------------------------------------------------
;;; 5. The hot corner
;;; ---------------------------------------------------------------------------

(defun check-hot-corner ()
  (let ((ov (make-overview-state)))
    (check "The corner settings exist with their documented defaults"
           (and (eq t (setting-value :hot-corner-mission-control))
                (= 120 (setting-value :hot-corner-dwell-ms))
                (plusp (length (setting-documentation (find-setting :hot-corner-mission-control))))
                (plusp (length (setting-documentation (find-setting :hot-corner-dwell-ms))))))
    (check "Arriving in the corner does not trigger" (null (overview-check-hot-corner ov 2 2 0)))
    (check "119 ms in the corner do not trigger" (null (overview-check-hot-corner ov 2 2 119)))
    (check "120 ms do" (eq :trigger (overview-check-hot-corner ov 2 2 120)))
    (check "Staying there does not trigger again" (null (overview-check-hot-corner ov 2 2 200)))
    (check "Nor does a short trip out of the corner"
           (and (null (overview-check-hot-corner ov 20 20 205))
                (null (overview-check-hot-corner ov 2 2 206))
                (null (overview-check-hot-corner ov 2 2 400))))
    (check "Leaving by more than 32 pixels arms it again"
           (null (overview-check-hot-corner ov 40 40 410)))
    (check "Back in the corner the dwell starts over"
           (and (null (overview-check-hot-corner ov 2 2 500))
                (null (overview-check-hot-corner ov 2 2 619))))
    (check "And 120 ms later it triggers again"
           (eq :trigger (overview-check-hot-corner ov 2 2 620)))
    (overview-check-hot-corner ov 400 300 700)
    (check "Leaving the corner before the dwell is over starts the count afresh"
           (and (null (overview-check-hot-corner ov 1 1 1000))
                (null (overview-check-hot-corner ov 10 10 1100))
                (null (overview-check-hot-corner ov 1 1 1150))
                (null (overview-check-hot-corner ov 1 1 1269))
                (eq :trigger (overview-check-hot-corner ov 1 1 1270))))
    (overview-check-hot-corner ov 400 300 1300)
    (check "Single-float positions work, and just outside the corner does not count"
           (and (null (overview-check-hot-corner ov 2.5f0 3.25f0 2000))
                (null (overview-check-hot-corner ov 2.5f0 6.0f0 2200))
                (null (overview-check-hot-corner ov 2.5f0 3.25f0 2300))
                (eq :trigger (overview-check-hot-corner ov 0.0f0 0.0f0 2420))))
    (overview-check-hot-corner ov 400 300 2500)
    (check "Without a time it reads the clock"
           (progn
             (setf *now* 50000)
             (and (null (overview-check-hot-corner ov 2 2))
                  (progn (setf *now* 50119) (null (overview-check-hot-corner ov 2 2)))
                  (progn (setf *now* 50120) (eq :trigger (overview-check-hot-corner ov 2 2))))))
    (overview-check-hot-corner ov 400 300 60000)
    (setf (setting-value :hot-corner-mission-control :by :config) nil)
    (unwind-protect
         (check "Switched off, it never triggers"
                (and (null (overview-check-hot-corner ov 2 2 61000))
                     (null (overview-check-hot-corner ov 2 2 62000))))
      (setf (setting-value :hot-corner-mission-control :by :config) t))
    (overview-check-hot-corner ov 400 300 63000)
    (setf (setting-value :hot-corner-dwell-ms :by :config) 0)
    (unwind-protect
         (check "With no dwell it triggers on arrival, once"
                (and (eq :trigger (overview-check-hot-corner ov 2 2 64000))
                     (null (overview-check-hot-corner ov 2 2 64001))))
      (setf (setting-value :hot-corner-dwell-ms :by :config) 120))
    (let ((engine (make-scene 1)))
      (overview-check-hot-corner ov 400 300 70000)
      (overview-check-hot-corner ov 2 2 70000)
      (check "A trigger opens the overview"
             (and (eq :trigger (overview-check-hot-corner ov 2 2 70120))
                  (overview-open ov engine)
                  (overview-active-p ov)))
      (overview-close ov engine)
      (settle ov engine))))

;;; ---------------------------------------------------------------------------
;;; 6. Chrome
;;; ---------------------------------------------------------------------------

(defconstant +scrim-pixel+ #xD8090D14
  "The scrim #x0B0F18D8 as a premultiplied canvas pixel.")

(defun check-chrome ()
  (multiple-value-bind (engine dev web) (pointer-scene)
    (declare (ignorable web))
    (let ((ov (make-overview-state))
          (canvas (make-rgba-canvas +screen-w+ +screen-h+))
          (theme (active-theme)))
      (unwind-protect
           (progn
             (motion-clear-all)
             (canvas-clear canvas #x123456FF)
             (check "A closed overview clears its canvas to transparent"
                    (progn (overview-render-chrome ov engine canvas theme)
                           (zerop (painted-count canvas))))
             (open-settled ov engine)
             (setf (surface-entry-texture-id (third dev)) 0)
             (overview-step ov engine)
             (check "Rendering returns the canvas and clears the dirty flag"
                    (and (overview-dirty-p ov)
                         (eq canvas (overview-render-chrome ov engine canvas theme))
                         (not (overview-dirty-p ov))))
             (check "The chrome paints the whole output"
                    (> (painted-count canvas) (floor (* +screen-w+ +screen-h+ 3) 4)))
             (check "The scrim is the dark translucent colour"
                    (and (= +scrim-pixel+ (pixel canvas 2 (- +screen-h+ 3)))
                         (= +scrim-pixel+ (pixel canvas (- +screen-w+ 3) (- +screen-h+ 3)))))
             (check "Every miniature has a transparent hole, edge to edge"
                    (every (lambda (entry)
                             (destructuring-bind (x y w h)
                                 (rect #'overview-window-card-target (card-of ov entry))
                               (and (zerop (pixel canvas x y))
                                    (zerop (pixel canvas (+ x w -1) (+ y h -1)))
                                    (zerop (pixel canvas (+ x (floor w 2)) (+ y (floor h 2)))))))
                           (list (first dev) (second dev))))
             (check "A window with nothing to show keeps a dark well instead"
                    (multiple-value-bind (x y) (centre (rect #'overview-window-card-target
                                                             (card-of ov (third dev))))
                      (= (opaque #x0B0D12FF) (pixel canvas x y))))
             (check "The card frames are opaque chrome around the holes"
                    (every (lambda (card)
                             (destructuring-bind (x y w h) (rect #'overview-window-card-frame card)
                               (and (= #xFF (ldb (byte 8 24) (pixel canvas (+ x 1) (+ y (floor h 2)))))
                                    (= #xFF (ldb (byte 8 24) (pixel canvas (+ x (floor w 2)) (+ y 8)))))))
                           (window-cards ov)))
             (check "Every Activity card carries its jewel colour along the top"
                    (every (lambda (activity)
                             (destructuring-bind (x y w h)
                                 (rect #'overview-activity-card-rect (strip-card ov activity))
                               (declare (ignore h))
                               (let ((jewel (opaque (theme-jewel-color activity theme))))
                                 (and (= jewel (pixel canvas (+ x 10) (+ y 1)))
                                      (= jewel (pixel canvas (+ x w -10) (+ y 3)))
                                      (/= jewel (pixel canvas (+ x 10) (+ y 4)))))))
                           '(:dev :web :kernel :docs)))
             (check "The selected Activity card wears the focus reticle"
                    (destructuring-bind (x y w h) (rect #'overview-activity-card-rect (strip-card ov :dev))
                      (declare (ignore w h))
                      (and (= (opaque (theme-warn-fg theme)) (pixel canvas (- x 3) (- y 3)))
                           (destructuring-bind (x y w h)
                               (rect #'overview-activity-card-rect (strip-card ov :web))
                             (declare (ignore w h))
                             (/= (opaque (theme-warn-fg theme)) (pixel canvas (- x 3) (- y 3)))))))
             (check "The :DEV card draws a box for each of its windows"
                    (let ((card (strip-card ov :dev)))
                      (loop for k below (overview-activity-card-preview-count card)
                            always (multiple-value-bind (x y w h) (overview-activity-card-preview card k)
                                     (declare (ignore w h))
                                     (= (opaque (theme-jewel-color :dev theme)) (pixel canvas x y))))))
             ;; Hover.
             (let ((card (card-of ov (first dev))))
               (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
                 (move-to ov engine x y))
               (overview-render-chrome ov engine canvas theme)
               (check "The highlighted card wears the focus reticle"
                      (destructuring-bind (x y w h) (rect #'overview-window-card-frame card)
                        (declare (ignore w h))
                        (= (opaque (theme-warn-fg theme)) (pixel canvas (- x 4) (- y 4))))))
             ;; Drag.
             (let ((card (card-of ov (first dev))))
               (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
                 (multiple-value-bind (dx dy) (centre (rect #'overview-activity-card-rect
                                                            (strip-card ov :docs)))
                   (button ov engine x y 1)
                   (move-to ov engine (+ x 30) y)
                   (move-to ov engine dx (+ dy 200))
                   (overview-render-chrome ov engine canvas theme)
                   (check "A dragged miniature leaves a dark well behind"
                          (= (opaque #x0B0D12FF) (pixel canvas x y)))
                   (multiple-value-bind (ops) (emit ov engine)
                     (destructuring-bind (kind handle qx qy qw qh) (car (last ops))
                       (declare (ignore kind handle))
                       (check "Its outline travels with it and leaves a hole for it"
                              (and (= (opaque (theme-jewel-color :dev theme))
                                      (pixel canvas (- (round qx) 2) (+ (round qy) (floor (round qh) 2))))
                                   (zerop (pixel canvas (round qx) (round qy)))
                                   (zerop (pixel canvas (+ (round qx) (round qw) -1)
                                                 (+ (round qy) (round qh) -1)))))))
                   (move-to ov engine dx dy)
                   (overview-render-chrome ov engine canvas theme)
                   (check "Over an Activity card the target wears the drop reticle"
                          (destructuring-bind (x y w h)
                              (rect #'overview-activity-card-rect (strip-card ov :docs))
                            (declare (ignore w h))
                            (= (opaque (theme-jewel-color :docs theme)) (pixel canvas (- x 4) (- y 4)))))
                   ;; Let go over the stage: nothing moves.
                   (button ov engine x y 0))))
             ;; An empty Activity.
             (click-strip ov engine (strip-card ov :kernel))
             (overview-render-chrome ov engine canvas theme)
             (check "An empty Activity shows a hint in the middle of the stage"
                    (multiple-value-bind (x y w h) (overview-stage-bounds ov)
                      (let ((cx (+ x (floor w 2))) (cy (+ y (floor h 2))))
                        (and (zerop (overview-window-count ov))
                             (/= +scrim-pixel+ (pixel canvas cx cy))
                             (loop for px from (- cx 120) to (+ cx 120)
                                     thereis (loop for py from (- cy 8) to (+ cy 8)
                                                     thereis (= (opaque (theme-muted-fg theme))
                                                                (pixel canvas px py))))))))
             ;; Mid-flight.
             (overview-close ov engine)
             (settle ov engine)
             (overview-open ov engine)
             (incf *now* 30)
             (overview-step ov engine)
             (overview-render-chrome ov engine canvas theme)
             (check "In mid-flight the scrim is fainter and the holes follow the miniatures"
                    (let ((zoom (overview-zoom)))
                      (and (< 0f0 zoom 1f0)
                           (< 0 (ldb (byte 8 24) (pixel canvas 2 (- +screen-h+ 3))) #xD8)
                           (every (lambda (card)
                                    (multiple-value-bind (x y w h)
                                        (overview-window-card-rect-at card zoom)
                                      (or (zerop (surface-entry-texture-id
                                                  (overview-window-card-entry card)))
                                          (zerop (pixel canvas (+ (round x) (floor (round w) 2))
                                                        (+ (round y) (floor (round h) 2)))))))
                                  (window-cards ov)))))
             (overview-close ov engine)
             (settle ov engine)
             (check "Once shut, the canvas is transparent again"
                    (progn (overview-render-chrome ov engine canvas theme)
                           (zerop (painted-count canvas)))))
        (destroy-rgba-canvas canvas)))))

;;; ---------------------------------------------------------------------------
;;; 7. Allocation
;;; ---------------------------------------------------------------------------

(defun check-allocation ()
  (multiple-value-bind (engine dev) (make-scene 5)
    (let ((ov (make-overview-state))
          (client (add-window engine "Client" :foreign t)))
      (declare (ignorable client))
      (motion-clear-all)
      ;; Closed.
      (overview-step ov engine)
      (check "A closed overview steps, emits and watches its corner without allocating"
             (zerop (consed (lambda ()
                              (dotimes (i 4096)
                                (overview-step ov engine)
                                (reset-ops)
                                (overview-emit-live-thumbnails ov engine *fbuf* +ops-offset+)
                                (overview-check-hot-corner ov 400 300 i))))))
      (open-settled ov engine)
      (check "The scene under test has six emittable cards with ids beyond a fixnum"
             (and (= 6 (overview-window-count ov))
                  (= 6 (nth-value 1 (emit ov engine)))
                  (not (typep (surface-entry-id (first dev)) 'fixnum))))
      ;; Warm every path once before measuring it.
      (reset-ops)
      (overview-emit-live-thumbnails ov engine *fbuf* +ops-offset+)
      (overview-check-hot-corner ov 2 2 0)
      (check "4,096 emits of the live miniatures and checks of the hot corner allocate 0 bytes"
             (zerop (consed (lambda ()
                              (dotimes (i 4096)
                                (reset-ops)
                                (overview-emit-live-thumbnails ov engine *fbuf* +ops-offset+)
                                (overview-check-hot-corner ov (if (evenp i) 2 400) 2 (* i 7)))))))
      (check "The measured emits really wrote their quads"
             (= 6 (op-count)))
      (check "4,096 hot corner checks on the clock allocate 0 bytes"
             (zerop (consed (lambda ()
                              (dotimes (i 4096)
                                (setf *now* (+ 100000 (* i 9)))
                                (overview-check-hot-corner ov (if (< (mod i 64) 40) 2 300) 1))))))
      (check "4,096 steps of an open overview at rest allocate 0 bytes"
             (zerop (consed (lambda () (dotimes (i 4096) (overview-step ov engine))))))
      (let ((card (overview-window-card ov 2)))
        (multiple-value-bind (x y) (centre (rect #'overview-window-card-target card))
          (move-to ov engine x y)
          (let ((fx (float x 1f0)) (fy (float y 1f0)))
            (check "4,096 pointer motions within one card allocate 0 bytes"
                   (zerop (consed (lambda ()
                                    (dotimes (i 4096)
                                      (overview-handle-pointer-motion
                                       ov engine (if (evenp i) fx (+ fx 2f0)) fy))))))
            ;; A drag: the miniature follows the pointer on every frame.
            (button ov engine x y 1)
            (move-to ov engine (+ x 30) (+ y 30))
            (check "4,096 emits and motions in the middle of a drag allocate 0 bytes"
                   (and (overview-drag-moved-p ov)
                        (zerop (consed (lambda ()
                                         (dotimes (i 4096)
                                           (overview-handle-pointer-motion
                                            ov engine (+ fx (float (mod i 50) 1f0)) (+ fy 30f0))
                                           (reset-ops)
                                           (overview-emit-live-thumbnails
                                            ov engine *fbuf* +ops-offset+)))))))
            (button ov engine (+ x 30) (+ y 30) 0))))
      ;; Animating.
      (overview-close ov engine)
      (check "4,096 steps and emits through the closing animation allocate 0 bytes"
             (let ((start *now*))
               (and (zerop (consed (lambda ()
                                     (dotimes (i 4096)
                                       (setf *now* (+ start (floor i 40)))
                                       (overview-step ov engine)
                                       (reset-ops)
                                       (overview-emit-live-thumbnails ov engine *fbuf* +ops-offset+)))))
                    (overview-closing-p ov))))
      (settle ov engine)
      (check "The overview ended after the measured animation" (not (overview-active-p ov))))))

;;; ---------------------------------------------------------------------------
;;; 8. Documentation
;;; ---------------------------------------------------------------------------

(defun undocumented-symbols ()
  (let ((missing nil))
    (do-external-symbols (symbol '#:generix.overview)
      (unless (or (documentation symbol 'function)
                  (documentation symbol 'variable)
                  (documentation symbol 'structure)
                  (documentation symbol 'type))
        (push symbol missing)))
    missing))

(defun check-documentation ()
  (check "Every exported symbol has a docstring" (null (undocumented-symbols)))
  (check "The hooks the session wires are all exported and defined"
         (every (lambda (name)
                  (multiple-value-bind (symbol status) (find-symbol name '#:generix.overview)
                    (and (eq status :external) (or (fboundp symbol) (boundp symbol)
                                                   (find-class symbol nil)))))
                '("OVERVIEW-STATE" "MAKE-OVERVIEW-STATE" "OVERVIEW-ACTIVE-P" "OVERVIEW-VISIBLE-P"
                  "OVERVIEW-DIRTY-P" "OVERVIEW-SELECTED-ACTIVITY" "OVERVIEW-HOVERED-WINDOW-ID"
                  "OVERVIEW-DRAGGING-WINDOW-ID" "OVERVIEW-OPEN" "OVERVIEW-CLOSE" "OVERVIEW-TOGGLE"
                  "OVERVIEW-COMPUTE-LAYOUT" "OVERVIEW-STEP" "OVERVIEW-RENDER-CHROME"
                  "OVERVIEW-EMIT-LIVE-THUMBNAILS" "OVERVIEW-HANDLE-POINTER-MOTION"
                  "OVERVIEW-HANDLE-POINTER-BUTTON" "OVERVIEW-HANDLE-KEY"
                  "OVERVIEW-CHECK-HOT-CORNER" "*OVERVIEW-NOW-FN*"))))

;;; ---------------------------------------------------------------------------
;;; The run
;;; ---------------------------------------------------------------------------

(with-checks ("Wave K3: Mission Control overview")
  (unwind-protect
       (progn
         (dolist (n '(0 1 2 3 5)) (check-packing n))
         (check-odd-shapes)
         (check-zoom)
         (check-pointer)
         (check-keyboard)
         (check-hot-corner)
         (check-chrome)
         (check-allocation)
         (check-documentation))
    (mapc #'destroy-tier1-engine *engines*)
    (sb-alien:free-alien *fbuf-alien*)))
