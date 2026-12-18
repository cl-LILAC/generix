;;;; Software scanout for the Generix HAL. The compositor owns frame and texture
;;;; operations. Input producers may run on other threads. No foreign routines.
(defpackage #:generix.fb-backend
  (:use #:cl #:generix.hal)
  (:export #:lisp-framebuffer-backend #:make-lisp-framebuffer-backend
           #:fb-width #:fb-height #:fb-stride #:fb-framebuffer-sap
           #:backend-submit-frame #:fb-inject-key #:fb-inject-pointer-motion
           #:fb-inject-pointer-button #:fb-inject-pointer-axis))
(in-package #:generix.fb-backend)

(defconstant +ops-offset+ 64)
(defconstant +packet-size+
  (+ +ops-offset+ (* generix.hal::+hal-max-draw-ops+ generix.hal::+hal-draw-op-size+)
     (* 16384 32))) ; reserved glyph-instance tail, c/hal.h
(defconstant +clip-limit+ 32)
(defconstant +ring-bytes+ (* +hal-event-ring-capacity+ generix.hal::+hal-event-size+))
(defconstant +input-bytes+ (+ +ring-bytes+ generix.hal::+hal-string-arena-size+))

(defstruct raster
  (width 0 :type fixnum) (height 0 :type fixnum) (stride 0 :type fixnum)
  (pixels (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
  (opaque-p nil :type boolean))

(defun make-bgra-raster (width height)
  (check-type width (integer 1 32768))
  (check-type height (integer 1 32768))
  (make-raster :width width :height height :stride (* width 4)
               :pixels (sb-sys:allocate-system-memory (* width height 4))))

(defun free-raster (r)
  (sb-sys:deallocate-system-memory (raster-pixels r) (* (raster-stride r) (raster-height r))))

(defstruct input-ring
  memory strings (slots (make-array +hal-event-ring-capacity+) :type simple-vector)
  (head 0 :type fixnum) (count 0 :type fixnum) draining)

(defun allocate-ring ()
  (let* ((ring (make-input-ring))
         (mem (sb-sys:allocate-system-memory +input-bytes+)))
    (setf (input-ring-memory ring) mem
          (input-ring-strings ring) (sb-sys:sap+ mem +ring-bytes+))
    (dotimes (i +hal-event-ring-capacity+)
      (setf (svref (input-ring-slots ring) i)
            (sb-sys:sap+ mem (* i generix.hal::+hal-event-size+))))
    ring))

(defclass lisp-framebuffer-backend ()
  ((width :initarg :width :initform 1280 :reader fb-width)
   (height :initarg :height :initform 720 :reader fb-height)
   (refresh-hz :initarg :refresh-hz :initform 60 :reader fb-refresh-hz)
   (screen :initform nil :accessor screen)
   (scanout-lock :initform (sb-thread:make-mutex :name "framebuffer scanout") :reader scanout-lock)
   (packet :initform nil :accessor frame-packet)
   (commits :initform 0 :accessor backend-commit-count)
   (clips :initform (make-array (* 4 (1+ +clip-limit+)) :element-type 'fixnum)
          :reader clip-stack)
   (textures :initform (make-hash-table :test 'eql) :reader textures)
   (next-texture :initform 0 :accessor last-texture)
   (ring :initform nil :accessor ring)
   (input-lock :initform (sb-thread:make-mutex :name "framebuffer input") :reader input-lock)
   (ready :initform (sb-thread:make-waitqueue) :reader ready)
   (emergency-mods :initform 0 :accessor emergency-mods)
   (emergency-key :initform 0 :accessor emergency-key)
   ;; A single published value, either text or a (MIME . bytes) pair.
   (clipboard :initform nil :accessor clipboard)
   (grab :initform 0 :accessor grab)
   (cursor :initform 0 :accessor cursor-shape)
   (xkb :initform "" :accessor xkb-options)))

(defun make-lisp-framebuffer-backend (&key (width 1280) (height 720) (refresh-hz 60))
  (make-instance 'lisp-framebuffer-backend :width width :height height :refresh-hz refresh-hz))

(defun fb-stride (backend) (* 4 (fb-width backend)))
(defun fb-framebuffer-sap (backend)
  "Borrow the compositor thread's premultiplied BGRA8888 scanout until
BACKEND-STOP. Other readers can obtain a synchronized copy with BACKEND-CAPTURE-RGBA."
  (raster-pixels (screen backend)))

(declaim (inline enqueue-event))
(defun enqueue-event (b kind target writer)
  (declare (type function writer) (dynamic-extent writer))
  (sb-thread:with-mutex ((input-lock b))
    (let ((q (ring b)))
      (when (and q (< (input-ring-count q) +hal-event-ring-capacity+))
        (let* ((slot (logand (+ (input-ring-head q) (input-ring-count q)) +hal-event-ring-mask+))
               (p (svref (input-ring-slots q) slot)))
          (dotimes (i 8) (setf (sb-sys:sap-ref-64 p (* i 8)) 0))
          (setf (sb-sys:sap-ref-32 p 0) kind
                (sb-sys:sap-ref-64 p 8) (* (get-internal-real-time)
                                           (floor 1000000000 internal-time-units-per-second))
                (sb-sys:sap-ref-64 p 16) target)
          (funcall writer p)
          (incf (input-ring-count q))
          (sb-thread:condition-notify (ready b))
          t)))))

(defmethod backend-start ((b lisp-framebuffer-backend))
  (unless (screen b)
    (unless (typep (fb-refresh-hz b) '(integer 1 1000))
      (error "Invalid refresh rate ~S" (fb-refresh-hz b)))
    (let ((started nil))
      (unwind-protect
           (progn
             (setf (screen b) (make-bgra-raster (fb-width b) (fb-height b))
                   (frame-packet b) (sb-sys:allocate-system-memory +packet-size+))
             (sb-thread:with-mutex ((input-lock b)) (setf (ring b) (allocate-ring)))
             (enqueue-event b +hal-ev-output-added+ 1
                            (lambda (p)
                              (setf (sb-sys:sap-ref-32 p 32) (fb-width b)
                                    (sb-sys:sap-ref-32 p 36) (fb-height b)
                                    (sb-sys:sap-ref-32 p 40) (* 1000 (fb-refresh-hz b))
                                    (sb-sys:sap-ref-32 p 44) 65536)))
             (setf started t))
        (unless started (backend-stop b)))))
  t)

(defmethod backend-stop ((b lisp-framebuffer-backend))
  (sb-thread:with-mutex ((input-lock b))
    (let ((q (ring b)))
      (setf (ring b) nil)
      (when (and q (not (input-ring-draining q)))
        (sb-sys:deallocate-system-memory (input-ring-memory q) +input-bytes+)))
    (sb-thread:condition-broadcast (ready b)))
  (sb-thread:with-mutex ((scanout-lock b))
    (maphash (lambda (id r) (declare (ignore id)) (free-raster r)) (textures b))
    (clrhash (textures b))
    (when (frame-packet b)
      (sb-sys:deallocate-system-memory (frame-packet b) +packet-size+)
      (setf (frame-packet b) nil))
    (when (screen b) (free-raster (screen b)) (setf (screen b) nil)))
  t)

(defmethod backend-wait-events ((b lisp-framebuffer-backend) timeout-ms)
  (let ((lock (input-lock b)))
    (unwind-protect
         (progn
           (sb-thread:grab-mutex lock)
           (let ((q (ring b)))
             (unless q (return-from backend-wait-events -1))
             (when (plusp (input-ring-count q)) (return-from backend-wait-events 1))
             (when (zerop timeout-ms) (return-from backend-wait-events 0))
             (let ((deadline (when (plusp timeout-ms)
                               (+ (get-internal-real-time)
                                  (ceiling (* timeout-ms internal-time-units-per-second) 1000)))))
               (loop
                 (let ((remaining (when deadline (- deadline (get-internal-real-time)))))
                   (when (and remaining (not (plusp remaining))) (return 0))
                   (unless (sb-thread:condition-wait
                            (ready b) lock
                            :timeout (when remaining (/ remaining (float internal-time-units-per-second 1d0))))
                     ;; SBCL can time out without reacquiring the mutex; unwind-protect
                     ;; checks holding-mutex-p before releasing LOCK.
                     (return 0)))
                 (unless (eq q (ring b)) (return -1))
                 (when (plusp (input-ring-count q)) (return 1))))))
      (when (sb-thread:holding-mutex-p lock)
        (sb-thread:release-mutex lock)))))

(defmethod backend-drain-events ((b lisp-framebuffer-backend) handler)
  ;; Keep the current slot reserved across the call. An input handler may
  ;; enqueue, stop, or unwind. Only events present at entry belong to this batch.
  (let (q (pending 0) (done 0))
    (declare (type fixnum pending done))
    (sb-thread:with-mutex ((input-lock b))
      (setf q (ring b))
      (unless (and q (plusp (input-ring-count q)) (not (input-ring-draining q)))
        (return-from backend-drain-events 0))
      (setf (input-ring-draining q) t pending (input-ring-count q)))
    (unwind-protect
         (loop repeat pending do
           (funcall handler (svref (input-ring-slots q) (input-ring-head q)) (input-ring-strings q))
           (incf done)
           (sb-thread:with-mutex ((input-lock b))
             (decf (input-ring-count q))
             (setf (input-ring-head q) (logand (1+ (input-ring-head q)) +hal-event-ring-mask+))
             (unless (eq q (ring b)) (return))))
      (sb-thread:with-mutex ((input-lock b))
        (setf (input-ring-draining q) nil)
        (unless (eq q (ring b))
          (sb-sys:deallocate-system-memory (input-ring-memory q) +input-bytes+))))
    done))

(defun fb-inject-key (b keycode keysym modifiers state)
  (enqueue-event b +hal-ev-key+ 1
                 (lambda (p)
                   (if (and (= state +hal-key-pressed+) (plusp keycode)
                            (= keycode (emergency-key b)) (= modifiers (emergency-mods b)))
                       (setf (sb-sys:sap-ref-32 p 0) +hal-ev-emergency-reset+)
                       (setf (sb-sys:sap-ref-32 p 24) keycode (sb-sys:sap-ref-32 p 28) keysym
                             (sb-sys:sap-ref-32 p 32) modifiers (sb-sys:sap-ref-32 p 36) state)))))

(defun fb-inject-pointer-motion (b x y &optional (dx 0f0) (dy 0f0))
  (enqueue-event b +hal-ev-pointer-motion+ 1
                 (lambda (p)
                   (setf (sb-sys:sap-ref-single p 24) (float dx 1f0)
                         (sb-sys:sap-ref-single p 28) (float dy 1f0)
                         (sb-sys:sap-ref-single p 32) (float x 1f0)
                         (sb-sys:sap-ref-single p 36) (float y 1f0)))))

(defun fb-inject-pointer-button (b button state &optional (modifiers 0))
  (enqueue-event b +hal-ev-pointer-button+ 1
                 (lambda (p)
                   (setf (sb-sys:sap-ref-32 p 24) button (sb-sys:sap-ref-32 p 28) state
                         (sb-sys:sap-ref-32 p 32) modifiers))))

(defun fb-inject-pointer-axis (b dx dy discrete &optional (source 0))
  (enqueue-event b +hal-ev-pointer-axis+ 1
                 (lambda (p)
                   (setf (sb-sys:sap-ref-32 p 24) source (sb-sys:signed-sap-ref-32 p 28) discrete
                         (sb-sys:sap-ref-single p 32) (float dx 1f0)
                         (sb-sys:sap-ref-single p 36) (float dy 1f0)))))

(defmethod backend-display-name ((b lisp-framebuffer-backend)) "framebuffer")
(defmethod backend-xwayland-display ((b lisp-framebuffer-backend)) "")
(defmethod backend-fbuf-off-ops ((b lisp-framebuffer-backend)) +ops-offset+)
;; This display has no foreign client surfaces.
(defmethod backend-configure-surface ((b lisp-framebuffer-backend) id w h flags)
  (declare (ignore id w h flags)) nil)
(defmethod backend-focus-surface ((b lisp-framebuffer-backend) seat id)
  (declare (ignore seat id)) nil)
(defmethod backend-close-surface ((b lisp-framebuffer-backend) id) (declare (ignore id)) nil)
(defmethod backend-clipboard-set ((b lisp-framebuffer-backend) text)
  (setf (clipboard b) (when (plusp (length text)) (copy-seq text))))
(defmethod backend-clipboard-get ((b lisp-framebuffer-backend))
  (let ((value (clipboard b)))
    (when (stringp value) (copy-seq value))))
(defmethod backend-clipboard-set-data ((b lisp-framebuffer-backend) mime-type octets)
  (let ((mime (or mime-type "application/octet-stream")))
    (when (zerop (length mime)) (return-from backend-clipboard-set-data -1))
    (let ((bytes (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                     (copy-seq octets)
                     (coerce octets '(simple-array (unsigned-byte 8) (*))))))
      (setf (clipboard b) (cons (copy-seq mime) bytes))
      (length bytes))))
(defmethod backend-clipboard-get-data ((b lisp-framebuffer-backend) mime-type)
  (let ((entry (clipboard b)))
    (when (and (consp entry) (or (null mime-type) (zerop (length mime-type))
                                 (string= (car entry) mime-type)))
      (copy-seq (cdr entry)))))
(defmethod backend-set-emergency-chord ((b lisp-framebuffer-backend) modifiers keycode)
  (sb-thread:with-mutex ((input-lock b))
    (setf (emergency-mods b) modifiers (emergency-key b) keycode)))
(defmethod backend-set-input-grab ((b lisp-framebuffer-backend) flags) (setf (grab b) flags))
(defmethod backend-set-cursor-shape ((b lisp-framebuffer-backend) seat shape)
  (declare (ignore seat)) (setf (cursor-shape b) shape))
(defmethod backend-set-xkb-options ((b lisp-framebuffer-backend) options)
  (setf (xkb-options b) (copy-seq options)))

(defmethod backend-begin-frame ((b lisp-framebuffer-backend) output-id)
  (let ((p (or (frame-packet b) (error "Framebuffer is stopped."))))
    (setf (sb-sys:sap-ref-64 p 0) (1+ (backend-commit-count b))
          (sb-sys:sap-ref-64 p 8) output-id
          (sb-sys:sap-ref-32 p 16) 0 (sb-sys:sap-ref-32 p 20) 0)
    p))

(defmethod backend-create-texture ((b lisp-framebuffer-backend) width height)
  (unless (screen b) (error "Framebuffer is stopped."))
  (let ((id (incf (last-texture b))))
    (setf (gethash id (textures b)) (make-bgra-raster width height))
    id))

(defmethod backend-destroy-texture ((b lisp-framebuffer-backend) id)
  (let ((r (gethash id (textures b))))
    (when r (remhash id (textures b)) (free-raster r) t)))

(defun %upload-raster-patch (r x y w h src stride)
  (declare (type raster r) (type fixnum x y w h stride)
           (type sb-sys:system-area-pointer src)
           (optimize (speed 3) (safety 0)))
  (let* ((dst (raster-pixels r))
         (dstride (raster-stride r))
         (row-bytes (the fixnum (ash w 2)))
         (full-p (and (zerop x) (zerop y)
                      (= w (raster-width r))
                      (= h (raster-height r))))
         (alpha-mask (if (or full-p (raster-opaque-p r)) #xFF000000 0))
         (s 0)
         (d (the fixnum (+ (the fixnum (* y dstride)) (the fixnum (ash x 2))))))
    (declare (type sb-sys:system-area-pointer dst)
             (type fixnum dstride row-bytes s d)
             (type (unsigned-byte 32) alpha-mask))
    (dotimes (row h)
      (declare (ignorable row))
      (loop for i fixnum from 0 below row-bytes by 4
            for px of-type (unsigned-byte 32) = (sb-sys:sap-ref-32 src (the fixnum (+ s i))) do
              (setf alpha-mask (logand alpha-mask px)
                    (sb-sys:sap-ref-32 dst (the fixnum (+ d i))) px))
      (incf s stride)
      (incf d dstride))
    (setf (raster-opaque-p r) (= (logand alpha-mask #xFF000000) #xFF000000))
    t))

(defmethod backend-upload-texture ((b lisp-framebuffer-backend) id x y w h src stride)
  (let ((r (gethash id (textures b))))
    (when (and r (typep src 'sb-sys:system-area-pointer) (not (zerop (sb-sys:sap-int src)))
               (typep x 'fixnum) (>= x 0) (typep y 'fixnum) (>= y 0)
               (typep w 'fixnum) (>= w 0) (typep h 'fixnum) (>= h 0)
               (typep stride 'fixnum)
               (<= (+ x w) (raster-width r)) (<= (+ y h) (raster-height r))
               (>= stride (* w 4)))
      ;; SRC already addresses the patch origin in the caller's allocation.
      (%upload-raster-patch r x y w h src stride))))

;;; The hot loops below operate on little-endian BGRA words. All four channels
;;; are premultiplied. Quantize only at channel multiplication (nearest byte).
(declaim (inline byte-product pack-bgra premultiply over tint-pixel store-over pixel-edge sample-index))

(defun byte-product (x y)
  (declare (type (unsigned-byte 8) x y)
           (optimize (speed 3) (safety 0)))
  (let ((t1 (the fixnum (+ (the fixnum (* x y)) 128))))
    (the (unsigned-byte 8) (ash (the fixnum (+ t1 (ash t1 -8))) -8))))

(defun pack-bgra (b g r a)
  (declare (type (unsigned-byte 8) b g r a)
           (optimize (speed 3) (safety 0)))
  (the (unsigned-byte 32) (logior b (ash g 8) (ash r 16) (ash a 24))))

(defun premultiply (rgba)
  (declare (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 0)))
  (let ((a (ldb (byte 8 0) rgba)))
    (pack-bgra (byte-product (ldb (byte 8 8) rgba) a)
               (byte-product (ldb (byte 8 16) rgba) a)
               (byte-product (ldb (byte 8 24) rgba) a) a)))

(defun over (src dst)
  (declare (type (unsigned-byte 32) src dst)
           (optimize (speed 3) (safety 0)))
  (let ((inv (the (unsigned-byte 8) (- 255 (ldb (byte 8 24) src)))))
    (the (unsigned-byte 32)
         (+ src (pack-bgra (byte-product inv (ldb (byte 8 0) dst))
                           (byte-product inv (ldb (byte 8 8) dst))
                           (byte-product inv (ldb (byte 8 16) dst))
                           (byte-product inv (ldb (byte 8 24) dst)))))))

(defun tint-pixel (src tint)
  ;; TINT is also a premultiplied BGRA word.
  (declare (type (unsigned-byte 32) src tint)
           (optimize (speed 3) (safety 0)))
  (pack-bgra (byte-product (ldb (byte 8 0) src) (ldb (byte 8 0) tint))
             (byte-product (ldb (byte 8 8) src) (ldb (byte 8 8) tint))
             (byte-product (ldb (byte 8 16) src) (ldb (byte 8 16) tint))
             (byte-product (ldb (byte 8 24) src) (ldb (byte 8 24) tint))))

(defun store-over (dst off src)
  (declare (type sb-sys:system-area-pointer dst) (type fixnum off) (type (unsigned-byte 32) src)
           (optimize (speed 3) (safety 0)))
  (let ((a (ldb (byte 8 24) src)))
    (cond ((= a 255) (setf (sb-sys:sap-ref-32 dst off) src))
          ((/= a 0) (setf (sb-sys:sap-ref-32 dst off) (over src (sb-sys:sap-ref-32 dst off)))))))

(defun fill-box (r l top right bottom color replace-p)
  (declare (type raster r) (type fixnum l top right bottom)
           (type (unsigned-byte 32) color) (optimize (speed 3)))
  (when (and (< l right) (< top bottom) (or replace-p (plusp color)))
    (let ((dst (raster-pixels r)) (stride (raster-stride r))
          (opaque (or replace-p (= (ldb (byte 8 24) color) 255))))
      (loop for y fixnum from top below bottom
            for start fixnum = (+ (* y stride) (* 4 l))
            for end fixnum = (+ start (* 4 (- right l))) do
              (if opaque
                  (loop for off fixnum from start below end by 4 do
                    (setf (sb-sys:sap-ref-32 dst off) color))
                  (loop for off fixnum from start below end by 4 do
                    (setf (sb-sys:sap-ref-32 dst off) (over color (sb-sys:sap-ref-32 dst off)))))))))

(defun pixel-edge (n)
  ;; A pixel belongs to [x,x+w) when its center belongs to that interval.
  ;; Saturate well beyond any scanout before converting foreign floats to integers.
  (declare (type double-float n) (optimize (speed 3)))
  (the fixnum (ceiling (min 1d10 (max -1d10 (- n .5d0))))))

(defun sample-index (coord size)
  (declare (type double-float coord) (type fixnum size) (optimize (speed 3)))
  (min (the fixnum (1- size)) (the fixnum (floor (* (float size 1d0) (max 0d0 (min 1d0 coord)))))))

(defun draw-quad (dst tex l top right bottom packet offset)
  (declare (type raster dst tex) (type fixnum l top right bottom offset)
           (type sb-sys:system-area-pointer packet) (optimize (speed 3)))
  (let* ((x (sb-sys:sap-ref-single packet (+ offset 16)))
         (y (sb-sys:sap-ref-single packet (+ offset 20)))
         (w (sb-sys:sap-ref-single packet (+ offset 24)))
         (h (sb-sys:sap-ref-single packet (+ offset 28)))
         (dx (float x 1d0))
         (dy (float y 1d0))
         (dw (float w 1d0))
         (dh (float h 1d0))
         (u0 (float (sb-sys:sap-ref-single packet (+ offset 32)) 1d0))
         (v0 (float (sb-sys:sap-ref-single packet (+ offset 36)) 1d0))
         (u1 (float (sb-sys:sap-ref-single packet (+ offset 40)) 1d0))
         (v1 (float (sb-sys:sap-ref-single packet (+ offset 44)) 1d0))
         (tint (premultiply (sb-sys:sap-ref-32 packet (+ offset 48))))
         (tw (raster-width tex)) (th (raster-height tex))
         (dstride (raster-stride dst)) (sstride (raster-stride tex))
         (src (raster-pixels tex)) (out (raster-pixels dst)))
    (declare (type single-float x y w h)
             (type double-float dx dy dw dh u0 v0 u1 v1)
             (type (unsigned-byte 32) tint)
             (type fixnum tw th dstride sstride)
             (type sb-sys:system-area-pointer src out))
    (when (and (plusp tint) (< l right) (< top bottom))
      (if (and (= tint #xffffffff) (= u0 0d0) (= v0 0d0) (= u1 1d0) (= v1 1d0)
               (= w (float tw 1f0)) (= h (float th 1f0))
               (= (ftruncate x) x) (= (ftruncate y) y))
          (let* ((ox (the fixnum (truncate x)))
                 (oy (the fixnum (truncate y)))
                 (row-bytes (the fixnum (ash (the fixnum (- right l)) 2)))
                 (d (the fixnum (+ (the fixnum (* top dstride)) (the fixnum (ash l 2)))))
                 (s (the fixnum (+ (the fixnum (* (the fixnum (- top oy)) sstride))
                                   (the fixnum (ash (the fixnum (- l ox)) 2))))))
            (declare (type fixnum ox oy row-bytes d s))
            (if (raster-opaque-p tex)
                (dotimes (row (the fixnum (- bottom top)))
                  (declare (ignore row))
                  (loop for i fixnum from 0 below row-bytes by 4 do
                    (setf (sb-sys:sap-ref-32 out (the fixnum (+ d i)))
                          (sb-sys:sap-ref-32 src (the fixnum (+ s i)))))
                  (incf d dstride)
                  (incf s sstride))
                (dotimes (row (the fixnum (- bottom top)))
                  (declare (ignore row))
                  (loop for i fixnum from 0 below row-bytes by 4 do
                    (store-over out (the fixnum (+ d i))
                                (sb-sys:sap-ref-32 src (the fixnum (+ s i)))))
                  (incf d dstride)
                  (incf s sstride))))
          (let ((du (/ (- u1 u0) dw))
                (dv (/ (- v1 v0) dh))
                (tinted-p (/= tint #xffffffff)))
            (declare (type double-float du dv))
            (if tinted-p
                (loop for row fixnum from top below bottom
                      for sy fixnum = (sample-index (+ v0 (* dv (- (+ (float row 1d0) .5d0) dy))) th)
                      for s fixnum = (the fixnum (* sy sstride))
                      for d fixnum = (the fixnum (* row dstride)) do
                        (loop for col fixnum from l below right
                              for sx fixnum = (sample-index (+ u0 (* du (- (+ (float col 1d0) .5d0) dx))) tw)
                              for word of-type (unsigned-byte 32) = (sb-sys:sap-ref-32 src (the fixnum (+ s (the fixnum (ash sx 2))))) do
                                (store-over out (the fixnum (+ d (the fixnum (ash col 2))))
                                            (tint-pixel word tint))))
                (loop for row fixnum from top below bottom
                      for sy fixnum = (sample-index (+ v0 (* dv (- (+ (float row 1d0) .5d0) dy))) th)
                      for s fixnum = (the fixnum (* sy sstride))
                      for d fixnum = (the fixnum (* row dstride)) do
                        (loop for col fixnum from l below right
                              for sx fixnum = (sample-index (+ u0 (* du (- (+ (float col 1d0) .5d0) dx))) tw)
                              for word of-type (unsigned-byte 32) = (sb-sys:sap-ref-32 src (the fixnum (+ s (the fixnum (ash sx 2))))) do
                                (store-over out (the fixnum (+ d (the fixnum (ash col 2)))) word)))))))))

(defun rasterize-packet (b p)
  (declare (type sb-sys:system-area-pointer p) (optimize (speed 3)))
  (let* ((dst (the raster (screen b)))
         (stack (the (simple-array fixnum (*)) (clip-stack b)))
         (count (sb-sys:sap-ref-32 p 16))
         (sp 0))
    (declare (fixnum sp))
    (when (> count generix.hal::+hal-max-draw-ops+) (error "Invalid frame op count ~D" count))
    (setf (aref stack 0) 0 (aref stack 1) 0
          (aref stack 2) (raster-width dst) (aref stack 3) (raster-height dst))
    (dotimes (index count)
      (let* ((off (+ +ops-offset+ (* index generix.hal::+hal-draw-op-size+)))
             (kind (sb-sys:sap-ref-32 p off))
             (cl (aref stack sp)) (ct (aref stack (+ sp 1)))
             (cr (aref stack (+ sp 2))) (cb (aref stack (+ sp 3))))
        (cond
          ((= kind +hal-op-clear+)
           (fill-box dst cl ct cr cb (premultiply (sb-sys:sap-ref-32 p (+ off 48))) t))
          ((= kind +hal-op-pop-clip+)
           (when (zerop sp) (error "Frame clip stack underflow"))
           (decf sp 4))
          ((or (= kind +hal-op-push-clip+) (= kind +hal-op-rect+) (= kind +hal-op-textured-quad+))
           (let* ((x (float (sb-sys:sap-ref-single p (+ off 16)) 1d0))
                  (y (float (sb-sys:sap-ref-single p (+ off 20)) 1d0))
                  (x0 (pixel-edge x)) (y0 (pixel-edge y))
                  (x1 (pixel-edge (+ x (sb-sys:sap-ref-single p (+ off 24)))))
                  (y1 (pixel-edge (+ y (sb-sys:sap-ref-single p (+ off 28)))))
                  (l (max cl x0)) (top (max ct y0)) (right (min cr x1)) (bottom (min cb y1)))
             (cond
               ((= kind +hal-op-push-clip+)
                (when (= sp (* 4 +clip-limit+)) (error "Frame clip stack overflow"))
                (incf sp 4)
                (setf (aref stack sp) l (aref stack (+ sp 1)) top
                      (aref stack (+ sp 2)) right (aref stack (+ sp 3)) bottom))
               ((= kind +hal-op-rect+)
                (fill-box dst l top right bottom (premultiply (sb-sys:sap-ref-32 p (+ off 48))) nil)
                (let ((bw (pixel-edge (float (sb-sys:sap-ref-single p (+ off 32)) 1d0)))
                      (border (premultiply (sb-sys:sap-ref-32 p (+ off 52)))))
                  ;; Split the border into disjoint strips. Translucent corners
                  ;; receive exactly one application of the border color.
                  (when (and (plusp bw) (plusp border))
                    (let ((y2 (max y0 (- y1 bw))) (y3 (min y1 (+ y0 bw))))
                      (fill-box dst l top right (min bottom y3) border nil)
                      (fill-box dst l (max top y2 y3) right bottom border nil)
                      (fill-box dst l (max top y3) (min right (+ x0 bw)) (min bottom y2) border nil)
                      (fill-box dst (max l (- x1 bw) (+ x0 bw)) (max top y3)
                                right (min bottom y2) border nil)))))
               (t
                (let ((tex (gethash (sb-sys:sap-ref-64 p (+ off 8)) (textures b))))
                  (when tex (draw-quad dst tex l top right bottom p off))))))))))
    (incf (backend-commit-count b))))

(defun backend-submit-frame (b p)
  "Execute a readable HAL frame packet synchronously. Clips intersect and are local
to this frame. CLEAR replaces pixels inside the clip, including their alpha."
  (unless (and (typep p 'sb-sys:system-area-pointer) (plusp (sb-sys:sap-int p)))
    (error "Missing HAL frame packet."))
  (sb-thread:with-mutex ((scanout-lock b))
    (unless (screen b) (error "Framebuffer is stopped."))
    (rasterize-packet b p)))

(defmethod backend-commit-frame ((b lisp-framebuffer-backend) p)
  (unless (and (frame-packet b) (sb-sys:sap= p (frame-packet b)))
    (error "Packet was not acquired from this backend."))
  (backend-submit-frame b p))

(defun capture-raster (r)
  (let* ((w (raster-width r)) (h (raster-height r))
         (pixels (raster-pixels r)) (rgba (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (loop for off below (length rgba) by 4
          for a = (sb-sys:sap-ref-8 pixels (+ off 3)) do
            (dotimes (i 3)
              (let ((v (sb-sys:sap-ref-8 pixels (+ off (- 2 i)))))
                (setf (aref rgba (+ off i))
                      (if (or (zerop a) (= a 255)) v (min 255 (round (* 255 v) a))))))
            (setf (aref rgba (+ off 3)) a))
    (values rgba w h)))

(defmethod backend-capture-rgba ((b lisp-framebuffer-backend) output-id)
  (sb-thread:with-mutex ((scanout-lock b))
    (if (and (screen b) (member output-id '(0 1)))
        (capture-raster (screen b))
        (values nil 0 0))))
