;;;; Linux evdev Gamepad FFI & 60 Hz Rewind Ring Buffer for Generix GBC Studio.
;;;;
;;;; 1. Lazily loads build/libgenerix_gamepad.so (ABI v1) via SB-ALIEN. Never
;;;;    signals at load time when the shared library or controller hardware is
;;;;    absent, and allocates 0 bytes on the 60 Hz polling hot path.
;;;; 2. Provides GBC-REWIND-BUFFER: a bounded circular ring buffer of in-memory
;;;;    emulator state snapshots working cleanly on both MOCK-GBC-MACHINE and
;;;;    SAMEBOY-MACHINE without polluting user save slots.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. Gamepad Configuration, Foreign Bindings & Lazy Loader
;;; ---------------------------------------------------------------------------

(defconstant +gx-pad-abi-version+ 1)

(defparameter *gbc-gamepad-mapping*
  '((:dpad-right . :right)
    (:dpad-left  . :left)
    (:dpad-up    . :up)
    (:dpad-down  . :down)
    (:south      . :a)
    (:east       . :b)
    (:select     . :select)
    (:start      . :start)
    (:l1         . :rewind))
  "Default Linux evdev gamepad mapping to Game Boy joypad buttons and studio actions.")

(defvar *gbc-gamepad-enabled-p* t
  "When NIL, gamepad polling is bypassed immediately with 0 B allocation.")

(defvar *gbc-gamepad-library-path* nil
  "Optional explicit override path to libgenerix_gamepad.so.")

(defvar *gbc-gamepad-lock* (sb-thread:make-mutex :name "Generix GBC Gamepad"))
(defvar *gbc-gamepad-library-loaded* nil)
(defvar *gbc-gamepad-library-unavailable* nil)
(defvar *gbc-gamepad-library-problem* "libgenerix_gamepad.so not loaded yet")
(defvar *gbc-gamepad-ctx* nil)

(sb-alien:define-alien-routine ("gx_pad_abi_version" %gx-pad-abi-version)
    (sb-alien:unsigned 32))

(sb-alien:define-alien-routine ("gx_pad_create" %gx-pad-create)
    sb-sys:system-area-pointer)

(sb-alien:define-alien-routine ("gx_pad_destroy" %gx-pad-destroy)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_pad_rescan" %gx-pad-rescan)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_pad_device_count" %gx-pad-device-count)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_pad_device_name" %gx-pad-device-name)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (idx (sb-alien:unsigned 32))
  (out sb-sys:system-area-pointer)
  (cap sb-alien:size-t))

(sb-alien:define-alien-routine ("gx_pad_poll_gbc_mask" %gx-pad-poll-gbc-mask)
    (sb-alien:unsigned 8)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_pad_poll_extra_mask" %gx-pad-poll-extra-mask)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(defun %gbc-gamepad-library-candidates ()
  (remove nil
          (list *gbc-gamepad-library-path*
                (sb-posix:getenv "GENERIX_GBC_GAMEPAD_LIBRARY")
                "build/libgenerix_gamepad.so"
                (ignore-errors
                 (namestring (asdf:system-relative-pathname :generix "build/libgenerix_gamepad.so"))))))

(defun %ensure-gamepad-library (&optional explicit-path)
  "Lazily load build/libgenerix_gamepad.so once. Returns T when usable, NIL otherwise."
  (sb-thread:with-mutex (*gbc-gamepad-lock*)
    (cond
      (*gbc-gamepad-library-loaded* t)
      ((and (null explicit-path) *gbc-gamepad-library-unavailable*) nil)
      (t
       (let ((candidates (if explicit-path
                             (list explicit-path)
                             (%gbc-gamepad-library-candidates))))
         (dolist (candidate candidates
                            (progn
                              (setf *gbc-gamepad-library-unavailable* t
                                    *gbc-gamepad-library-problem*
                                    "libgenerix_gamepad.so not found")
                              nil))
           (let ((file (ignore-errors (probe-file candidate))))
             (when file
               (return
                 (handler-case
                     (progn
                       (sb-alien:load-shared-object (namestring file) :dont-save t)
                       (let ((abi (%gx-pad-abi-version)))
                         (unless (= abi +gx-pad-abi-version+)
                           (error "libgenerix_gamepad.so ABI mismatch: got ~D, expected ~D"
                                  abi +gx-pad-abi-version+)))
                       (setf *gbc-gamepad-library-loaded* t
                             *gbc-gamepad-library-unavailable* nil
                             *gbc-gamepad-library-problem* nil)
                       t)
                   (error (c)
                     (setf *gbc-gamepad-library-unavailable* t
                           *gbc-gamepad-library-problem* (format nil "~A" c))
                     nil)))))))))))

(defun %ensure-gamepad-ctx ()
  "Return the active gx_pad_ctx_t SAP, lazily loading the library and creating the context."
  (or *gbc-gamepad-ctx*
      (when (%ensure-gamepad-library)
        (sb-thread:with-mutex (*gbc-gamepad-lock*)
          (or *gbc-gamepad-ctx*
              (let ((ptr (%gx-pad-create)))
                (if (sb-sys:sap= ptr (sb-sys:int-sap 0))
                    nil
                    (setf *gbc-gamepad-ctx* ptr))))))))

(defun %decode-pad-utf8 (octets len)
  (let ((n (max 0 (min len (length octets)))))
    (handler-case
        (sb-ext:octets-to-string octets :external-format :utf-8 :end n)
      (error ()
        (let ((s (make-string n)))
          (dotimes (i n s)
            (let ((b (aref octets i)))
              (setf (char s i) (if (<= 32 b 126) (code-char b) #\?)))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Public Gamepad API
;;; ---------------------------------------------------------------------------

(defun gbc-gamepad-available-p ()
  "Return T when libgenerix_gamepad.so is loaded and an evdev context is active, else NIL."
  (and (%ensure-gamepad-ctx) t))

(defun gbc-gamepad-poll-mask ()
  "Poll connected Linux evdev gamepads with 0 B allocation on the hot path.
Returns (VALUES gbc-joypad-mask extra-action-mask), where gbc-joypad-mask is the
8-bit SameBoy joypad bitmask and extra-action-mask bit 0 is L1/Rewind.
Returns (VALUES 0 0) cleanly when disabled or when no library/device is present."
  (declare (optimize (speed 3) (safety 1)))
  (unless *gbc-gamepad-enabled-p*
    (return-from gbc-gamepad-poll-mask (values 0 0)))
  (let ((ctx *gbc-gamepad-ctx*))
    (when ctx
      (return-from gbc-gamepad-poll-mask
        (values (%gx-pad-poll-gbc-mask ctx)
                (%gx-pad-poll-extra-mask ctx)))))
  (when *gbc-gamepad-library-unavailable*
    (return-from gbc-gamepad-poll-mask (values 0 0)))
  (let ((ctx (%ensure-gamepad-ctx)))
    (if ctx
        (values (%gx-pad-poll-gbc-mask ctx)
                (%gx-pad-poll-extra-mask ctx))
        (values 0 0))))

(defun gbc-gamepad-device-count ()
  "Return the number of currently connected evdev gamepads (0 if unavailable)."
  (let ((ctx (%ensure-gamepad-ctx)))
    (if ctx (%gx-pad-device-count ctx) 0)))

(defun gbc-gamepad-device-name (index)
  "Return the human-readable name string of connected gamepad INDEX, or NIL."
  (when (and (integerp index) (>= index 0))
    (let ((ctx (%ensure-gamepad-ctx)))
      (when ctx
        (let* ((buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
               (len (sb-sys:with-pinned-objects (buf)
                      (%gx-pad-device-name ctx index (sb-sys:vector-sap buf) (length buf)))))
          (when (>= len 0)
            (%decode-pad-utf8 buf len)))))))

(defun gbc-gamepad-rescan ()
  "Rescan /dev/input/event* for newly connected or disconnected gamepads.
Returns the number of connected gamepads (0 if library is absent)."
  (sb-thread:with-mutex (*gbc-gamepad-lock*)
    (setf *gbc-gamepad-library-unavailable* nil))
  (let ((ctx (%ensure-gamepad-ctx)))
    (if ctx
        (max 0 (%gx-pad-rescan ctx))
        0)))

(defun gbc-gamepad-close ()
  "Close and release the native evdev gamepad context (safe to call repeatedly)."
  (sb-thread:with-mutex (*gbc-gamepad-lock*)
    (when *gbc-gamepad-ctx*
      (let ((ctx *gbc-gamepad-ctx*))
        (setf *gbc-gamepad-ctx* nil)
        (when *gbc-gamepad-library-loaded*
          (%gx-pad-destroy ctx)))))
  nil)

;;; ---------------------------------------------------------------------------
;;; 3. 60 Hz Circular Rewind Ring Buffer (Mock & SameBoy Backends)
;;; ---------------------------------------------------------------------------

(defgeneric %capture-rewind-snapshot (machine existing-snap)
  (:documentation "Capture an internal rewind state snapshot from MACHINE, optionally reusing EXISTING-SNAP."))

(defgeneric %restore-rewind-snapshot (machine snap)
  (:documentation "Restore MACHINE from an internal rewind state snapshot SNAP."))

(defmethod %capture-rewind-snapshot ((m mock-gbc-machine) existing-snap)
  (let ((cpu (%mock-cpu m))
        (bus (%mock-bus m))
        (wram (%mock-wram m))
        (vram (%mock-vram m))
        (oam (%mock-oam m)))
    (if (and (consp existing-snap)
             (= (length existing-snap) 5)
             (typep (first existing-snap) 'gbc-cpu-state))
        (destructuring-bind (old-cpu old-bus old-wram old-vram old-oam) existing-snap
          (declare (ignore old-cpu))
          (setf (first existing-snap) (copy-gbc-cpu-state cpu))
          (replace old-bus bus)
          (replace old-wram wram)
          (replace old-vram vram)
          (replace old-oam oam)
          existing-snap)
        (list (copy-gbc-cpu-state cpu)
              (copy-seq bus)
              (copy-seq wram)
              (copy-seq vram)
              (copy-seq oam)))))

(defmethod %restore-rewind-snapshot ((m mock-gbc-machine) snap)
  (destructuring-bind (cpu bus wram vram oam) snap
    (setf (%mock-cpu m) (copy-gbc-cpu-state cpu))
    (replace (%mock-bus m) bus)
    (replace (%mock-wram m) wram)
    (replace (%mock-vram m) vram)
    (replace (%mock-oam m) oam)
    (%mock-repaint-fb m)
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none :pc (cpu-pc cpu))))
  t)

(defmethod %capture-rewind-snapshot ((m sameboy-machine) existing-snap)
  (let* ((h (%require-sameboy-handle m))
         (needed (%gx-gbc-save-state-size h)))
    (when (zerop needed)
      (error "gx_gbc_save_state_size returned 0 during rewind push"))
    (let* ((buf (if (and (typep existing-snap '(simple-array (unsigned-byte 8) (*)))
                         (= (length existing-snap) needed))
                    existing-snap
                    (make-array needed :element-type '(unsigned-byte 8) :initial-element 0)))
           (rc (sb-sys:with-pinned-objects (buf)
                 (%gx-gbc-save-state-to-buffer h (sb-sys:vector-sap buf) needed))))
      (when (< rc 0)
        (error "gx_gbc_save_state_to_buffer failed during rewind push (err ~D)" rc))
      buf)))

(defmethod %restore-rewind-snapshot ((m sameboy-machine) snap)
  (let* ((h (%require-sameboy-handle m))
         (buf (%ensure-simple-u8-vector snap))
         (rc (sb-sys:with-pinned-objects (buf)
               (%gx-gbc-load-state-from-buffer h (sb-sys:vector-sap buf) (length buf)))))
    (when (< rc 0)
      (error "gx_gbc_load_state_from_buffer failed during rewind step-back (err ~D)" rc))
    (setf (gbc-last-stop m) (make-gbc-stop-event :reason :none))
    t))

(defmethod %capture-rewind-snapshot ((m gbc-machine) existing-snap)
  (declare (ignore existing-snap))
  (let* ((tmp-key "__generix_rewind_tmp__")
         (slot (gbc-save-state m tmp-key)))
    (prog1 (slot-bytes slot)
      (gbc-delete-save-slot m tmp-key))))

(defmethod %restore-rewind-snapshot ((m gbc-machine) snap)
  (let ((tmp-key "__generix_rewind_tmp__"))
    (setf (gethash tmp-key (%machine-save-slots m))
          (make-instance 'gbc-save-slot :name tmp-key :bytes snap))
    (unwind-protect
         (progn
           (gbc-load-state m tmp-key)
           t)
      (gbc-delete-save-slot m tmp-key))))

(defclass gbc-rewind-buffer ()
  ((capacity        :initarg :capacity        :initform 180 :reader rewind-capacity)
   (interval-frames :initarg :interval-frames :initform 4   :accessor rewind-interval-frames)
   (slots           :initarg :slots           :accessor %rewind-slots)
   (head            :initform 0               :accessor %rewind-head)
   (count           :initform 0               :accessor %rewind-count :reader rewind-count)
   (frame-accum     :initform 0               :accessor %rewind-frame-accum)))

(defmethod print-object ((buf gbc-rewind-buffer) stream)
  (print-unreadable-object (buf stream :type t)
    (format stream "~D/~D snapshots (interval=~D)"
            (rewind-count buf) (rewind-capacity buf) (rewind-interval-frames buf))))

(defun make-gbc-rewind-buffer (&key (capacity 180) (interval-frames 4))
  "Create a circular GBC-REWIND-BUFFER holding up to CAPACITY in-memory state snapshots,
sampled once every INTERVAL-FRAMES calls to GBC-REWIND-PUSH."
  (let ((cap (max 1 capacity))
        (iv (max 1 interval-frames)))
    (make-instance 'gbc-rewind-buffer
                   :capacity cap
                   :interval-frames iv
                   :slots (make-array cap :initial-element nil))))

(defun gbc-rewind-can-step-back-p (buf)
  "Return T when BUF holds at least one snapshot that can be restored."
  (and (typep buf 'gbc-rewind-buffer)
       (plusp (rewind-count buf))))

(defun gbc-rewind-clear (buf)
  "Discard all snapshots in BUF and release their references. Returns BUF."
  (when buf
    (let ((slots (%rewind-slots buf)))
      (dotimes (i (length slots))
        (setf (aref slots i) nil)))
    (setf (%rewind-head buf) 0
          (%rewind-count buf) 0
          (%rewind-frame-accum buf) 0))
  buf)

(defun gbc-rewind-push (buf machine &key force)
  "Sample MACHINE's state into circular ring buffer BUF.
Unless FORCE is true, pushes once every (REWIND-INTERVAL-FRAMES BUF) calls.
Returns T when a snapshot was recorded, NIL when skipped or MACHINE is closed."
  (when (and buf machine (gbc-open-p machine))
    (let ((interval (max 1 (rewind-interval-frames buf))))
      (if force
          (setf (%rewind-frame-accum buf) 0)
          (progn
            (incf (%rewind-frame-accum buf))
            (when (< (%rewind-frame-accum buf) interval)
              (return-from gbc-rewind-push nil))
            (setf (%rewind-frame-accum buf) 0)))
      (let* ((cap (rewind-capacity buf))
             (slots (%rewind-slots buf))
             (head (%rewind-head buf))
             (snap (%capture-rewind-snapshot machine (aref slots head))))
        (setf (aref slots head) snap
              (%rewind-head buf) (let ((next (1+ head)))
                                   (if (= next cap) 0 next)))
        (when (< (%rewind-count buf) cap)
          (incf (%rewind-count buf)))
        t))))

(defun gbc-rewind-step-back (buf machine)
  "Pop the most recent snapshot from BUF and restore MACHINE to it.
Returns T if restored, or NIL if BUF is empty or MACHINE is closed."
  (when (and buf machine (gbc-open-p machine) (plusp (%rewind-count buf)))
    (let* ((cap (rewind-capacity buf))
           (slots (%rewind-slots buf))
           (prev (if (zerop (%rewind-head buf))
                     (1- cap)
                     (1- (%rewind-head buf))))
           (snap (aref slots prev)))
      (unless snap
        (return-from gbc-rewind-step-back nil))
      (setf (%rewind-head buf) prev
            (%rewind-frame-accum buf) 0)
      (decf (%rewind-count buf))
      (%restore-rewind-snapshot machine snap)
      t)))
