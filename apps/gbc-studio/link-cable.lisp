;;;; Two private SameBoy cores per debugger. Both are owned by the Studio
;;;; thread (or the headless dispatcher). No ROM path means no battery writes.
(in-package #:generix.gbc-studio)

(sb-alien:define-alien-routine ("gx_gbc_link_step" %gx-link-step) sb-alien:int
  (a sb-sys:system-area-pointer) (b sb-sys:system-area-pointer)
  (frames sb-alien:unsigned-int) (connected sb-alien:int))

(sb-alien:define-alien-routine ("gx_gbc_link_bits" %gx-link-bits) sb-alien:unsigned-long-long
  (m sb-sys:system-area-pointer))

(defstruct cable a b (connected t) (elapsed 0))

(defun %cable (m)
  (and (typep m 'sameboy-machine) (%link-pair m)))

(defun %require-cable (m)
  (or (%cable m) (error "Start a LINK pair first.")))

(defun %close-cable (m)
  (let ((pair (%cable m)))
    (when pair
      (setf (%link-pair m) nil)
      (unwind-protect (gbc-close (cable-a pair))
        (gbc-close (cable-b pair))))))

(defmethod gbc-close :before ((m sameboy-machine)) (%close-cable m))

(defun %start-cable (m &optional rom-a rom-b)
  "Boot two private CGBs using the current cartridge or explicit ROM vectors."
  (unless (and (typep m 'sameboy-machine) (gbc-open-p m))
    (error "LINK needs the SameBoy backend."))
  (let* ((source (or rom-a (gbc-read-region m :rom 0 (gbc-region-size m :rom))))
         (a nil) (b nil))
    (dolist (rom (list source (or rom-b source)))
      (unless (<= #x150 (length rom) #x800000)
        (error "Load a cartridge before starting LINK.")))
    (unwind-protect
         (progn
           (setf a (make-gbc-machine :model :cgb-e :backend :sameboy)
                 b (make-gbc-machine :model :cgb-e :backend :sameboy))
           (gbc-load-rom-octets a source)
           (gbc-load-rom-octets b (or rom-b source))
           ;; Replace only after both boots succeeded.
           (%close-cable m)
           (setf (%link-pair m) (make-cable :a a :b b)
                 a nil b nil)
           (%link-pair m))
      (when a (gbc-close a))
      (when b (gbc-close b)))))

(defun %cable-bits (machine)
  (%gx-link-bits (%require-sameboy-handle machine)))

(defun %step-cable (pair frames keys-a keys-b)
  (check-type frames (integer 1 180))
  (check-type keys-a (unsigned-byte 8))
  (check-type keys-b (unsigned-byte 8))
  (let ((a (cable-a pair)) (b (cable-b pair)))
    (unwind-protect
         (progn
           (setf (gbc-key-mask a) keys-a (gbc-key-mask b) keys-b)
           (unless (zerop (%gx-link-step (%require-sameboy-handle a)
                                         (%require-sameboy-handle b)
                                         frames (if (cable-connected pair) 1 0)))
             (error "LINK cores stalled. Restart the pair."))
           (incf (cable-elapsed pair) frames))
      (setf (gbc-key-mask a) 0 (gbc-key-mask b) 0))))
