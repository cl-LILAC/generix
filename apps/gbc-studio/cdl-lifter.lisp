;;;; Stage-1 Deterministic CDL-Guided ROM -> CHROMA Layer 1 Disassembler,
;;;; Lockstep Differential Verifier, and CDL MCP Tools for Generix GBC Studio.
;;;;
;;;; Wave 3 Track 3:
;;;;   - FFI wrappers for SameBoy's per-ROM-byte Code/Data Logger (CDL) +
;;;;     lightweight fallback for MOCK-GBC-MACHINE.
;;;;   - Deterministic Stage-1 lifter (LIFT-ROM-TO-CHROMA / WRITE-LIFTED-CHROMA-FILE)
;;;;     that emits a valid, self-contained CHROMA Layer 1 Lisp `defchroma-program`
;;;;     whose fixed-address sections re-assemble BIT-FOR-BIT identically to the
;;;;     original ROM bytes.
;;;;   - GBC-LOCKSTEP-DIFF for differential verification of original vs lifted/
;;;;     refactored ROMs across frames and deterministic joypad schedules.
;;;;   - MCP tools `gbc_cdl_export_chroma` and `gbc_lockstep_diff`.

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. CDL Flag Constants & Additive SameBoy FFI Bindings
;;; ---------------------------------------------------------------------------

(defconstant +cdl-flag-code+        #x01)
(defconstant +cdl-flag-data+        #x02)
(defconstant +cdl-flag-target+      #x04)
(defconstant +cdl-flag-entry+       #x08)
(defconstant +cdl-flag-bank-switch+ #x10)

(sb-alien:define-alien-routine ("gx_gbc_cdl_start" %gx-gbc-cdl-start)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_cdl_stop" %gx-gbc-cdl-stop)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_cdl_reset" %gx-gbc-cdl-reset)
    sb-alien:void
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_cdl_active" %gx-gbc-cdl-active)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_cdl_size" %gx-gbc-cdl-size)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("gx_gbc_cdl_copy" %gx-gbc-cdl-copy)
    (sb-alien:signed 32)
  (ctx sb-sys:system-area-pointer)
  (out-flags sb-sys:system-area-pointer)
  (cap (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_seed_random" %gx-gbc-seed-random)
    sb-alien:void
  (seed (sb-alien:unsigned 64)))

(defun %cdl-foreign-available-p ()
  "True when libgenerix_gbc.so exports the additive Wave 3 CDL symbols."
  (and (fboundp '%ensure-sameboy-library)
       (funcall '%ensure-sameboy-library)
       (not (null (ignore-errors (sb-sys:find-foreign-symbol-address "gx_gbc_cdl_start"))))))

;;; ---------------------------------------------------------------------------
;;; 2. CDL Machine API (SameBoy Foreign + Mock Fallback)
;;; ---------------------------------------------------------------------------

(defstruct (%mock-cdl-state (:conc-name %mcdl-))
  (active-p nil :type boolean)
  (flags    (make-array 0 :element-type '(unsigned-byte 8))
            :type (simple-array (unsigned-byte 8) (*))))

(defvar *mock-cdl-states*
  (make-hash-table :test #'eq :weakness :key)
  "Per-MOCK-GBC-MACHINE fallback CDL state table.")

(defun %ensure-mock-cdl (m &optional (allocate-p nil))
  (let* ((st (gethash m *mock-cdl-states*))
         (rom-sz (max 0 (gbc-region-size m :rom))))
    (when (and allocate-p
               (or (null st) (/= (length (%mcdl-flags st)) rom-sz)))
      (setf st (make-%mock-cdl-state
                :active-p nil
                :flags (make-array rom-sz :element-type '(unsigned-byte 8) :initial-element 0)))
      (setf (gethash m *mock-cdl-states*) st))
    st))

(defun %mock-cdl-mark-pc (m)
  (let ((st (gethash m *mock-cdl-states*)))
    (when (and st (%mcdl-active-p st))
      (let* ((flags (%mcdl-flags st))
             (len (length flags))
             (pc (cpu-pc (gbc-snapshot-cpu m))))
        (when (and (< pc #x8000) (< pc len))
          (setf (aref flags pc)
                (logior (aref flags pc)
                        +cdl-flag-code+
                        (if (member pc '(#x0100 #x0040 #x0048 #x0050 #x0058 #x0060))
                            +cdl-flag-entry+
                            0))))))))

(defmethod gbc-step-instruction :after ((m mock-gbc-machine))
  (%mock-cdl-mark-pc m))

(defmethod gbc-step-frame :after ((m mock-gbc-machine))
  (%mock-cdl-mark-pc m))

(defgeneric gbc-cdl-start (machine)
  (:documentation "Enable per-ROM-byte Code/Data Logging on MACHINE. Returns T."))

(defgeneric gbc-cdl-stop (machine)
  (:documentation "Disable Code/Data Logging on MACHINE (preserving collected flags). Returns NIL."))

(defgeneric gbc-cdl-reset (machine)
  (:documentation "Clear all collected CDL flags on MACHINE to 0. Returns T."))

(defgeneric gbc-cdl-active-p (machine)
  (:documentation "Return T when Code/Data Logging is currently active on MACHINE."))

(defgeneric gbc-cdl-snapshot (machine)
  (:documentation "Return a fresh (simple-array (unsigned-byte 8) (*)) copy of MACHINE's CDL flags."))

(defmethod gbc-cdl-start ((m sameboy-machine))
  (unless (%cdl-foreign-available-p)
    (error "libgenerix_gbc.so does not export gx_gbc_cdl_start (rebuild with make gbc)."))
  (let* ((h (%require-sameboy-handle m))
         (rc (%gx-gbc-cdl-start h)))
    (when (< rc 0)
      (error "gx_gbc_cdl_start failed (err ~D)" rc))
    t))

(defmethod gbc-cdl-stop ((m sameboy-machine))
  (when (and (gbc-open-p m) (%cdl-foreign-available-p))
    (%gx-gbc-cdl-stop (%require-sameboy-handle m)))
  nil)

(defmethod gbc-cdl-reset ((m sameboy-machine))
  (when (and (gbc-open-p m) (%cdl-foreign-available-p))
    (%gx-gbc-cdl-reset (%require-sameboy-handle m)))
  t)

(defmethod gbc-cdl-active-p ((m sameboy-machine))
  (and (gbc-open-p m)
       (%cdl-foreign-available-p)
       (not (zerop (%gx-gbc-cdl-active (%require-sameboy-handle m))))))

(defmethod gbc-cdl-snapshot ((m sameboy-machine))
  (unless (%cdl-foreign-available-p)
    (return-from gbc-cdl-snapshot
      (make-array 0 :element-type '(unsigned-byte 8))))
  (let* ((h (%require-sameboy-handle m))
         (sz (%gx-gbc-cdl-size h)))
    (if (zerop sz)
        (make-array 0 :element-type '(unsigned-byte 8))
        (let ((out (make-array sz :element-type '(unsigned-byte 8) :initial-element 0)))
          (let ((n (sb-sys:with-pinned-objects (out)
                     (%gx-gbc-cdl-copy h (sb-sys:vector-sap out) sz))))
            (when (< n 0)
              (error "gx_gbc_cdl_copy failed (err ~D)" n))
            (if (= n sz) out (subseq out 0 n)))))))

(defmethod gbc-cdl-start ((m gbc-machine))
  (let ((st (%ensure-mock-cdl m t)))
    (setf (%mcdl-active-p st) t)
    (%mock-cdl-mark-pc m)
    t))

(defmethod gbc-cdl-stop ((m gbc-machine))
  (let ((st (gethash m *mock-cdl-states*)))
    (when st
      (setf (%mcdl-active-p st) nil)))
  nil)

(defmethod gbc-cdl-reset ((m gbc-machine))
  (let ((st (gethash m *mock-cdl-states*)))
    (when st
      (fill (%mcdl-flags st) 0)))
  t)

(defmethod gbc-cdl-active-p ((m gbc-machine))
  (let ((st (gethash m *mock-cdl-states*)))
    (and st (%mcdl-active-p st) t)))

(defmethod gbc-cdl-snapshot ((m gbc-machine))
  (let ((st (gethash m *mock-cdl-states*)))
    (if st
        (let* ((src (%mcdl-flags st))
               (dst (make-array (length src) :element-type '(unsigned-byte 8))))
          (replace dst src)
          dst)
        (make-array 0 :element-type '(unsigned-byte 8)))))

(defun gbc-cdl-stats (machine-or-flags)
  "Compute CDL coverage statistics from a GBC-MACHINE or a CDL flags byte vector.
Returns a plist:
  (:rom-bytes N :code-bytes C :data-bytes D :unknown-bytes U
   :target-bytes T :entry-bytes E :bank-switch-bytes B
   :coverage-pct PCT :banks ((:bank 0 :size ... :code ... :data ... :unknown ... :coverage-pct ...) ...))."
  (let* ((flags (if (typep machine-or-flags 'gbc-machine)
                    (gbc-cdl-snapshot machine-or-flags)
                    (%ensure-simple-u8-vector machine-or-flags)))
         (n (length flags))
         (code 0)
         (data 0)
         (unknown 0)
         (targets 0)
         (entries 0)
         (bank-sw 0)
         (bank-size #x4000)
         (num-banks (if (zerop n) 0 (ceiling n bank-size)))
         (banks nil))
    (dotimes (b num-banks)
      (let* ((start (* b bank-size))
             (end (min n (+ start bank-size)))
             (bsz (- end start))
             (bc 0) (bd 0) (bu 0))
        (loop for i from start below end
              for f = (aref flags i)
              do (cond
                   ((logtest f +cdl-flag-code+) (incf bc) (incf code))
                   ((logtest f +cdl-flag-data+) (incf bd) (incf data))
                   (t                           (incf bu) (incf unknown)))
                 (when (logtest f +cdl-flag-target+)      (incf targets))
                 (when (logtest f +cdl-flag-entry+)       (incf entries))
                 (when (logtest f +cdl-flag-bank-switch+) (incf bank-sw)))
        (push (list :bank b
                    :size bsz
                    :code bc
                    :data bd
                    :unknown bu
                    :coverage-pct (if (plusp bsz)
                                      (* 100.0d0 (/ (float (+ bc bd) 0.0d0) bsz))
                                      0.0d0))
              banks)))
    (list :rom-bytes n
          :code-bytes code
          :data-bytes data
          :unknown-bytes unknown
          :target-bytes targets
          :entry-bytes entries
          :bank-switch-bytes bank-sw
          :coverage-pct (if (plusp n)
                            (* 100.0d0 (/ (float (+ code data) 0.0d0) n))
                            0.0d0)
          :banks (nreverse banks))))

;;; ---------------------------------------------------------------------------
;;; 3. Stage-1 Deterministic SM83 -> CHROMA Layer 1 Lifter
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-reg8-syms*
  #(":b" ":c" ":d" ":e" ":h" ":l" "(:hl)" ":a"))

(defparameter *%chroma-rp-syms*
  #(":bc" ":de" ":hl" ":sp"))

(defparameter *%chroma-rp2-syms*
  #(":bc" ":de" ":hl" ":af"))

(defparameter *%chroma-cc-syms*
  #(":nz" ":z" ":nc" ":c"))

(defparameter *%chroma-cb-rot-syms*
  #("rlc" "rrc" "rl" "rr" "sla" "sra" "swap" "srl"))

(defparameter *%chroma-misc0-forms*
  #("(rlca)" "(rrca)" "(rla)" "(rra)" "(daa)" "(cpl)" "(scf)" "(ccf)"))

(defun %read-rom-octets-arg (rom-or-path)
  "Accept either an octet sequence or a file path/pathname and return a simple u8 vector."
  (etypecase rom-or-path
    ((simple-array (unsigned-byte 8) (*)) rom-or-path)
    ((or pathname string)
     (with-open-file (in (pathname rom-or-path)
                         :direction :input
                         :element-type '(unsigned-byte 8))
       (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
         (read-sequence buf in)
         buf)))
    (sequence
     (%ensure-simple-u8-vector rom-or-path))))

(defun %parse-rom-header-meta (rom)
  "Decode CHROMA DEFCHROMA-PROGRAM header metadata from cartridge header $0134..$014F."
  (let* ((len (length rom))
         (title (if (>= len #x0143)
                    (with-output-to-string (s)
                      (loop for i from #x0134 below #x0143
                            for b = (aref rom i)
                            until (zerop b)
                            do (write-char (if (<= 32 b 126) (code-char b) #\Space) s)))
                    "LIFTED"))
         (cgb-byte (if (> len #x0143) (aref rom #x0143) #xC0))
         (cgb-mode (case cgb-byte
                     (#xC0 :cgb-only)
                     (#x80 :cgb-compat)
                     (otherwise :dmg)))
         (mbc-byte (if (> len #x0147) (aref rom #x0147) #x19))
         (mbc (case mbc-byte
                (#x00 :rom-only)
                (#x01 :mbc1)
                (#x11 :mbc3)
                (#x19 :mbc5)
                (#x1A :mbc5+ram)
                (#x1B :mbc5+ram+battery)
                (otherwise :mbc5)))
         (ram-byte (if (> len #x0149) (aref rom #x0149) #x00))
         (ram-size (case ram-byte
                     (#x00 0)
                     (#x02 8192)
                     (#x03 32768)
                     (#x04 131072)
                     (#x05 65536)
                     (otherwise 0))))
    (values title cgb-mode mbc ram-size)))

(defun %sanitize-chroma-ident (raw &key (default "lifted-rom") (for-label nil))
  "Sanitize RAW into a safe CHROMA Lisp symbol name that never collides with CL/CHROMA bindings."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline)
                         (if (symbolp raw) (symbol-name raw) (or raw ""))))
         (out (with-output-to-string (buf)
                (loop for ch across s
                      do (cond
                           ((or (alpha-char-p ch) (digit-char-p ch)
                                (char= ch #\_)
                                (and (not for-label) (char= ch #\-)))
                            (write-char ch buf))
                           ((char= ch #\-)
                            (write-char #\_ buf))
                           ((char= ch #\.)
                            (write-char #\_ buf))
                           (t
                            (write-char #\_ buf)))))))
    (when (zerop (length out))
      (setf out default))
    (when (digit-char-p (char out 0))
      (setf out (concatenate 'string (if for-label "SYM_" "prog-") out)))
    (when for-label
      ;; Avoid colliding with any constant, special var, function, or CL/CHROMA symbol
      ;; because SM83-ASM's %compile-chroma-expr evaluates boundp/constantp symbols!
      (let* ((up (string-upcase out))
             (cl-sym (find-symbol up :cl))
             (chroma-pkg (find-package :generix.chroma))
             (chroma-sym (and chroma-pkg (find-symbol up chroma-pkg))))
        (when (or (member up '("T" "NIL" "BANK" "LOW" "HIGH" "SIZE-OF") :test #'string=)
                  (and cl-sym (or (constantp cl-sym) (boundp cl-sym) (fboundp cl-sym)
                                  (special-operator-p cl-sym) (macro-function cl-sym)))
                  (and chroma-sym (or (constantp chroma-sym) (boundp chroma-sym)
                                      (fboundp chroma-sym) (macro-function chroma-sym))))
          (setf out (concatenate 'string "SYM_" out)))))
    out))

(defun %sm83-insn-length-at (rom off limit)
  "Return exact SM83 instruction length (1..3) at ROM[OFF], or NIL if illegal/truncated."
  (when (>= off limit)
    (return-from %sm83-insn-length-at nil))
  (let ((op (aref rom off)))
    (cond
      ;; Illegal SM83 opcodes must stay raw (db ...)
      ((member op '(#xD3 #xDB #xDD #xE3 #xE4 #xEB #xEC #xED #xF4 #xFC #xFD))
       nil)
      ;; STOP only encodes cleanly in CHROMA as (stop) when operand byte is $00
      ((= op #x10)
       (if (and (< (1+ off) limit) (zerop (aref rom (1+ off))))
           2
           nil))
      ;; 3-byte instructions
      ((member op '(#x01 #x08 #x11 #x21 #x31
                    #xC2 #xC3 #xC4 #xCA #xCC #xCD #xD2 #xD4 #xDA #xDC
                    #xEA #xFA))
       (if (<= (+ off 3) limit) 3 nil))
      ;; 2-byte instructions
      ((member op '(#x06 #x0E #x16 #x18 #x1E #x20 #x26 #x28 #x2E
                    #x30 #x36 #x38 #x3E
                    #xC6 #xCB #xCE #xD6 #xDE #xE0 #xE6 #xE8 #xEE #xF0 #xF6 #xF8 #xFE))
       (if (<= (+ off 2) limit) 2 nil))
      ;; All other opcodes are 1 byte
      (t 1))))

(defun %can-lift-code-insn-p (rom flags file-off span-end-off)
  "True when ROM[FILE-OFF] can be deterministically lifted to an exact SM83 S-expr."
  (when (and (< file-off span-end-off)
             (logtest (aref flags file-off) +cdl-flag-code+))
    (let ((len (%sm83-insn-length-at rom file-off span-end-off)))
      (when len
        (loop for k from 1 below len
              for f = (aref flags (+ file-off k))
              always (and (logtest f +cdl-flag-code+)
                          (not (logtest f (logior +cdl-flag-target+ +cdl-flag-entry+)))))))))

(defun %format-sm83-chroma-form (rom file-off cpu-addr bank label-coords)
  "Format the SM83 instruction at ROM[FILE-OFF] (CPU-ADDR in BANK) as an exact
CHROMA `(asm ...)` S-expression string. Returns (VALUES form-string byte-length)."
  (let* ((op (aref rom file-off))
         (x (ldb (byte 2 6) op))
         (y (ldb (byte 3 3) op))
         (z (ldb (byte 3 0) op))
         (p (ash y -1))
         (q (logand y 1)))
    (flet ((u8 ()  (aref rom (1+ file-off)))
           (s8 ()  (%u8->s8 (aref rom (1+ file-off))))
           (u16 () (logior (aref rom (1+ file-off))
                           (ash (aref rom (+ file-off 2)) 8)))
           (resolve-abs-target (nn)
             (let* ((tbank (if (< nn #x4000) 0 bank))
                    (lbl (and (< nn #x8000)
                              (gethash (cons tbank nn) label-coords))))
               (or lbl (format nil "#x~4,'0X" nn))))
           (resolve-jr-target (rel)
             (let* ((target (logand (+ cpu-addr 2 rel) #xFFFF))
                    (same-window-p (if (< cpu-addr #x4000)
                                       (< target #x4000)
                                       (<= #x4000 target #x7FFF)))
                    (lbl (and same-window-p
                              (gethash (cons bank target) label-coords))))
               (or lbl (format nil "~D" rel)))))
      (ecase x
        ;; Quadrant 0: $00..$3F
        (0
         (ecase z
           (0
            (case y
              (0 (values "(nop)" 1))
              (1 (values (format nil "(ld (:@ #x~4,'0X) :sp)" (u16)) 3))
              (2 (values "(stop)" 2))
              (3 (values (format nil "(jr ~A)" (resolve-jr-target (s8))) 2))
              (otherwise
               (values (format nil "(jr ~A ~A)"
                               (svref *%chroma-cc-syms* (- y 4))
                               (resolve-jr-target (s8)))
                       2))))
           (1
            (if (zerop q)
                (values (format nil "(ld ~A #x~4,'0X)" (svref *%chroma-rp-syms* p) (u16)) 3)
                (values (format nil "(add :hl ~A)" (svref *%chroma-rp-syms* p)) 1)))
           (2
            (let ((form (case y
                          (0 "(ld (:bc) :a)")
                          (1 "(ld :a (:bc))")
                          (2 "(ld (:de) :a)")
                          (3 "(ld :a (:de))")
                          (4 "(ld (:hl+) :a)")
                          (5 "(ld :a (:hl+))")
                          (6 "(ld (:hl-) :a)")
                          (7 "(ld :a (:hl-))"))))
              (values form 1)))
           (3
            (values (format nil "(~A ~A)"
                            (if (zerop q) "inc" "dec")
                            (svref *%chroma-rp-syms* p))
                    1))
           (4 (values (format nil "(inc ~A)" (svref *%chroma-reg8-syms* y)) 1))
           (5 (values (format nil "(dec ~A)" (svref *%chroma-reg8-syms* y)) 1))
           (6 (values (format nil "(ld ~A #x~2,'0X)" (svref *%chroma-reg8-syms* y) (u8)) 2))
           (7 (values (svref *%chroma-misc0-forms* y) 1))))

        ;; Quadrant 1: $40..$7F
        (1
         (if (= op #x76)
             (values "(halt)" 1)
             (values (format nil "(ld ~A ~A)"
                             (svref *%chroma-reg8-syms* y)
                             (svref *%chroma-reg8-syms* z))
                     1)))

        ;; Quadrant 2: $80..$BF
        (2
         (let ((rhs (svref *%chroma-reg8-syms* z)))
           (values (case y
                     (0 (format nil "(add :a ~A)" rhs))
                     (1 (format nil "(adc :a ~A)" rhs))
                     (2 (format nil "(sub ~A)" rhs))
                     (3 (format nil "(sbc :a ~A)" rhs))
                     (4 (format nil "(and ~A)" rhs))
                     (5 (format nil "(xor ~A)" rhs))
                     (6 (format nil "(or ~A)" rhs))
                     (7 (format nil "(cp ~A)" rhs)))
                   1)))

        ;; Quadrant 3: $C0..$FF
        (3
         (ecase z
           (0
            (case y
              ((0 1 2 3) (values (format nil "(ret ~A)" (svref *%chroma-cc-syms* y)) 1))
              (4 (values (format nil "(ldh (:ff00+ #x~2,'0X) :a)" (u8)) 2))
              (5 (values (format nil "(add :sp ~D)" (s8)) 2))
              (6 (values (format nil "(ldh :a (:ff00+ #x~2,'0X))" (u8)) 2))
              (7 (values (format nil "(ld :hl (:sp+ ~D))" (s8)) 2))))
           (1
            (if (zerop q)
                (values (format nil "(pop ~A)" (svref *%chroma-rp2-syms* p)) 1)
                (ecase p
                  (0 (values "(ret)" 1))
                  (1 (values "(reti)" 1))
                  (2 (values "(jp :hl)" 1))
                  (3 (values "(ld :sp :hl)" 1)))))
           (2
            (case y
              ((0 1 2 3)
               (values (format nil "(jp ~A ~A)"
                               (svref *%chroma-cc-syms* y)
                               (resolve-abs-target (u16)))
                       3))
              (4 (values "(ldh (:c) :a)" 1))
              (5 (values (format nil "(ld (:@ #x~4,'0X) :a)" (u16)) 3))
              (6 (values "(ldh :a (:c))" 1))
              (7 (values (format nil "(ld :a (:@ #x~4,'0X))" (u16)) 3))))
           (3
            (case y
              (0 (values (format nil "(jp ~A)" (resolve-abs-target (u16))) 3))
              (1
               (let* ((cb (u8))
                      (cb-x (ldb (byte 2 6) cb))
                      (cb-y (ldb (byte 3 3) cb))
                      (cb-z (ldb (byte 3 0) cb))
                      (reg (svref *%chroma-reg8-syms* cb-z)))
                 (values (ecase cb-x
                           (0 (format nil "(~A ~A)" (svref *%chroma-cb-rot-syms* cb-y) reg))
                           (1 (format nil "(bit ~D ~A)" cb-y reg))
                           (2 (format nil "(res ~D ~A)" cb-y reg))
                           (3 (format nil "(set ~D ~A)" cb-y reg)))
                         2)))
              (6 (values "(di)" 1))
              (7 (values "(ei)" 1))
              (otherwise (error "Illegal opcode #x~2,'0X reached formatter." op))))
           (4
            (values (format nil "(call ~A ~A)"
                            (svref *%chroma-cc-syms* y)
                            (resolve-abs-target (u16)))
                    3))
           (5
            (if (zerop q)
                (values (format nil "(push ~A)" (svref *%chroma-rp2-syms* p)) 1)
                (values (format nil "(call ~A)" (resolve-abs-target (u16))) 3)))
           (6
            (let ((n (u8)))
              (values (case y
                        (0 (format nil "(add :a #x~2,'0X)" n))
                        (1 (format nil "(adc :a #x~2,'0X)" n))
                        (2 (format nil "(sub #x~2,'0X)" n))
                        (3 (format nil "(sbc :a #x~2,'0X)" n))
                        (4 (format nil "(and #x~2,'0X)" n))
                        (5 (format nil "(xor #x~2,'0X)" n))
                        (6 (format nil "(or #x~2,'0X)" n))
                        (7 (format nil "(cp #x~2,'0X)" n)))
                      2)))
           (7
            (values (format nil "(rst #x~2,'0X)" (* y 8)) 1))))))))

(defstruct (%lifted-chunk (:conc-name %lc-))
  (kind      :data :type keyword) ; :code or :data
  (bank      0     :type fixnum)
  (cpu-addr  0     :type fixnum)
  (file-off  0     :type fixnum)
  (length    0     :type fixnum)
  (sec-name  ""    :type string)
  ;; For :code chunks, list of (file-off cpu-addr insn-len)
  (insns     nil   :type list))

(defun %split-active-spans (rom flags file-base cpu-start cpu-end &key force-full (min-ff-gap 32))
  "Split [CPU-START, CPU-END) into non-empty active sub-spans (cpu-s . cpu-e),
omitting long runs of unflagged #xFF bytes (which CHROMA's linker fills automatically)."
  (when force-full
    (return-from %split-active-spans (list (cons cpu-start cpu-end))))
  (let ((spans nil)
        (cur-start nil)
        (pos cpu-start))
    (flet ((unflagged-ff-p (cpu-addr)
             (let ((foff (+ file-base (- cpu-addr (if (< cpu-addr #x4000) 0 #x4000)))))
               (and (= (aref rom foff) #xFF)
                    (zerop (aref flags foff))))))
      (loop while (< pos cpu-end) do
        (if (unflagged-ff-p pos)
            (let ((run-start pos))
              (loop while (and (< pos cpu-end) (unflagged-ff-p pos))
                    do (incf pos))
              (let ((run-len (- pos run-start)))
                (cond
                  ;; Skip leading #xFF, trailing #xFF, or long interior #xFF gaps
                  ((or (null cur-start) (= pos cpu-end) (>= run-len min-ff-gap))
                   (when cur-start
                     (push (cons cur-start run-start) spans)
                     (setf cur-start nil)))
                  (t
                   ;; Short interior #xFF run: keep inside active span
                   nil))))
            (progn
              (unless cur-start
                (setf cur-start pos))
              (incf pos))))
      (when cur-start
        (push (cons cur-start cpu-end) spans))
      (nreverse spans))))

(defun %collect-user-symbol-map (symbol-table)
  "Build hash-table (bank . cpu-addr) -> raw symbol name for ROM symbols in SYMBOL-TABLE."
  (let ((ht (make-hash-table :test #'equal)))
    (when (and symbol-table (fboundp 'symbol-table-entries))
      (dolist (sym (funcall 'symbol-table-entries symbol-table))
        (let ((addr (sym-address sym))
              (bank (max 0 (sym-bank sym)))
              (name (sym-name sym)))
          (when (and (< addr #x8000)
                     (stringp name)
                     (plusp (length name))
                     ;; Skip RGBDS local sublabels containing '.'
                     (not (position #\. name)))
            (let ((eff-bank (if (< addr #x4000) 0 bank)))
              (unless (gethash (cons eff-bank addr) ht)
                (setf (gethash (cons eff-bank addr) ht) name)))))))
    ht))

(defun %alloc-unique-ident (candidate used-names)
  "Return CANDIDATE (or CANDIDATE_2, _3, ...) guaranteed unique in USED-NAMES (case-insensitive)."
  (if (not (gethash candidate used-names))
      (progn
        (setf (gethash candidate used-names) t)
        candidate)
      (loop for n from 2
            for alt = (format nil "~A_~D" candidate n)
            unless (gethash alt used-names)
              do (setf (gethash alt used-names) t)
                 (return alt))))

(defun %plan-lifted-chunks (rom flags symbol-table)
  "Deterministic Pass 1: partition ROM into ordered %LIFTED-CHUNK structs and
populate LABEL-COORDS ((bank . cpu-addr) -> unique CHROMA label string)."
  (let* ((rom-len (length rom))
         (bank-size #x4000)
         (num-banks (max 1 (ceiling rom-len bank-size)))
         (user-syms (%collect-user-symbol-map symbol-table))
         (used-names (make-hash-table :test #'equalp))
         (label-coords (make-hash-table :test #'equal))
         (chunks nil)
         (bank-has-chunk (make-array num-banks :initial-element nil)))
    (labels ((assign-label-at (bank cpu-addr &key force-name)
               (let ((key (cons bank cpu-addr)))
                 (or (gethash key label-coords)
                     (let* ((raw (or force-name
                                     (gethash key user-syms)
                                     (if (zerop bank)
                                         (format nil "L_~4,'0X" cpu-addr)
                                         (format nil "L_B~2,'0X_~4,'0X" bank cpu-addr))))
                            (clean (%sanitize-chroma-ident raw :default "L_SYM" :for-label t))
                            (uniq (%alloc-unique-ident clean used-names)))
                       (setf (gethash key label-coords) uniq)
                       uniq))))
             (scan-span (bank file-base cpu-start cpu-end)
               (let* ((cpu-base (if (zerop bank) 0 #x4000))
                      (span-end-off (+ file-base (- cpu-end cpu-base)))
                      (pos cpu-start))
                 (loop while (< pos cpu-end) do
                   (let ((foff (+ file-base (- pos cpu-base))))
                     (if (%can-lift-code-insn-p rom flags foff span-end-off)
                         ;; Accumulate contiguous CODE run
                         (let ((chunk-start pos)
                               (chunk-foff foff)
                               (insns nil))
                           (loop while (< pos cpu-end)
                                 for cur-foff = (+ file-base (- pos cpu-base))
                                 while (%can-lift-code-insn-p rom flags cur-foff span-end-off)
                                 do (let ((ilen (%sm83-insn-length-at rom cur-foff span-end-off))
                                          (f (aref flags cur-foff)))
                                      (when (or (gethash (cons bank pos) user-syms)
                                                (logtest f (logior +cdl-flag-target+ +cdl-flag-entry+)))
                                        (assign-label-at bank pos))
                                      (push (list cur-foff pos ilen) insns)
                                      (incf pos ilen)))
                           (let* ((sec-lbl (assign-label-at
                                            bank chunk-start
                                            :force-name (or (gethash (cons bank chunk-start) user-syms)
                                                            (if (zerop bank)
                                                                (format nil "Code_~4,'0X" chunk-start)
                                                                (format nil "Code_B~2,'0X_~4,'0X" bank chunk-start))))))
                             (setf (aref bank-has-chunk bank) t)
                             (push (make-%lifted-chunk
                                    :kind :code
                                    :bank bank
                                    :cpu-addr chunk-start
                                    :file-off chunk-foff
                                    :length (- pos chunk-start)
                                    :sec-name sec-lbl
                                    :insns (nreverse insns))
                                   chunks)))
                         ;; Accumulate contiguous DATA/unknown run
                         (let ((chunk-start pos)
                               (chunk-foff foff))
                           (loop while (< pos cpu-end)
                                 for cur-foff = (+ file-base (- pos cpu-base))
                                 until (%can-lift-code-insn-p rom flags cur-foff span-end-off)
                                 do (when (and (> pos chunk-start)
                                               (gethash (cons bank pos) user-syms))
                                      ;; Split data chunk at named user symbols so data tables get clean labels
                                      (return))
                                    (incf pos))
                           (let* ((sec-lbl (assign-label-at
                                            bank chunk-start
                                            :force-name (or (gethash (cons bank chunk-start) user-syms)
                                                            (if (zerop bank)
                                                                (format nil "Data_~4,'0X" chunk-start)
                                                                (format nil "Data_B~2,'0X_~4,'0X" bank chunk-start))))))
                             (setf (aref bank-has-chunk bank) t)
                             (push (make-%lifted-chunk
                                    :kind :data
                                    :bank bank
                                    :cpu-addr chunk-start
                                    :file-off chunk-foff
                                    :length (- pos chunk-start)
                                    :sec-name sec-lbl)
                                   chunks)))))))))
      ;; Bank 0: split around reserved cartridge header $0104..$014F
      (let ((b0-end (min #x4000 rom-len)))
        ;; Range 1: $0000..$0100 (vectors)
        (when (> b0-end 0)
          (dolist (sp (%split-active-spans rom flags 0 0 (min #x0100 b0-end)))
            (scan-span 0 0 (car sp) (cdr sp))))
        ;; Range 2: $0100..$0104 (entry stub — always emitted so user-entry-p is true)
        (when (>= b0-end #x0104)
          (dolist (sp (%split-active-spans rom flags 0 #x0100 #x0104 :force-full t))
            (scan-span 0 0 (car sp) (cdr sp))))
        ;; Range 3: $0150..$4000 (main ROM0)
        (when (> b0-end #x0150)
          (dolist (sp (%split-active-spans rom flags 0 #x0150 b0-end))
            (scan-span 0 0 (car sp) (cdr sp)))))
      ;; ROMX banks 1 .. (num-banks - 1)
      (loop for b from 1 below num-banks
            for fbase = (* b bank-size)
            for blen = (min bank-size (- rom-len fbase))
            when (plusp blen)
              do (dolist (sp (%split-active-spans rom flags fbase #x4000 (+ #x4000 blen)))
                   (scan-span b fbase (car sp) (cdr sp))))
      ;; Preserve exact ROM bank count if > 2 banks and last bank was pure #xFF
      (when (and (> num-banks 2)
                 (not (aref bank-has-chunk (1- num-banks))))
        (let* ((last-b (1- num-banks))
               (fbase (* last-b bank-size))
               (sec-lbl (%alloc-unique-ident (format nil "Bank_~2,'0X_Pad" last-b) used-names)))
          (push (make-%lifted-chunk
                 :kind :data
                 :bank last-b
                 :cpu-addr #x4000
                 :file-off fbase
                 :length 1
                 :sec-name sec-lbl)
                chunks)))
      (values (nreverse chunks) label-coords))))

(defun %format-flag-note (flag-byte)
  (let ((tags nil))
    (when (logtest flag-byte +cdl-flag-entry+)       (push "ENTRY" tags))
    (when (logtest flag-byte +cdl-flag-target+)      (push "TARGET" tags))
    (when (logtest flag-byte +cdl-flag-bank-switch+) (push "BANK_SWITCH" tags))
    (when tags
      (format nil " [~{~A~^,~}]" (nreverse tags)))))

(defun lift-rom-to-chroma (rom-octets cdl-flags &key program-name symbol-table)
  "Deterministically lift ROM-OCTETS using CDL-FLAGS into a valid, self-contained
CHROMA Layer 1 Lisp `defchroma-program` source string.

CODE runs are lifted to exact CHROMA SM83 S-expressions; DATA/unknown runs are
emitted as compact `(db ...)` blocks at exact fixed bank/address placements around
the cartridge header `$0104..$014F`, so re-assembling with CHROMA reproduces the
original ROM bytes bit-for-bit identically."
  (let* ((rom (%read-rom-octets-arg rom-octets))
         (rom-len (length rom))
         (flags (let ((vec (make-array rom-len :element-type '(unsigned-byte 8) :initial-element 0)))
                  (when cdl-flags
                    (let* ((src (%ensure-simple-u8-vector cdl-flags))
                           (n (min rom-len (length src))))
                      (replace vec src :end1 n :end2 n)))
                  vec)))
    (multiple-value-bind (title cgb-mode mbc ram-size)
        (%parse-rom-header-meta rom)
      (let* ((prog-ident (%sanitize-chroma-ident
                          (or program-name
                              (if (plusp (length title))
                                  (format nil "lifted-~A" (string-downcase title))
                                  "lifted-rom"))
                          :default "lifted-rom"
                          :for-label nil))
             (stats (gbc-cdl-stats flags)))
        (multiple-value-bind (chunks label-coords)
            (%plan-lifted-chunks rom flags symbol-table)
          (with-output-to-string (out)
            (format out ";;;; Lifted by Generix GBC Studio Stage-1 Deterministic CDL Lifter~%")
            (format out ";;;; ROM: ~S (~D bytes, ~D banks) | CDL: ~D code, ~D data, ~D unknown (~,1F% covered)~%~%"
                    title rom-len (max 1 (ceiling rom-len #x4000))
                    (getf stats :code-bytes)
                    (getf stats :data-bytes)
                    (getf stats :unknown-bytes)
                    (getf stats :coverage-pct))
            (format out "(in-package #:generix.chroma)~%~%")
            (format out "(defchroma-program ~A~%" prog-ident)
            (format out "    (:title ~S :cgb-mode ~S :mbc ~S :ram-size ~D)~%"
                    title cgb-mode mbc ram-size)
            (dolist (ch chunks)
              (let* ((bank (%lc-bank ch))
                     (addr (%lc-cpu-addr ch))
                     (sec-name (%lc-sec-name ch))
                     (bank-spec (if (zerop bank) ":rom0" (format nil "~D" bank))))
                (ecase (%lc-kind ch)
                  (:code
                   (format out "~%  (defproc ~A (:bank ~A :fixed-address #x~4,'0X)~%"
                           sec-name bank-spec addr)
                   (dolist (ins (%lc-insns ch))
                     (destructuring-bind (foff caddr ilen) ins
                       (declare (ignore ilen))
                       ;; Emit interior labels (section start already emits sec-name)
                       (when (/= caddr addr)
                         (let ((lbl (gethash (cons bank caddr) label-coords)))
                           (when lbl
                             (format out "    (label ~A)~%" lbl))))
                       (let ((form (%format-sm83-chroma-form rom foff caddr bank label-coords))
                             (note (%format-flag-note (aref flags foff))))
                         (if note
                             (format out "    ~A ; $~4,'0X~A~%" form caddr note)
                             (format out "    ~A~%" form)))))
                   (format out "  )~%"))
                  (:data
                   (let ((fstart (%lc-file-off ch))
                         (len (%lc-length ch)))
                     (format out "~%  (defdata ~A (:bank ~A :fixed-address #x~4,'0X)~%"
                             sec-name bank-spec addr)
                     (loop for off from 0 below len by 16
                           for row-end = (min len (+ off 16))
                           do (format out "    (db")
                              (loop for k from off below row-end
                                    do (format out " #x~2,'0X" (aref rom (+ fstart k))))
                              (format out ")~%"))
                     (format out "  )~%"))))))
            (format out ")~%")))))))

(defun write-lifted-chroma-file (path rom-octets cdl-flags &key program-name symbol-table)
  "Lift ROM-OCTETS with CDL-FLAGS via LIFT-ROM-TO-CHROMA and write the UTF-8 Lisp
source file to PATH. Returns (VALUES pathname source-string)."
  (let* ((p (pathname path))
         (src (lift-rom-to-chroma rom-octets cdl-flags
                                  :program-name program-name
                                  :symbol-table symbol-table)))
    (ensure-directories-exist p)
    (with-open-file (out p :direction :output
                           :if-exists :supersede
                           :external-format :utf-8)
      (write-string src out))
    (values p src)))

;;; ---------------------------------------------------------------------------
;;; 4. Lockstep Differential Verifier (GBC-LOCKSTEP-DIFF)
;;; ---------------------------------------------------------------------------

(defun %fnv1a-32-u8 (octets)
  "Compute deterministic 32-bit FNV-1a hash of an (unsigned-byte 8) vector."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((h #x811C9DC5))
    (declare (type (unsigned-byte 32) h))
    (loop for i from 0 below (length octets)
          do (setf h (logand (* (logxor h (aref octets i)) #x01000193) #xFFFFFFFF)))
    h))

(defun %normalize-button-mask (spec)
  "Convert an integer bitmask or list/vector of button keywords/strings to 8-bit GBC joypad mask."
  (cond
    ((null spec) 0)
    ((integerp spec) (logand spec #xFF))
    ((or (listp spec) (vectorp spec))
     (let ((mask 0))
       (map nil (lambda (b)
                  (let ((name (string-downcase (if (symbolp b) (symbol-name b) (princ-to-string b)))))
                    (setf mask
                          (logior mask
                                  (cond
                                    ((string= name "right")  +gbc-key-right+)
                                    ((string= name "left")   +gbc-key-left+)
                                    ((string= name "up")     +gbc-key-up+)
                                    ((string= name "down")   +gbc-key-down+)
                                    ((string= name "a")      +gbc-key-a+)
                                    ((string= name "b")      +gbc-key-b+)
                                    ((string= name "select") +gbc-key-select+)
                                    ((string= name "start")  +gbc-key-start+)
                                    (t 0))))))
            spec)
       mask))
    (t 0)))

(defun %build-input-schedule-table (input-schedule)
  "Normalize INPUT-SCHEDULE into a hash-table mapping frame-index -> 8-bit joypad mask.
Accepts entries shaped as (frame . mask-or-buttons), (frame mask-or-buttons),
(:frame N :buttons ...), or hash-tables with \"frame\" and \"buttons\"."
  (let ((ht (make-hash-table :test #'eql)))
    (when input-schedule
      (map nil
           (lambda (entry)
             (cond
               ((hash-table-p entry)
                (let ((f (gethash "frame" entry))
                      (b (gethash "buttons" entry)))
                  (when (integerp f)
                    (setf (gethash f ht) (%normalize-button-mask b)))))
               ((and (consp entry) (keywordp (car entry)))
                (let ((f (getf entry :frame))
                      (b (or (getf entry :buttons) (getf entry :mask) 0)))
                  (when (integerp f)
                    (setf (gethash f ht) (%normalize-button-mask b)))))
               ((and (consp entry) (integerp (car entry)))
                (let* ((f (car entry))
                       (tail (cdr entry))
                       (spec (if (and (consp tail) (null (cdr tail))
                                      (or (integerp (car tail)) (listp (car tail)) (vectorp (car tail))))
                                 (car tail)
                                 tail)))
                  (setf (gethash f ht) (%normalize-button-mask spec))))))
           input-schedule))
    ht))

(defun %compare-cpu-states (ca cb)
  "Return a list of differing CPU register/PPU fields between CA and CB."
  (let ((diffs nil))
    (flet ((chk (kw va vb)
             (unless (= va vb)
               (push (list :field kw :a va :b vb) diffs))))
      (chk :af        (cpu-af ca)        (cpu-af cb))
      (chk :bc        (cpu-bc ca)        (cpu-bc cb))
      (chk :de        (cpu-de ca)        (cpu-de cb))
      (chk :hl        (cpu-hl ca)        (cpu-hl cb))
      (chk :sp        (cpu-sp ca)        (cpu-sp cb))
      (chk :pc        (cpu-pc ca)        (cpu-pc cb))
      (chk :rom-bank  (cpu-rom-bank ca)  (cpu-rom-bank cb))
      (chk :wram-bank (cpu-wram-bank ca) (cpu-wram-bank cb))
      (chk :vram-bank (cpu-vram-bank ca) (cpu-vram-bank cb))
      (chk :lcdc      (cpu-lcdc ca)      (cpu-lcdc cb))
      (chk :stat      (cpu-stat ca)      (cpu-stat cb))
      (chk :scx       (cpu-scx ca)       (cpu-scx cb))
      (chk :scy       (cpu-scy ca)       (cpu-scy cb))
      (chk :ly        (cpu-ly ca)        (cpu-ly cb))
      (chk :if        (cpu-if ca)        (cpu-if cb))
      (chk :ie        (cpu-ie ca)        (cpu-ie cb)))
    (nreverse diffs)))

(defun %count-rom-byte-diffs (rom-a rom-b)
  (let* ((la (length rom-a))
         (lb (length rom-b))
         (common (min la lb))
         (diffs (abs (- la lb))))
    (loop for i from 0 below common
          when (/= (aref rom-a i) (aref rom-b i))
            do (incf diffs))
    diffs))

(defun gbc-lockstep-diff (rom-a-octets rom-b-octets
                          &key (frames 60) input-schedule
                               (model :cgb-e) (backend :auto)
                               (max-wram-diffs 32))
  "Boot ROM-A-OCTETS and ROM-B-OCTETS (byte vectors or file paths) on two fresh
machines, step FRAMES frames in lockstep applying INPUT-SCHEDULE, and compare
framebuffer FNV-1a hashes, CPU registers, and WRAM contents.

Returns a plist:
  (:equal-p BOOL :backend :sameboy|:mock :frames-run N :first-diff-frame NIL|K
   :framebuffer-equal-p BOOL :framebuffer-hash-a U32 :framebuffer-hash-b U32
   :cpu-diffs ((:field KW :a VA :b VB) ...)
   :wram-diff-count N :wram-diffs ((:offset OFF :a BA :b BB) ...)
   :rom-diff-count N)."
  (let* ((rom-a (%read-rom-octets-arg rom-a-octets))
         (rom-b (%read-rom-octets-arg rom-b-octets))
         (nframes (max 0 frames))
         (sched (%build-input-schedule-table input-schedule))
         (rom-diffs (%count-rom-byte-diffs rom-a rom-b))
         (ma nil)
         (mb nil))
    (unwind-protect
         (progn
           (let ((det-seed #x5A17C0DE12345678))
             (when (sameboy-available-p)
               (ignore-errors (%gx-gbc-seed-random det-seed)))
             (setf ma (make-gbc-machine :model model :backend backend))
             (when (typep ma 'sameboy-machine)
               (ignore-errors (%gx-gbc-seed-random det-seed)))
             (gbc-load-rom-octets ma rom-a)
             (when (sameboy-available-p)
               (ignore-errors (%gx-gbc-seed-random det-seed)))
             (setf mb (make-gbc-machine :model model :backend backend))
             (when (typep mb 'sameboy-machine)
               (ignore-errors (%gx-gbc-seed-random det-seed)))
             (gbc-load-rom-octets mb rom-b))
           (let ((first-diff-frame nil)
                 (fb-hash-a 0)
                 (fb-hash-b 0)
                 (cpu-diffs nil))
             (dotimes (f nframes)
               (multiple-value-bind (mask present-p) (gethash f sched)
                 (when present-p
                   (setf (gbc-key-mask ma) mask
                         (gbc-key-mask mb) mask)))
               (gbc-step-frame ma)
               (gbc-step-frame mb)
               (setf fb-hash-a (%fnv1a-32-u8 (gbc-framebuffer-octets ma))
                     fb-hash-b (%fnv1a-32-u8 (gbc-framebuffer-octets mb))
                     cpu-diffs (%compare-cpu-states (gbc-snapshot-cpu ma)
                                                    (gbc-snapshot-cpu mb)))
               (when (and (null first-diff-frame)
                          (or (/= fb-hash-a fb-hash-b)
                              (not (null cpu-diffs))))
                 (setf first-diff-frame f)))
             (when (zerop nframes)
               (setf fb-hash-a (%fnv1a-32-u8 (gbc-framebuffer-octets ma))
                     fb-hash-b (%fnv1a-32-u8 (gbc-framebuffer-octets mb))
                     cpu-diffs (%compare-cpu-states (gbc-snapshot-cpu ma)
                                                    (gbc-snapshot-cpu mb))))
             ;; Compare WRAM across both machines
             (let* ((wram-sz (min (gbc-region-size ma :wram)
                                  (gbc-region-size mb :wram)))
                    (wram-a (gbc-read-region ma :wram 0 wram-sz))
                    (wram-b (gbc-read-region mb :wram 0 wram-sz))
                    (wram-diff-count 0)
                    (wram-diffs nil))
               (loop for i from 0 below (min (length wram-a) (length wram-b))
                     for ba = (aref wram-a i)
                     for bb = (aref wram-b i)
                     when (/= ba bb)
                       do (incf wram-diff-count)
                          (when (< (length wram-diffs) max-wram-diffs)
                            (push (list :offset i :a ba :b bb) wram-diffs)))
               (setf wram-diffs (nreverse wram-diffs))
               (let ((fb-eq (= fb-hash-a fb-hash-b)))
                 (list :equal-p (and fb-eq
                                     (null cpu-diffs)
                                     (zerop wram-diff-count)
                                     (null first-diff-frame))
                       :backend (if (typep ma 'sameboy-machine) :sameboy :mock)
                       :frames-run nframes
                       :first-diff-frame first-diff-frame
                       :framebuffer-equal-p fb-eq
                       :framebuffer-hash-a fb-hash-a
                       :framebuffer-hash-b fb-hash-b
                       :cpu-diffs cpu-diffs
                       :wram-diff-count wram-diff-count
                       :wram-diffs wram-diffs
                       :rom-diff-count rom-diffs)))))
      (when ma (ignore-errors (gbc-close ma)))
      (when mb (ignore-errors (gbc-close mb))))))

;;; ---------------------------------------------------------------------------
;;; 5. MCP Tools: gbc_cdl_export_chroma & gbc_lockstep_diff
;;; ---------------------------------------------------------------------------

(defun %cdl-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %cdl-jarr (&rest elems)
  (coerce elems 'vector))

(defun %cdl-jbool (v)
  (if v t :false))

(defun %cdl-schema-obj (properties &key required)
  (let ((ht (%cdl-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %cdl-get-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if found-p v default))
      default))

(defun %cdl-parse-model-kw (raw fallback)
  (if (and (stringp raw) (plusp (length raw)))
      (let ((s (string-downcase raw)))
        (cond
          ((string= s "cgb-e") :cgb-e)
          ((string= s "cgb-c") :cgb-c)
          ((string= s "dmg-b") :dmg-b)
          ((string= s "mgb")   :mgb)
          ((string= s "agb-a") :agb-a)
          (t fallback)))
      fallback))

(defun %tool-gbc-cdl-export-chroma (m args)
  (let* ((output-path (%cdl-get-arg args "output_path" nil))
         (program-name (%cdl-get-arg args "program_name" nil))
         (include-raw (%cdl-get-arg args "include_source" t))
         (include-source (not (or (null include-raw) (eq include-raw :false))))
         (rom-sz (gbc-region-size m :rom))
         (rom (if (plusp rom-sz)
                  (gbc-read-region m :rom 0 rom-sz)
                  (error "No ROM loaded on active GBC machine.")))
         (raw-flags (gbc-cdl-snapshot m))
         (flags (if (plusp (length raw-flags))
                    raw-flags
                    (make-array (length rom) :element-type '(unsigned-byte 8) :initial-element 0)))
         (stats (gbc-cdl-stats flags))
         (src (if (and (stringp output-path) (plusp (length output-path)))
                  (multiple-value-bind (p text)
                      (write-lifted-chroma-file output-path rom flags
                                                :program-name program-name
                                                :symbol-table (gbc-symbol-table m))
                    (setf output-path (namestring p))
                    text)
                  (lift-rom-to-chroma rom flags
                                      :program-name program-name
                                      :symbol-table (gbc-symbol-table m))))
         (res (%cdl-jobj "program_name" (or program-name (gbc-rom-title m) "lifted-rom")
                         "output_path" output-path
                         "cdl_active" (%cdl-jbool (gbc-cdl-active-p m))
                         "rom_bytes" (getf stats :rom-bytes)
                         "code_bytes" (getf stats :code-bytes)
                         "data_bytes" (getf stats :data-bytes)
                         "unknown_bytes" (getf stats :unknown-bytes)
                         "coverage_pct" (getf stats :coverage-pct)
                         "source_length" (length src))))
    (when include-source
      (setf (gethash "source" res) src))
    res))

(defun %tool-gbc-lockstep-diff (m args)
  (let ((rom-a (%cdl-get-arg args "rom_a_path" nil))
        (rom-b (%cdl-get-arg args "rom_b_path" nil))
        (frames (%cdl-get-arg args "frames" 60))
        (schedule (%cdl-get-arg args "input_schedule" nil))
        (model (%cdl-parse-model-kw (%cdl-get-arg args "model" nil) (gbc-model m))))
    (unless (and (stringp rom-a) (plusp (length rom-a)))
      (error "gbc_lockstep_diff requires a non-empty string 'rom_a_path'."))
    (unless (and (stringp rom-b) (plusp (length rom-b)))
      (error "gbc_lockstep_diff requires a non-empty string 'rom_b_path'."))
    (unless (and (integerp frames) (<= 1 frames 3600))
      (error "gbc_lockstep_diff 'frames' must be an integer in 1..3600."))
    (let* ((diff (gbc-lockstep-diff rom-a rom-b
                                    :frames frames
                                    :input-schedule schedule
                                    :model model))
           (cpu-diffs-arr
             (coerce (mapcar (lambda (d)
                               (%cdl-jobj "field" (string-downcase (symbol-name (getf d :field)))
                                          "a" (getf d :a)
                                          "b" (getf d :b)))
                             (getf diff :cpu-diffs))
                     'vector))
           (wram-diffs-arr
             (coerce (mapcar (lambda (d)
                               (%cdl-jobj "offset" (getf d :offset)
                                          "offset_hex" (format nil "$~4,'0X" (getf d :offset))
                                          "a" (getf d :a)
                                          "b" (getf d :b)))
                             (getf diff :wram-diffs))
                     'vector)))
      (%cdl-jobj "equal" (%cdl-jbool (getf diff :equal-p))
                 "backend" (string-downcase (symbol-name (getf diff :backend)))
                 "frames_run" (getf diff :frames-run)
                 "first_diff_frame" (getf diff :first-diff-frame)
                 "framebuffer_equal" (%cdl-jbool (getf diff :framebuffer-equal-p))
                 "framebuffer_hash_a" (format nil "$~8,'0X" (getf diff :framebuffer-hash-a))
                 "framebuffer_hash_b" (format nil "$~8,'0X" (getf diff :framebuffer-hash-b))
                 "cpu_diffs" cpu-diffs-arr
                 "wram_diff_count" (getf diff :wram-diff-count)
                 "wram_diffs" wram-diffs-arr
                 "rom_diff_count" (getf diff :rom-diff-count)))))

(defun register-gbc-cdl-mcp-tools ()
  "Register the Wave 3 CDL & lockstep diff MCP tools (`gbc_cdl_export_chroma`, `gbc_lockstep_diff`)."
  (when (fboundp 'register-gbc-mcp-tool)
    (funcall 'register-gbc-mcp-tool
             "gbc_cdl_export_chroma"
             "Lift the active ROM using collected Code/Data Logger (CDL) flags into a deterministic, bit-for-bit re-assemblable CHROMA Layer 1 Lisp program."
             (%cdl-schema-obj
              (%cdl-jobj "output_path" (%cdl-jobj "type" "string"
                                                  "description" "Optional output path to write the lifted CHROMA .lisp file.")
                         "program_name" (%cdl-jobj "type" "string"
                                                   "description" "Optional CHROMA defchroma-program Lisp symbol name.")
                         "include_source" (%cdl-jobj "type" "boolean" "default" t
                                                     "description" "Whether to include the lifted Lisp source text in the response.")))
             #'%tool-gbc-cdl-export-chroma)
    (funcall 'register-gbc-mcp-tool
             "gbc_lockstep_diff"
             "Boot two .gb/.gbc ROMs in lockstep across identical frames and joypad inputs, comparing framebuffer FNV-1a hashes, CPU registers, and WRAM diffs."
             (%cdl-schema-obj
              (%cdl-jobj "rom_a_path" (%cdl-jobj "type" "string"
                                                 "description" "Path to the first .gb/.gbc ROM.")
                         "rom_b_path" (%cdl-jobj "type" "string"
                                                 "description" "Path to the second .gb/.gbc ROM.")
                         "frames" (%cdl-jobj "type" "integer" "minimum" 1 "maximum" 3600 "default" 60
                                             "description" "Number of frames to execute in lockstep.")
                         "input_schedule" (%cdl-jobj "type" "array"
                                                     "description" "Optional list of {frame, buttons} input events.")
                         "model" (%cdl-jobj "type" "string"
                                            "enum" (%cdl-jarr "cgb-e" "cgb-c" "dmg-b" "mgb" "agb-a")
                                            "description" "Optional Game Boy hardware model."))
              :required '("rom_a_path" "rom_b_path"))
             #'%tool-gbc-lockstep-diff))
  '("gbc_cdl_export_chroma" "gbc_lockstep_diff"))

(defun unregister-gbc-cdl-mcp-tools ()
  "Unregister the Wave 3 CDL & lockstep diff MCP tools."
  (when (fboundp 'unregister-gbc-mcp-tool)
    (funcall 'unregister-gbc-mcp-tool "gbc_cdl_export_chroma")
    (funcall 'unregister-gbc-mcp-tool "gbc_lockstep_diff"))
  t)

(when (fboundp 'register-gbc-mcp-tool)
  (register-gbc-cdl-mcp-tools))
