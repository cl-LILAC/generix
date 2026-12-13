;;;; RGBDS `.asm` Source Exporter for CHROMA Programs.
;;;;
;;;; Emits clean, human-readable RGBDS assembly from a CHROMA-PROGRAM (linked or
;;;; unlinked), complete with SECTION headers (`ROM0[$XXXX]`, `ROMX, BANK[N]`,
;;;; `WRAM0`, `WRAMX`, `HRAM`, `VRAM`, `SRAM`), labels, instructions, `db`/`dw`/`ds`
;;;; directives, alignment directives, and bank-usage comments.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; Expression & Directive Formatting Helpers
;;; ---------------------------------------------------------------------------

(defun %power-of-two-log2 (n)
  "If positive integer N is a power of two > 1, return log2(N); else NIL."
  (when (and (integerp n) (> n 1) (zerop (logand n (1- n))))
    (1- (integer-length n))))

(defun %format-rgbds-expr (expr)
  "Render a CHROMA constant/symbol expression into RGBDS assembly expression syntax."
  (cond
    ((integerp expr)
     (cond
       ((< expr 0) (format nil "-$~X" (- expr)))
       ((<= expr #xFF) (format nil "$~2,'0X" expr))
       ((<= expr #xFFFF) (format nil "$~4,'0X" expr))
       (t (format nil "$~X" expr))))
    ((eq expr :@) "@")
    ((or (stringp expr) (and (symbolp expr) (not (keywordp expr))))
     (normalize-symbol-name expr))
    ((consp expr)
     (let ((op (car expr))
           (args (cdr expr)))
       (case op
         ((+ cl:+)
          (format nil "(~{~A~^ + ~})" (mapcar #'%format-rgbds-expr args)))
         ((- cl:-)
          (if (= (length args) 1)
              (format nil "(-~A)" (%format-rgbds-expr (first args)))
              (format nil "(~{~A~^ - ~})" (mapcar #'%format-rgbds-expr args))))
         ((* cl:*)
          (format nil "(~{~A~^ * ~})" (mapcar #'%format-rgbds-expr args)))
         ((/ cl:/ truncate)
          (format nil "(~A / ~A)"
                  (%format-rgbds-expr (first args))
                  (%format-rgbds-expr (second args))))
         ((mod cl:mod)
          (format nil "(~A % ~A)"
                  (%format-rgbds-expr (first args))
                  (%format-rgbds-expr (second args))))
         ((logand cl:logand &)
          (format nil "(~{~A~^ & ~})" (mapcar #'%format-rgbds-expr args)))
         ((logior cl:logior \|)
          (format nil "(~{~A~^ | ~})" (mapcar #'%format-rgbds-expr args)))
         ((logxor cl:logxor ^)
          (format nil "(~{~A~^ ^ ~})" (mapcar #'%format-rgbds-expr args)))
         ((ash cl:ash <<)
          (format nil "(~A << ~A)"
                  (%format-rgbds-expr (first args))
                  (%format-rgbds-expr (second args))))
         ((>>)
          (format nil "(~A >> ~A)"
                  (%format-rgbds-expr (first args))
                  (%format-rgbds-expr (second args))))
         ((low :low)
          (format nil "LOW(~A)" (%format-rgbds-expr (first args))))
         ((high :high)
          (format nil "HIGH(~A)" (%format-rgbds-expr (first args))))
         ((bank :bank)
          (format nil "BANK(~A)" (%format-rgbds-expr (first args))))
         (otherwise
          (cond
            ((and (symbolp op) (string-equal (symbol-name op) "LOW"))
             (format nil "LOW(~A)" (%format-rgbds-expr (first args))))
            ((and (symbolp op) (string-equal (symbol-name op) "HIGH"))
             (format nil "HIGH(~A)" (%format-rgbds-expr (first args))))
            ((and (symbolp op) (string-equal (symbol-name op) "BANK"))
             (format nil "BANK(~A)" (%format-rgbds-expr (first args))))
            (t (format nil "~A" expr)))))))
    (t
     (format nil "~A" expr))))

(defun %format-rgbds-section-header (section)
  "Format the RGBDS `SECTION \"Name\", ...` directive for SECTION."
  (let* ((name (section-name section))
         (kind (section-kind section))
         (fixed (section-fixed-address section))
         (resolved-addr (section-resolved-address section))
         (resolved-bank (section-resolved-bank section))
         (decl-bank (section-bank section))
         (bank (cond
                 ((and (member kind '(:romx :wramx :vram1 :sram))
                       (plusp resolved-bank))
                  resolved-bank)
                 ((integerp decl-bank) decl-bank)
                 ((eq kind :vram1) 1)
                 ((member kind '(:romx :wramx)) 1)
                 (t 0)))
         (align-log2 (%power-of-two-log2 (section-align section)))
         (align-suffix (if (and align-log2 (null fixed))
                           (format nil ", ALIGN[~D]" align-log2)
                           "")))
    (ecase kind
      (:rom0
       (let ((addr (or fixed (when (plusp resolved-addr) resolved-addr))))
         (if addr
             (format nil "SECTION ~S, ROM0[$~4,'0X]" name addr)
             (format nil "SECTION ~S, ROM0~A" name align-suffix))))
      (:romx
       (if fixed
           (format nil "SECTION ~S, ROMX[$~4,'0X], BANK[~D]" name fixed bank)
           (format nil "SECTION ~S, ROMX, BANK[~D]~A" name bank align-suffix)))
      (:wram0
       (if fixed
           (format nil "SECTION ~S, WRAM0[$~4,'0X]" name fixed)
           (format nil "SECTION ~S, WRAM0~A" name align-suffix)))
      (:wramx
       (if fixed
           (format nil "SECTION ~S, WRAMX[$~4,'0X], BANK[~D]" name fixed bank)
           (format nil "SECTION ~S, WRAMX, BANK[~D]~A" name bank align-suffix)))
      (:hram
       (if fixed
           (format nil "SECTION ~S, HRAM[$~4,'0X]" name fixed)
           (format nil "SECTION ~S, HRAM~A" name align-suffix)))
      (:vram0
       (if fixed
           (format nil "SECTION ~S, VRAM[$~4,'0X], BANK[0]" name fixed)
           (format nil "SECTION ~S, VRAM, BANK[0]~A" name align-suffix)))
      (:vram1
       (if fixed
           (format nil "SECTION ~S, VRAM[$~4,'0X], BANK[1]" name fixed)
           (format nil "SECTION ~S, VRAM, BANK[1]~A" name align-suffix)))
      (:sram
       (if fixed
           (format nil "SECTION ~S, SRAM[$~4,'0X], BANK[~D]" name fixed bank)
           (format nil "SECTION ~S, SRAM, BANK[~D]~A" name bank align-suffix))))))

(defun %emit-rgbds-bytes (stream data)
  "Write BYTE sequence DATA as RGBDS `db $XX, ...` lines (16 bytes per line)."
  (let ((len (length data)))
    (loop for start from 0 below len by 16
          for end = (min len (+ start 16))
          do (write-string "    db " stream)
             (loop for i from start below end
                   do (when (> i start) (write-string ", " stream))
                      (format stream "$~2,'0X" (logand (aref data i) #xFF)))
             (terpri stream))))

(defun %emit-rgbds-section-items (stream section)
  (let ((ram-p (member (section-kind section) '(:wram0 :wramx :hram :vram0 :vram1 :sram))))
    (loop for item across (section-items section)
          do (etypecase item
               (chroma-label
                (let* ((raw (label-name item))
                       (local-p (or (label-local-p item)
                                    (and (plusp (length raw)) (char= (char raw 0) #\.))))
                       (display (if (and local-p
                                         (or (zerop (length raw))
                                             (not (char= (char raw 0) #\.))))
                                    (concatenate 'string "." raw)
                                    raw)))
                  (format stream "~A:~%" display)))
               (chroma-insn
                (let ((asm (insn-asm-text item)))
                  (if (and asm (plusp (length asm)))
                      (format stream "    ~A~%" asm)
                      (let ((raw (insn-bytes item))
                            (sz (insn-size item)))
                        (write-string "    db " stream)
                        (loop for i from 0 below sz
                              do (when (plusp i) (write-string ", " stream))
                                 (format stream "$~2,'0X"
                                         (if (< i (length raw))
                                             (logand (aref raw i) #xFF)
                                             0)))
                        (when (insn-op item)
                          (format stream " ; ~A" (insn-op item)))
                        (terpri stream)))))
               (chroma-bytes
                (%emit-rgbds-bytes stream (bytes-data item)))
               (chroma-word
                (format stream "    dw ~A~%" (%format-rgbds-expr (word-expr item))))
               (chroma-space
                (let ((cnt (max 0 (space-count item)))
                      (fill (logand (space-fill item) #xFF)))
                  (if (or ram-p (zerop fill))
                      (format stream "    ds ~D~%" cnt)
                      (format stream "    ds ~D, $~2,'0X~%" cnt fill))))
               (chroma-align
                (let ((log2 (%power-of-two-log2 (align-boundary item))))
                  (if log2
                      (format stream "    ALIGN ~D~%" log2)
                      (format stream "    ; align ~D~%" (align-boundary item)))))))))

;;; ---------------------------------------------------------------------------
;;; Public Export API
;;; ---------------------------------------------------------------------------

(defun export-program-to-rgbds (program)
  "Render PROGRAM into clean, readable RGBDS `.asm` assembly source text."
  (with-output-to-string (out)
    (format out "; =============================================================================~%")
    (format out "; Generated by CHROMA (Generix GBC Studio)~%")
    (format out "; Program: ~A | Title: ~A | Mode: ~A | MBC: ~A~%"
            (program-name program)
            (program-title program)
            (program-cgb-mode program)
            (program-mbc program))
    (when (program-rom-octets program)
      (format out "; ROM Size: ~D bytes (~D banks)~%"
              (length (program-rom-octets program))
              (truncate (length (program-rom-octets program)) +rom-bank-size+)))
    (when (program-bank-usage program)
      (format out ";~%; Bank Usage Summary:~%")
      (dolist (entry (program-bank-usage program))
        (format out ";   Bank ~2,'0D: ~5D / ~D bytes used (~5D free)~@[ [~{~A~^, ~}]~]~%"
                (getf entry :bank)
                (getf entry :used)
                (getf entry :capacity)
                (getf entry :free)
                (getf entry :sections))))
    (format out "; =============================================================================~%~%")
    (dolist (sec (program-sections program))
      (let ((resolved-addr (section-resolved-address sec))
            (resolved-bank (section-resolved-bank sec))
            (len (section-byte-length sec)))
        (format out "; --- Section ~A (~A, bank ~D~@[, $~4,'0X~]~@[, ~D bytes~]) ---~%"
                (section-name sec)
                (section-kind sec)
                resolved-bank
                (when (or (plusp resolved-addr) (section-fixed-address sec))
                  (or (section-fixed-address sec) resolved-addr))
                (when (plusp len) len))
        (format out "~A~%" (%format-rgbds-section-header sec))
        (%emit-rgbds-section-items out sec)
        (terpri out)))))

(defun write-rgbds-file (program path)
  "Write RGBDS `.asm` source for PROGRAM to PATH. Returns PATH."
  (let ((p (pathname path)))
    (ensure-directories-exist p)
    (with-open-file (out p :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (export-program-to-rgbds program) out))
    p))
