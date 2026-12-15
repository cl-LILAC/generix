;;;; CHROMA Wave 6 Track 3: Live SM83/Hex ROM Patcher, Revertible Patch Ledger,
;;;; Standard IPS Codec, and Motif `PATCH` Workbench (`ui-chroma-rom-patcher`).
;;;;
;;;; Provides:
;;;;   1. `chroma-assemble-patch-spec` — assembles either hex byte strings
;;;;      ("00 00 3E 63", "$AF,$EA,$00,$C0") OR CHROMA SM83 Lisp instruction
;;;;      strings/lists ("(nop) (ld :a 99) (ret)", '((nop) (ld :a #x63) (ret)))
;;;;      using CHROMA's real SM83 assembler into a `(simple-array (unsigned-byte 8) (*))`.
;;;;   2. `chroma-patch-ledger` / `make-chroma-patch-ledger` / `patch-ledger-entries`
;;;;      + `chroma-apply-rom-patch` / `chroma-toggle-rom-patch` / `chroma-revert-all-patches`
;;;;      for live, revertible `:rom` and `:bus` memory patching on Mock & SameBoy.
;;;;   3. Standard IPS codec: `encode-ips-patch` (with RLE compression for long runs
;;;;      and `#x454F46` "EOF" offset guard), `decode-ips-patch` (normal + RLE),
;;;;      and `write-ips-patch-file`.
;;;;   4. `export-patch-ledger-chroma` — generates clean, readable CHROMA Lisp code
;;;;      replaying every enabled patch in a ledger.
;;;;   5. `ui-chroma-rom-patcher` — Motif quick-hack workbench (NOP 1B, NOP 3B, RET,
;;;;      LD A,$63, REVERT ALL, EXPORT IPS, SEND->CODE, clickable live patch ledger
;;;;      rows) with strictly 0 B idle allocation.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Patch Spec Assembler (Hex Byte Strings & CHROMA SM83 Lisp Forms)
;;; ---------------------------------------------------------------------------

(defun %rp-coerce-u8-vector (seq)
  "Convert a sequence of byte integers 0..255 into a fresh simple (unsigned-byte 8) vector."
  (let* ((n (length seq))
         (out (make-array n :element-type '(unsigned-byte 8))))
    (etypecase seq
      (list
       (loop for b in seq
             for i from 0
             do (unless (and (integerp b) (<= 0 b 255))
                  (error 'chroma-assembly-error
                         :format-control "Patch byte ~S out of 0..255 range."
                         :format-arguments (list b)))
                (setf (aref out i) b)))
      (vector
       (dotimes (i n)
         (let ((b (aref seq i)))
           (unless (and (integerp b) (<= 0 b 255))
             (error 'chroma-assembly-error
                    :format-control "Patch byte ~S out of 0..255 range."
                    :format-arguments (list b)))
           (setf (aref out i) b)))))
    out))

(defun %rp-hex-char-p (ch)
  (not (null (digit-char-p ch 16))))

(defun %rp-whitespace-or-sep-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return)
      (char= ch #\,) (char= ch #\;) (char= ch #\:)))

(defun %rp-split-hex-tokens (str)
  "Split STR on whitespace, commas, semicolons, and colons into non-empty token strings."
  (let ((tokens nil)
        (start nil)
        (len (length str)))
    (dotimes (i len)
      (let ((ch (char str i)))
        (if (%rp-whitespace-or-sep-p ch)
            (when start
              (push (subseq str start i) tokens)
              (setf start nil))
            (unless start
              (setf start i)))))
    (when start
      (push (subseq str start len) tokens))
    (nreverse tokens)))

(defun %rp-strip-hex-prefix (tok)
  "Strip optional $, 0x, 0X, #x, or #X prefix from hex token TOK.
Returns (VALUES hex-body had-prefix-p)."
  (let ((n (length tok)))
    (cond
      ((and (>= n 2) (char= (char tok 0) #\$))
       (values (subseq tok 1) t))
      ((and (>= n 3)
            (or (and (char= (char tok 0) #\0) (member (char tok 1) '(#\x #\X)))
                (and (char= (char tok 0) #\#) (member (char tok 1) '(#\x #\X)))))
       (values (subseq tok 2) t))
      (t
       (values tok nil)))))

(defun %rp-try-parse-hex-string (str)
  "Attempt to parse STR as a sequence of hex bytes (e.g. \"00 00 3E 63\", \"$AF,$EA,$00,$C0\").
Returns (VALUES simple-u8-vector T) on success, or (VALUES NIL NIL) if STR is not a hex byte spec."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) str)))
    (when (or (zerop (length trimmed))
              (char= (char trimmed 0) #\()
              (char= (char trimmed 0) #\;))
      (return-from %rp-try-parse-hex-string (values nil nil)))
    (let ((tokens (%rp-split-hex-tokens trimmed))
          (bytes nil))
      (when (null tokens)
        (return-from %rp-try-parse-hex-string (values nil nil)))
      (dolist (tok tokens)
        (multiple-value-bind (body had-prefix-p) (%rp-strip-hex-prefix tok)
          (declare (ignore had-prefix-p))
          (let ((blen (length body)))
            (unless (and (plusp blen)
                         (every #'%rp-hex-char-p body))
              (return-from %rp-try-parse-hex-string (values nil nil)))
            (cond
              ((<= blen 2)
               (push (parse-integer body :radix 16) bytes))
              ((evenp blen)
               (loop for i from 0 below blen by 2 do
                 (push (parse-integer body :start i :end (+ i 2) :radix 16) bytes)))
              (t
               (return-from %rp-try-parse-hex-string (values nil nil)))))))
      (values (%rp-coerce-u8-vector (nreverse bytes)) t))))

(defparameter *%rp-chroma-op-names*
  '("ASM" "LD" "LDH" "LD-HL-SP+" "PUSH" "PUSH-R" "POP" "POP-R"
    "ADD" "ADC" "SUB" "SBC" "AND" "AND-A" "XOR" "XOR-A" "OR" "OR-A" "CP" "CP-A"
    "INC" "DEC" "DAA" "CPL" "SCF" "CCF" "NOP" "HALT" "STOP" "DI" "EI"
    "RLCA" "RRCA" "RLA" "RRA" "JP" "JR" "CALL" "CALL-SUB" "RET" "RETI" "RST"
    "RLC" "RRC" "RL" "RR" "SLA" "SRA" "SWAP" "SRL"
    "BIT" "BIT-OP" "RES" "RES-OP" "SET" "SET-OP"
    "DB" "DW" "DS" "LABEL" "LOCAL-LABEL" "ALIGN-TO" "ORG-PAD"
    "EMIT-BYTES" "EMIT-WORD" "EMIT-WORDS" "EMIT-SPACE" "EMIT-ALIGN"
    "EMIT-LABEL" "EMIT-LOCAL-LABEL" "EMIT-ASM"
    "WHEN-FLAG" "UNLESS-FLAG" "IF-FLAG" "LOOP-WHILE-FLAG"
    "REPEAT-B" "REPEAT-BC" "WITH-SAVED-REGS"
    "BANK" "LOW" "HIGH"))

(defun %rp-normalize-lisp-form (form)
  "Ensure CHROMA SM83 mnemonic symbols in FORM are interned in #:GENERIX.CHROMA
so callers from any package can pass quoted SM83 instruction lists cleanly."
  (cond
    ((consp form)
     (cons (%rp-normalize-lisp-form (car form))
           (%rp-normalize-lisp-form (cdr form))))
    ((and (symbolp form)
          (not (keywordp form))
          (not (null form))
          (not (eq form t))
          (not (eq (symbol-package form) (find-package :generix.chroma)))
          (member (string-upcase (symbol-name form)) *%rp-chroma-op-names* :test #'string=))
     (intern (string-upcase (symbol-name form)) :generix.chroma))
    (t form)))

(defun %rp-read-all-chroma-forms (str)
  "Read all S-expressions from STR in package #:GENERIX.CHROMA with *READ-EVAL* disabled."
  (let ((*package* (find-package :generix.chroma))
        (*read-eval* nil)
        (eof (gensym "EOF"))
        (forms nil))
    (with-input-from-string (in str)
      (loop for form = (read in nil eof)
            until (eq form eof)
            do (push form forms)))
    (nreverse forms)))

(defun %rp-assemble-chroma-forms (forms org)
  "Assemble a list of CHROMA SM83 forms at origin ORG using CHROMA's real SM83
assembler and two-pass section encoder, without mutating *ACTIVE-CHROMA-PROGRAM*."
  (when (null forms)
    (error 'chroma-assembly-error
           :format-control "Empty CHROMA patch instruction list."))
  (let* ((eff-org (logand org #xFFFF))
         (kind (if (< eff-org #x4000) :rom0 :romx))
         (bank (if (< eff-org #x4000) 0 1))
         (norm-forms (mapcar #'%rp-normalize-lisp-form forms))
         (tmp-prog (make-chroma-program "ChromaLivePatch"))
         (sec (make-chroma-section "LivePatch" :kind kind :bank bank :fixed-address eff-org)))
    (setf (section-resolved-bank sec) bank
          (section-resolved-address sec) eff-org)
    (let ((*current-program* tmp-prog)
          (*current-section* sec)
          (*package* (find-package :generix.chroma)))
      (eval `(asm ,@norm-forms)))
    ;; Build symbol table: seed with active program symbols (if any), then add patch local labels
    (let ((sym-table (make-hash-table :test #'equal)))
      (when (and *active-chroma-program*
                 (typep *active-chroma-program* 'chroma-program)
                 (hash-table-p (program-symbols *active-chroma-program*)))
        (maphash (lambda (k v) (setf (gethash k sym-table) v))
                 (program-symbols *active-chroma-program*)))
      (%collect-section-symbols sec sym-table :allow-overwrite t)
      (multiple-value-bind (bytes len)
          (%encode-section-bytes sec eff-org sym-table)
        (declare (ignore len))
        bytes))))

(defun chroma-assemble-patch-spec (spec &key (org #x0100))
  "Assemble patch SPEC at origin ORG into a `(simple-array (unsigned-byte 8) (*))`.
SPEC may be:
  - A byte vector `(and (vectorp spec) (not (stringp spec)))`
  - A list of integer bytes `'(0 0 #x3E #x63)`
  - A hex byte string `\"00 00 3E 63\"` or `\"$AF,$EA,$00,$C0\"`
  - A CHROMA SM83 Lisp instruction string `\"(nop) (ld :a 99) (ret)\"`
  - A single CHROMA SM83 form `'(ld :a #x63)` or list of forms `'((nop) (ld :a #x63) (ret))`."
  (cond
    ((and (vectorp spec) (not (stringp spec)))
     (%rp-coerce-u8-vector spec))
    ((stringp spec)
     (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) spec)))
       (when (zerop (length trimmed))
         (error 'chroma-assembly-error :format-control "Empty patch specification string."))
       (multiple-value-bind (hex-bytes ok) (%rp-try-parse-hex-string trimmed)
         (if ok
             hex-bytes
             (let ((forms (%rp-read-all-chroma-forms trimmed)))
               (unless (and forms (every #'consp forms))
                 (error 'chroma-assembly-error
                        :format-control "Invalid patch spec ~S (expected hex bytes or CHROMA SM83 forms)."
                        :format-arguments (list spec)))
               (%rp-assemble-chroma-forms forms org))))))
    ((consp spec)
     (cond
       ((every #'integerp spec)
        (%rp-coerce-u8-vector spec))
       ((symbolp (car spec))
        (if (string-equal (symbol-name (car spec)) "ASM")
            (%rp-assemble-chroma-forms (cdr spec) org)
            (%rp-assemble-chroma-forms (list spec) org)))
       (t
        (%rp-assemble-chroma-forms spec org))))
    (t
     (error 'chroma-assembly-error
            :format-control "Unsupported patch spec: ~S"
            :format-arguments (list spec)))))

;;; ---------------------------------------------------------------------------
;;; 2. Revertible Patch Ledger & Live ROM/Bus Patch Operations
;;; ---------------------------------------------------------------------------

(defclass chroma-patch-ledger ()
  ((rom-name :initarg :rom-name :initform ""  :accessor %ledger-rom-name)
   (next-id  :initform 1                      :accessor %ledger-next-id)
   (entries  :initform nil                    :accessor %ledger-entries)
   (revision :initform 0                      :accessor %ledger-revision))
  (:documentation "Tracks revertible live ROM and bus patches for Generix GBC Studio."))

(defmethod print-object ((ledger chroma-patch-ledger) stream)
  (print-unreadable-object (ledger stream :type t)
    (let* ((ents (%ledger-entries ledger))
           (active (count-if (lambda (e) (getf e :enabled-p)) ents)))
      (format stream "~A (~D/~D active)"
              (if (plusp (length (%ledger-rom-name ledger)))
                  (%ledger-rom-name ledger)
                  "unnamed")
              active (length ents)))))

(defun make-chroma-patch-ledger (&key (rom-name ""))
  "Create a fresh CHROMA-PATCH-LEDGER."
  (make-instance 'chroma-patch-ledger :rom-name (or rom-name "")))

(defun patch-ledger-entries (ledger)
  "Return the list of patch entry plists recorded in LEDGER in chronological order."
  (copy-list (%ledger-entries ledger)))

(defun %rp-format-hex-bytes (octets)
  (with-output-to-string (out)
    (dotimes (i (length octets))
      (when (plusp i) (write-char #\Space out))
      (format out "~2,'0X" (aref octets i)))))

(defun %rp-spec-to-asm-text (spec patched-bytes)
  (cond
    ((stringp spec) (string-trim '(#\Space #\Tab #\Newline #\Return) spec))
    ((and (vectorp spec) (not (stringp spec))) (%rp-format-hex-bytes patched-bytes))
    ((and (consp spec) (every #'integerp spec)) (%rp-format-hex-bytes patched-bytes))
    (t (format nil "~S" spec))))

(defun %rp-read-machine-bytes (machine region rom-offset address count)
  "Read COUNT bytes from MACHINE at REGION (:ROM uses ROM-OFFSET, :BUS uses ADDRESS)."
  (if (or (null machine) (zerop count))
      (make-array count :element-type '(unsigned-byte 8) :initial-element 0)
      (ecase region
        (:rom
         (let* ((raw (gbc:gbc-read-region machine :rom rom-offset count))
                (out (make-array count :element-type '(unsigned-byte 8) :initial-element 0)))
           (replace out raw :end1 (min count (length raw)))
           out))
        (:bus
         (let ((out (make-array count :element-type '(unsigned-byte 8) :initial-element 0)))
           (dotimes (i count out)
             (setf (aref out i) (gbc:gbc-read-u8 machine (logand (+ address i) #xFFFF)))))))))

(defun %rp-write-machine-bytes (machine region rom-offset address octets)
  "Write OCTETS to MACHINE at REGION (:ROM uses ROM-OFFSET, :BUS uses ADDRESS)."
  (when (and machine (plusp (length octets)))
    (ecase region
      (:rom
       (gbc:gbc-write-region machine :rom rom-offset octets))
      (:bus
       (dotimes (i (length octets))
         (gbc:gbc-write-u8 machine (logand (+ address i) #xFFFF) (aref octets i))))))
  (length octets))

(defun chroma-apply-rom-patch (ledger machine address spec &key label (bank -1))
  "Assemble SPEC at ADDRESS, snapshot original bytes from MACHINE, write patched bytes
live into MACHINE (:rom for < $8000, :bus for >= $8000), record a revertible entry in
LEDGER, and return the entry plist."
  (let* ((addr (logand address #xFFFF))
         (region (if (< addr #x8000) :rom :bus))
         (eff-bank (cond
                     ((< addr #x4000) 0)
                     ((< addr #x8000) (max 1 bank))
                     (t (if (>= bank 0) bank 0))))
         (rom-offset (cond
                       ((< addr #x4000) addr)
                       ((< addr #x8000) (+ (* eff-bank #x4000) (- addr #x4000)))
                       (t addr)))
         (patched (chroma-assemble-patch-spec spec :org addr))
         (n (length patched))
         (orig (%rp-read-machine-bytes machine region rom-offset addr n))
         (id (%ledger-next-id ledger))
         (asm-text (%rp-spec-to-asm-text spec patched))
         (eff-label (or label (format nil "Patch #~D @ $~4,'0X" id addr)))
         (entry (list :id id
                      :label eff-label
                      :address addr
                      :bank eff-bank
                      :rom-offset rom-offset
                      :region region
                      :original-bytes orig
                      :patched-bytes patched
                      :enabled-p t
                      :asm-text asm-text)))
    (%rp-write-machine-bytes machine region rom-offset addr patched)
    (incf (%ledger-next-id ledger))
    (setf (%ledger-entries ledger) (append (%ledger-entries ledger) (list entry)))
    (incf (%ledger-revision ledger))
    entry))

(defun chroma-toggle-rom-patch (ledger machine patch-id)
  "Toggle patch PATCH-ID in LEDGER on/off, writing original bytes to MACHINE on disable
and re-applying patched bytes on enable. Returns the updated entry plist, or NIL if not found."
  (let ((entry (find patch-id (%ledger-entries ledger) :key (lambda (e) (getf e :id)))))
    (unless entry
      (return-from chroma-toggle-rom-patch nil))
    (let ((new-state (not (getf entry :enabled-p)))
          (region (getf entry :region))
          (rom-off (getf entry :rom-offset))
          (addr (getf entry :address)))
      (if new-state
          (%rp-write-machine-bytes machine region rom-off addr (getf entry :patched-bytes))
          (%rp-write-machine-bytes machine region rom-off addr (getf entry :original-bytes)))
      (setf (getf entry :enabled-p) new-state)
      (incf (%ledger-revision ledger))
      entry)))

(defun chroma-revert-all-patches (ledger machine)
  "Disable and revert every currently enabled patch in LEDGER (in reverse chronological order
so overlapping patches unwind cleanly). Returns the number of reverted patches."
  (let ((reverted 0))
    (dolist (entry (reverse (%ledger-entries ledger)))
      (when (getf entry :enabled-p)
        (%rp-write-machine-bytes machine
                                 (getf entry :region)
                                 (getf entry :rom-offset)
                                 (getf entry :address)
                                 (getf entry :original-bytes))
        (setf (getf entry :enabled-p) nil)
        (incf reverted)))
    (when (plusp reverted)
      (incf (%ledger-revision ledger)))
    reverted))

;;; ---------------------------------------------------------------------------
;;; 3. Standard IPS Codec (`encode-ips-patch`, `decode-ips-patch`, `write-ips-patch-file`)
;;; ---------------------------------------------------------------------------

(defconstant +ips-eof-offset+ #x454F46)
(defconstant +ips-max-record-len+ #xFFFF)
(defconstant +ips-rle-threshold+ 16)

(defun %ips-push-u24-be (vec val)
  (vector-push-extend (ldb (byte 8 16) val) vec)
  (vector-push-extend (ldb (byte 8 8) val) vec)
  (vector-push-extend (ldb (byte 8 0) val) vec))

(defun %ips-push-u16-be (vec val)
  (vector-push-extend (ldb (byte 8 8) val) vec)
  (vector-push-extend (ldb (byte 8 0) val) vec))

(defun %ips-all-equal-byte-p (bytes start end)
  "Return T if BYTES[start..end-1] all equal BYTES[start]."
  (when (< start end)
    (let ((b0 (aref bytes start)))
      (loop for i from (1+ start) below end
            always (= (aref bytes i) b0)))))

(defun %ips-emit-chunk (out off bytes start len &optional prefix-byte)
  "Emit one IPS record (<= 65535 bytes) at OFF for BYTES[start..start+len).
Guards against OFF == #x454F46 ('EOF') by backing up 1 byte to #x454F45 with PREFIX-BYTE."
  (let ((eff-off off)
        (use-prefix nil)
        (eff-len len))
    (when (= eff-off +ips-eof-offset+)
      (setf eff-off (1- +ips-eof-offset+)
            use-prefix t
            eff-len (1+ len)))
    (when (or (< eff-off 0) (> eff-off #xFFFFFF))
      (error 'chroma-error
             :format-control "IPS offset #x~X out of 24-bit range (0..#xFFFFFF)."
             :format-arguments (list eff-off)))
    (when (> eff-len +ips-max-record-len+)
      (error 'chroma-error
             :format-control "IPS chunk length ~D exceeds 65535."
             :format-arguments (list eff-len)))
    (%ips-push-u24-be out eff-off)
    (let* ((first-b (if use-prefix (logand (or prefix-byte 0) #xFF) (aref bytes start)))
           (rle-p (and (>= eff-len +ips-rle-threshold+)
                       (%ips-all-equal-byte-p bytes start (+ start len))
                       (or (not use-prefix) (= first-b (aref bytes start))))))
      (if rle-p
          ;; RLE record: size = 0, then 16-bit BE count + 1 byte value
          (progn
            (%ips-push-u16-be out 0)
            (%ips-push-u16-be out eff-len)
            (vector-push-extend first-b out))
          ;; Standard record: 16-bit BE length + literal bytes
          (progn
            (%ips-push-u16-be out eff-len)
            (when use-prefix
              (vector-push-extend first-b out))
            (loop for i from start below (+ start len) do
              (vector-push-extend (aref bytes i) out)))))))

(defun %ips-normalize-encode-entries (entries)
  "Accept either a CHROMA-PATCH-LEDGER, ledger entry plists, or raw (:offset :bytes) plists.
Returns a list of (offset bytes prev-byte) triples for enabled :ROM records."
  (let ((raw-list (if (typep entries 'chroma-patch-ledger)
                      (patch-ledger-entries entries)
                      entries))
        (result nil))
    (dolist (e raw-list (nreverse result))
      (let* ((is-ledger-entry (or (member :region e) (member :patched-bytes e)))
             (include-p (if is-ledger-entry
                            (and (getf e :enabled-p)
                                 (eq (getf e :region) :rom))
                            t)))
        (when include-p
          (let* ((off (if is-ledger-entry (getf e :rom-offset) (getf e :offset)))
                 (raw-bytes (if is-ledger-entry (getf e :patched-bytes) (getf e :bytes)))
                 (bytes (if (typep raw-bytes '(simple-array (unsigned-byte 8) (*)))
                            raw-bytes
                            (%rp-coerce-u8-vector raw-bytes)))
                 (prev-b (getf e :prev-byte)))
            (when (and (integerp off) (plusp (length bytes)))
              (push (list off bytes prev-b) result))))))))

(defun encode-ips-patch (entries)
  "Encode enabled :ROM patch ENTRIES (or a CHROMA-PATCH-LEDGER, or raw (:offset :bytes) plists)
into a standard IPS `(simple-array (unsigned-byte 8) (*))` payload (`\"PATCH\"` ... `\"EOF\"`).
Supports RLE encoding for long uniform runs and guards offset `#x454F46` (\"EOF\") by backing
up 1 byte to `#x454F45`."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (norm (%ips-normalize-encode-entries entries)))
    ;; "PATCH" magic header
    (dolist (b '(#x50 #x41 #x54 #x43 #x48))
      (vector-push-extend b out))
    (dolist (item norm)
      (destructuring-bind (base-off bytes prev-b) item
        (let ((total (length bytes))
              (pos 0))
          (loop while (< pos total) do
            (let* ((cur-off (+ base-off pos))
                   (rem (- total pos))
                   (max-chunk (if (= cur-off +ips-eof-offset+)
                                  (1- +ips-max-record-len+)
                                  +ips-max-record-len+))
                   (chunk-len (min rem max-chunk)))
              ;; Avoid ending a split chunk right before #x454F46 if more bytes follow,
              ;; so the next chunk starts cleanly at #x454F45 with its real payload byte!
              (when (and (< (+ pos chunk-len) total)
                         (= (+ cur-off chunk-len) +ips-eof-offset+)
                         (> chunk-len 1))
                (decf chunk-len))
              (let ((eff-prev (if (plusp pos) (aref bytes (1- pos)) prev-b)))
                (%ips-emit-chunk out cur-off bytes pos chunk-len eff-prev))
              (incf pos chunk-len))))))
    ;; "EOF" terminator
    (dolist (b '(#x45 #x4F #x46))
      (vector-push-extend b out))
    ;; Return a tight simple (unsigned-byte 8) vector
    (let ((final (make-array (length out) :element-type '(unsigned-byte 8))))
      (replace final out)
      final)))

(defun decode-ips-patch (octets)
  "Decode a standard IPS octet vector (supporting both literal records and RLE records)
into a list of `(:offset OFF :bytes U8)` plists."
  (let* ((buf (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                  octets
                  (%rp-coerce-u8-vector octets)))
         (n (length buf)))
    (unless (and (>= n 8)
                 (= (aref buf 0) #x50)
                 (= (aref buf 1) #x41)
                 (= (aref buf 2) #x54)
                 (= (aref buf 3) #x43)
                 (= (aref buf 4) #x48))
      (error 'chroma-error
             :format-control "Invalid IPS header (expected 5-byte ASCII \"PATCH\")."))
    (let ((pos 5)
          (records nil))
      (loop
        (when (> (+ pos 3) n)
          (error 'chroma-error :format-control "Unexpected end of IPS patch before EOF marker."))
        (let ((off (logior (ash (aref buf pos) 16)
                           (ash (aref buf (+ pos 1)) 8)
                           (aref buf (+ pos 2)))))
          (incf pos 3)
          (when (= off +ips-eof-offset+)
            (return (nreverse records)))
          (when (> (+ pos 2) n)
            (error 'chroma-error :format-control "Truncated IPS record size at byte ~D."
                   :format-arguments (list pos)))
          (let ((sz (logior (ash (aref buf pos) 8)
                            (aref buf (+ pos 1)))))
            (incf pos 2)
            (if (zerop sz)
                ;; RLE record: 2-byte BE count + 1-byte fill value
                (progn
                  (when (> (+ pos 3) n)
                    (error 'chroma-error :format-control "Truncated IPS RLE record at byte ~D."
                           :format-arguments (list pos)))
                  (let* ((rle-len (logior (ash (aref buf pos) 8)
                                          (aref buf (+ pos 1))))
                         (rle-val (aref buf (+ pos 2)))
                         (payload (make-array rle-len :element-type '(unsigned-byte 8)
                                                      :initial-element rle-val)))
                    (incf pos 3)
                    (push (list :offset off :bytes payload) records)))
                ;; Normal literal record
                (progn
                  (when (> (+ pos sz) n)
                    (error 'chroma-error :format-control "Truncated IPS payload (~D bytes) at byte ~D."
                           :format-arguments (list sz pos)))
                  (let ((payload (make-array sz :element-type '(unsigned-byte 8))))
                    (replace payload buf :start2 pos :end2 (+ pos sz))
                    (incf pos sz)
                    (push (list :offset off :bytes payload) records))))))))))

(defun write-ips-patch-file (ledger output-path)
  "Encode LEDGER (or raw IPS entry list) to standard IPS format, write to OUTPUT-PATH,
and return (VALUES pathname byte-count)."
  (let* ((octets (encode-ips-patch ledger))
         (p (pathname output-path)))
    (ensure-directories-exist p)
    (with-open-file (out p :direction :output :if-exists :supersede
                           :element-type '(unsigned-byte 8))
      (write-sequence octets out))
    (values p (length octets))))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA Lisp Exporter (`export-patch-ledger-chroma`)
;;; ---------------------------------------------------------------------------

(defun export-patch-ledger-chroma (ledger)
  "Generate clean, readable CHROMA Lisp code replaying every enabled patch in LEDGER."
  (let* ((entries (if (typep ledger 'chroma-patch-ledger)
                      (patch-ledger-entries ledger)
                      ledger))
         (rom-name (if (typep ledger 'chroma-patch-ledger)
                       (%ledger-rom-name ledger)
                       ""))
         (enabled (remove-if-not (lambda (e) (getf e :enabled-p)) entries)))
    (with-output-to-string (out)
      (format out ";;;; ==========================================================================~%")
      (format out ";;;; CHROMA Patch Ledger Export~@[ — ROM: ~A~]~%"
              (and (plusp (length rom-name)) rom-name))
      (format out ";;;; Enabled patches: ~D (of ~D recorded)~%"
              (length enabled) (length entries))
      (format out ";;;; ==========================================================================~%~%")
      (format out "(in-package #:generix.chroma)~%~%")
      (format out "(defun apply-chroma-rom-patches (machine &optional (ledger (make-chroma-patch-ledger :rom-name ~S)))~%"
              rom-name)
      (format out "  \"Apply ~D exported live ROM/bus patches to MACHINE.\"~%" (length enabled))
      (if (null enabled)
          (format out "  (declare (ignore machine))~%  ;; No enabled patches in ledger.~%")
          (dolist (e enabled)
            (let* ((addr (getf e :address))
                   (bank (getf e :bank))
                   (off (getf e :rom-offset))
                   (reg (getf e :region))
                   (lbl (getf e :label))
                   (orig (getf e :original-bytes))
                   (patched (getf e :patched-bytes))
                   (spec-str (or (getf e :asm-text) (%rp-format-hex-bytes patched))))
              (format out "  ;; ~A [~A bank ~D off $~6,'0X]: ~A -> ~A~%"
                      lbl reg bank off
                      (%rp-format-hex-bytes orig)
                      (%rp-format-hex-bytes patched))
              (format out "  (chroma-apply-rom-patch ledger machine #x~4,'0X ~S :bank ~D :label ~S)~%"
                      addr spec-str bank lbl))))
      (format out "  ledger)~%"))))

;;; ---------------------------------------------------------------------------
;;; 5. Motif UI Widget: `ui-chroma-rom-patcher` (Strictly 0-B Idle)
;;; ---------------------------------------------------------------------------

(defparameter *%rp-btn-labels*
  #("NOP 1B" "NOP 3B" "RET" "LD A,$63" "REVERT ALL" "EXPORT IPS" "SEND->CODE" "FREE CAVES" "DETOUR"))

(defparameter *%rp-btn-widths*
  #(58 58 42 74 88 86 90 86 64))

(defconstant +rp-btn-count+ 9)
(defconstant +rp-row-height+ 20)
(defconstant +rp-list-y+ 84)

(defclass ui-chroma-rom-patcher (generix.ui:ui-node)
  ((app              :initarg :app            :initform nil :reader %rp-app)
   (machine          :initarg :machine        :initform nil :accessor %rp-machine)
   (ledger           :initarg :ledger         :initform nil :accessor %rp-ledger)
   (target-address   :initarg :target-address :initform nil :accessor %rp-target-address)
   (target-bank      :initarg :target-bank    :initform -1  :accessor %rp-target-bank)
   (ips-export-path  :initarg :ips-export-path :initform nil :accessor %rp-ips-export-path)
   (last-ips-octets  :initform nil            :accessor %rp-last-ips-octets)
   (last-chroma-code :initform ""             :accessor %rp-last-chroma-code)
   (scroll-row       :initform 0              :accessor %rp-scroll-row)
   ;; Revision-cached display strings (0-B idle render!)
   (dirty-p          :initform t              :accessor %rp-dirty-p)
   (cached-app-rev   :initform -1             :accessor %rp-cached-app-rev)
   (cached-led-rev   :initform -1             :accessor %rp-cached-led-rev)
   (cached-pc        :initform -1             :accessor %rp-cached-pc)
   (cached-addr-str  :initform "TARGET: $0100 (BANK 0)" :accessor %rp-cached-addr-str)
   (cached-status    :initform "Ready — click quick-hack button or toggle a patch row"
                     :accessor %rp-cached-status)
   (cached-row-strs  :initform #()            :accessor %rp-cached-row-strs)
   (cached-row-ids   :initform (make-array 0 :element-type 'fixnum) :accessor %rp-cached-row-ids)
   (cached-row-on    :initform (make-array 0 :element-type 'fixnum) :accessor %rp-cached-row-on))
  (:default-initargs :focusable-p t :min-w 480 :min-h 220 :weight 1)
  (:documentation "Interactive Motif ROM Patcher (`PATCH` tab) with quick-hack buttons,
live clickable patch ledger rows, IPS export, SEND->CODE, and 0-B idle allocation."))

(defmethod initialize-instance :after ((node ui-chroma-rom-patcher) &key)
  (unless (%rp-ledger node)
    (setf (%rp-ledger node) (make-chroma-patch-ledger))))

(defun %rp-resolve-machine (node)
  (or (%rp-machine node)
      (let ((app (%rp-app node)))
        (and app (fboundp 'gbc:studio-machine) (gbc:studio-machine app)))
      (and (fboundp '%editor-resolve-machine) (%editor-resolve-machine nil))))

(defun %rp-studio-rev (node)
  (let ((app (%rp-app node)))
    (if app
        (let* ((pkg (find-package :generix.gbc-studio))
               (sym (and pkg (find-symbol "%STUDIO-STATE-REVISION" pkg))))
          (if (and sym (fboundp sym))
              (the fixnum (funcall sym app))
              0))
        0)))

(defun %rp-effective-target (node machine)
  "Return (VALUES target-address effective-bank tracking-pc-p)."
  (let ((explicit (%rp-target-address node))
        (bank (%rp-target-bank node)))
    (cond
      ((integerp explicit)
       (let* ((a (logand explicit #xFFFF))
              (b (cond ((< a #x4000) 0)
                       ((< a #x8000) (max 1 bank))
                       (t 0))))
         (values a b nil)))
      ((and machine (gbc:gbc-open-p machine))
       (let* ((cpu (gbc:gbc-snapshot-cpu machine))
              (pc (gbc:cpu-pc cpu))
              (b (cond ((< pc #x4000) 0)
                       ((< pc #x8000) (if (>= bank 1) bank (max 1 (gbc:cpu-rom-bank cpu))))
                       (t 0))))
         (values pc b t)))
      (t
       (values #x0100 0 nil)))))

(defun %rp-format-hex-preview (octets &optional (max-bytes 4))
  (let ((n (length octets)))
    (if (<= n (+ max-bytes 2))
        (%rp-format-hex-bytes octets)
        (with-output-to-string (out)
          (dotimes (i max-bytes)
            (when (plusp i) (write-char #\Space out))
            (format out "~2,'0X" (aref octets i)))
          (write-string ".." out)))))

(defun %rp-rebuild-cache (node)
  (let* ((m (%rp-resolve-machine node))
         (ledger (%rp-ledger node))
         (entries (%ledger-entries ledger))
         (n (length entries)))
    (multiple-value-bind (addr bank pc-track-p) (%rp-effective-target node m)
      (setf (%rp-cached-pc node) addr
            (%rp-cached-addr-str node)
            (format nil "TARGET: $~4,'0X  BANK ~D~:[ (MANUAL)~; (LIVE PC)~]  |  ~D/~D PATCHES ACTIVE"
                    addr bank pc-track-p
                    (count-if (lambda (e) (getf e :enabled-p)) entries)
                    n)))
    (let ((strs (make-array n))
          (ids (make-array n :element-type 'fixnum :initial-element 0))
          (ons (make-array n :element-type 'fixnum :initial-element 0)))
      (loop for e in entries
            for i from 0
            do (let ((on-p (getf e :enabled-p))
                     (id (getf e :id))
                     (addr (getf e :address))
                     (bank (getf e :bank))
                     (lbl (getf e :label))
                     (orig (getf e :original-bytes))
                     (patched (getf e :patched-bytes)))
                 (setf (aref ids i) id
                       (aref ons i) (if on-p 1 0)
                       (aref strs i)
                       (if (> (length patched) 6)
                           (format nil "[~A] #~D $~2,'0X:~4,'0X ~A (~DB: ~A -> ~A)"
                                   (if on-p "ON " "OFF")
                                   id bank addr lbl (length patched)
                                   (%rp-format-hex-preview orig 4)
                                   (%rp-format-hex-preview patched 4))
                           (format nil "[~A] #~D $~2,'0X:~4,'0X ~A (~A -> ~A)"
                                   (if on-p "ON " "OFF")
                                   id bank addr lbl
                                   (%rp-format-hex-bytes orig)
                                   (%rp-format-hex-bytes patched))))))
      (setf (%rp-cached-row-strs node) strs
            (%rp-cached-row-ids node) ids
            (%rp-cached-row-on node) ons))))

(defun %rp-ensure-cache (node)
  (let ((app-rev (%rp-studio-rev node))
        (led-rev (%ledger-revision (%rp-ledger node))))
    (declare (type fixnum app-rev led-rev))
    (when (or (%rp-dirty-p node)
              (/= app-rev (the fixnum (%rp-cached-app-rev node)))
              (/= led-rev (the fixnum (%rp-cached-led-rev node))))
      (%rp-rebuild-cache node)
      (setf (%rp-cached-app-rev node) app-rev
            (%rp-cached-led-rev node) led-rev
            (%rp-dirty-p node) nil)))
  nil)

(defun %rp-button-rect (idx)
  "Return (VALUES bx by bw bh) relative to widget origin for quick-hack button IDX (0..6)."
  (declare (type fixnum idx))
  (let ((x 8)
        (y 8)
        (h 22)
        (gap 5))
    (declare (type fixnum x y h gap))
    (if (< idx 4)
        (progn
          (dotimes (i idx)
            (incf x (+ (the fixnum (svref *%rp-btn-widths* i)) gap)))
          (values x y (the fixnum (svref *%rp-btn-widths* idx)) h))
        (progn
          (setf y 34)
          (loop for i fixnum from 4 below idx do
            (incf x (+ (the fixnum (svref *%rp-btn-widths* i)) gap)))
          (values x y (the fixnum (svref *%rp-btn-widths* idx)) h)))))

(defun %rp-run-quick-action (node btn-idx)
  (let* ((m (%rp-resolve-machine node))
         (ledger (%rp-ledger node)))
    (multiple-value-bind (addr bank pc-track-p) (%rp-effective-target node m)
      (declare (ignore pc-track-p))
      (case btn-idx
        (0 ; NOP 1B
         (let ((e (chroma-apply-rom-patch ledger m addr "(nop)"
                                          :bank bank
                                          :label (format nil "NOP 1B @ $~4,'0X" addr))))
           (setf (%rp-cached-status node)
                 (format nil "Applied ~A (1 byte)" (getf e :label)))))
        (1 ; NOP 3B
         (let ((e (chroma-apply-rom-patch ledger m addr "(nop) (nop) (nop)"
                                          :bank bank
                                          :label (format nil "NOP 3B @ $~4,'0X" addr))))
           (setf (%rp-cached-status node)
                 (format nil "Applied ~A (3 bytes)" (getf e :label)))))
        (2 ; RET
         (let ((e (chroma-apply-rom-patch ledger m addr "(ret)"
                                          :bank bank
                                          :label (format nil "RET @ $~4,'0X" addr))))
           (setf (%rp-cached-status node)
                 (format nil "Applied ~A ($C9)" (getf e :label)))))
        (3 ; LD A,$63
         (let ((e (chroma-apply-rom-patch ledger m addr "(ld :a #x63)"
                                          :bank bank
                                          :label (format nil "LD A,$63 @ $~4,'0X" addr))))
           (setf (%rp-cached-status node)
                 (format nil "Applied ~A ($3E $63)" (getf e :label)))))
        (4 ; REVERT ALL
         (let ((cnt (chroma-revert-all-patches ledger m)))
           (setf (%rp-cached-status node)
                 (format nil "Reverted ~D active patch~:P" cnt))))
        (5 ; EXPORT IPS
         (let ((ips (encode-ips-patch ledger)))
           (setf (%rp-last-ips-octets node) ips)
           (if (%rp-ips-export-path node)
               (multiple-value-bind (p sz)
                   (write-ips-patch-file ledger (%rp-ips-export-path node))
                 (setf (%rp-cached-status node)
                       (format nil "Wrote IPS ~A (~D bytes)" (namestring p) sz)))
               (setf (%rp-cached-status node)
                     (format nil "Encoded IPS patch (~D bytes, ~D active)"
                             (length ips)
                             (count-if (lambda (e) (getf e :enabled-p))
                                       (%ledger-entries ledger)))))))
        (6 ; SEND->CODE
         (let ((code (export-patch-ledger-chroma ledger))
               (app (%rp-app node)))
           (setf (%rp-last-chroma-code node) code)
           (if (and app (fboundp 'gbc:gbc-studio-send-to-code))
               (progn
                 (funcall 'gbc:gbc-studio-send-to-code app code)
                 (setf (%rp-cached-status node)
                       (format nil "Sent ~D chars of CHROMA patch code to HACK -> CODE"
                               (length code))))
               (setf (%rp-cached-status node)
                     (format nil "Exported ~D chars of CHROMA patch Lisp"
                             (length code))))))
        (7 ; FREE CAVES (Wave 8 Track 3)
         (if (fboundp 'chroma-find-free-space)
             (let ((caves (funcall 'chroma-find-free-space m :min-size 16 :max-results 4)))
               (if caves
                   (let ((c0 (first caves)))
                     (setf (%rp-cached-status node)
                           (format nil "Free caves: ~D found · Top: B~2,'0X:$~4,'0X (~D B, fill $~2,'0X)"
                                   (length caves) (getf c0 :bank) (getf c0 :addr)
                                   (getf c0 :size) (getf c0 :fill-byte))))
                   (setf (%rp-cached-status node) "No contiguous >=16B free caves found in ROM")))
             (setf (%rp-cached-status node) "Free-space scanner not loaded")))
        (8 ; DETOUR (Wave 8 Track 3)
         (if (fboundp 'chroma-install-detour-patch)
             (let ((res (funcall 'chroma-install-detour-patch ledger m addr "(nop) (nop)"
                                 :bank bank :mode :call
                                 :label (format nil "Detour @ $~4,'0X" addr))))
               (if (getf res :ok)
                   (let ((cv (getf res :cave)))
                     (setf (%rp-cached-status node)
                           (format nil "Installed CALL detour $~4,'0X -> B~2,'0X:$~4,'0X (~D B)"
                                   addr (getf cv :bank) (getf cv :addr) (getf res :payload-bytes))))
                   (setf (%rp-cached-status node)
                         (format nil "Detour failed: ~A" (or (getf res :reason) :error)))))
             (setf (%rp-cached-status node) "Detour patcher not loaded")))))
    (setf (%rp-dirty-p node) t)
    (%rp-ensure-cache node)
    (generix.ui:ui-invalidate node)
    t))

(defmethod generix.ui:ui-measure ((node ui-chroma-rom-patcher) w h)
  (declare (ignore w h))
  (values 480 220))

(defmethod generix.ui:ui-render ((node ui-chroma-rom-patcher) canvas theme root)
  (%rp-ensure-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (btn-bg (generix.theme:bevel-ramp-base cr))
         (btn-fg (generix.theme:bevel-ramp-fg cr))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (rows (%rp-cached-row-strs node))
         (ons (%rp-cached-row-on node))
         (nrows (length rows))
         (scroll (%rp-scroll-row node)))
    (declare (type fixnum dx dy w h nrows scroll))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme) hi lo :bevel 2 :sunken-p t)
    ;; 1. Quick-hack preset buttons (2 compact rows)
    (dotimes (i +rp-btn-count+)
      (multiple-value-bind (bx by bw bh) (%rp-button-rect i)
        (declare (type fixnum bx by bw bh))
        (let ((bg (if (= i 6) (generix.theme:bevel-ramp-base ar) btn-bg))
              (tfg (if (= i 6) (generix.theme:bevel-ramp-fg ar) btn-fg)))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx bx) (+ dy by) bw bh bg hi lo :bevel 1)
          (generix.canvas:canvas-draw-text
           canvas (svref *%rp-btn-labels* i) (+ dx bx 6) (+ dy by 4) tfg :font :mono-small))))
    ;; 2. Live target address strip
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 8) (+ dy 60) (max 40 (- w 16)) 20 #x202834FF)
    (generix.canvas:canvas-draw-text
     canvas (%rp-cached-addr-str node) (+ dx 14) (+ dy 64)
     (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; 3. Clickable live patch ledger rows
    (let* ((list-h (max 0 (- h +rp-list-y+ 24)))
           (vis-rows (max 0 (truncate list-h +rp-row-height+)))
           (row-w (max 40 (- w 16))))
      (declare (type fixnum list-h vis-rows row-w))
      (if (zerop nrows)
          (generix.canvas:canvas-draw-text
           canvas "No live patches recorded — click NOP 1B / RET / LD A,$63 above"
           (+ dx 12) (+ dy +rp-list-y+ 6) (generix.theme:theme-warn-fg theme) :font :mono-small)
          (let ((end-r (min nrows (+ scroll vis-rows))))
            (declare (type fixnum end-r))
            (loop for r fixnum from scroll below end-r
                  for vis-i fixnum from 0
                  do (let* ((ry (+ dy +rp-list-y+ (* vis-i +rp-row-height+)))
                            (on-p (= (aref ons r) 1))
                            (row-bg (cond
                                      (on-p (if (oddp vis-i) #x1B2B24FF #x1E3229FF))
                                      ((oddp vis-i) #x171D26FF)
                                      (t #x1C232EFF)))
                            (row-fg (if on-p #x8CE6B0FF #x8894A4FF)))
                       (declare (type fixnum ry))
                       (generix.canvas:canvas-fill-rect canvas (+ dx 8) ry row-w +rp-row-height+ row-bg)
                       (generix.canvas:canvas-draw-text
                        canvas (svref rows r) (+ dx 12) (+ ry 4) row-fg :font :mono-small))))))
    ;; 4. Footer status bar
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 4) (+ dy h -20) (max 1 (- w 8)) 1 lo)
    (generix.canvas:canvas-draw-text
     canvas (%rp-cached-status node) (+ dx 8) (+ dy h -16) fg :font :mono-small)))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-rom-patcher) (button (eql 272)))
  (values :edit "Click quick-hack preset button or click any patch ledger row to toggle on/off"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-rom-patcher) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (%rp-ensure-cache node)
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. Quick-hack buttons
      (dotimes (i +rp-btn-count+)
        (multiple-value-bind (bx by bw bh) (%rp-button-rect i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (return-from generix.ui:ui-handle-pointer (%rp-run-quick-action node i)))))
      ;; 2. Clickable patch ledger rows -> toggle patch live
      (let* ((ids (%rp-cached-row-ids node))
             (nrows (length ids))
             (scroll (%rp-scroll-row node)))
        (when (and (plusp nrows) (>= ly +rp-list-y+) (< ly (- (generix.ui:ui-h node) 22)))
          (let ((row-i (+ scroll (floor (- ly +rp-list-y+) +rp-row-height+))))
            (when (and (<= 0 row-i) (< row-i nrows))
              (let* ((pid (aref ids row-i))
                     (entry (chroma-toggle-rom-patch (%rp-ledger node)
                                                     (%rp-resolve-machine node)
                                                     pid)))
                (when entry
                  (setf (%rp-cached-status node)
                        (format nil "Toggled #~D (~A) -> ~A"
                                pid (getf entry :label)
                                (if (getf entry :enabled-p) "ON" "OFF"))
                        (%rp-dirty-p node) t)
                  (%rp-ensure-cache node)
                  (generix.ui:ui-invalidate node)
                  (return-from generix.ui:ui-handle-pointer t)))))))))
  nil)
