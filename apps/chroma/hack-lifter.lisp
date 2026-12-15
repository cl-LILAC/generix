;;;; CHROMA Wave 6 Track 2: Interactive ROM Disassembler, Bank Heatmap,
;;;; Routine Discovery, Symbol Annotation, 1:1 Lift Verifier & Motif HACK->LIFT Widget.
;;;;
;;;; Provides:
;;;;   - CHROMA-DISCOVER-ROUTINES: discovers vectors, entries, symbols & CDL targets
;;;;     with side-by-side SM83 disassembly and CHROMA Layer 1 Lisp previews
;;;;   - CHROMA-ANNOTATE-SYMBOL: adds/updates a GBC-SYMBOL directly in the machine's
;;;;     live GBC-SYMBOL-TABLE so subsequent disassemblies and Stage-2 lifts use it
;;;;   - CHROMA-VERIFY-LIFT-ROUNDTRIP: lifts ROM (Stage 1 or 2), re-assembles in memory
;;;;     while preserving *ACTIVE-CHROMA-PROGRAM*/*CURRENT-PROGRAM*, and proves bit-for-bit EQUALP
;;;;   - UI-CHROMA-HACK-LIFTER: native Motif HACK->LIFT panel with per-bank CDL heatmap,
;;;;     clickable CDL ON/OFF, RESET, LIFT S1, LIFT S2, SEND->CODE, VERIFY 1:1,
;;;;     routine list, side-by-side SM83 / CHROMA preview, and strictly 0 B idle allocation.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. ROM Addressing & SM83/CHROMA Side-by-Side Preview Helpers
;;; ---------------------------------------------------------------------------

(defun %hl-resolve-machine (explicit-machine &optional app)
  "Resolve EXPLICIT-MACHINE, APP's studio machine, or GBC:*ACTIVE-GBC-STUDIO*'s machine."
  (or explicit-machine
      (and app
           (typep app 'gbc:gbc-studio-app)
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine app))
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine gbc:*active-gbc-studio*))))

(defun %hl-read-machine-rom (machine)
  "Read MACHINE's full ROM region into a simple (unsigned-byte 8) vector, or NIL if empty."
  (when (and machine (gbc:gbc-open-p machine))
    (let ((sz (gbc:gbc-region-size machine :rom)))
      (when (plusp sz)
        (gbc:gbc-read-region machine :rom 0 sz)))))

(defun %hl-normalize-cdl-flags (machine rom-len cdl-flags)
  "Return a simple (unsigned-byte 8) vector of length ROM-LEN with CDL flags."
  (let ((vec (make-array rom-len :element-type '(unsigned-byte 8) :initial-element 0))
        (src (or cdl-flags
                 (and machine (gbc:gbc-open-p machine)
                      (gbc:gbc-cdl-snapshot machine)))))
    (when (and src (plusp (length src)))
      (let ((n (min rom-len (length src))))
        (dotimes (i n)
          (setf (aref vec i) (logand (elt src i) #xFF)))))
    vec))

(defun %hl-rom-offset (bank cpu-addr)
  "Map (BANK, CPU-ADDR) in $0000..$7FFF to a flat ROM file offset."
  (let ((a (logand cpu-addr #xFFFF)))
    (if (< a #x4000)
        a
        (+ (* (max 1 bank) #x4000) (- a #x4000)))))

(defun %hl-offset->bank-addr (rom-offset)
  "Convert a flat ROM file offset into (VALUES bank cpu-address)."
  (let ((bank (floor rom-offset #x4000))
        (in-bank (mod rom-offset #x4000)))
    (values bank (if (zerop bank) in-bank (+ #x4000 in-bank)))))

(defun %hl-vector-table ()
  '((#x0100 "entry_0100"  :entry  "ENTRY")
    (#x0040 "vblank_isr"  :vector "VECTOR")
    (#x0048 "stat_isr"    :vector "VECTOR")
    (#x0050 "timer_isr"   :vector "VECTOR")
    (#x0058 "serial_isr"  :vector "VECTOR")
    (#x0060 "joypad_isr"  :vector "VECTOR")))

(defun %hl-vector-has-code-p (rom flags addr)
  "True when Bank-0 hardware vector ADDR appears populated or touched by CDL."
  (and (< (+ addr 3) (length rom))
       (or (not (zerop (aref flags addr)))
           (let ((b0 (aref rom addr))
                 (b1 (aref rom (1+ addr)))
                 (b2 (aref rom (+ addr 2))))
             (not (or (and (= b0 #xFF) (= b1 #xFF) (= b2 #xFF))
                      (and (= b0 #x00) (= b1 #x00) (= b2 #x00))))))))

(defun %hl-build-label-coords (symtab)
  "Build a (bank . cpu-addr) -> symbol-name hash table from SYMTAB for CHROMA formatting."
  (let ((ht (make-hash-table :test #'equal)))
    (when symtab
      (dolist (sym (gbc:symbol-table-entries symtab))
        (let ((addr (gbc:sym-address sym))
              (bank (max 0 (gbc:sym-bank sym)))
              (name (gbc:sym-name sym)))
          (when (and (< addr #x8000) (stringp name) (plusp (length name))
                     (not (position #\. name)))
            (let ((eff-bank (if (< addr #x4000) 0 bank)))
              (unless (gethash (cons eff-bank addr) ht)
                (setf (gethash (cons eff-bank addr) ht) name)))))))
    ht))

(defun %hl-format-chroma-insn (rom file-off cpu-addr bank limit label-coords)
  "Format one SM83 instruction at ROM[FILE-OFF] into CHROMA Layer 1 Lisp.
Safely falls back to (db ...) for illegal or truncated opcodes."
  (let ((valid-len (if (fboundp 'gbc::%sm83-insn-length-at)
                       (funcall 'gbc::%sm83-insn-length-at rom file-off limit)
                       nil)))
    (cond
      ((and valid-len (fboundp 'gbc::%format-sm83-chroma-form-stage2))
       (multiple-value-bind (form len io-note)
           (funcall 'gbc::%format-sm83-chroma-form-stage2 rom file-off cpu-addr bank label-coords)
         (values (if io-note (format nil "~A ; ~A" form io-note) form) len)))
      ((and valid-len (fboundp 'gbc::%format-sm83-chroma-form))
       (funcall 'gbc::%format-sm83-chroma-form rom file-off cpu-addr bank label-coords))
      (t
       (values (format nil "(db #x~2,'0X)" (aref rom file-off)) 1)))))

(defun %hl-terminal-opcode-p (op)
  "True for unconditional routine-ending control-flow opcodes (RET, RETI, JP nn, JP HL)."
  (member op '(#xC9 #xD9 #xC3 #xE9)))

(defun %hl-disassemble-routine-preview (rom rom-offset cpu-addr bank max-end symtab label-coords
                                        &key (max-insns 10))
  "Disassemble up to MAX-INSNS instructions for one discovered routine.
Returns (VALUES byte-size sm83-lines chroma-lines)."
  (let* ((rom-len (length rom))
         (bank-end (min rom-len (* (1+ bank) #x4000)))
         (limit (min bank-end max-end))
         (pos rom-offset)
         (addr cpu-addr)
         (sm83-lines nil)
         (chroma-lines nil)
         (total-bytes 0))
    (flet ((reader (a)
             (let* ((delta (logand (- a cpu-addr) #xFFFF))
                    (idx (+ rom-offset delta)))
               (if (and (<= 0 idx) (< idx rom-len))
                   (aref rom idx)
                   #x00))))
      (loop repeat max-insns
            while (< pos limit)
            do (let* ((op (aref rom pos))
                      (insn (gbc:disassemble-instruction #'reader addr
                                                         :bank bank
                                                         :symbol-table symtab))
                      (ilen (max 1 (min (- limit pos) (gbc:insn-length insn)))))
                 (multiple-value-bind (cform clen)
                     (%hl-format-chroma-insn rom pos addr bank limit label-coords)
                   (declare (ignore clen))
                   (push (gbc:format-instruction insn) sm83-lines)
                   (push cform chroma-lines))
                 (incf pos ilen)
                 (incf addr ilen)
                 (incf total-bytes ilen)
                 (when (%hl-terminal-opcode-p op)
                   (return)))))
    (values (max 1 total-bytes)
            (nreverse sm83-lines)
            (nreverse chroma-lines))))

;;; ---------------------------------------------------------------------------
;;; 2. CHROMA-DISCOVER-ROUTINES
;;; ---------------------------------------------------------------------------

(defun chroma-discover-routines (machine &key cdl-flags (max-routines 64))
  "Inspect live MACHINE's ROM, CDL-FLAGS (or live GBC-CDL-SNAPSHOT), interrupt
vectors ($0040..$0060, $0100), and GBC-SYMBOL-TABLE.
Returns a list of routine descriptor plists:
  (:name S :address A :bank B :rom-offset OFF :size N :kind K :source-tag TAG
   :preview-sm83 LIST-OF-STRINGS :preview-chroma LIST-OF-STRINGS)
where :kind is one of :VECTOR, :ENTRY, :SYMBOL, or :CDL-TARGET."
  (let ((rom (%hl-read-machine-rom machine)))
    (unless (and rom (plusp (length rom)))
      (return-from chroma-discover-routines nil))
    (let* ((rom-len (length rom))
           (flags (%hl-normalize-cdl-flags machine rom-len cdl-flags))
           (symtab (gbc:gbc-symbol-table machine))
           (label-coords (%hl-build-label-coords symtab))
           ;; rom-offset -> plist (:name :address :bank :rom-offset :kind :source-tag)
           (by-offset (make-hash-table :test #'eql)))
      ;; 1. Hardware entry point ($0100) and active interrupt vectors ($0040..$0060)
      (dolist (vec (%hl-vector-table))
        (destructuring-bind (addr vname vkind vtag) vec
          (when (and (< addr rom-len)
                     (or (eq vkind :entry)
                         (%hl-vector-has-code-p rom flags addr)))
            (setf (gethash addr by-offset)
                  (list :name vname
                        :address addr
                        :bank 0
                        :rom-offset addr
                        :kind vkind
                        :source-tag vtag)))))
      ;; 2. ROM symbols from live GBC-SYMBOL-TABLE
      (when symtab
        (dolist (sym (gbc:symbol-table-entries symtab))
          (let ((addr (gbc:sym-address sym))
                (sname (gbc:sym-name sym))
                (skind (gbc:sym-kind sym)))
            (when (and (< addr #x8000)
                       (not (<= #x0104 addr #x014F))
                       (stringp sname)
                       (plusp (length sname))
                       (not (position #\. sname))
                       (not (member skind '(:data :const :bank :line :local))))
              (let* ((eff-bank (if (< addr #x4000) 0 (max 1 (gbc:sym-bank sym))))
                     (foff (%hl-rom-offset eff-bank addr)))
                (when (< foff rom-len)
                  (let ((existing (gethash foff by-offset)))
                    (if existing
                        ;; Keep vector/entry kind, upgrade with user/symbol name
                        (setf (getf existing :name) sname)
                        (setf (gethash foff by-offset)
                              (list :name sname
                                    :address addr
                                    :bank eff-bank
                                    :rom-offset foff
                                    :kind :symbol
                                    :source-tag "SYM"))))))))))
      ;; 3. CDL-discovered code entries, jump/call targets, and code run starts
      (let ((prev-code-p nil))
        (dotimes (foff rom-len)
          (let* ((in-header-p (<= #x0104 foff #x014F))
                 (f (aref flags foff))
                 (is-code (and (not in-header-p)
                               (logtest f gbc:+cdl-flag-code+)))
                 (is-entry (and (not in-header-p)
                                (logtest f gbc:+cdl-flag-entry+)))
                 (is-target (and (not in-header-p)
                                 (logtest f gbc:+cdl-flag-target+)))
                 (is-run-start (and is-code (not prev-code-p))))
            (when (and (or is-entry is-target is-run-start)
                       (not (gethash foff by-offset)))
              (multiple-value-bind (bank addr) (%hl-offset->bank-addr foff)
                (let ((kind (if is-entry :entry :cdl-target))
                      (tag (cond (is-entry "CDL:ENTRY")
                                 (is-target "CDL:TARGET")
                                 (t "CDL:CODE")))
                      (dname (if (or is-entry is-run-start)
                                 (format nil "sub_B~2,'0X_~4,'0X" bank addr)
                                 (format nil "loc_B~2,'0X_~4,'0X" bank addr))))
                  (setf (gethash foff by-offset)
                        (list :name dname
                              :address addr
                              :bank bank
                              :rom-offset foff
                              :kind kind
                              :source-tag tag)))))
            (setf prev-code-p is-code))))
      ;; Sort by ROM offset and attach size + side-by-side SM83 / CHROMA previews
      (let* ((sorted (sort (loop for v being the hash-values of by-offset collect v)
                           #'< :key (lambda (e) (getf e :rom-offset))))
             (total (length sorted))
             (limit (min total (max 1 (or max-routines 64))))
             (vec (coerce sorted 'simple-vector))
             (out nil))
        (dotimes (i limit)
          (let* ((entry (svref vec i))
                 (foff (getf entry :rom-offset))
                 (addr (getf entry :address))
                 (bank (getf entry :bank))
                 (next-foff (if (< (1+ i) total)
                                (getf (svref vec (1+ i)) :rom-offset)
                                rom-len))
                 (max-end (min next-foff (+ foff 64))))
            (multiple-value-bind (sz sm83-lines chroma-lines)
                (%hl-disassemble-routine-preview rom foff addr bank max-end
                                                 symtab label-coords
                                                 :max-insns 10)
              (push (list :name (getf entry :name)
                          :address addr
                          :bank bank
                          :rom-offset foff
                          :size sz
                          :kind (getf entry :kind)
                          :source-tag (getf entry :source-tag)
                          :preview-sm83 sm83-lines
                          :preview-chroma chroma-lines)
                    out))))
        (nreverse out)))))

;;; ---------------------------------------------------------------------------
;;; 3. CHROMA-ANNOTATE-SYMBOL
;;; ---------------------------------------------------------------------------

(defun chroma-annotate-symbol (machine address name &key (bank -1) (kind :code))
  "Add or update a GBC:GBC-SYMBOL at ADDRESS (with optional BANK and KIND) in
MACHINE's live GBC-SYMBOL-TABLE (creating a fresh table if none exists).
Supersedes any prior symbol at the same (bank, address) so subsequent
disassemblies and Stage-2 CHROMA lifts immediately use NAME. Returns the GBC-SYMBOL."
  (unless machine
    (error 'chroma-error :format-control "CHROMA-ANNOTATE-SYMBOL requires a GBC machine."))
  (let* ((addr (logand address #xFFFF))
         (clean-name (string-trim '(#\Space #\Tab #\Return #\Newline)
                                  (if (stringp name) name (symbol-name name))))
         (eff-bank (cond
                     ((< addr #x4000) 0)
                     ((and (integerp bank) (>= bank 0)) bank)
                     ((<= #x4000 addr #x7FFF)
                      (if (gbc:gbc-open-p machine)
                          (max 1 (gbc:cpu-rom-bank (gbc:gbc-snapshot-cpu machine)))
                          1))
                     (t bank))))
    (when (zerop (length clean-name))
      (error 'chroma-error :format-control "CHROMA-ANNOTATE-SYMBOL requires a non-empty symbol name."))
    (let* ((new-sym (make-instance 'gbc:gbc-symbol
                                   :name clean-name
                                   :bank eff-bank
                                   :address addr
                                   :kind kind))
           (old-tab (gbc:gbc-symbol-table machine))
           (old-entries (when old-tab (gbc:symbol-table-entries old-tab)))
           (banked-p (or (<= #x4000 addr #x7FFF)
                         (<= #xD000 addr #xDFFF)))
           (filtered
             (loop for s in old-entries
                   for sa = (gbc:sym-address s)
                   for sb = (if (< sa #x4000) 0 (gbc:sym-bank s))
                   unless (or (and (= sa addr)
                                   (or (not banked-p)
                                       (= sb eff-bank)))
                              (string-equal (gbc:sym-name s) clean-name))
                     collect s))
           ;; Place new-sym FIRST so %collect-user-symbol-map and resolve-address prefer it
           (new-tab (gbc:make-symbol-table (cons new-sym filtered))))
      (setf (gbc:gbc-symbol-table machine) new-tab)
      new-sym)))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA-VERIFY-LIFT-ROUNDTRIP
;;; ---------------------------------------------------------------------------

(defun %hl-read-all-chroma-forms (source-string)
  "Read all top-level Lisp forms from SOURCE-STRING safely in package #:GENERIX.CHROMA."
  (let ((*package* (find-package :generix.chroma))
        (*read-eval* nil)
        (eof (gensym "EOF"))
        (forms nil))
    (with-input-from-string (in source-string)
      (loop for form = (read in nil eof)
            until (eq form eof)
            do (push form forms)))
    (nreverse forms)))

(defun %hl-eval-and-assemble-lifted-source (source-string)
  "Evaluate and assemble a lifted DEFCHROMA-PROGRAM source string in memory,
cleanly restoring *ACTIVE-CHROMA-PROGRAM*, *CURRENT-PROGRAM*, *CURRENT-SECTION*,
and any temporary *CHROMA-PROGRAMS* entry. Returns the assembled ROM octet vector."
  (let ((prev-active *active-chroma-program*)
        (prev-current *current-program*)
        (prev-section *current-section*)
        (prog-sym nil)
        (had-fn nil)
        (prev-fn nil)
        (reg-key nil)
        (had-reg nil)
        (prev-reg nil))
    (unwind-protect
         (let ((*package* (find-package :generix.chroma))
               (*current-program* nil)
               (*current-section* nil)
               (forms (%hl-read-all-chroma-forms source-string)))
           (dolist (form forms)
             (cond
               ((and (consp form)
                     (symbolp (car form))
                     (string-equal (symbol-name (car form)) "IN-PACKAGE"))
                nil)
               ((and (consp form)
                     (symbolp (car form))
                     (string-equal (symbol-name (car form)) "DEFCHROMA-PROGRAM"))
                (setf prog-sym (second form)
                      had-fn (and (symbolp prog-sym) (fboundp prog-sym))
                      prev-fn (and had-fn (symbol-function prog-sym))
                      reg-key (string-upcase (normalize-symbol-name prog-sym)))
                (multiple-value-bind (v found) (gethash reg-key *chroma-programs*)
                  (setf prev-reg v had-reg found))
                (eval form))
               (t
                (eval form))))
           (unless (and prog-sym (fboundp prog-sym))
             (error 'chroma-error
                    :format-control "Lifted CHROMA source did not define a DEFCHROMA-PROGRAM."))
           (let* ((prog (funcall prog-sym))
                  (octets (or (program-rom-octets prog)
                              (program-rom-octets (assemble-program prog)))))
             octets))
      ;; Clean restoration of global state
      (setf *active-chroma-program* prev-active
            *current-program* prev-current
            *current-section* prev-section)
      (when reg-key
        (if had-reg
            (setf (gethash reg-key *chroma-programs*) prev-reg)
            (remhash reg-key *chroma-programs*)))
      (when (and prog-sym (symbolp prog-sym))
        (if had-fn
            (setf (symbol-function prog-sym) prev-fn)
            (when (fboundp prog-sym)
              (fmakunbound prog-sym)))))))

(defun chroma-verify-lift-roundtrip (machine &key (stage 2) cdl-flags program-name)
  "Lift MACHINE's active ROM via GBC:LIFT-ROM-TO-CHROMA (:STAGE STAGE,
:SYMBOL-TABLE (GBC:GBC-SYMBOL-TABLE MACHINE)), evaluate & re-assemble the lifted
DEFCHROMA-PROGRAM in memory (restoring *ACTIVE-CHROMA-PROGRAM* and *CURRENT-PROGRAM*
cleanly), and compare byte-for-byte EQUALP against the live ROM octets.
Returns plist:
  (:equal-p BOOL :rom-bytes N :diff-count D :first-diff-offset OFF :stage STAGE :source SRC)."
  (let ((orig-rom (%hl-read-machine-rom machine)))
    (unless (and orig-rom (plusp (length orig-rom)))
      (error 'chroma-error
             :format-control "CHROMA-VERIFY-LIFT-ROUNDTRIP: machine has no loaded ROM."))
    (let* ((rom-len (length orig-rom))
           (flags (%hl-normalize-cdl-flags machine rom-len cdl-flags))
           (temp-name (or program-name
                          (format nil "verify-s~D-tmp-~D" stage (get-internal-real-time))))
           (src (gbc:lift-rom-to-chroma orig-rom flags
                                        :program-name temp-name
                                        :symbol-table (gbc:gbc-symbol-table machine)
                                        :stage stage))
           (rebuilt (%hl-eval-and-assemble-lifted-source src))
           (len-b (length rebuilt))
           (diff-count 0)
           (first-diff nil))
      (dotimes (i (min rom-len len-b))
        (when (/= (aref orig-rom i) (aref rebuilt i))
          (unless first-diff (setf first-diff i))
          (incf diff-count)))
      (when (/= rom-len len-b)
        (unless first-diff (setf first-diff (min rom-len len-b)))
        (incf diff-count (abs (- rom-len len-b))))
      (list :equal-p (and (equalp orig-rom rebuilt) t)
            :rom-bytes rom-len
            :diff-count diff-count
            :first-diff-offset first-diff
            :stage stage
            :source src))))

;;; ---------------------------------------------------------------------------
;;; 5. UI-CHROMA-HACK-LIFTER (Motif HACK->LIFT Panel, Strictly 0-B Idle)
;;; ---------------------------------------------------------------------------

(defconstant +%hl-color-code+    #x2E9E5BFF)
(defconstant +%hl-color-data+    #xD89A2BFF)
(defconstant +%hl-color-unknown+ #x3D4754FF)
(defconstant +%hl-color-ok+      #x22A858FF)
(defconstant +%hl-color-err+     #xC83848FF)

(defparameter *%hl-btn-labels-idle*
  #("CDL ON" "RESET" "LIFT S1" "LIFT S2" "SEND->CODE" "VERIFY 1:1"))

(defparameter *%hl-btn-labels-rec*
  #("CDL OFF" "RESET" "LIFT S1" "LIFT S2" "SEND->CODE" "VERIFY 1:1"))

(defparameter *%hl-btn-keywords*
  #(:cdl-toggle :reset :lift-s1 :lift-s2 :send-to-code :verify))

(defclass ui-chroma-hack-lifter (generix.ui:ui-node)
  ((app               :initarg :app            :initform nil :accessor hack-lifter-app)
   (machine           :initarg :machine        :initform nil :accessor hack-lifter-machine)
   (on-send-to-code   :initarg :on-send-to-code :initform nil :accessor hack-lifter-on-send-to-code)
   (dirty-p           :initform t              :accessor %hl-dirty-p)
   (cached-active-p   :initform nil            :accessor %hl-cached-active-p)
   (cached-header-str :initform "NO ROM"       :accessor %hl-cached-header-str)
   ;; Vector of #(bank-label pct-label code data size)
   (cached-bank-rows  :initform #()            :accessor %hl-cached-bank-rows)
   ;; Discovered routine descriptors + pre-formatted display rows (0-B during idle paint!)
   (routines          :initform nil            :accessor hack-lifter-routines)
   (cached-r-labels   :initform #()            :accessor %hl-cached-routine-labels)
   (selected-index    :initform 0              :accessor hack-lifter-selected-index)
   (cached-sm83-lines :initform #()            :accessor %hl-cached-sm83-lines)
   (cached-chr-lines  :initform #()            :accessor %hl-cached-chroma-lines)
   (cached-sel-hdr    :initform "Select a routine" :accessor %hl-cached-sel-header)
   ;; Lift / verify results
   (last-stage        :initform 2              :accessor hack-lifter-last-stage)
   (last-source       :initform nil            :accessor hack-lifter-last-source)
   (last-verify       :initform nil            :accessor hack-lifter-last-verify)
   (verify-badge-str  :initform "UNVERIFIED"   :accessor %hl-verify-badge-str)
   (verify-badge-ok   :initform :none          :accessor %hl-verify-badge-ok)
   (status-text       :initform "HACK Lifter ready" :accessor hack-lifter-status-text))
  (:default-initargs :focusable-p t :min-w 440 :min-h 320 :weight 1)
  (:documentation "Interactive Motif ROM Disassembler, Bank Heatmap & CHROMA Lifter (0-B idle)."))

(defun %hl-widget-machine (node)
  (%hl-resolve-machine (hack-lifter-machine node) (hack-lifter-app node)))

(defun %hl-format-kb (bytes)
  (if (>= bytes 1024)
      (format nil "~,1FK" (/ (float bytes 0.0d0) 1024.0d0))
      (format nil "~DB" bytes)))

(defun %hl-sync-selected-preview (node)
  "Pre-cache the selected routine's header and SM83/CHROMA preview vectors."
  (let* ((routines (hack-lifter-routines node))
         (n (length routines))
         (idx (if (plusp n)
                  (max 0 (min (1- n) (hack-lifter-selected-index node)))
                  0)))
    (setf (hack-lifter-selected-index node) idx)
    (if (zerop n)
        (setf (%hl-cached-sel-header node) "No routines discovered"
              (%hl-cached-sm83-lines node) #()
              (%hl-cached-chroma-lines node) #())
        (let ((r (nth idx routines)))
          (setf (%hl-cached-sel-header node)
                (format nil "~A  B~2,'0X:$~4,'0X  (~D B) [~A]"
                        (getf r :name) (getf r :bank) (getf r :address)
                        (getf r :size) (getf r :source-tag))
                (%hl-cached-sm83-lines node)
                (coerce (or (getf r :preview-sm83) nil) 'simple-vector)
                (%hl-cached-chroma-lines node)
                (coerce (or (getf r :preview-chroma) nil) 'simple-vector))))))

(defun %hack-lifter-refresh (node)
  "Refresh cached CDL bank heatmap, routine list, and preview vectors.
Called ONLY when dirty-p is true or after an explicit user action (0 B idle)."
  (let ((m (%hl-widget-machine node)))
    (if (and m (gbc:gbc-open-p m))
        (multiple-value-bind (banks total) (gbc:cdl-bank-coverage-summary m)
          (let* ((active (gbc:gbc-cdl-active-p m))
                 (code (or (getf total :code) 0))
                 (data (or (getf total :data) 0))
                 (pct  (or (getf total :coverage-pct) 0.0d0))
                 (brows (make-array (length banks)))
                 (routines (chroma-discover-routines m :max-routines 48))
                 (rlabels (make-array (length routines))))
            (loop for b in banks
                  for i from 0
                  do (setf (aref brows i)
                           (vector (format nil "B~2,'0X" (getf b :bank))
                                   (format nil "~5,1F%" (getf b :coverage-pct))
                                   (getf b :code)
                                   (getf b :data)
                                   (max 1 (getf b :size)))))
            (loop for r in routines
                  for i from 0
                  do (setf (aref rlabels i)
                           (format nil "~2,'0X:$~4,'0X ~A"
                                   (getf r :bank) (getf r :address) (getf r :name))))
            (setf (%hl-cached-active-p node) active
                  (%hl-cached-header-str node)
                  (format nil "CODE ~A  DATA ~A  ~,1F%"
                          (%hl-format-kb code) (%hl-format-kb data) pct)
                  (%hl-cached-bank-rows node) brows
                  (hack-lifter-routines node) routines
                  (%hl-cached-routine-labels node) rlabels)
            (%hl-sync-selected-preview node)))
        (setf (%hl-cached-active-p node) nil
              (%hl-cached-header-str node) "NO MACHINE"
              (%hl-cached-bank-rows node) #()
              (hack-lifter-routines node) nil
              (%hl-cached-routine-labels node) #()
              (%hl-cached-sel-header node) "No GBC machine attached"
              (%hl-cached-sm83-lines node) #()
              (%hl-cached-chroma-lines node) #())))
  (setf (%hl-dirty-p node) nil)
  node)

(defun %hl-ensure-cache (node)
  "Refresh cache ONLY when dirty-p is non-nil; allocates 0 bytes when clean."
  (when (%hl-dirty-p node)
    (%hack-lifter-refresh node))
  nil)

(defun %hl-set-status (node text)
  (setf (hack-lifter-status-text node) text)
  (let ((app (hack-lifter-app node)))
    (when (and app
               (typep app 'gbc:gbc-studio-app)
               (fboundp '(setf gbc:studio-status-message)))
      (funcall #'(setf gbc:studio-status-message) text app)))
  text)

(defun %hl-do-lift (node stage)
  (let ((m (%hl-widget-machine node)))
    (unless (and m (gbc:gbc-open-p m))
      (%hl-set-status node "No open GBC machine to lift")
      (generix.ui:ui-invalidate node)
      (return-from %hl-do-lift nil))
    (let ((rom (%hl-read-machine-rom m)))
      (unless (and rom (plusp (length rom)))
        (%hl-set-status node "No ROM loaded to lift")
        (generix.ui:ui-invalidate node)
        (return-from %hl-do-lift nil))
      (let* ((flags (%hl-normalize-cdl-flags m (length rom) nil))
             (src (gbc:lift-rom-to-chroma rom flags
                                          :symbol-table (gbc:gbc-symbol-table m)
                                          :stage stage)))
        (setf (hack-lifter-last-stage node) stage
              (hack-lifter-last-source node) src
              (%hl-dirty-p node) t)
        (%hl-set-status node (format nil "Lifted Stage-~D CHROMA (~D chars)" stage (length src)))
        (generix.ui:ui-invalidate node)
        src))))

(defun %hl-do-send-to-code (node)
  (let ((src (or (hack-lifter-last-source node)
                 (%hl-do-lift node (or (hack-lifter-last-stage node) 2)))))
    (unless src
      (return-from %hl-do-send-to-code nil))
    (let ((app (hack-lifter-app node))
          (dispatched nil))
      (when (and app (fboundp 'gbc:gbc-studio-send-to-code))
        (funcall 'gbc:gbc-studio-send-to-code app src)
        (setf dispatched t))
      (when (hack-lifter-on-send-to-code node)
        (funcall (hack-lifter-on-send-to-code node) src)
        (setf dispatched t))
      (%hl-set-status node
                      (if dispatched
                          (format nil "Sent Stage-~D source (~D chars) -> HACK CODE"
                                  (hack-lifter-last-stage node) (length src))
                          (format nil "Stage-~D source ready (~D chars; no CODE host)"
                                  (hack-lifter-last-stage node) (length src))))
      (generix.ui:ui-invalidate node)
      src)))

(defun %hl-do-verify (node)
  (let ((m (%hl-widget-machine node)))
    (unless (and m (gbc:gbc-open-p m))
      (%hl-set-status node "No open GBC machine to verify")
      (generix.ui:ui-invalidate node)
      (return-from %hl-do-verify nil))
    (let* ((stage (or (hack-lifter-last-stage node) 2))
           (res (chroma-verify-lift-roundtrip m :stage stage))
           (ok (getf res :equal-p)))
      (setf (hack-lifter-last-verify node) res
            (hack-lifter-last-source node) (getf res :source)
            (%hl-verify-badge-ok node) (if ok :ok :err)
            (%hl-verify-badge-str node)
            (if ok
                "1:1 OK"
                (format nil "DIFF ~D" (getf res :diff-count))))
      (%hl-set-status node
                      (if ok
                          (format nil "VERIFY 1:1 PASSED: Stage-~D ~D B bit-identical"
                                  stage (getf res :rom-bytes))
                          (format nil "VERIFY DIFF: ~D byte(s) differ @ $~X"
                                  (getf res :diff-count)
                                  (or (getf res :first-diff-offset) 0))))
      (generix.ui:ui-invalidate node)
      res)))

;; Pure geometric layout helpers shared by UI-RENDER and UI-HANDLE-POINTER

(defun %hack-lifter-button-rect (node idx)
  "Node-local (VALUES x y w h) for toolbar button IDX (0..5)."
  (let* ((pad 8)
         (gap 4)
         (w (max 360 (generix.ui:ui-w node)))
         (bw (max 52 (floor (- w (* 2 pad) (* 5 gap)) 6))))
    (values (+ pad (* idx (+ bw gap))) 28 bw 22)))

(defun %hack-lifter-heatmap-height (node)
  (let ((nb (min 4 (length (%hl-cached-bank-rows node)))))
    (+ 16 (* (max 1 nb) 15))))

(defun %hack-lifter-split-y (node)
  (+ 56 (%hack-lifter-heatmap-height node) 6))

(defun %hack-lifter-routine-rect (node row-idx)
  (let* ((sy (%hack-lifter-split-y node))
         (w (max 360 (generix.ui:ui-w node)))
         (list-w (max 132 (min 180 (floor (* w 34) 100)))))
    (values 8 (+ sy 18 (* row-idx 16)) list-w 15)))

(defmethod generix.ui:ui-render ((node ui-chroma-hack-lifter) canvas theme root)
  (%hl-ensure-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (active (%hl-cached-active-p node))
         (brows (%hl-cached-bank-rows node))
         (rlabels (%hl-cached-routine-labels node))
         (labels (if active *%hl-btn-labels-rec* *%hl-btn-labels-idle*)))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    ;; Header line: title + REC/IDLE badge + coverage + 1:1 badge
    (generix.canvas:canvas-draw-text
     canvas "HACK LIFTER" (+ dx 8) (+ dy 8)
     (generix.theme:theme-syn-kw theme) :font :mono-bold)
    (let ((badge-bg (if active +%hl-color-ok+ +%hl-color-unknown+)))
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx 104) (+ dy 6) 36 16 badge-bg
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr) :bevel 1)
      (generix.canvas:canvas-draw-text
       canvas (if active "REC" "IDLE") (+ dx 110) (+ dy 8) #xF8F8FFFF :font :mono-small))
    (when (> w 260)
      (generix.canvas:canvas-draw-text
       canvas (%hl-cached-header-str node) (+ dx 148) (+ dy 8) fg :font :mono-small))
    (when (> w 380)
      (let* ((vstate (%hl-verify-badge-ok node))
             (vbg (case vstate
                    (:ok +%hl-color-ok+)
                    (:err +%hl-color-err+)
                    (otherwise +%hl-color-unknown+))))
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx w -84) (+ dy 6) 76 16 vbg
         (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr) :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (%hl-verify-badge-str node) (+ dx w -78) (+ dy 8) #xF8F8FFFF :font :mono-small)))
    ;; 6 Clickable toolbar buttons
    (dotimes (i 6)
      (multiple-value-bind (bx by bw bh) (%hack-lifter-button-rect node i)
        (let* ((px (+ dx bx))
               (py (+ dy by))
               (hi-p (and (= i 0) active))
               (bg (if hi-p
                       (generix.theme:bevel-ramp-base ar)
                       (generix.theme:bevel-ramp-base cr)))
               (bfg (if hi-p
                        (generix.theme:bevel-ramp-fg ar)
                        (generix.theme:bevel-ramp-fg cr))))
          (generix.canvas:canvas-fill-bevel-rect
           canvas px py bw bh bg
           (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr) :bevel 1)
          (generix.canvas:canvas-draw-text
           canvas (svref labels i) (+ px 4) (+ py 5) bfg :font :mono-small))))
    ;; Per-bank CDL coverage heatmap
    (let* ((hm-y (+ dy 56))
           (nb (min 4 (length brows)))
           (bar-x (+ dx 38))
           (pct-w 50)
           (bar-w (max 40 (- w 38 pct-w 14))))
      ;; Legend
      (generix.canvas:canvas-fill-rect canvas (+ dx 8) (+ hm-y 2) 8 8 +%hl-color-code+)
      (generix.canvas:canvas-draw-text canvas "CODE" (+ dx 20) hm-y fg :font :mono-small)
      (generix.canvas:canvas-fill-rect canvas (+ dx 62) (+ hm-y 2) 8 8 +%hl-color-data+)
      (generix.canvas:canvas-draw-text canvas "DATA" (+ dx 74) hm-y fg :font :mono-small)
      (generix.canvas:canvas-fill-rect canvas (+ dx 116) (+ hm-y 2) 8 8 +%hl-color-unknown+)
      (generix.canvas:canvas-draw-text canvas "UNK" (+ dx 128) hm-y fg :font :mono-small)
      (if (zerop nb)
          (generix.canvas:canvas-draw-text
           canvas "Click CDL ON and step frames to record bank coverage"
           (+ dx 8) (+ hm-y 16) (generix.theme:theme-warn-fg theme) :font :mono-small)
          (dotimes (i nb)
            (let* ((row (aref brows i))
                   (blbl (svref row 0))
                   (plbl (svref row 1))
                   (code (svref row 2))
                   (data (svref row 3))
                   (sz   (svref row 4))
                   (ry (+ hm-y 15 (* i 15)))
                   (cw (min bar-w (floor (* code bar-w) sz)))
                   (dw (min (- bar-w cw) (floor (* data bar-w) sz))))
              (when (and (plusp code) (zerop cw)) (setf cw 1))
              (when (and (plusp data) (zerop dw) (< cw bar-w)) (setf dw 1))
              (generix.canvas:canvas-draw-text canvas blbl (+ dx 8) (+ ry 1) fg :font :mono-small)
              (generix.canvas:canvas-fill-rect canvas bar-x (+ ry 1) bar-w 11 +%hl-color-unknown+)
              (when (plusp cw)
                (generix.canvas:canvas-fill-rect canvas bar-x (+ ry 1) cw 11 +%hl-color-code+))
              (when (plusp dw)
                (generix.canvas:canvas-fill-rect canvas (+ bar-x cw) (+ ry 1) dw 11 +%hl-color-data+))
              (generix.canvas:canvas-draw-text
               canvas plbl (+ bar-x bar-w 6) (+ ry 1) fg :font :mono-small)))))
    ;; Lower split: Discovered routine list (left) + Side-by-side SM83 & CHROMA preview (right)
    (let* ((sy (+ dy (%hack-lifter-split-y node)))
           (footer-h 20)
           (panel-h (max 40 (- (+ dy h (- footer-h)) sy 4)))
           (list-w (max 132 (min 180 (floor (* w 34) 100))))
           (prev-x (+ dx 8 list-w 6))
           (prev-w (max 120 (- w list-w 22)))
           (half-w (floor (- prev-w 6) 2))
           (max-rows (max 1 (floor (- panel-h 18) 16))))
      ;; Routine list box
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx 8) sy list-w panel-h #x141A24FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas "ROUTINES" (+ dx 12) (+ sy 3)
       (generix.theme:theme-syn-def theme) :font :mono-small)
      (let ((nr (min max-rows (length rlabels)))
            (sel (hack-lifter-selected-index node)))
        (dotimes (i nr)
          (let ((ry (+ sy 18 (* i 16))))
            (when (= i sel)
              (generix.canvas:canvas-fill-rect
               canvas (+ dx 10) ry (max 1 (- list-w 4)) 15 #x284868FF))
            (generix.canvas:canvas-draw-text
             canvas (aref rlabels i) (+ dx 12) (+ ry 2)
             (if (= i sel) #xF8F8FFFF fg) :font :mono-small))))
      ;; Side-by-side SM83 | CHROMA preview box
      (generix.canvas:canvas-fill-bevel-rect
       canvas prev-x sy prev-w panel-h #x121720FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas (%hl-cached-sel-header node) (+ prev-x 6) (+ sy 3)
       (generix.theme:theme-syn-def theme) :font :mono-small)
      ;; Divider between SM83 and CHROMA columns
      (generix.canvas:canvas-fill-rect
       canvas (+ prev-x half-w 2) (+ sy 18) 1 (max 1 (- panel-h 20))
       (generix.theme:theme-hairline theme))
      (let* ((sm83 (%hl-cached-sm83-lines node))
             (chrs (%hl-cached-chroma-lines node))
             (nlines (min max-rows (max (length sm83) (length chrs)))))
        (dotimes (i nlines)
          (let ((ry (+ sy 18 (* i 16))))
            (when (< i (length sm83))
              (generix.canvas:canvas-draw-text
               canvas (aref sm83 i) (+ prev-x 6) (+ ry 2) fg :font :mono-small))
            (when (< i (length chrs))
              (generix.canvas:canvas-draw-text
               canvas (aref chrs i) (+ prev-x half-w 8) (+ ry 2)
               (generix.theme:theme-syn-str theme) :font :mono-small))))))
    ;; Footer status line + Wave 7 ->PATCH routine promotion pill
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 4) (+ dy h -20) (max 1 (- w 8)) 1 (generix.theme:theme-hairline theme))
    (generix.canvas:canvas-draw-text
     canvas (hack-lifter-status-text node) (+ dx 8) (+ dy h -16) fg :font :mono-small)
    (when (and (> w 240) (plusp (length rlabels)))
      (let ((px (+ dx w -72))
            (py (+ dy h -18)))
        (generix.canvas:canvas-fill-bevel-rect
         canvas px py 64 16 (generix.theme:bevel-ramp-base cr)
         (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr) :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas "->PATCH" (+ px 6) (+ py 2) (generix.theme:bevel-ramp-fg cr) :font :mono-small)))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-hack-lifter) (button (eql 272)))
  (values :select "Click CDL ON/OFF, RESET, LIFT S1/S2, SEND->CODE, VERIFY 1:1, or routine row"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-hack-lifter) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (%hl-ensure-cache node)
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. Toolbar buttons
      (dotimes (i 6)
        (multiple-value-bind (bx by bw bh) (%hack-lifter-button-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (let ((m (%hl-widget-machine node)))
              (ecase (svref *%hl-btn-keywords* i)
                (:cdl-toggle
                 (when (and m (gbc:gbc-open-p m))
                   (if (gbc:gbc-cdl-active-p m)
                       (progn (gbc:gbc-cdl-stop m) (%hl-set-status node "CDL stopped"))
                       (progn (gbc:gbc-cdl-start m) (%hl-set-status node "CDL recording")))
                   (setf (%hl-dirty-p node) t)
                   (generix.ui:ui-invalidate node)))
                (:reset
                 (when (and m (gbc:gbc-open-p m))
                   (gbc:gbc-cdl-reset m)
                   (%hl-set-status node "CDL coverage reset")
                   (setf (%hl-dirty-p node) t)
                   (generix.ui:ui-invalidate node)))
                (:lift-s1 (%hl-do-lift node 1))
                (:lift-s2 (%hl-do-lift node 2))
                (:send-to-code (%hl-do-send-to-code node))
                (:verify (%hl-do-verify node))))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 2. Discovered routine rows
      (let ((nr (min 12 (length (hack-lifter-routines node)))))
        (dotimes (i nr)
          (multiple-value-bind (rx ry rw rh) (%hack-lifter-routine-rect node i)
            (when (and (<= rx lx) (< lx (+ rx rw)) (<= ry ly) (< ly (+ ry rh)))
              (setf (hack-lifter-selected-index node) i)
              (%hl-sync-selected-preview node)
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; 3. Wave 7 ->PATCH footer promotion pill
      (let* ((w (generix.ui:ui-w node))
             (h (generix.ui:ui-h node))
             (routines (hack-lifter-routines node))
             (sel (hack-lifter-selected-index node))
             (app (hack-lifter-app node)))
        (when (and app (> w 240) (<= 0 sel (1- (length routines)))
                   (<= (- w 72) lx) (< lx (- w 8))
                   (<= (- h 18) ly) (< ly (- h 2)))
          (let ((r (nth sel routines)))
            (when (and r (fboundp 'chroma-promote-routine-to-patch))
              (chroma-promote-routine-to-patch app (getf r :address)
                                               :bank (or (getf r :bank) -1)
                                               :label (getf r :name))
              (%hl-set-status node (format nil "Promoted ~A to HACK -> PATCH" (getf r :name)))
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t))))))))
