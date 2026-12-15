;;;; Live Generix GBC Studio Bridge, Hot-Patching, Live Eval, MCP Extension Tools,
;;;; and Desktop Commands for CHROMA (Phase 2A Track 4).
;;;;
;;;; Connects pure-Lisp CHROMA compilation directly to live SameBoy / mock GBC
;;;; machines in Generix GBC Studio with zero external tools and zero temp files.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Internal Dynamic Context & JSON Helpers
;;; ---------------------------------------------------------------------------

(defvar *%chroma-eval-machine* nil
  "Dynamically bound target GBC-MACHINE during CHROMA-EVAL-FORM / MCP tool execution.")

(defvar *%chroma-eval-studio* nil
  "Dynamically bound target GBC-STUDIO-APP during CHROMA-EVAL-FORM / MCP tool execution.")

(defun %jobj (&rest pairs)
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash (if (stringp k) k (string-downcase (symbol-name k))) ht) v))
    ht))

(defun %jarr (&rest elements)
  (coerce elements 'vector))

(defun %jbool (val)
  (if val t :false))

(defun %schema-obj (properties &key required)
  (let ((ht (%jobj "type" "object"
                   "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if (and found-p (not (null v))) v default))
      default))

(defun %signal-invalid-params (fmt &rest args)
  (let* ((msg (apply #'format nil fmt args))
         (pkg (find-package :generix.gbc-studio))
         (cond-sym (and pkg (find-symbol "%MCP-INVALID-PARAMS" pkg))))
    (if (and cond-sym (find-class cond-sym nil))
        (error cond-sym :message msg)
        (error 'chroma-error :format-control "~A" :format-arguments (list msg)))))

;;; ---------------------------------------------------------------------------
;;; 2. Target Machine, Studio, Program & Color Helpers
;;; ---------------------------------------------------------------------------

(defun %resolve-target-studio (&optional studio)
  (or studio
      *%chroma-eval-studio*
      (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)))

(defun %resolve-target-machine (&key machine studio (error-p t))
  (let ((st (%resolve-target-studio studio)))
    (or machine
        *%chroma-eval-machine*
        (and st (fboundp 'gbc:studio-machine) (gbc:studio-machine st))
        (when error-p
          (error 'chroma-error
                 :format-control "No target GBC machine or active GBC Studio available.")))))

(defun %refresh-studio-ui (studio status-message)
  "Refresh GBC Studio UI status, revision, and widgets when STUDIO is live."
  (when (and studio (fboundp 'gbc:studio-status-message))
    (ignore-errors
      (setf (gbc:studio-status-message studio) status-message)
      (let* ((pkg (find-package :generix.gbc-studio))
             (bump (and pkg (find-symbol "%STUDIO-BUMP-REVISION" pkg)))
             (sync (and pkg (find-symbol "%STUDIO-SYNC" pkg))))
        (when (and bump (fboundp bump))
          (funcall bump studio))
        (when (and sync (fboundp sync))
          (funcall sync studio :force t)))))
  studio)

(defun %find-section-ci (section-name program)
  "Find SECTION-NAME in PROGRAM using exact match first, then case-insensitive fallback."
  (unless program
    (error 'chroma-error :format-control "No CHROMA program provided."))
  (let ((target (normalize-symbol-name section-name)))
    (or (find target (program-sections program) :key #'section-name :test #'string=)
        (find target (program-sections program) :key #'section-name :test #'string-equal))))

(defun %ensure-assembled (program)
  (when (and (null (program-rom-octets program))
             (fboundp 'assemble-program))
    (funcall 'assemble-program program))
  program)

(defun %program-matches-machine-p (prog machine)
  "Return T when PROG's assembled ROM matches the ROM currently loaded in MACHINE."
  (when (and prog (typep prog 'chroma-program) (program-rom-octets prog)
             machine (gbc:gbc-open-p machine))
    (let* ((prom (program-rom-octets prog))
           (plen (length prom))
           (mlen (gbc:gbc-region-size machine :rom)))
      (and (= plen mlen)
           (>= mlen #x0150)
           (equalp (subseq prom #x0134 #x0150)
                   (gbc:gbc-read-region machine :rom #x0134 28))))))

(defun %machine-has-external-rom-p (machine)
  "Return T when MACHINE currently has a loaded ROM (not an empty/default mock machine)."
  (when (and machine (gbc:gbc-open-p machine))
    (let ((crc (gbc:gbc-rom-crc32 machine))
          (title (or (gbc:gbc-rom-title machine) "")))
      (and (integerp crc) (plusp crc)
           (not (member title '("" "NO-ROM" "MOCK-GBC-TEST") :test #'string-equal))))))

(defun %resolve-chroma-program (program-or-name &key (rebuild-if-builder t) machine (allow-demo-fallback t))
  "Resolve PROGRAM-OR-NAME (a CHROMA-PROGRAM, builder thunk, registered name, or NIL)
into an assembled CHROMA-PROGRAM. When MACHINE is provided and PROGRAM-OR-NAME is NIL,
refuses to silently substitute CHROMA-DEMO or a mismatched *ACTIVE-CHROMA-PROGRAM* for
an unrelated loaded ROM."
  (let ((prog
          (cond
            ((null program-or-name)
             (cond
               (*active-chroma-program*
                (when (and machine (%machine-has-external-rom-p machine)
                           (not (%program-matches-machine-p *active-chroma-program* machine)))
                  (error 'chroma-error
                         :format-control "Loaded ROM (~A) does not match active CHROMA program (~A). Run chroma_compile or pass explicit 'program'."
                         :format-arguments (list (or (gbc:gbc-rom-title machine) "unknown")
                                                 (program-name *active-chroma-program*))))
                *active-chroma-program*)
               ((or (not allow-demo-fallback)
                    (and machine (%machine-has-external-rom-p machine)))
                (error 'chroma-error
                       :format-control "No active CHROMA program for loaded ROM (~A). Run chroma_compile to compile/load a CHROMA program, or pass an explicit 'program' argument."
                       :format-arguments (list (or (and machine (gbc:gbc-rom-title machine)) "unknown"))))
               (t
                (let ((demo (find-chroma-program "CHROMA-DEMO")))
                  (cond
                    ((functionp demo) (funcall demo))
                    ((typep demo 'chroma-program) demo)
                    (t (error 'chroma-error
                              :format-control "No active CHROMA program and CHROMA-DEMO is not registered.")))))))
            ((typep program-or-name 'chroma-program)
             program-or-name)
            ((functionp program-or-name)
             (funcall program-or-name))
            ((or (stringp program-or-name) (symbolp program-or-name))
             (let* ((norm (normalize-symbol-name program-or-name))
                    (entry (find-chroma-program norm)))
               (cond
                 ((and (not rebuild-if-builder)
                       *active-chroma-program*
                       (string-equal (program-name *active-chroma-program*) norm))
                  *active-chroma-program*)
                 ((functionp entry)
                  (funcall entry))
                 ((typep entry 'chroma-program)
                  entry)
                 ((and *active-chroma-program*
                       (string-equal (program-name *active-chroma-program*) norm))
                  *active-chroma-program*)
                 ((and (symbolp program-or-name) (fboundp program-or-name))
                  (let ((res (funcall program-or-name)))
                    (unless (typep res 'chroma-program)
                      (error 'chroma-error
                             :format-control "Function ~S did not return a CHROMA-PROGRAM (got ~S)."
                             :format-arguments (list program-or-name res)))
                    res))
                 (t
                  (error 'chroma-error
                         :format-control "Unknown CHROMA program: ~S"
                         :format-arguments (list program-or-name))))))
            (t
             (error 'chroma-error
                    :format-control "Invalid CHROMA program designator: ~S"
                    :format-arguments (list program-or-name))))))
    (unless (typep prog 'chroma-program)
      (error 'chroma-error
             :format-control "CHROMA program builder did not produce a CHROMA-PROGRAM: ~S"
             :format-arguments (list prog)))
    (%ensure-assembled prog)))

(defun %coerce-color-rgb555 (spec)
  "Convert a color specification into a 15-bit CGB RGB555 integer."
  (cond
    ((fboundp 'parse-color-rgb555)
     (logand (funcall 'parse-color-rgb555 spec) #x7FFF))
    ((integerp spec)
     (logand spec #x7FFF))
    ((stringp spec)
     (let* ((s (string-trim '(#\Space #\Tab) spec))
            (hex (cond ((and (plusp (length s)) (char= (char s 0) #\#)) (subseq s 1))
                       ((and (plusp (length s)) (char= (char s 0) #\$)) (subseq s 1))
                       ((and (>= (length s) 2) (string-equal (subseq s 0 2) "0x")) (subseq s 2))
                       (t s))))
       (cond
         ((= (length hex) 6)
          (let* ((val (parse-integer hex :radix 16))
                 (r (ldb (byte 8 16) val))
                 (g (ldb (byte 8 8) val))
                 (b (ldb (byte 8 0) val)))
            (logior (ash r -3) (ash (ash g -3) 5) (ash (ash b -3) 10))))
         ((= (length hex) 4)
          (logand (parse-integer hex :radix 16) #x7FFF))
         (t (error 'chroma-error
                   :format-control "Invalid hex color spec: ~S"
                   :format-arguments (list spec))))))
    ((and (listp spec) (= (length spec) 3) (every #'integerp spec))
     (destructuring-bind (r g b) spec
       (logior (ash (logand r #xFF) -3)
               (ash (ash (logand g #xFF) -3) 5)
               (ash (ash (logand b #xFF) -3) 10))))
    (t (error 'chroma-error
              :format-control "Invalid color specification: ~S"
              :format-arguments (list spec)))))

(defun %rgb555->hex (rgb555)
  (let* ((r5 (ldb (byte 5 0) rgb555))
         (g5 (ldb (byte 5 5) rgb555))
         (b5 (ldb (byte 5 10) rgb555))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (format nil "#~2,'0X~2,'0X~2,'0X" r g b)))

(defun %normalize-palette-kind (kind)
  (cond
    ((eq kind :bg) :bg)
    ((eq kind :obj) :obj)
    ((and (stringp kind) (string-equal kind "bg")) :bg)
    ((and (stringp kind) (string-equal kind "obj")) :obj)
    ((and (symbolp kind) (string-equal (symbol-name kind) "BG")) :bg)
    ((and (symbolp kind) (string-equal (symbol-name kind) "OBJ")) :obj)
    (t (error 'chroma-error
              :format-control "Invalid palette kind ~S (expected :BG or :OBJ)."
              :format-arguments (list kind)))))

;;; ---------------------------------------------------------------------------
;;; 3. Live Compilation, Loading & Hot-Patching
;;; ---------------------------------------------------------------------------

(defun chroma-compile-and-load (program-or-name &key studio machine restore-slot save-before-reload)
  "Compile (or re-build) PROGRAM-OR-NAME and load its ROM octets and symbol table
directly into MACHINE or STUDIO without creating temporary files.
Optionally saves state into SAVE-BEFORE-RELOAD before loading, and restores
RESTORE-SLOT afterward. Returns the assembled CHROMA-PROGRAM."
  (let* ((prog (%resolve-chroma-program program-or-name :rebuild-if-builder t))
         (octets (program-rom-octets prog))
         (st (%resolve-target-studio studio))
         (m (%resolve-target-machine :machine machine :studio st :error-p t)))
    (unless (and octets (plusp (length octets)))
      (error 'chroma-error
             :format-control "CHROMA program ~A produced empty ROM octets."
             :format-arguments (list (program-name prog))))
    (when save-before-reload
      (gbc:gbc-save-state m (string save-before-reload)))
    (gbc:gbc-load-rom-octets m octets :title (program-title prog))
    (when (program-symbol-table prog)
      (setf (gbc:gbc-symbol-table m) (program-symbol-table prog)))
    (setf *active-chroma-program* prog)
    (when restore-slot
      (gbc:gbc-load-state m (string restore-slot)))
    (when (and st (or studio (eq m (gbc:studio-machine st))))
      (%refresh-studio-ui
       st
       (format nil "CHROMA loaded ~A (~:D B, ~,1F ms)"
               (program-name prog) (length octets) (program-compile-time-ms prog))))
    prog))

(defun chroma-hot-patch-palette (machine kind palette-index colors)
  "Live-patch 4 CGB palette entries into KIND (:BG or :OBJ) PALETTE-INDEX (0..7)
directly in MACHINE's palette RAM with ZERO emulator reset.
Also updates any matching CHROMA-PALETTE-ASSET on *ACTIVE-CHROMA-PROGRAM*.
Returns the 8 written little-endian bytes."
  (let ((norm-kind (%normalize-palette-kind kind)))
    (unless (and (integerp palette-index) (<= 0 palette-index 7))
      (error 'chroma-error
             :format-control "palette-index must be an integer in 0..7, got ~S."
             :format-arguments (list palette-index)))
    (let ((color-list (cond
                        ((listp colors) colors)
                        ((vectorp colors) (coerce colors 'list))
                        (t (error 'chroma-error
                                  :format-control "colors must be a sequence of 4 color specs, got ~S."
                                  :format-arguments (list colors))))))
      (unless (= (length color-list) 4)
        (error 'chroma-error
               :format-control "Expected exactly 4 colors for CGB palette, got ~D."
               :format-arguments (list (length color-list))))
      (let ((rgb555 (make-array 4 :initial-element 0))
            (bytes (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
            (region (ecase norm-kind (:bg :bgp) (:obj :obp))))
        (loop for i from 0 below 4
              for c in color-list
              for val = (%coerce-color-rgb555 c)
              do (setf (aref rgb555 i) val
                       (aref bytes (* i 2)) (ldb (byte 8 0) val)
                       (aref bytes (1+ (* i 2))) (ldb (byte 8 8) val)))
        (gbc:gbc-write-region machine region (* palette-index 8) bytes)
        (when *active-chroma-program*
          (dolist (pal (program-palettes *active-chroma-program*))
            (when (and (eq (palette-asset-kind pal) norm-kind)
                       (= (palette-asset-index pal) palette-index))
              (setf (slot-value pal 'colors-rgb555) (copy-seq rgb555)))))
        (let ((st (%resolve-target-studio)))
          (when (and st (eq machine (gbc:studio-machine st)))
            (%refresh-studio-ui
             st
             (format nil "Hot-patched ~A palette #~D" (string-upcase (symbol-name norm-kind)) palette-index))))
        bytes))))

(defun chroma-hot-patch-section (program section-name new-section machine)
  "Attempt an in-place zero-reset ROM hot-patch of SECTION-NAME in PROGRAM with
NEW-SECTION on live MACHINE via TRY-PATCH-SECTION.
When NEW-SECTION fits within the existing slot capacity, writes the patched bytes
directly into MACHINE's :ROM region and updates PROGRAM-ROM-OCTETS in place,
returning (VALUES :PATCHED ROM-OFFSET BANK ADDR BYTE-LENGTH).
When it exceeds slot capacity, returns (VALUES :RELOAD-REQUIRED NIL NIL NIL NIL)."
  (unless (fboundp 'try-patch-section)
    (error 'chroma-error :format-control "Linker TRY-PATCH-SECTION is not loaded."))
  (let* ((prog (%resolve-chroma-program program :rebuild-if-builder nil))
         (old-sec (%find-section-ci section-name prog))
         (canonical-name (if old-sec (section-name old-sec) (normalize-symbol-name section-name))))
    (multiple-value-bind (patched-bytes rom-offset bank addr ok-p)
        (funcall 'try-patch-section prog canonical-name new-section)
      (cond
        ((and ok-p patched-bytes (integerp rom-offset))
         (gbc:gbc-write-region machine :rom rom-offset patched-bytes)
         (let ((rom (program-rom-octets prog)))
           (when (and rom (<= (+ rom-offset (length patched-bytes)) (length rom)))
             (replace rom patched-bytes :start1 rom-offset)))
         (let ((st (%resolve-target-studio)))
           (when (and st (eq machine (gbc:studio-machine st)))
             (%refresh-studio-ui
              st
              (format nil "Hot-patched section ~A ($~2,'0X:$~4,'0X, ~D B)"
                      canonical-name bank addr (length patched-bytes)))))
         (values :patched rom-offset bank addr (length patched-bytes)))
        (t
         (values :reload-required nil nil nil nil))))))

;;; ---------------------------------------------------------------------------
;;; 4. Safe Live CHROMA Form Evaluation
;;; ---------------------------------------------------------------------------

(defun %read-chroma-forms-safe (source)
  "Read all top-level Lisp forms from SOURCE string in package :GENERIX.CHROMA
with *READ-EVAL* strictly disabled."
  (let ((*package* (find-package :generix.chroma))
        (*read-eval* nil)
        (eof (gensym "EOF")))
    (with-input-from-string (in source)
      (loop for form = (read in nil eof)
            until (eq form eof)
            collect form))))

(defun %head-named-p (form expected-name)
  (and (consp form)
       (symbolp (car form))
       (string-equal (symbol-name (car form)) expected-name)))

(defun %eval-color-list-arg (arg)
  "Extract a color sequence from a DEFPALETTE form's COLORS argument whether
written unquoted (\"#FFF\" ...), quoted '(\"#FFF\" ...), or as a Lisp form."
  (cond
    ((and (consp arg) (eq (car arg) 'quote))
     (second arg))
    ((and (consp arg) (member (car arg) '(list vector)))
     (eval arg))
    ((or (listp arg) (vectorp arg))
     arg)
    (t (eval arg))))

(defun %eval-single-chroma-form (form machine studio program)
  (cond
    ;; 1. Live zero-reset palette tweak: (defpalette name kind index colors ...)
    ((%head-named-p form "DEFPALETTE")
     (destructuring-bind (name kind index colors &rest rest) (cdr form)
       (declare (ignore rest))
       (let* ((m (%resolve-target-machine :machine machine :studio studio :error-p t))
              (resolved-kind (if (or (keywordp kind) (stringp kind)) kind (eval kind)))
              (resolved-index (if (integerp index) index (eval index)))
              (resolved-colors (%eval-color-list-arg colors))
              (bytes (chroma-hot-patch-palette m resolved-kind resolved-index resolved-colors)))
         (list :action :palette-patched
               :name (normalize-symbol-name name)
               :kind (%normalize-palette-kind resolved-kind)
               :index resolved-index
               :bytes bytes))))

    ;; 2. Full program definition: (defchroma-program name (...) ...)
    ((%head-named-p form "DEFCHROMA-PROGRAM")
     (let ((prog-name (second form)))
       (eval form)
       (let ((m (%resolve-target-machine :machine machine :studio studio :error-p nil)))
         (if m
             (let ((prog (chroma-compile-and-load prog-name :machine m :studio studio)))
               (list :action :program-loaded
                     :name (program-name prog)
                     :title (program-title prog)
                     :rom-bytes (length (program-rom-octets prog))
                     :compile-time-ms (program-compile-time-ms prog)
                     :program prog))
             (let ((prog (%resolve-chroma-program prog-name :rebuild-if-builder t)))
               (setf *active-chroma-program* prog)
               (list :action :program-compiled
                     :name (program-name prog)
                     :title (program-title prog)
                     :rom-bytes (length (program-rom-octets prog))
                     :compile-time-ms (program-compile-time-ms prog)
                     :program prog))))))

    ;; 3. Section hot-patch: (defproc name (...) ...) / (defdata name (...) ...)
    ((or (%head-named-p form "DEFPROC") (%head-named-p form "DEFDATA"))
     (let* ((sec-name (second form))
            (prog (or program *active-chroma-program*))
            (old-sec (and prog (%find-section-ci sec-name prog)))
            (m (%resolve-target-machine :machine machine :studio studio :error-p nil)))
       (if (and prog old-sec m)
           (let* ((tmp (with-chroma-program (p "HOT-PATCH-TMP")
                         (eval form)))
                  (new-sec (or (%find-section-ci sec-name tmp)
                               (first (program-sections tmp)))))
             (unless new-sec
               (error 'chroma-error
                      :format-control "Evaluating ~S produced no CHROMA section."
                      :format-arguments (list sec-name)))
             (multiple-value-bind (status rom-offset bank addr byte-len)
                 (chroma-hot-patch-section prog (section-name old-sec) new-sec m)
               (if (eq status :patched)
                   (list :action :section-patched
                         :section (section-name old-sec)
                         :rom-offset rom-offset
                         :bank bank
                         :address addr
                         :byte-length byte-len)
                   (list :action :reload-required
                         :section (section-name old-sec)
                         :slot-capacity (section-slot-capacity old-sec)
                         :message "Replacement section exceeds existing slot capacity; full reload required."))))
           (list :action :reload-required
                 :section (normalize-symbol-name sec-name)
                 :message (cond
                            ((null prog) "No active CHROMA program to hot-patch.")
                            ((null old-sec) (format nil "Section ~A not found in active program ~A."
                                                    (normalize-symbol-name sec-name)
                                                    (program-name prog)))
                            (t "No live GBC machine attached for section hot-patch."))))))

    ;; 4. General CHROMA expression
    (t
     (let ((val (eval form)))
       (when (typep val 'chroma-program)
         (setf *active-chroma-program* (%ensure-assembled val)))
       (list :action :evaluated
             :value val)))))

(defun chroma-eval-form (form-or-string &key machine studio program)
  "Evaluate FORM-OR-STRING safely in package :GENERIX.CHROMA and apply live
changes to MACHINE/STUDIO when recognized as a DEFPALETTE, DEFCHROMA-PROGRAM,
DEFPROC, or DEFDATA form. Returns a descriptive result plist."
  (let* ((st (%resolve-target-studio studio))
         (m (%resolve-target-machine :machine machine :studio st :error-p nil))
         (prog (or program *active-chroma-program*))
         (*package* (find-package :generix.chroma))
         (*%chroma-eval-machine* m)
         (*%chroma-eval-studio* st))
    (cond
      ((stringp form-or-string)
       (let ((forms (%read-chroma-forms-safe form-or-string)))
         (unless forms
           (error 'chroma-error :format-control "No CHROMA forms found in input string."))
         (let ((last-res nil))
           (dolist (f forms last-res)
             (setf last-res (%eval-single-chroma-form f m st (or *active-chroma-program* prog)))))))
      (t
       (%eval-single-chroma-form form-or-string m st prog)))))

;;; ---------------------------------------------------------------------------
;;; 5. Section Disassembly & Program Summary Inspection
;;; ---------------------------------------------------------------------------

(defun %section-rom-offset (section)
  "Compute the byte offset in PROGRAM-ROM-OCTETS for a ROM0 or ROMX SECTION."
  (let ((kind (section-kind section))
        (bank (section-resolved-bank section))
        (addr (section-resolved-address section)))
    (ecase kind
      (:rom0 addr)
      (:romx (+ (* (max 1 bank) #x4000) (- addr #x4000))))))

(defun chroma-disassemble-section (program section-name)
  "Disassemble ROM section SECTION-NAME from PROGRAM using GBC Studio's SM83
disassembler. Returns (VALUES ENTRIES TOTAL-CYCLES BYTE-LENGTH) where each entry
is a plist (:ADDRESS :BANK :BYTES :LENGTH :MNEMONIC :CYCLES :FORMATTED :SYMBOL-NOTE)."
  (let* ((prog (%resolve-chroma-program program :rebuild-if-builder nil))
         (sec (%find-section-ci section-name prog))
         (rom (program-rom-octets prog)))
    (unless sec
      (error 'chroma-error
             :format-control "Section ~S not found in CHROMA program ~A."
             :format-arguments (list section-name (program-name prog))))
    (unless (member (section-kind sec) '(:rom0 :romx))
      (error 'chroma-error
             :format-control "Section ~A has kind ~S (only :ROM0 and :ROMX sections can be disassembled)."
             :format-arguments (list (section-name sec) (section-kind sec))))
    (unless (and rom (plusp (length rom)))
      (error 'chroma-error
             :format-control "CHROMA program ~A has no assembled ROM octets."
             :format-arguments (list (program-name prog))))
    (let* ((bank (section-resolved-bank sec))
           (base-addr (section-resolved-address sec))
           (byte-len (section-byte-length sec))
           (end-addr (+ base-addr byte-len))
           (rom-off (%section-rom-offset sec))
           (rom-len (length rom))
           (symtab (program-symbol-table prog))
           (reader (lambda (a)
                     (let ((idx (+ rom-off (- a base-addr))))
                       (if (<= 0 idx (1- rom-len))
                           (aref rom idx)
                           0))))
           (pc base-addr)
           (total-cycles 0)
           (entries nil))
      (loop while (< pc end-addr) do
        (let* ((insn (gbc:disassemble-instruction reader pc :bank bank :symbol-table symtab))
               (len (max 1 (gbc:insn-length insn)))
               (cyc (gbc:insn-cycles insn))
               (formatted (if (fboundp 'gbc:format-instruction)
                              (gbc:format-instruction insn)
                              (format nil "$~4,'0X: ~A" (gbc:insn-address insn) (gbc:insn-mnemonic insn)))))
          (incf total-cycles cyc)
          (push (list :address (gbc:insn-address insn)
                      :bank (gbc:insn-bank insn)
                      :bytes (gbc:insn-bytes insn)
                      :length len
                      :mnemonic (gbc:insn-mnemonic insn)
                      :cycles cyc
                      :formatted formatted
                      :symbol-note (gbc:insn-symbol-note insn))
                entries)
          (incf pc len)))
      (values (nreverse entries) total-cycles byte-len))))

(defun chroma-program-summary (program)
  "Return a structured JSON-ready hash-table summarizing PROGRAM's metadata,
ROM size, compile timing, symbol count, bank usage, sections, and assets."
  (let* ((prog (%resolve-chroma-program program :rebuild-if-builder nil))
         (rom (program-rom-octets prog))
         (bank-report (if (fboundp 'program-bank-report)
                          (funcall 'program-bank-report prog)
                          nil)))
    (%jobj
     "name" (program-name prog)
     "title" (program-title prog)
     "cgb_mode" (string-downcase (symbol-name (program-cgb-mode prog)))
     "mbc" (string-downcase (symbol-name (program-mbc prog)))
     "ram_size" (program-ram-size prog)
     "rom_bytes" (if rom (length rom) 0)
     "compile_time_ms" (float (program-compile-time-ms prog) 1.0d0)
     "symbol_count" (hash-table-count (program-symbols prog))
     "banks" (coerce
              (loop for b in bank-report
                    collect (%jobj "bank" (getf b :bank)
                                   "used" (getf b :used)
                                   "free" (getf b :free)
                                   "capacity" (or (getf b :capacity) 16384)
                                   "sections" (coerce (mapcar #'normalize-symbol-name
                                                              (getf b :sections))
                                                      'vector)))
              'vector)
     "sections" (coerce
                 (loop for sec in (program-sections prog)
                       collect (%jobj "name" (section-name sec)
                                      "kind" (string-downcase (symbol-name (section-kind sec)))
                                      "bank" (section-resolved-bank sec)
                                      "address" (section-resolved-address sec)
                                      "address_hex" (format nil "$~4,'0X" (section-resolved-address sec))
                                      "byte_length" (section-byte-length sec)
                                      "slot_capacity" (section-slot-capacity sec)))
                 'vector)
     "palettes" (coerce
                 (loop for pal in (program-palettes prog)
                       for rgb = (coerce (palette-asset-colors-rgb555 pal) 'vector)
                       collect (%jobj "name" (palette-asset-name pal)
                                      "kind" (string-downcase (symbol-name (palette-asset-kind pal)))
                                      "index" (palette-asset-index pal)
                                      "label" (palette-asset-label pal)
                                      "rgb555" (coerce (loop for i from 0 below (length rgb)
                                                             collect (aref rgb i))
                                                       'vector)
                                      "hex" (coerce (loop for i from 0 below (length rgb)
                                                          collect (%rgb555->hex (aref rgb i)))
                                                    'vector)))
                 'vector)
     "tiles" (coerce
              (loop for tile in (program-tiles prog)
                    collect (%jobj "name" (tile-asset-name tile)
                                   "count" (tile-asset-count tile)
                                   "bytes_length" (length (tile-asset-bytes tile))
                                   "label" (tile-asset-label tile)))
              'vector)
     "metasprites" (coerce
                    (loop for ms in (program-metasprites prog)
                          collect (%jobj "name" (metasprite-asset-name ms)
                                         "entry_count" (length (metasprite-asset-entries ms))
                                         "label" (metasprite-asset-label ms)))
                    'vector)
     "blobs" (coerce
              (loop for blob in (program-blobs prog)
                    collect (%jobj "name" (blob-asset-name blob)
                                   "bytes_length" (length (blob-asset-bytes blob))
                                   "bank" (blob-asset-bank blob)
                                   "label" (blob-asset-label blob)))
              'vector))))

;;; ---------------------------------------------------------------------------
;;; 6. MCP Extension Tools (Registered onto Generix GBC Studio MCP Server)
;;; ---------------------------------------------------------------------------

(defun %eval-result->json (res)
  "Convert a CHROMA-EVAL-FORM result plist into a JSON-encodable hash-table."
  (let ((action (getf res :action)))
    (case action
      (:palette-patched
       (let ((bytes (getf res :bytes)))
         (%jobj "action" "palette_patched"
                "name" (getf res :name)
                "kind" (string-downcase (symbol-name (getf res :kind)))
                "index" (getf res :index)
                "bytes" (coerce (loop for i from 0 below (length bytes)
                                      collect (aref bytes i))
                                'vector))))
      (:program-loaded
       (%jobj "action" "program_loaded"
              "name" (getf res :name)
              "title" (getf res :title)
              "rom_bytes" (getf res :rom-bytes)
              "compile_time_ms" (float (or (getf res :compile-time-ms) 0.0d0) 1.0d0)
              "summary" (when (typep (getf res :program) 'chroma-program)
                          (chroma-program-summary (getf res :program)))))
      (:program-compiled
       (%jobj "action" "program_compiled"
              "name" (getf res :name)
              "title" (getf res :title)
              "rom_bytes" (getf res :rom-bytes)
              "compile_time_ms" (float (or (getf res :compile-time-ms) 0.0d0) 1.0d0)))
      (:section-patched
       (%jobj "action" "section_patched"
              "section" (getf res :section)
              "rom_offset" (getf res :rom-offset)
              "bank" (getf res :bank)
              "address" (getf res :address)
              "address_hex" (format nil "$~4,'0X" (getf res :address))
              "byte_length" (getf res :byte-length)))
      (:reload-required
       (%jobj "action" "reload_required"
              "section" (getf res :section)
              "slot_capacity" (getf res :slot-capacity)
              "message" (getf res :message)))
      (otherwise
       (let ((val (getf res :value)))
         (%jobj "action" "evaluated"
                "value" (cond
                          ((typep val 'chroma-program) (chroma-program-summary val))
                          ((or (null val) (eq val t) (eq val :false)
                               (integerp val) (floatp val) (stringp val) (hash-table-p val))
                           val)
                          ((vectorp val) val)
                          (t (princ-to-string val)))))))))

(defun %mcp-chroma-compile (machine args)
  (let ((prog-name (%arg args "program"))
        (source (%arg args "source"))
        (restore-slot (%arg args "restore_slot"))
        (save-before (%arg args "save_before_reload")))
    (when (and prog-name (not (stringp prog-name)))
      (%signal-invalid-params "program must be a string"))
    (when (and source (not (stringp source)))
      (%signal-invalid-params "source must be a string"))
    (when (and restore-slot (not (stringp restore-slot)))
      (%signal-invalid-params "restore_slot must be a string"))
    (when (and save-before (not (stringp save-before)))
      (%signal-invalid-params "save_before_reload must be a string"))
    (let ((prog
            (cond
              ((and source (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) source))))
               (when save-before
                 (gbc:gbc-save-state machine save-before))
               (let* ((res (chroma-eval-form source :machine machine))
                      (p (or (getf res :program)
                             (and (typep (getf res :value) 'chroma-program) (getf res :value))
                             *active-chroma-program*)))
                 (unless p
                   (error 'chroma-error
                          :format-control "CHROMA source did not define or return a CHROMA program."))
                 ;; Ensure loaded into machine with optional restore-slot
                 (if (eq (getf res :action) :program-loaded)
                     (progn
                       (when restore-slot (gbc:gbc-load-state machine restore-slot))
                       p)
                     (chroma-compile-and-load p :machine machine :restore-slot restore-slot))))
              (t
               (chroma-compile-and-load (or prog-name "chroma-demo")
                                        :machine machine
                                        :restore-slot restore-slot
                                        :save-before-reload save-before)))))
      (let ((summary (chroma-program-summary prog)))
        (setf (gethash "loaded" summary) t
              (gethash "saved_slot" summary) save-before
              (gethash "restored_slot" summary) restore-slot)
        summary))))

(defun %mcp-chroma-eval (machine args)
  (let ((source (%arg args "source")))
    (unless (and (stringp source) (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) source))))
      (%signal-invalid-params "chroma_eval requires a non-empty string 'source'"))
    (%eval-result->json (chroma-eval-form source :machine machine :program *active-chroma-program*))))

(defun %mcp-chroma-inspect-program (machine args)
  (let ((prog-name (%arg args "program")))
    (when (and prog-name (not (stringp prog-name)))
      (%signal-invalid-params "program must be a string"))
    (let ((prog (%resolve-chroma-program prog-name
                                         :rebuild-if-builder nil
                                         :machine machine)))
      (chroma-program-summary prog))))

(defun %mcp-chroma-disassemble-proc (machine args)
  (let ((section (%arg args "section"))
        (prog-name (%arg args "program")))
    (unless (and (stringp section) (plusp (length section)))
      (%signal-invalid-params "chroma_disassemble_proc requires a non-empty string 'section'"))
    (when (and prog-name (not (stringp prog-name)))
      (%signal-invalid-params "program must be a string"))
    (let* ((prog (%resolve-chroma-program prog-name
                                          :rebuild-if-builder nil
                                          :machine machine))
           (sec (%find-section-ci section prog)))
      (unless sec
        (%signal-invalid-params "Unknown section ~S in program ~A" section (program-name prog)))
      (multiple-value-bind (entries total-cycles byte-len)
          (chroma-disassemble-section prog (section-name sec))
        (let ((insns
                (coerce
                 (loop for e in entries
                       for b = (getf e :bytes)
                       collect (%jobj "address" (getf e :address)
                                      "address_hex" (format nil "$~4,'0X" (getf e :address))
                                      "bank" (getf e :bank)
                                      "bytes" (coerce (loop for i from 0 below (length b)
                                                            collect (aref b i))
                                                      'vector)
                                      "length" (getf e :length)
                                      "mnemonic" (getf e :mnemonic)
                                      "cycles" (getf e :cycles)
                                      "formatted" (getf e :formatted)
                                      "symbol_note" (getf e :symbol-note)))
                 'vector)))
          (%jobj "program" (program-name prog)
                 "section" (section-name sec)
                 "bank" (section-resolved-bank sec)
                 "address" (section-resolved-address sec)
                 "address_hex" (format nil "$~4,'0X" (section-resolved-address sec))
                 "byte_length" byte-len
                 "slot_capacity" (section-slot-capacity sec)
                 "total_cycles" total-cycles
                 "instruction_count" (length entries)
                 "instructions" insns
                 "text" (format nil "~{~A~^~%~}"
                                (mapcar (lambda (e) (getf e :formatted)) entries))))))))

(defparameter *%chroma-mcp-tool-names*
  '("chroma_compile"
    "chroma_eval"
    "chroma_inspect_program"
    "chroma_disassemble_proc"))

(defun register-chroma-mcp-tools ()
  "Register the 4 CHROMA MCP extension tools on the Generix GBC Studio MCP server."
  (gbc:register-gbc-mcp-tool
   "chroma_compile"
   "Compile a registered CHROMA program (default \"chroma-demo\") or inline CHROMA Lisp source into a pure-Lisp CGB ROM and load it directly into the live emulator."
   (%schema-obj
    (%jobj "program" (%jobj "type" "string"
                            "default" "chroma-demo"
                            "description" "Registered CHROMA program name (ignored when 'source' is provided).")
           "source" (%jobj "type" "string"
                           "description" "Optional CHROMA Lisp source string (e.g. a defchroma-program form) to compile and load.")
           "restore_slot" (%jobj "type" "string"
                                 "description" "Optional save slot name to restore immediately after loading.")
           "save_before_reload" (%jobj "type" "string"
                                       "description" "Optional save slot name to snapshot before loading.")))
   #'%mcp-chroma-compile)

  (gbc:register-gbc-mcp-tool
   "chroma_eval"
   "Live-evaluate a CHROMA Lisp form (defpalette zero-reset hot-patch, defproc/defdata ROM hot-patch, defchroma-program rebuild, or general expression) against the live emulator."
   (%schema-obj
    (%jobj "source" (%jobj "type" "string"
                           "description" "CHROMA Lisp form string to evaluate live."))
    :required '("source"))
   #'%mcp-chroma-eval)

  (gbc:register-gbc-mcp-tool
   "chroma_inspect_program"
   "Inspect the active (or named) CHROMA program: ROM size, compile time, symbol count, MBC5 bank usage, sections, palettes, tiles, metasprites, and blobs."
   (%schema-obj
    (%jobj "program" (%jobj "type" "string"
                            "description" "Optional registered CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-inspect-program)

  (gbc:register-gbc-mcp-tool
   "chroma_disassemble_proc"
   "Disassemble a named CHROMA ROM section/proc into SM83 instructions with byte length, slot capacity, symbol annotations, and total T-cycles."
   (%schema-obj
    (%jobj "section" (%jobj "type" "string"
                            "description" "Section or proc name to disassemble (case-insensitive).")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*."))
    :required '("section"))
   #'%mcp-chroma-disassemble-proc)

  *%chroma-mcp-tool-names*)

(defun unregister-chroma-mcp-tools ()
  "Unregister all 4 CHROMA MCP extension tools from the Generix GBC Studio MCP server."
  (dolist (name *%chroma-mcp-tool-names*)
    (gbc:unregister-gbc-mcp-tool name))
  t)

;; Register CHROMA MCP tools automatically when studio-bridge.lisp loads.
(register-chroma-mcp-tools)

;;; ---------------------------------------------------------------------------
;;; 7. Generix Desktop Commands
;;; ---------------------------------------------------------------------------

(defun %ensure-gbc-studio-app ()
  "Return the active GBC-STUDIO-APP, launching one if none is currently open."
  (or (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)
      (let ((opened (proto:invoke-command 'gbc:open-gbc-studio nil)))
        (or (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)
            (when (typep opened 'gbc:gbc-studio-app) opened)))))

(proto:define-command chroma-build-and-run ((object proto:presentation-object)) ()
  "Build CHROMA-DEMO (or OBJECT if it names a CHROMA program) and run it in Generix GBC Studio."
  (let* ((target (cond
                   ((typep object 'chroma-program) object)
                   ((functionp object) object)
                   ((and (or (stringp object) (and (symbolp object) object))
                         (find-chroma-program object))
                    object)
                   (t 'chroma-demo)))
         (studio (%ensure-gbc-studio-app)))
    (chroma-compile-and-load target :studio studio)))

(proto:define-command chroma-reload-demo ((object proto:presentation-object)) ()
  "Rebuild and hot-reload CHROMA-DEMO into Generix GBC Studio."
  (declare (ignore object))
  (let ((studio (%ensure-gbc-studio-app)))
    (chroma-compile-and-load 'chroma-demo :studio studio)))
