;;;; Live Semantic Struct & Entity Inspector, Cycle Profiler, and Phase 2B MCP
;;;; Extension Tools for CHROMA (Phase 2B Track 4).
;;;;
;;;; Reads and mutates typed WRAM structs (DEFWRAM) and SoA entity pools
;;;; (DEFENTITY) directly on live SameBoy / mock GBC machines using the schema
;;;; registry in ir.lisp, profiles per-proc SM83 execution cycles, and registers
;;;; 4 Phase 2B MCP tools onto Generix GBC Studio (24 total MCP tools).

(in-package #:generix.chroma)

(declaim (ftype function run-gbc-scenario run-scenario-steps
                         scenario-passed-p scenario-checks scenario-frames-run
                         scenario-screenshots scenario-failures))

;;; ---------------------------------------------------------------------------
;;; 1. WRAM & Schema Address Resolution Helpers
;;; ---------------------------------------------------------------------------

(defun %sym-address (program label-name)
  "Look up LABEL-NAME in PROGRAM-SYMBOLS (case-insensitive fallback).
Returns (VALUES ADDRESS BANK) or NIL."
  (when (and program label-name)
    (let ((entry (%lookup-symbol label-name (program-symbols program) nil)))
      (when entry
        (values (csym-address entry) (csym-bank entry))))))

(defun %read-wram-byte (machine bank addr)
  "Read one byte from WRAM, using direct bus read for bank 0/1 and :WRAM region
access for banked CGB WRAMX banks 2..7."
  (let ((a (logand addr #xFFFF)))
    (if (and (> bank 1) (<= #xD000 a #xDFFF))
        (let* ((off (+ (* bank #x1000) (- a #xD000)))
               (buf (gbc:gbc-read-region machine :wram off 1)))
          (if (plusp (length buf)) (aref buf 0) 0))
        (gbc:gbc-read-u8 machine a))))

(defun %read-wram-u16 (machine bank addr)
  "Read a little-endian 16-bit word from WRAM."
  (let ((a (logand addr #xFFFF)))
    (if (and (> bank 1) (<= #xD000 a #xDFFF))
        (let ((lo (%read-wram-byte machine bank a))
              (hi (%read-wram-byte machine bank (logand (1+ a) #xFFFF))))
          (logior lo (ash hi 8)))
        (gbc:gbc-read-u16 machine a))))

(defun %write-wram-byte (machine bank addr value)
  "Write one byte to WRAM, using direct bus write for bank 0/1 and :WRAM region
access for banked CGB WRAMX banks 2..7."
  (let ((a (logand addr #xFFFF))
        (v (logand value #xFF)))
    (if (and (> bank 1) (<= #xD000 a #xDFFF))
        (let ((off (+ (* bank #x1000) (- a #xD000)))
              (buf (make-array 1 :element-type '(unsigned-byte 8) :initial-element v)))
          (gbc:gbc-write-region machine :wram off buf)
          v)
        (gbc:gbc-write-u8 machine a v))))

(defun %resolve-struct-base-address (program schema)
  (or (%sym-address program (struct-base-label schema))
      (%sym-address program (struct-name schema))
      (struct-fixed-address schema)
      (error 'chroma-error
             :format-control "Could not resolve WRAM base address for struct ~A."
             :format-arguments (list (struct-name schema)))))

(defun %resolve-struct-field-address (program schema field base-addr)
  (or (and (field-label field) (%sym-address program (field-label field)))
      (%sym-address program (format nil "~A.~A" (struct-name schema) (field-name field)))
      (+ base-addr (field-offset field))))

(defun %resolve-entity-field-addrs (program schema field)
  "Resolve (VALUES LO-ADDR HI-ADDR) for an entity SoA field array."
  (let* ((soa-labels (entity-soa-labels schema))
         (soa-pair (when (and soa-labels (consp (first soa-labels)))
                     (assoc (field-name field) soa-labels
                            :key #'normalize-symbol-name :test #'string-equal)))
         (lo-label (or (field-label field)
                       (and soa-pair
                            (if (consp (cdr soa-pair)) (cadr soa-pair) (cdr soa-pair)))
                       (format nil "~A.~A" (entity-name schema) (field-name field))))
         (lo-addr (%sym-address program lo-label)))
    (unless lo-addr
      (error 'chroma-error
             :format-control "Could not resolve SoA array address ~A for entity ~A field ~A."
             :format-arguments (list lo-label (entity-name schema) (field-name field))))
    (let ((hi-addr
            (when (= (field-size field) 2)
              (let* ((hi-raw (and soa-pair (consp (cdr soa-pair)) (cddr soa-pair)))
                     (hi-from-soa (if (consp hi-raw) (car hi-raw) hi-raw))
                     (hi-label (or (field-hi-label field)
                                   hi-from-soa
                                   (format nil "~A_HI" lo-label))))
                (or (%sym-address program hi-label)
                    (+ lo-addr (entity-pool-size schema)))))))
      (values lo-addr hi-addr))))

(defun %field-name-keyword (field)
  (intern (string-upcase (field-name field)) :keyword))

;;; ---------------------------------------------------------------------------
;;; 2. Live Semantic Struct Inspector & Mutator
;;; ---------------------------------------------------------------------------

(defun chroma-read-struct (machine program struct-name)
  "Read all typed fields of WRAM struct STRUCT-NAME from live MACHINE using PROGRAM's
symbol table and schema registry.
Returns (:NAME str :BASE-ADDRESS addr :BANK b :FIELDS ((kw :VALUE v :RAW r :TYPE t :ADDRESS a :SIZE s) ...))."
  (let* ((prog (or program *active-chroma-program*))
         (schema (find-struct-schema struct-name prog)))
    (unless prog
      (error 'chroma-error :format-control "No active CHROMA program for CHROMA-READ-STRUCT."))
    (unless schema
      (error 'chroma-error
             :format-control "Unknown CHROMA struct schema: ~S"
             :format-arguments (list struct-name)))
    (let* ((bank (struct-bank schema))
           (base-addr (%resolve-struct-base-address prog schema))
           (fields
             (loop for f in (struct-fields schema)
                   for addr = (%resolve-struct-field-address prog schema f base-addr)
                   for sz = (field-size f)
                   for raw = (if (= sz 2)
                                 (%read-wram-u16 machine bank addr)
                                 (%read-wram-byte machine bank addr))
                   for decoded = (decode-field-value f raw)
                   collect (list (%field-name-keyword f)
                                 :value decoded
                                 :raw raw
                                 :type (field-type f)
                                 :address addr
                                 :size sz))))
      (list :name (struct-name schema)
            :base-address base-addr
            :bank bank
            :fields fields))))

(defun chroma-write-struct-field (machine program struct-name field-name value)
  "Encode VALUE according to FIELD-NAME's schema in STRUCT-NAME and write it
live into MACHINE's WRAM. Returns the decoded semantic value."
  (let* ((prog (or program *active-chroma-program*))
         (schema (find-struct-schema struct-name prog)))
    (unless prog
      (error 'chroma-error :format-control "No active CHROMA program for CHROMA-WRITE-STRUCT-FIELD."))
    (unless schema
      (error 'chroma-error
             :format-control "Unknown CHROMA struct schema: ~S"
             :format-arguments (list struct-name)))
    (let ((field (find-field-schema schema field-name)))
      (unless field
        (error 'chroma-error
               :format-control "Unknown field ~S in CHROMA struct ~A."
               :format-arguments (list field-name (struct-name schema))))
      (let* ((bank (struct-bank schema))
             (base-addr (%resolve-struct-base-address prog schema))
             (addr (%resolve-struct-field-address prog schema field base-addr))
             (norm-val (if (and (eq (field-type field) :bits)
                                (vectorp value)
                                (not (stringp value)))
                           (coerce value 'list)
                           value))
             (raw (encode-field-value field norm-val)))
        (if (= (field-size field) 2)
            (progn
              (%write-wram-byte machine bank addr (ldb (byte 8 0) raw))
              (%write-wram-byte machine bank (logand (1+ addr) #xFFFF) (ldb (byte 8 8) raw)))
            (%write-wram-byte machine bank addr raw))
        (decode-field-value field raw)))))

;;; ---------------------------------------------------------------------------
;;; 3. Live Semantic Entity Pool Inspector & State Forcing
;;; ---------------------------------------------------------------------------

(defun chroma-read-entities (machine program entity-name &key active-only)
  "Read SoA entity pool slots for ENTITY-NAME from live MACHINE.
When ACTIVE-ONLY is true, skips slots whose ACTIVE byte is 0.
Returns a list of slot plists:
  (:INDEX i :ACTIVE-P bool :STATE decoded-state :FIELDS ((kw :VALUE v :RAW r :TYPE t) ...))."
  (let* ((prog (or program *active-chroma-program*))
         (schema (find-entity-schema entity-name prog)))
    (unless prog
      (error 'chroma-error :format-control "No active CHROMA program for CHROMA-READ-ENTITIES."))
    (unless schema
      (error 'chroma-error
             :format-control "Unknown CHROMA entity schema: ~S"
             :format-arguments (list entity-name)))
    (let* ((bank (entity-bank schema))
           (pool (entity-pool-size schema))
           (resolved
             (loop for f in (entity-fields schema)
                   collect (multiple-value-bind (lo hi)
                               (%resolve-entity-field-addrs prog schema f)
                             (list f lo hi)))))
      (loop for idx from 0 below pool
            for active-raw = 1
            for state-val = nil
            for field-entries =
              (loop for (f lo hi) in resolved
                    for raw = (if (= (field-size f) 2)
                                  (logior (%read-wram-byte machine bank (+ lo idx))
                                          (ash (%read-wram-byte machine bank (+ hi idx)) 8))
                                  (%read-wram-byte machine bank (+ lo idx)))
                    for decoded = (decode-field-value f raw)
                    do (when (string-equal (field-name f) "ACTIVE")
                         (setf active-raw raw))
                       (when (string-equal (field-name f) "STATE")
                         (setf state-val decoded))
                    collect (list (%field-name-keyword f)
                                  :value decoded
                                  :raw raw
                                  :type (field-type f)))
            for active-p = (not (zerop active-raw))
            unless (and active-only (not active-p))
              collect (list :index idx
                            :active-p active-p
                            :state state-val
                            :fields field-entries)))))

(defun chroma-force-entity-state (machine program entity-name index state-name)
  "Force entity slot INDEX of ENTITY-NAME into STATE-NAME by writing its state ID
directly into the live STATE SoA array in WRAM. Returns the resolved state keyword."
  (let* ((prog (or program *active-chroma-program*))
         (schema (find-entity-schema entity-name prog)))
    (unless prog
      (error 'chroma-error :format-control "No active CHROMA program for CHROMA-FORCE-ENTITY-STATE."))
    (unless schema
      (error 'chroma-error
             :format-control "Unknown CHROMA entity schema: ~S"
             :format-arguments (list entity-name)))
    (unless (and (integerp index) (<= 0 index (1- (entity-pool-size schema))))
      (error 'chroma-error
             :format-control "Entity ~A slot index ~S out of range (0..~D)."
             :format-arguments (list (entity-name schema) index (1- (entity-pool-size schema)))))
    (let ((st (find-state-schema schema state-name))
          (state-field (find-field-schema schema "STATE")))
      (unless st
        (error 'chroma-error
               :format-control "Unknown state ~S for entity ~A (valid: ~S)."
               :format-arguments (list state-name (entity-name schema)
                                       (mapcar #'state-name (entity-states schema)))))
      (unless state-field
        (error 'chroma-error
               :format-control "Entity ~A has no STATE field."
               :format-arguments (list (entity-name schema))))
      (multiple-value-bind (state-base _) (%resolve-entity-field-addrs prog schema state-field)
        (declare (ignore _))
        (%write-wram-byte machine (entity-bank schema) (+ state-base index) (state-id st))
        (state-name st)))))

;;; ---------------------------------------------------------------------------
;;; 4. Per-Proc SM83 Cycle Profiler
;;; ---------------------------------------------------------------------------

(defun %build-rom-section-ranges (program)
  "Build a sorted list of #(BANK START-ADDR END-ADDR SECTION-NAME) for all ROM sections."
  (let ((ranges nil))
    (when program
      (dolist (sec (program-sections program))
        (when (and (member (section-kind sec) '(:rom0 :romx))
                   (> (section-byte-length sec) 0))
          (let* ((bank (if (eq (section-kind sec) :rom0) 0 (section-resolved-bank sec)))
                 (start (section-resolved-address sec))
                 (end (+ start (section-byte-length sec))))
            (push (vector bank start end (section-name sec)) ranges)))))
    (sort ranges
          (lambda (a b)
            (if (= (svref a 0) (svref b 0))
                (< (svref a 1) (svref b 1))
                (< (svref a 0) (svref b 0)))))))

(defun %locate-pc-section (ranges rom-bank pc)
  "Find the ROM section name covering (EFF-BANK, PC), or \"<BOOT/OTHER>\"."
  (let ((eff-bank (cond
                    ((< pc #x4000) 0)
                    ((< pc #x8000) rom-bank)
                    (t -1))))
    (when (>= eff-bank 0)
      (dolist (r ranges)
        (when (and (= (svref r 0) eff-bank)
                   (<= (svref r 1) pc)
                   (< pc (svref r 2)))
          (return-from %locate-pc-section (values (svref r 3) eff-bank)))))
    (values "<BOOT/OTHER>" (max 0 eff-bank))))

(defun %locate-pc-section-index (range-vec rom-bank pc)
  "Binary-search RANGE-VEC (sorted simple-vector of #(BANK START END NAME)) for (EFF-BANK, PC).
Returns (VALUES INDEX EFF-BANK), where INDEX is -1 when PC is outside known ROM sections."
  (declare (type simple-vector range-vec)
           (type fixnum rom-bank pc))
  (let ((eff-bank (cond
                    ((< pc #x4000) 0)
                    ((< pc #x8000) rom-bank)
                    (t -1))))
    (declare (type fixnum eff-bank))
    (when (>= eff-bank 0)
      (let ((lo 0)
            (hi (1- (length range-vec))))
        (declare (type fixnum lo hi))
        (loop while (<= lo hi) do
          (let* ((mid (ash (+ lo hi) -1))
                 (r (the simple-vector (svref range-vec mid)))
                 (rb (the fixnum (svref r 0)))
                 (rs (the fixnum (svref r 1)))
                 (re (the fixnum (svref r 2))))
            (declare (type fixnum mid rb rs re))
            (cond
              ((or (< eff-bank rb) (and (= eff-bank rb) (< pc rs)))
               (setf hi (1- mid)))
              ((or (> eff-bank rb) (>= pc re))
               (setf lo (1+ mid)))
              (t (return-from %locate-pc-section-index (values mid eff-bank))))))))
    (values -1 (max 0 eff-bank))))

(defun %prof-call-in-slice (thunk)
  (let ((fn (find-symbol "%MCP-CALL-IN-SLICE" :generix.gbc-studio)))
    (if (and fn (fboundp fn))
        (funcall fn thunk)
        (funcall thunk))))

(defun %prof-slicing-active-p ()
  (let ((sym (find-symbol "*MCP-SLICE-RUNNER*" :generix.gbc-studio)))
    (and sym (boundp sym) (not (null (symbol-value sym))))))

(defun chroma-profile-procs (machine program &key (frames 2) (max-steps 50000))
  "Profile live SM83 execution on MACHINE instruction-by-instruction for up to
FRAMES VBlank transitions or MAX-STEPS active (non-HALT) instructions, attributing
cycles, steps, and section entry counts to each ROM section in PROGRAM.
Time spent halted (CPU HALT / opcode $76) is tracked in a dedicated \"<HALT/IDLE>\"
row and does not consume the active MAX-STEPS budget.
Returns (:TOTAL-CYCLES N :ACTIVE-CYCLES A :HALT-CYCLES H :TOTAL-STEPS M
         :FRAMES-REQUESTED R :FRAMES-PROFILED F :TRUNCATED BOOL :HOTSPOTS (...))
with hotspots sorted descending by :CYCLES."
  (let* ((prog (or program *active-chroma-program*))
         (ranges (%build-rom-section-ranges prog))
         (range-vec (coerce ranges 'simple-vector))
         (n-ranges (length range-vec))
         (range-cycles (make-array n-ranges :element-type 'fixnum :initial-element 0))
         (range-steps (make-array n-ranges :element-type 'fixnum :initial-element 0))
         (range-entries (make-array n-ranges :element-type 'fixnum :initial-element 0))
         (other-stats (make-hash-table :test #'eql))
         (halt-cycles 0)
         (halt-steps 0)
         (halt-entries 0)
         (total-cycles 0)
         (active-steps 0)
         (total-ticks 0)
         (max-active (max 1 max-steps))
         (max-total-ticks (* max-active 8))
         (frames-profiled 0)
         (prev-id most-negative-fixnum)
         (halt-sec-id most-positive-fixnum)
         (cpu (%prof-call-in-slice (lambda () (gbc:gbc-snapshot-cpu machine))))
         (prev-fc (gbc:cpu-frame-count cpu))
         (target-frames (max 1 frames))
         (slice-ticks (if (%prof-slicing-active-p) 20000 max-total-ticks)))
    (loop while (and (< frames-profiled target-frames)
                     (< active-steps max-active)
                     (< total-ticks max-total-ticks))
          do (%prof-call-in-slice
              (lambda ()
                (loop repeat slice-ticks
                      while (and (< frames-profiled target-frames)
                                 (< active-steps max-active)
                                 (< total-ticks max-total-ticks))
                      do (let* ((pc (gbc:cpu-pc cpu))
                                (bank (gbc:cpu-rom-bank cpu))
                                (halted-p (or (gbc:cpu-halted-p cpu)
                                              (= (gbc:gbc-read-u8 machine pc) #x76)))
                                (ev (gbc:gbc-step-instruction machine))
                                (cyc (max 1 (gbc:stop-cycles-run ev)))
                                (cpu-next (gbc:gbc-snapshot-cpu machine))
                                (cur-fc (gbc:cpu-frame-count cpu-next)))
                           (incf total-ticks 1)
                           (incf total-cycles cyc)
                           (if halted-p
                               (progn
                                 (incf halt-cycles cyc)
                                 (incf halt-steps 1)
                                 (unless (= prev-id halt-sec-id)
                                   (incf halt-entries 1)
                                   (setf prev-id halt-sec-id)))
                               (multiple-value-bind (idx eff-bank)
                                   (%locate-pc-section-index range-vec bank pc)
                                 (let ((sec-id (if (>= idx 0) idx (- -1 eff-bank))))
                                   (if (>= idx 0)
                                       (progn
                                         (incf (aref range-cycles idx) cyc)
                                         (incf (aref range-steps idx) 1)
                                         (unless (= sec-id prev-id)
                                           (incf (aref range-entries idx) 1)
                                           (setf prev-id sec-id)))
                                       (let ((cell (or (gethash eff-bank other-stats)
                                                       (setf (gethash eff-bank other-stats) (vector 0 0 0)))))
                                         (incf (svref cell 0) cyc)
                                         (incf (svref cell 1) 1)
                                         (unless (= sec-id prev-id)
                                           (incf (svref cell 2) 1)
                                           (setf prev-id sec-id))))
                                   (incf active-steps 1))))
                           (setf cpu cpu-next)
                           (cond
                             ((> cur-fc prev-fc)
                              (incf frames-profiled (- cur-fc prev-fc))
                              (setf prev-fc cur-fc))
                             ((eq (gbc:stop-reason ev) :frame)
                              (incf frames-profiled 1))))))))
    (let ((hotspots nil)
          (active-cycles (max 0 (- total-cycles halt-cycles)))
          (truncated (< frames-profiled target-frames)))
      (dotimes (i n-ranges)
        (let ((st (aref range-steps i)))
          (when (plusp st)
            (let* ((r (svref range-vec i))
                   (c (aref range-cycles i))
                   (pct (if (plusp total-cycles)
                            (* 100.0d0 (/ (float c 1.0d0) (float total-cycles 1.0d0)))
                            0.0d0)))
              (push (list :section (svref r 3)
                          :bank (svref r 0)
                          :cycles c
                          :steps st
                          :entries (aref range-entries i)
                          :pct pct)
                    hotspots)))))
      (maphash (lambda (eff-bank cell)
                 (let* ((c (svref cell 0))
                        (pct (if (plusp total-cycles)
                                 (* 100.0d0 (/ (float c 1.0d0) (float total-cycles 1.0d0)))
                                 0.0d0)))
                   (push (list :section "<BOOT/OTHER>"
                               :bank eff-bank
                               :cycles c
                               :steps (svref cell 1)
                               :entries (svref cell 2)
                               :pct pct)
                         hotspots)))
               other-stats)
      (when (plusp halt-steps)
        (let ((pct (if (plusp total-cycles)
                       (* 100.0d0 (/ (float halt-cycles 1.0d0) (float total-cycles 1.0d0)))
                       0.0d0)))
          (push (list :section "<HALT/IDLE>"
                      :bank 0
                      :cycles halt-cycles
                      :steps halt-steps
                      :entries halt-entries
                      :pct pct)
                hotspots)))
      (setf hotspots (sort hotspots #'> :key (lambda (h) (getf h :cycles))))
      (list :total-cycles total-cycles
            :active-cycles active-cycles
            :halt-cycles halt-cycles
            :total-steps active-steps
            :halt-steps halt-steps
            :frames-requested target-frames
            :frames-profiled frames-profiled
            :truncated truncated
            :hotspots hotspots))))

;;; ---------------------------------------------------------------------------
;;; 5. JSON Encoders & Phase 2B MCP Extension Tools (4 New Tools -> 24 Total)
;;; ---------------------------------------------------------------------------

(defun %semantic-value->json (val field-type)
  (cond
    ((eq field-type :bits)
     (coerce (mapcar (lambda (k) (string-downcase (normalize-symbol-name k)))
                     (if (listp val) val (list val)))
             'vector))
    ((keywordp val) (string-downcase (symbol-name val)))
    ((null val) nil)
    ((or (integerp val) (floatp val) (stringp val)) val)
    ((rationalp val) (float val 1.0d0))
    ((symbolp val) (string-downcase (symbol-name val)))
    ((listp val)
     (if (and (plusp (length val))
              (evenp (length val))
              (loop for k in val by #'cddr always (keywordp k)))
         (let ((ht (%jobj)))
           (loop for (k v) on val by #'cddr
                 do (setf (gethash (substitute #\_ #\- (string-downcase (symbol-name k))) ht)
                          (%semantic-value->json v nil)))
           ht)
         (coerce (mapcar (lambda (x) (%semantic-value->json x nil)) val) 'vector)))
    (t (princ-to-string val))))

(defun %struct-plist->json (st)
  (let ((fields-obj (%jobj)))
    (dolist (fentry (getf st :fields))
      (let* ((fname (string-downcase (symbol-name (first fentry))))
             (fplist (rest fentry))
             (ftype (getf fplist :type)))
        (setf (gethash fname fields-obj)
              (%jobj "value" (%semantic-value->json (getf fplist :value) ftype)
                     "raw" (getf fplist :raw)
                     "type" (string-downcase (symbol-name ftype))
                     "address" (getf fplist :address)
                     "address_hex" (format nil "$~4,'0X" (getf fplist :address))
                     "size" (getf fplist :size)))))
    (%jobj "name" (getf st :name)
           "base_address" (getf st :base-address)
           "base_address_hex" (format nil "$~4,'0X" (getf st :base-address))
           "bank" (getf st :bank)
           "fields" fields-obj)))

(defun %entity-slot->json (slot)
  (let ((fields-obj (%jobj)))
    (dolist (fentry (getf slot :fields))
      (let* ((fname (string-downcase (symbol-name (first fentry))))
             (fplist (rest fentry))
             (ftype (getf fplist :type)))
        (setf (gethash fname fields-obj)
              (%jobj "value" (%semantic-value->json (getf fplist :value) ftype)
                     "raw" (getf fplist :raw)
                     "type" (string-downcase (symbol-name ftype))))))
    (%jobj "index" (getf slot :index)
           "active" (%jbool (getf slot :active-p))
           "state" (%semantic-value->json (getf slot :state) :enum)
           "fields" fields-obj)))

(defun %entity-pool->json (machine prog schema &key active-only)
  (let ((slots (chroma-read-entities machine prog (entity-name schema) :active-only active-only)))
    (%jobj "name" (entity-name schema)
           "pool_size" (entity-pool-size schema)
           "bank" (entity-bank schema)
           "active_only" (%jbool active-only)
           "states" (coerce (mapcar (lambda (st) (string-downcase (symbol-name (state-name st))))
                                    (entity-states schema))
                            'vector)
           "count" (length slots)
           "slots" (coerce (mapcar #'%entity-slot->json slots) 'vector))))

(defun %scenario-check->json (chk)
  (%jobj "op" (string-downcase (symbol-name (getf chk :op)))
         "passed" (%jbool (getf chk :passed-p))
         "label" (or (getf chk :label) "")
         "expected" (%semantic-value->json (getf chk :expected) nil)
         "actual" (%semantic-value->json (getf chk :actual) nil)
         "detail" (getf chk :detail)))

(defun %scenario-result->json (res)
  (%jobj "passed" (%jbool (scenario-passed-p res))
         "frames_run" (scenario-frames-run res)
         "check_count" (length (scenario-checks res))
         "failure_count" (length (scenario-failures res))
         "checks" (coerce (mapcar #'%scenario-check->json (scenario-checks res)) 'vector)
         "failures" (coerce (scenario-failures res) 'vector)
         "screenshots" (coerce (scenario-screenshots res) 'vector)))

(defun %mcp-chroma-inspect-struct (machine args)
  (let* ((prog-name (%arg args "program"))
         (struct-name (%arg args "struct"))
         (field-name (%arg args "field"))
         (has-value (and (hash-table-p args)
                         (nth-value 1 (gethash "value" args))))
         (prog (%resolve-chroma-program prog-name
                                        :rebuild-if-builder nil
                                        :machine machine)))
    (when (and struct-name (not (stringp struct-name)))
      (%signal-invalid-params "struct must be a string"))
    (when (and field-name (not (stringp field-name)))
      (%signal-invalid-params "field must be a string"))
    (cond
      ((or field-name has-value)
       (unless (and struct-name field-name has-value)
         (%signal-invalid-params "Mutating a struct field requires 'struct', 'field', and 'value'"))
       (let* ((val (gethash "value" args))
              (schema (find-struct-schema struct-name prog))
              (fschema (and schema (find-field-schema schema field-name)))
              (new-val (chroma-write-struct-field machine prog struct-name field-name val))
              (updated (%struct-plist->json (chroma-read-struct machine prog struct-name))))
         (setf (gethash "program" updated) (program-name prog)
               (gethash "mutated" updated) t
               (gethash "mutated_field" updated) field-name
               (gethash "new_value" updated) (%semantic-value->json new-val (and fschema (field-type fschema))))
         updated))
      (struct-name
       (let ((obj (%struct-plist->json (chroma-read-struct machine prog struct-name))))
         (setf (gethash "program" obj) (program-name prog))
         obj))
      (t
       (let ((all (loop for schema in (program-structs prog)
                        collect (%struct-plist->json
                                 (chroma-read-struct machine prog (struct-name schema))))))
         (%jobj "program" (program-name prog)
                "count" (length all)
                "structs" (coerce all 'vector)))))))

(defun %mcp-chroma-inspect-entities (machine args)
  (let* ((prog-name (%arg args "program"))
         (entity-name (%arg args "entity"))
         (active-only (and (hash-table-p args)
                           (let ((v (gethash "active_only" args)))
                             (and v (not (eq v :false))))))
         (force-state (%arg args "force_state"))
         (index (and (hash-table-p args) (gethash "index" args)))
         (prog (%resolve-chroma-program prog-name
                                        :rebuild-if-builder nil
                                        :machine machine)))
    (when (and entity-name (not (stringp entity-name)))
      (%signal-invalid-params "entity must be a string"))
    (when (and force-state (not (stringp force-state)))
      (%signal-invalid-params "force_state must be a string"))
    (cond
      (force-state
       (unless (and entity-name (integerp index))
         (%signal-invalid-params "force_state requires string 'entity' and integer 'index'"))
       (let* ((new-st (chroma-force-entity-state machine prog entity-name index force-state))
              (schema (find-entity-schema entity-name prog))
              (pool-json (%entity-pool->json machine prog schema :active-only active-only)))
         (setf (gethash "program" pool-json) (program-name prog)
               (gethash "forced" pool-json) t
               (gethash "forced_index" pool-json) index
               (gethash "new_state" pool-json) (string-downcase (symbol-name new-st)))
         pool-json))
      (entity-name
       (let ((schema (find-entity-schema entity-name prog)))
         (unless schema
           (%signal-invalid-params "Unknown CHROMA entity: ~S" entity-name))
         (let ((pool-json (%entity-pool->json machine prog schema :active-only active-only)))
           (setf (gethash "program" pool-json) (program-name prog))
           pool-json)))
      (t
       (let ((all (loop for schema in (program-entities prog)
                        collect (%entity-pool->json machine prog schema :active-only active-only))))
         (%jobj "program" (program-name prog)
                "count" (length all)
                "entities" (coerce all 'vector)))))))

(defun %mcp-chroma-profile-procs (machine args)
  (let* ((prog-name (%arg args "program"))
         (frames (or (%arg args "frames") 2))
         (max-steps (or (%arg args "max_steps") 40000))
         (prog (%prof-call-in-slice
                (lambda ()
                  (%resolve-chroma-program prog-name
                                           :rebuild-if-builder nil
                                           :machine machine)))))
    (unless (and (integerp frames) (<= 1 frames 10))
      (%signal-invalid-params "frames must be an integer in 1..10"))
    (unless (and (integerp max-steps) (<= 100 max-steps 200000))
      (%signal-invalid-params "max_steps must be an integer in 100..200000"))
    (let* ((prof (chroma-profile-procs machine prog :frames frames :max-steps max-steps))
           (hotspots
             (coerce
              (loop for h in (getf prof :hotspots)
                    collect (%jobj "section" (getf h :section)
                                   "bank" (getf h :bank)
                                   "cycles" (getf h :cycles)
                                   "steps" (getf h :steps)
                                   "entries" (getf h :entries)
                                   "pct" (getf h :pct)))
              'vector)))
      (%jobj "program" (program-name prog)
             "total_cycles" (getf prof :total-cycles)
             "active_cycles" (getf prof :active-cycles)
             "halt_cycles" (getf prof :halt-cycles)
             "total_steps" (getf prof :total-steps)
             "halt_steps" (getf prof :halt-steps)
             "frames_requested" (getf prof :frames-requested)
             "frames_profiled" (getf prof :frames-profiled)
             "truncated" (%jbool (getf prof :truncated))
             "hotspots" hotspots))))

(defun %mcp-chroma-run-scenario (machine args)
  (let ((scenario-name (%arg args "scenario"))
        (steps (and (hash-table-p args) (gethash "steps" args)))
        (prog-name (%arg args "program")))
    (when (and scenario-name (not (stringp scenario-name)))
      (%signal-invalid-params "scenario must be a string"))
    (when (and steps (not (and (vectorp steps) (not (stringp steps)))))
      (%signal-invalid-params "steps must be a JSON array of step objects"))
    (unless (or scenario-name steps)
      (%signal-invalid-params "chroma_run_scenario requires 'scenario' or 'steps'"))
    (let* ((prog (%prof-call-in-slice
                  (lambda ()
                    (cond
                      (prog-name (%resolve-chroma-program prog-name :rebuild-if-builder nil :machine machine))
                      (*active-chroma-program* *active-chroma-program*)
                      (t nil)))))
           (res (if steps
                    (run-scenario-steps machine prog steps)
                    (run-gbc-scenario scenario-name :machine machine :program prog))))
      (%scenario-result->json res))))

(defparameter *%chroma-2b-mcp-tool-names*
  '("chroma_inspect_struct"
    "chroma_inspect_entities"
    "chroma_profile_procs"
    "chroma_run_scenario"))

(defun register-chroma-2b-mcp-tools ()
  "Register the 4 CHROMA Phase 2B semantic debugging, profiling, and scenario MCP tools."
  (gbc:register-gbc-mcp-tool
   "chroma_inspect_struct"
   "Inspect live decoded WRAM struct(s) (fixed8.8, enums, bitflags, ints) or mutate a struct field live by passing struct + field + value."
   (%schema-obj
    (%jobj "struct" (%jobj "type" "string"
                           "description" "Optional struct name; omit to inspect all structs in the active program.")
           "field" (%jobj "type" "string"
                          "description" "Optional field name to mutate live (requires 'struct' and 'value').")
           "value" (%jobj "description" "New semantic value for 'field' (number, enum string, or bitflag array/int).")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-inspect-struct)

  (gbc:register-gbc-mcp-tool
   "chroma_inspect_entities"
   "Inspect live GOAL SoA entity pool slots (active status, decoded state, typed fields) or force an entity slot's state live."
   (%schema-obj
    (%jobj "entity" (%jobj "type" "string"
                           "description" "Optional entity pool name; omit to inspect all entity pools.")
           "active_only" (%jobj "type" "boolean" "default" :false
                                "description" "When true, return only active entity slots.")
           "force_state" (%jobj "type" "string"
                                "description" "Optional state name to force live onto slot 'index' (requires 'entity' and 'index').")
           "index" (%jobj "type" "integer" "minimum" 0
                          "description" "Entity slot index for 'force_state'.")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-inspect-entities)

  (gbc:register-gbc-mcp-tool
   "chroma_profile_procs"
   "Profile live SM83 execution instruction-by-instruction for 1..10 frames and return sorted per-proc cycle hotspots."
   (%schema-obj
    (%jobj "frames" (%jobj "type" "integer" "minimum" 1 "maximum" 10 "default" 2
                           "description" "Target number of VBlank frames to profile (1..10).")
           "max_steps" (%jobj "type" "integer" "minimum" 100 "maximum" 200000 "default" 40000
                              "description" "Maximum SM83 instructions to execute (100..200000).")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-profile-procs)

  (gbc:register-gbc-mcp-tool
   "chroma_run_scenario"
   "Run a declarative GBC verification scenario (either a registered 'scenario' name or an inline 'steps' array) and return a structured pass/fail report."
   (%schema-obj
    (%jobj "scenario" (%jobj "type" "string"
                             "description" "Registered scenario name defined with DEFGBC-SCENARIO.")
           "steps" (%jobj "type" "array"
                          "items" (%jobj "type" "object")
                          "description" "Inline JSON array of scenario step objects (boot_cgb, step_frames, hold, assert_struct, assert_entity_state, assert_oam_count, assert_frame_cpu, assert_sp_above, snapshot, restore, screenshot).")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name; defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-run-scenario)

  *%chroma-2b-mcp-tool-names*)

(defun unregister-chroma-2b-mcp-tools ()
  "Unregister the 4 CHROMA Phase 2B MCP extension tools."
  (dolist (name *%chroma-2b-mcp-tool-names*)
    (gbc:unregister-gbc-mcp-tool name))
  t)

;; Automatically register Phase 2B MCP tools when semantic-debug.lisp loads.
(register-chroma-2b-mcp-tools)

;;; ---------------------------------------------------------------------------
;;; 6. Wave 3 CHROMA MCP Tools & Program Summary Resource
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-wave3-mcp-tool-names*
  '("chroma_hot_patch" "chroma_inspect_scene" "chroma_import_uge"))

(defun %mcp-chroma-hot-patch (machine args)
  (let* ((kind-raw (or (%arg args "kind") "bg"))
         (index (%arg args "index"))
         (colors (%arg args "colors")))
    (unless (stringp kind-raw)
      (%signal-invalid-params "kind must be 'bg' or 'obj'"))
    (unless (and (integerp index) (<= 0 index 7))
      (%signal-invalid-params "index must be an integer in 0..7"))
    (unless (and (or (vectorp colors) (listp colors))
                 (= (length colors) 4))
      (%signal-invalid-params "colors must be a 4-element array of RGB555 integers or '#RRGGBB' strings"))
    (let* ((kind-kw (cond
                      ((string-equal kind-raw "bg") :bg)
                      ((string-equal kind-raw "obj") :obj)
                      (t (%signal-invalid-params "Unknown palette kind: ~S (expected 'bg' or 'obj')" kind-raw))))
           (bytes (chroma-hot-patch-palette machine kind-kw index colors)))
      (%jobj "patched" t
             "kind" (string-downcase (symbol-name kind-kw))
             "index" index
             "bytes" (coerce bytes 'vector)))))

(defun %scene-asset->json (sc)
  (%jobj "name" (scene-name sc)
         "width" (scene-width sc)
         "height" (scene-height sc)
         "label" (or (scene-label sc) "")
         "collision_label" (or (scene-collision-label sc) "")
         "actor_count" (length (scene-actors sc))
         "trigger_count" (length (scene-triggers sc))
         "exit_count" (length (scene-exits sc))
         "dialog_count" (length (scene-dialogs sc))
         "actors" (coerce (mapcar (lambda (a) (%semantic-value->json a nil))
                                  (scene-actors sc))
                          'vector)
         "exits" (coerce (mapcar (lambda (e) (%semantic-value->json e nil))
                                 (scene-exits sc))
                         'vector)
         "triggers" (coerce (mapcar (lambda (tr) (%semantic-value->json tr nil))
                                    (scene-triggers sc))
                            'vector)))

(defun %mcp-chroma-inspect-scene (machine args)
  (let* ((prog-name (%arg args "program"))
         (scene-name (%arg args "scene"))
         (prog (%resolve-chroma-program prog-name
                                        :rebuild-if-builder nil
                                        :machine machine)))
    (when (and scene-name (not (stringp scene-name)))
      (%signal-invalid-params "scene must be a string"))
    (if scene-name
        (let ((sc (find-scene-asset scene-name prog)))
          (unless sc
            (%signal-invalid-params "Unknown scene ~S in program ~A" scene-name (program-name prog)))
          (let ((obj (%scene-asset->json sc)))
            (setf (gethash "program" obj) (program-name prog))
            obj))
        (let ((all (mapcar #'%scene-asset->json (program-scenes prog))))
          (%jobj "program" (program-name prog)
                 "count" (length all)
                 "scenes" (coerce all 'vector))))))

(defun %mcp-chroma-import-uge (machine args)
  (declare (ignore machine))
  (let ((path (%arg args "path"))
        (song-name (or (%arg args "name") "UGE_SONG")))
    (unless (and (stringp path) (plusp (length path)))
      (%signal-invalid-params "chroma_import_uge requires a non-empty string 'path'"))
    (unless (probe-file path)
      (%signal-invalid-params "UGE file not found: ~A" path))
    (let* ((octets (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
                     (let* ((len (file-length in))
                            (buf (make-array len :element-type '(unsigned-byte 8))))
                       (read-sequence buf in)
                       buf)))
           (song (parse-uge-octets octets :name song-name))
           (orders (song-asset-orders song))
           (order-lens (if (or (listp orders) (vectorp orders))
                           (coerce (map 'list #'length orders) 'vector)
                           (%jarr))))
      (%jobj "path" (namestring (truename path))
             "file_bytes" (length octets)
             "name" (song-asset-name song)
             "title" (or (song-asset-title song) "")
             "artist" (or (song-asset-artist song) "")
             "ticks_per_row" (song-asset-ticks-per-row song)
             "pattern_count" (length (song-asset-patterns song))
             "instrument_count" (length (song-asset-instruments song))
             "wave_count" (length (song-asset-waves song))
             "order_lengths" order-lens))))

(defun %chroma-program-summary-resource (machine)
  (declare (ignore machine))
  (let ((prog *active-chroma-program*))
    (if prog
        (%jobj "active" t
               "name" (program-name prog)
               "title" (program-title prog)
               "section_count" (length (program-sections prog))
               "struct_count" (length (program-structs prog))
               "entity_count" (length (program-entities prog))
               "scene_count" (length (program-scenes prog))
               "song_count" (length (program-songs prog))
               "sfx_count" (length (program-sfx prog))
               "structs" (coerce (mapcar #'struct-name (program-structs prog)) 'vector)
               "entities" (coerce (mapcar #'entity-name (program-entities prog)) 'vector)
               "scenes" (coerce (mapcar #'scene-name (program-scenes prog)) 'vector)
               "songs" (coerce (mapcar #'song-asset-name (program-songs prog)) 'vector)
               "sfx" (coerce (mapcar #'sfx-asset-name (program-sfx prog)) 'vector))
        (%jobj "active" :false
               "message" "No active CHROMA program compiled yet. Call chroma_compile first."))))

(defun register-chroma-wave3-mcp-tools ()
  "Register Wave 3 CHROMA MCP tools (chroma_hot_patch, chroma_inspect_scene, chroma_import_uge)
and the chroma://program/summary MCP resource."
  (gbc:register-gbc-mcp-tool
   "chroma_hot_patch"
   "Live zero-reset hot-patch of a CGB BG or OBJ 4-color palette directly into the running emulator's palette RAM."
   (%schema-obj
    (%jobj "kind" (%jobj "type" "string" "enum" (%jarr "bg" "obj") "default" "bg"
                         "description" "Palette kind: 'bg' or 'obj'.")
           "index" (%jobj "type" "integer" "minimum" 0 "maximum" 7
                          "description" "Palette slot index (0..7).")
           "colors" (%jobj "type" "array" "minItems" 4 "maxItems" 4
                           "description" "4 color entries as RGB555 integers (0..32767) or '#RRGGBB' hex strings."))
    :required '("index" "colors"))
   #'%mcp-chroma-hot-patch)

  (gbc:register-gbc-mcp-tool
   "chroma_inspect_scene"
   "Inspect registered CHROMA Layer 3 defscene rooms (dimensions, actors, exits, triggers, dialogs) in the active or named CHROMA program."
   (%schema-obj
    (%jobj "scene" (%jobj "type" "string"
                          "description" "Optional scene name; omit to list all scenes in the program.")
           "program" (%jobj "type" "string"
                            "description" "Optional CHROMA program name (e.g. 'chroma-quest'); defaults to *ACTIVE-CHROMA-PROGRAM*.")))
   #'%mcp-chroma-inspect-scene)

  (gbc:register-gbc-mcp-tool
   "chroma_import_uge"
   "Parse a Thor Tracker / hUGETracker .uge v5 or v6 song file and return its title, artist, tempo, pattern/instrument/wave counts, and order lengths."
   (%schema-obj
    (%jobj "path" (%jobj "type" "string" "description" "Filesystem path to the .uge song file.")
           "name" (%jobj "type" "string" "default" "UGE_SONG" "description" "Optional CHROMA song symbol name."))
    :required '("path"))
   #'%mcp-chroma-import-uge)

  (when (fboundp 'gbc:register-gbc-mcp-resource)
    (gbc:register-gbc-mcp-resource
     "chroma://program/summary"
     "CHROMA Active Program Summary"
     "JSON summary of the active CHROMA program's sections, WRAM structs, SoA entity pools, Layer 3 scenes, songs, and SFX."
     "application/json"
     #'%chroma-program-summary-resource))

  *%chroma-wave3-mcp-tool-names*)

(defun unregister-chroma-wave3-mcp-tools ()
  "Unregister Wave 3 CHROMA MCP tools and resource."
  (dolist (name *%chroma-wave3-mcp-tool-names*)
    (gbc:unregister-gbc-mcp-tool name))
  (when (fboundp 'gbc:unregister-gbc-mcp-resource)
    (gbc:unregister-gbc-mcp-resource "chroma://program/summary"))
  t)

(register-chroma-wave3-mcp-tools)
