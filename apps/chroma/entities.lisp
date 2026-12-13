;;;; CHROMA Phase 2B GOAL Entities (Structure-of-Arrays) & State Machines.
;;;;
;;;; Compiles declarative `(defentity ...)` specifications into:
;;;;   - Contiguous Structure-of-Arrays (SoA) WRAM pools (`<NAME>.<FIELD>`, plus
;;;;     `<NAME>.<FIELD>_HI` for 16-bit `:u16`/`:s16`/`:fixed8.8` fields)
;;;;   - Registered `chroma-entity-schema` metadata on `*current-program*`
;;;;   - Fast SM83 pool & state-machine procs (`<NAME>_INIT_POOL`, `<NAME>_SPAWN`,
;;;;     `<NAME>_DESPAWN`, `<NAME>_GO_STATE`, `<NAME>_TICK_ALL`) and 16-bit jump
;;;;     tables (`<NAME>_TICK_TABLE`, optional `_ENTER_TABLE` / `_EXIT_TABLE`)
;;;;   - Hardware OAM sync routine (`emit-entity-oam-sync` -> `<NAME>_SYNC_OAM`)
;;;;
;;;; CRITICAL INVARIANT: Register C holds the active entity slot index (0..pool-1)
;;;; across all state handlers and transitions.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Field & State Clause Parsing
;;; ---------------------------------------------------------------------------

(defun %as-keyword (x)
  (if (keywordp x)
      x
      (intern (string-upcase (normalize-symbol-name x)) :keyword)))

(defun %unquote-init (val)
  (if (and (consp val) (eq (car val) 'quote) (consp (cdr val)) (null (cddr val)))
      (second val)
      val))

(defun %parse-entity-field-spec (ename spec pool offset)
  "Parse `(fname type &key init)` into a CHROMA-FIELD-SCHEMA for entity ENAME."
  (unless (and (consp spec) (>= (length spec) 2))
    (error 'chroma-error
           :format-control "Invalid entity field specification ~S in entity ~A."
           :format-arguments (list spec ename)))
  (let* ((raw-name (first spec))
         (type-spec (second spec))
         (plist (cddr spec))
         (fname (normalize-symbol-name raw-name))
         (init-supplied-p (not (eq (getf plist :init :%missing%) :%missing%)))
         (raw-init (if init-supplied-p (%unquote-init (getf plist :init)) nil))
         (lbl (format nil "~A.~A" ename fname)))
    (cond
      ((member type-spec '(:u8 :s8))
       (make-chroma-field-schema
        :name fname :type type-spec :offset offset :size 1
        :init (if init-supplied-p raw-init 0)
        :label lbl :hi-label nil))
      ((member type-spec '(:u16 :s16 :fixed8.8))
       (make-chroma-field-schema
        :name fname :type type-spec :offset offset :size 2
        :init (if init-supplied-p raw-init 0)
        :label lbl :hi-label (format nil "~A.~A_HI" ename fname)))
      ((and (consp type-spec) (eq (car type-spec) :enum))
       (let* ((kws (mapcar #'%as-keyword (cdr type-spec)))
              (alist (loop for kw in kws for i from 0 collect (cons kw i))))
         (unless kws
           (error 'chroma-error :format-control "Empty :enum field ~A in entity ~A."
                                :format-arguments (list fname ename)))
         (make-chroma-field-schema
          :name fname :type :enum :offset offset :size 1
          :init (if init-supplied-p raw-init (first kws))
          :enum-values alist
          :label lbl :hi-label nil)))
      ((and (consp type-spec) (eq (car type-spec) :bits))
       (let* ((kws (mapcar #'%as-keyword (cdr type-spec)))
              (alist (loop for kw in kws for i from 0 collect (cons kw i))))
         (when (> (length kws) 8)
           (error 'chroma-error :format-control ":bits field ~A has >8 flags (~D)."
                                :format-arguments (list fname (length kws))))
         (make-chroma-field-schema
          :name fname :type :bits :offset offset :size 1
          :init (if init-supplied-p raw-init 0)
          :bit-names alist
          :label lbl :hi-label nil)))
      (t
       (error 'chroma-error
              :format-control "Unsupported field type ~S for field ~A in entity ~A (pool ~D)."
              :format-arguments (list type-spec fname ename pool))))))

(defun %parse-state-clause (ename clause id)
  "Parse `(:state kw (:enter ...) (:tick ...) (:exit ...))` ->
(VALUES chroma-state-schema enter-body tick-body exit-body)."
  (unless (and (consp clause) (eq (car clause) :state) (>= (length clause) 2))
    (error 'chroma-error
           :format-control "Invalid :state clause ~S in entity ~A."
           :format-arguments (list clause ename)))
  (let* ((kw (%as-keyword (second clause)))
         (sname (symbol-name kw))
         (hooks (cddr clause))
         (enter-body nil)
         (tick-body nil)
         (exit-body nil))
    (dolist (h hooks)
      (unless (and (consp h) (keywordp (car h)))
        (error 'chroma-error
               :format-control "Invalid hook ~S in state ~S of entity ~A."
               :format-arguments (list h kw ename)))
      (ecase (car h)
        (:enter (setf enter-body (append enter-body (cdr h))))
        (:tick  (setf tick-body  (append tick-body  (cdr h))))
        (:exit  (setf exit-body  (append exit-body  (cdr h))))))
    (values (make-chroma-state-schema
             :name kw
             :id id
             :enter-label (when enter-body (format nil "~A_~A_ENTER" ename sname))
             :tick-label  (when tick-body  (format nil "~A_~A_TICK"  ename sname))
             :exit-label  (when exit-body  (format nil "~A_~A_EXIT"  ename sname)))
            enter-body
            tick-body
            exit-body)))

;;; ---------------------------------------------------------------------------
;;; 2. SM83 Indexing, Jump-Table Dispatch & State Body Compiler Helpers
;;; ---------------------------------------------------------------------------

(defun %entity-ensure-helpers ()
  "Ensure ROM0 `ChromaJumpHL` and `ChromaNoopRet` helpers exist."
  (if (fboundp '%ensure-jump-hl-helper)
      (funcall '%ensure-jump-hl-helper)
      (unless (find-section "ChromaJumpHL" *current-program*)
        (with-section ("ChromaJumpHL" :kind :rom0 :bank 0 :metadata '(:runtime t))
          (emit-label "ChromaJumpHL")
          (emit-asm :jp :hl))))
  (if (fboundp '%ensure-noop-ret-helper)
      (funcall '%ensure-noop-ret-helper)
      (unless (find-section "ChromaNoopRet" *current-program*)
        (with-section ("ChromaNoopRet" :kind :rom0 :bank 0 :metadata '(:runtime t))
          (emit-label "ChromaNoopRet")
          (emit-asm :ret)))))

(defun %emit-soa-index-hl (array-label)
  "Load HL = ARRAY-LABEL + C (unsigned 8-bit slot index in C). Clobbers HL, B, flags; preserves A, C, D, E."
  (emit-asm :ld :hl array-label)
  (emit-asm :ld :b 0)
  (emit-asm :add :hl :bc))

(defun %emit-jump-table-call (table-label)
  "Call 16-bit proc pointer at TABLE-LABEL[A * 2] via `ChromaJumpHL`.
Input:  A = state ID (0..127), C = entity slot index.
Preserves C across lookup and into target handler; handler's RET returns right after."
  (let ((nc-lbl (%gen-local-label "JTBL_NC")))
    (emit-asm :add :a :a)
    (emit-asm :ld :hl table-label)
    (emit-asm :add :a :l)
    (emit-asm :ld :l :a)
    (emit-asm :jr :nc nc-lbl)
    (emit-asm :inc :h)
    (emit-local-label nc-lbl)
    (emit-asm :ld :a '(:hl+))
    (emit-asm :ld :h '(:hl))
    (emit-asm :ld :l :a)
    (emit-asm :call "ChromaJumpHL")))

(defun %maybe-with-wram-bank (wram-bank thunk)
  (if (and (integerp wram-bank) (plusp wram-bank))
      (with-wram-bank wram-bank
        (funcall thunk))
      (funcall thunk)))

(defun %compile-entity-body-fallback (forms)
  "Standalone fallback state-body compiler when Track 1 `compile-goal-body` is not loaded.
Supports `(go-state :kw)`, `(progn ...)`, `(asm ...)`, and direct Lisp emitter calls."
  (dolist (form forms)
    (cond
      ((null form) nil)
      ((and (consp form) (eq (car form) 'go-state))
       (go-state (second form)))
      ((and (consp form) (eq (car form) 'progn))
       (%compile-entity-body-fallback (cdr form)))
      (t
       (eval form)))))

(defun %compile-entity-state-body (schema body-forms)
  "Compile BODY-FORMS under `*current-entity-schema*` = SCHEMA and terminate with `RET`."
  (let ((*current-entity-schema* schema))
    (if (fboundp 'compile-goal-body)
        (funcall 'compile-goal-body body-forms)
        (%compile-entity-body-fallback body-forms)))
  (emit-asm :ret))

;;; ---------------------------------------------------------------------------
;;; 3. DEFENTITY Core Implementation
;;; ---------------------------------------------------------------------------

(defun %emit-entity-section (sec-name code-kind sec-bank auto-p thunk)
  "Emit one entity proc/table: separate section when bank is fixed/ROM0, shared section when :auto."
  (if auto-p
      (funcall thunk)
      (with-section (sec-name :kind code-kind :bank sec-bank :metadata '(:entity t))
        (funcall thunk))))

(defun %define-entity (name options clauses)
  "Runtime engine for `(defentity name (&key pool bank metasprite code-bank) &body clauses)`."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for defentity ~A."
                         :format-arguments (list name)))
  (destructuring-bind (&key (pool 8) (bank 0) metasprite (code-bank :rom0)) options
    (unless (and (integerp pool) (<= 1 pool 255))
      (error 'chroma-error
             :format-control "Entity ~A pool size ~S must be an integer in 1..255."
             :format-arguments (list name pool)))
    (let* ((ename (normalize-symbol-name name))
           (wram-bank (if (or (null bank) (eql bank 0)) 0 bank))
           (wram-kind (if (zerop wram-bank) :wram0 :wramx))
           (code-kind (if (or (eq code-bank :rom0) (eql code-bank 0)) :rom0 :romx))
           (sec-bank (cond
                       ((eq code-kind :rom0) 0)
                       ((integerp code-bank) code-bank)
                       ((eq code-bank :auto) :auto)
                       (t 1)))
           (auto-code-p (eq sec-bank :auto))
           (field-clauses nil)
           (state-clauses nil))
      ;; 1. Partition clauses into field specs and :state specs
      (dolist (c clauses)
        (if (and (consp c) (eq (car c) :state))
            (push c state-clauses)
            (push c field-clauses)))
      (setf field-clauses (nreverse field-clauses)
            state-clauses (nreverse state-clauses))
      (unless state-clauses
        (setf state-clauses (list '(:state :default))))
      (when (> (length state-clauses) 127)
        (error 'chroma-error :format-control "Entity ~A has >127 states." :format-arguments (list ename)))

      ;; 2. Parse states
      (let ((state-schemas nil)
            (state-bodies nil) ; list of (state-schema enter-body tick-body exit-body)
            (any-enter-p nil)
            (any-exit-p nil))
        (loop for sc in state-clauses
              for id from 0
              do (multiple-value-bind (st enter-b tick-b exit-b)
                     (%parse-state-clause ename sc id)
                   (when enter-b (setf any-enter-p t))
                   (when exit-b  (setf any-exit-p t))
                   (push st state-schemas)
                   (push (list st enter-b tick-b exit-b) state-bodies)))
        (setf state-schemas (nreverse state-schemas)
              state-bodies (nreverse state-bodies))

        ;; 3. Build implicit ACTIVE & STATE fields + user fields
        (let* ((state-kws (mapcar #'state-name state-schemas))
               (all-field-specs
                 (list* `(active :u8 :init 0)
                        `(state (:enum ,@state-kws) :init ,(first state-kws))
                        field-clauses))
               (fields nil)
               (soa-labels nil)
               (byte-offset 0))
          (dolist (fspec all-field-specs)
            (let ((fs (%parse-entity-field-spec ename fspec pool byte-offset)))
              (push fs fields)
              (push (field-label fs) soa-labels)
              (incf byte-offset pool)
              (when (field-hi-label fs)
                (push (field-hi-label fs) soa-labels)
                (incf byte-offset pool))))
          (setf fields (nreverse fields)
                soa-labels (nreverse soa-labels))

          (let* ((active-lbl (field-label (first fields)))
                 (state-lbl  (field-label (second fields)))
                 (init-lbl       (format nil "~A_INIT_POOL" ename))
                 (spawn-lbl      (format nil "~A_SPAWN" ename))
                 (despawn-lbl    (format nil "~A_DESPAWN" ename))
                 (go-state-lbl   (format nil "~A_GO_STATE" ename))
                 (tick-all-lbl   (format nil "~A_TICK_ALL" ename))
                 (tick-tbl-lbl   (format nil "~A_TICK_TABLE" ename))
                 (enter-tbl-lbl  (format nil "~A_ENTER_TABLE" ename))
                 (exit-tbl-lbl   (format nil "~A_EXIT_TABLE" ename))
                 (schema (make-chroma-entity-schema
                          :name ename
                          :pool-size pool
                          :bank wram-bank
                          :metasprite metasprite
                          :fields fields
                          :states state-schemas
                          :soa-labels soa-labels
                          :init-label init-lbl
                          :spawn-label spawn-lbl
                          :despawn-label despawn-lbl
                          :go-state-label go-state-lbl
                          :tick-all-label tick-all-lbl
                          :tick-table-label tick-tbl-lbl)))

            ;; 4. Register schema on *CURRENT-PROGRAM* BEFORE compiling state bodies
            (setf (program-entities *current-program*)
                  (append (remove ename (program-entities *current-program*)
                                  :key #'entity-name :test #'string-equal)
                          (list schema)))

            ;; 5. Allocate SoA WRAM arrays (one contiguous POOL-byte array per byte plane)
            (with-section ((format nil "~A_SOA" ename)
                           :kind wram-kind :bank wram-bank
                           :metadata (list :entity ename :soa t))
              (dolist (f fields)
                (emit-label (field-label f))
                (emit-space pool 0)
                (when (field-hi-label f)
                  (emit-label (field-hi-label f))
                  (emit-space pool 0))))

            ;; 6. Ensure ROM0 ChromaJumpHL & ChromaNoopRet helpers exist
            (%entity-ensure-helpers)

            ;; 7. Emit all entity procs, state hooks, and jump tables
            (flet ((emit-all-code ()
                     ;; (a) <NAME>_INIT_POOL: zeroes ACTIVE[0..pool-1]
                     (%emit-entity-section
                      init-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label init-lbl)
                        (%maybe-with-wram-bank
                         wram-bank
                         (lambda ()
                           (let ((loop-lbl (%gen-local-label "EINIT")))
                             (emit-asm :ld :hl active-lbl)
                             (emit-asm :ld :b pool)
                             (emit-asm :xor :a)
                             (emit-local-label loop-lbl)
                             (emit-asm :ld '(:hl+) :a)
                             (emit-asm :dec :b)
                             (emit-asm :jr :nz loop-lbl))))
                        (emit-asm :ret)))

                     ;; (b) <NAME>_SPAWN: finds free slot C, initializes fields & STATE=0, calls state 0 :enter, returns A=C (or $FF if full)
                     (%emit-entity-section
                      spawn-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label spawn-lbl)
                        (%maybe-with-wram-bank
                         wram-bank
                         (lambda ()
                           (let ((scan-lbl (%gen-local-label "ESPAWN_SCAN"))
                                 (found-lbl (%gen-local-label "ESPAWN_FOUND"))
                                 (done-lbl (%gen-local-label "ESPAWN_DONE"))
                                 (state0-enter (state-enter-label (first state-schemas))))
                             (emit-asm :ld :hl active-lbl)
                             (emit-asm :ld :c 0)
                             (emit-local-label scan-lbl)
                             (emit-asm :ld :a '(:hl+))
                             (emit-asm :or :a)
                             (emit-asm :jr :z found-lbl)
                             (emit-asm :inc :c)
                             (emit-asm :ld :a :c)
                             (emit-asm :cp pool)
                             (emit-asm :jr :nz scan-lbl)
                             (emit-asm :ld :a #xFF)
                             (emit-asm :jr done-lbl)
                             (emit-local-label found-lbl)
                             ;; ACTIVE[C] = 1 (HL was incremented past ACTIVE[C])
                             (emit-asm :dec :hl)
                             (emit-asm :ld '(:hl) 1)
                             ;; STATE[C] = 0
                             (%emit-soa-index-hl state-lbl)
                             (emit-asm :ld '(:hl) 0)
                             ;; Initialize every user field's SoA entry [C] to its encoded :init
                             (dolist (f (cddr fields))
                               (let ((enc (encode-field-value f (field-init f))))
                                 (%emit-soa-index-hl (field-label f))
                                 (emit-asm :ld '(:hl) (ldb (byte 8 0) enc))
                                 (when (field-hi-label f)
                                   (%emit-soa-index-hl (field-hi-label f))
                                   (emit-asm :ld '(:hl) (ldb (byte 8 8) enc)))))
                             ;; Invoke state 0's :enter hook (preserving C)
                             (when state0-enter
                               (emit-asm :push :bc)
                               (emit-asm :call state0-enter)
                               (emit-asm :pop :bc))
                             (emit-asm :ld :a :c)
                             (emit-local-label done-lbl)
                             ;; Preserve return value in E across WRAMX bank restore epilogue
                             (when (and (integerp wram-bank) (plusp wram-bank))
                               (emit-asm :ld :e :a)))))
                        (when (and (integerp wram-bank) (plusp wram-bank))
                          (emit-asm :ld :a :e))
                        (emit-asm :ret)))

                     ;; (c) <NAME>_DESPAWN: C = slot; calls current state's :exit (if any), sets ACTIVE[C] = 0
                     (%emit-entity-section
                      despawn-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label despawn-lbl)
                        (%maybe-with-wram-bank
                         wram-bank
                         (lambda ()
                           (when any-exit-p
                             (emit-asm :push :bc)
                             (%emit-soa-index-hl state-lbl)
                             (emit-asm :ld :a '(:hl))
                             (%emit-jump-table-call exit-tbl-lbl)
                             (emit-asm :pop :bc))
                           (%emit-soa-index-hl active-lbl)
                           (emit-asm :ld '(:hl) 0)))
                        (emit-asm :ret)))

                     ;; (d) <NAME>_GO_STATE: C = slot, A = target state ID; exit old -> store STATE[C] -> enter new; preserves C
                     (%emit-entity-section
                      go-state-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label go-state-lbl)
                        (emit-asm :push :bc)
                        ;; Preserve target state ID in D across WRAMX bank-switch prologue if banked
                        (when (and (integerp wram-bank) (plusp wram-bank))
                          (emit-asm :ld :d :a))
                        (%maybe-with-wram-bank
                         wram-bank
                         (lambda ()
                           (when (and (integerp wram-bank) (plusp wram-bank))
                             (emit-asm :ld :a :d))
                           (when any-exit-p
                             ;; Save new state ID (A) and C across old state's :exit hook
                             (emit-asm :push :af)
                             (emit-asm :push :bc)
                             (%emit-soa-index-hl state-lbl)
                             (emit-asm :ld :a '(:hl))
                             (%emit-jump-table-call exit-tbl-lbl)
                             (emit-asm :pop :bc)
                             (emit-asm :pop :af))
                           ;; Store STATE[C] = new_id (A still holds new_id!)
                           (%emit-soa-index-hl state-lbl)
                           (emit-asm :ld '(:hl) :a)
                           (when any-enter-p
                             (%emit-jump-table-call enter-tbl-lbl))))
                        (emit-asm :pop :bc)
                        (emit-asm :ret)))

                     ;; (e) <NAME>_TICK_ALL: loops C = 0..pool-1; dispatches STATE[C] via TICK_TABLE
                     (%emit-entity-section
                      tick-all-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label tick-all-lbl)
                        (%maybe-with-wram-bank
                         wram-bank
                         (lambda ()
                           (let ((loop-lbl (%gen-local-label "ETICK_LOOP"))
                                 (next-lbl (%gen-local-label "ETICK_NEXT")))
                             (emit-asm :ld :c 0)
                             (emit-local-label loop-lbl)
                             (%emit-soa-index-hl active-lbl)
                             (emit-asm :ld :a '(:hl))
                             (emit-asm :or :a)
                             (emit-asm :jr :z next-lbl)
                             (emit-asm :push :bc)
                             (%emit-soa-index-hl state-lbl)
                             (emit-asm :ld :a '(:hl))
                             (%emit-jump-table-call tick-tbl-lbl)
                             (emit-asm :pop :bc)
                             (emit-local-label next-lbl)
                             (emit-asm :inc :c)
                             (emit-asm :ld :a :c)
                             (emit-asm :cp pool)
                             (emit-asm :jr :nz loop-lbl))))
                        (emit-asm :ret)))

                     ;; (f) Jump tables: TICK_TABLE (always), ENTER_TABLE / EXIT_TABLE (when used)
                     (%emit-entity-section
                      tick-tbl-lbl code-kind sec-bank auto-code-p
                      (lambda ()
                        (emit-label tick-tbl-lbl)
                        (dolist (st state-schemas)
                          (emit-word (or (state-tick-label st) "ChromaNoopRet")))))
                     (when any-enter-p
                       (%emit-entity-section
                        enter-tbl-lbl code-kind sec-bank auto-code-p
                        (lambda ()
                          (emit-label enter-tbl-lbl)
                          (dolist (st state-schemas)
                            (emit-word (or (state-enter-label st) "ChromaNoopRet"))))))
                     (when any-exit-p
                       (%emit-entity-section
                        exit-tbl-lbl code-kind sec-bank auto-code-p
                        (lambda ()
                          (emit-label exit-tbl-lbl)
                          (dolist (st state-schemas)
                            (emit-word (or (state-exit-label st) "ChromaNoopRet"))))))

                     ;; (g) Individual state hook procs (:enter, :tick, :exit)
                     (dolist (sb state-bodies)
                       (destructuring-bind (st enter-b tick-b exit-b) sb
                         (when enter-b
                           (%emit-entity-section
                            (state-enter-label st) code-kind sec-bank auto-code-p
                            (lambda ()
                              (emit-label (state-enter-label st))
                              (%compile-entity-state-body schema enter-b))))
                         (when tick-b
                           (%emit-entity-section
                            (state-tick-label st) code-kind sec-bank auto-code-p
                            (lambda ()
                              (emit-label (state-tick-label st))
                              (%compile-entity-state-body schema tick-b))))
                         (when exit-b
                           (%emit-entity-section
                            (state-exit-label st) code-kind sec-bank auto-code-p
                            (lambda ()
                              (emit-label (state-exit-label st))
                              (%compile-entity-state-body schema exit-b))))))))
              (if auto-code-p
                  (with-section ((format nil "~A_CODE" ename)
                                 :kind :romx :bank :auto
                                 :metadata (list :entity ename :code t))
                    (emit-all-code))
                  (emit-all-code)))
            schema))))))

(defmacro defentity (name (&key (pool 8) (bank 0) metasprite (code-bank :rom0)) &body clauses)
  "Declare a GOAL SoA entity pool and finite state machine in *CURRENT-PROGRAM*.
CLAUSES are field specs `(fname type &key init)` and state specs
`(:state state-kw (:enter ...) (:tick ...) (:exit ...))`."
  `(%define-entity ',name
                   (list :pool ,pool
                         :bank ,bank
                         :metasprite ,metasprite
                         :code-bank ,code-bank)
                   ',clauses))

;;; ---------------------------------------------------------------------------
;;; 4. Entity Helper Emitters & State Transition
;;; ---------------------------------------------------------------------------

(defun go-state (state-name)
  "Emit a state transition to STATE-NAME for the active entity slot in register C.
Preserves register C."
  (unless *current-entity-schema*
    (error 'chroma-error
           :format-control "go-state ~S called outside a DEFENTITY state body."
           :format-arguments (list state-name)))
  (let ((st (find-state-schema *current-entity-schema* state-name)))
    (unless st
      (error 'chroma-error
             :format-control "Unknown state ~S for entity ~A (valid: ~S)."
             :format-arguments (list state-name
                                     (entity-name *current-entity-schema*)
                                     (mapcar #'state-name (entity-states *current-entity-schema*)))))
    (emit-asm :ld :a (state-id st))
    (emit-asm :call (entity-go-state-label *current-entity-schema*))))

(defun %entity-proc-label (entity-name slot-reader suffix)
  (let ((schema (find-entity-schema entity-name)))
    (if schema
        (funcall slot-reader schema)
        (format nil "~A_~A" (normalize-symbol-name entity-name) suffix))))

(defun emit-entity-init-pool (entity-name)
  "Emit `call <ENTITY>_INIT_POOL` into *CURRENT-SECTION*."
  (emit-asm :call (%entity-proc-label entity-name #'entity-init-label "INIT_POOL")))

(defun emit-entity-spawn (entity-name)
  "Emit `call <ENTITY>_SPAWN` (returns slot index in A, or $FF if full) into *CURRENT-SECTION*."
  (emit-asm :call (%entity-proc-label entity-name #'entity-spawn-label "SPAWN")))

(defun emit-entity-despawn (entity-name)
  "Emit `call <ENTITY>_DESPAWN` (expects slot index in C) into *CURRENT-SECTION*."
  (emit-asm :call (%entity-proc-label entity-name #'entity-despawn-label "DESPAWN")))

(defun emit-entity-tick-all (entity-name)
  "Emit `call <ENTITY>_TICK_ALL` into *CURRENT-SECTION*."
  (emit-asm :call (%entity-proc-label entity-name #'entity-tick-all-label "TICK_ALL")))

;;; ---------------------------------------------------------------------------
;;; 5. Entity -> Hardware OAM Sync (`emit-entity-oam-sync`)
;;; ---------------------------------------------------------------------------

(defun emit-entity-oam-sync (entity-name &key (oam-slot-base 0) (tile 1) (palette 0) (flags 0) (bank :rom0))
  "Emit proc `<NAME>_SYNC_OAM` synchronizing ENTITY-NAME's active slots into hardware OAM
starting at `$FE00 + (oam-slot-base * 4)`.
- Inactive slots write `Y = 0` (hiding the sprite).
- Active slots write `(Y, X, tile, (logior flags (logand palette 7)))`, using `Y_HI`/`X_HI`
  when Y/X are `:fixed8.8` fields.
Returns the emitted proc label string `<NAME>_SYNC_OAM`."
  (unless *current-program*
    (error 'chroma-error :format-control "No active CHROMA program for emit-entity-oam-sync."))
  (let ((schema (find-entity-schema entity-name)))
    (unless schema
      (error 'chroma-error
             :format-control "Unknown entity ~S for emit-entity-oam-sync."
             :format-arguments (list entity-name)))
    (let* ((ename (entity-name schema))
           (pool (entity-pool-size schema))
           (wram-bank (entity-bank schema))
           (active-field (find-field-schema schema "ACTIVE"))
           (y-field (find-field-schema schema "Y"))
           (x-field (find-field-schema schema "X")))
      (unless (and active-field y-field x-field)
        (error 'chroma-error
               :format-control "Entity ~A must define X and Y fields for emit-entity-oam-sync."
               :format-arguments (list ename)))
      (unless (and (integerp oam-slot-base) (<= 0 oam-slot-base) (<= (+ oam-slot-base pool) 40))
        (error 'chroma-error
               :format-control "OAM slot range ~D..~D for entity ~A exceeds 40 hardware OAM sprites."
               :format-arguments (list oam-slot-base (+ oam-slot-base pool -1) ename)))
      (let* ((active-lbl (field-label active-field))
             (y-lbl (if (eq (field-type y-field) :fixed8.8)
                        (field-hi-label y-field)
                        (field-label y-field)))
             (x-lbl (if (eq (field-type x-field) :fixed8.8)
                        (field-hi-label x-field)
                        (field-label x-field)))
             (proc-lbl (format nil "~A_SYNC_OAM" ename))
             (oam-addr (+ +oam-base+ (* oam-slot-base 4)))
             (attr-byte (logand (logior flags (logand palette 7)) #xFF))
             (tile-byte (logand tile #xFF))
             (code-kind (if (or (eq bank :rom0) (eql bank 0)) :rom0 :romx))
             (sec-bank (cond
                         ((eq code-kind :rom0) 0)
                         ((integerp bank) bank)
                         ((eq bank :auto) :auto)
                         (t 1))))
        (with-section (proc-lbl :kind code-kind :bank sec-bank :metadata (list :entity ename :oam-sync t))
          (emit-label proc-lbl)
          (%maybe-with-wram-bank
           wram-bank
           (lambda ()
             (let ((loop-lbl (%gen-local-label "EOAM_LOOP"))
                   (active-br (%gen-local-label "EOAM_ACT"))
                   (next-lbl (%gen-local-label "EOAM_NEXT")))
               (emit-asm :ld :de oam-addr)
               (emit-asm :ld :c 0)
               (emit-local-label loop-lbl)
               ;; Check ACTIVE[C]
               (%emit-soa-index-hl active-lbl)
               (emit-asm :ld :a '(:hl))
               (emit-asm :or :a)
               (emit-asm :jr :nz active-br)
               ;; Inactive: hide sprite (Y = 0) and advance DE by 4
               (emit-asm :xor :a)
               (emit-asm :ld '(:de) :a)
               (emit-asm :inc :de)
               (emit-asm :inc :de)
               (emit-asm :inc :de)
               (emit-asm :inc :de)
               (emit-asm :jr next-lbl)
               ;; Active: copy Y, X, tile, attr
               (emit-local-label active-br)
               (%emit-soa-index-hl y-lbl)
               (emit-asm :ld :a '(:hl))
               (emit-asm :ld '(:de) :a)
               (emit-asm :inc :de)
               (%emit-soa-index-hl x-lbl)
               (emit-asm :ld :a '(:hl))
               (emit-asm :ld '(:de) :a)
               (emit-asm :inc :de)
               (emit-asm :ld :a tile-byte)
               (emit-asm :ld '(:de) :a)
               (emit-asm :inc :de)
               (emit-asm :ld :a attr-byte)
               (emit-asm :ld '(:de) :a)
               (emit-asm :inc :de)
               (emit-local-label next-lbl)
               (emit-asm :inc :c)
               (emit-asm :ld :a :c)
               (emit-asm :cp pool)
               (emit-asm :jr :nz loop-lbl))))
          (emit-asm :ret))
        proc-lbl))))
