;;;; Declarative Scenario & Invariant Runner for CHROMA Phase 2B.
;;;;
;;;; Supports both Lisp DSL scenarios (DEFGBC-SCENARIO / RUN-GBC-SCENARIO) and
;;;; JSON hash-table step arrays (from the CHROMA_RUN_SCENARIO MCP tool).

(in-package #:generix.chroma)

(declaim (ftype function chroma-read-struct chroma-read-entities))

;;; ---------------------------------------------------------------------------
;;; 1. Scenario Result Model & Registry
;;; ---------------------------------------------------------------------------

(defstruct (chroma-scenario-result (:conc-name scenario-))
  (passed-p t :type boolean)
  (checks nil :type list)
  (frames-run 0 :type fixnum)
  (screenshots nil :type list)
  (failures nil :type list))

(defvar *chroma-scenarios* (make-hash-table :test #'equal)
  "Registry of named CHROMA scenarios: UPCASE-NAME -> (:NAME str :PROGRAM prog :STEPS list).")

(defmacro defgbc-scenario (name (&key program) &body steps)
  "Register a named declarative GBC test/verification scenario."
  (let ((norm (string-upcase (normalize-symbol-name name))))
    `(progn
       (setf (gethash ,norm *chroma-scenarios*)
             (list :name ,norm
                   :program ',program
                   :steps ',steps))
       ',name)))

;;; ---------------------------------------------------------------------------
;;; 2. Button, Comparison & Step-Normalization Helpers
;;; ---------------------------------------------------------------------------

(defun %scenario-truthy-p (val)
  (and val (not (eq val :false))))

(defun %parse-scenario-buttons (buttons)
  "Convert a sequence of button keywords/strings (or an integer bitmask) into an 8-bit joypad mask."
  (cond
    ((null buttons) 0)
    ((integerp buttons) (logand buttons #xFF))
    ((or (listp buttons) (and (vectorp buttons) (not (stringp buttons))))
     (let ((mask 0)
           (items (if (listp buttons) buttons (coerce buttons 'list))))
       (dolist (b items mask)
         (let* ((kw (if (keywordp b)
                        b
                        (intern (string-upcase (normalize-symbol-name b)) :keyword)))
                (pair (assoc kw gbc:*gbc-key-names*)))
           (unless pair
             (error 'chroma-error
                    :format-control "Unknown GBC button in scenario step: ~S"
                    :format-arguments (list b)))
           (setf mask (logior mask (cdr pair)))))))
    (t
     (error 'chroma-error
            :format-control "Invalid buttons specification in scenario: ~S"
            :format-arguments (list buttons)))))

(defun %normalize-step-op (op)
  (let ((s (string-downcase
            (substitute #\- #\_
                        (if (stringp op) op (symbol-name op))))))
    (intern (string-upcase s) :keyword)))

(defun %normalize-compare-op (op)
  (cond
    ((keywordp op)
     (case op
       ((:= :== :eq) :=)
       ((:/= :!= :ne) :/=)
       ((:< :lt) :<)
       ((:<= :le) :<=)
       ((:> :gt) :>)
       ((:>= :ge) :>=)
       ((:has-flag :has_flag) :has-flag)
       ((:lacks-flag :lacks_flag) :lacks-flag)
       (otherwise
        (error 'chroma-error
               :format-control "Unsupported assertion operator: ~S"
               :format-arguments (list op)))))
    ((stringp op)
     (let ((s (string-downcase (string-trim '(#\Space #\Tab) op))))
       (cond
         ((member s '("==" "=" "eq") :test #'string=) :=)
         ((member s '("!=" "/=" "ne") :test #'string=) :/=)
         ((member s '("<" "lt") :test #'string=) :<)
         ((member s '("<=" "le") :test #'string=) :<=)
         ((member s '(">" "gt") :test #'string=) :>)
         ((member s '(">=" "ge") :test #'string=) :>=)
         ((member s '("has_flag" "has-flag") :test #'string=) :has-flag)
         ((member s '("lacks_flag" "lacks-flag") :test #'string=) :lacks-flag)
         (t (error 'chroma-error
                   :format-control "Unsupported assertion operator: ~S"
                   :format-arguments (list op))))))
    ((symbolp op)
     (%normalize-compare-op (intern (string-upcase (symbol-name op)) :keyword)))
    (t
     (error 'chroma-error
            :format-control "Unsupported assertion operator: ~S"
            :format-arguments (list op)))))

(defun %values-equal-p (actual expected)
  (cond
    ((and (realp actual) (realp expected))
     (if (and (integerp actual) (integerp expected))
         (= actual expected)
         (< (abs (- (float actual 1.0d0) (float expected 1.0d0))) 1.0d-4)))
    ((and (or (symbolp actual) (stringp actual))
          (or (symbolp expected) (stringp expected)))
     (string-equal (normalize-symbol-name actual)
                   (normalize-symbol-name expected)))
    ((and (listp actual) (or (listp expected) (and (vectorp expected) (not (stringp expected)))))
     (let ((exp-list (if (listp expected) expected (coerce expected 'list))))
       (and (= (length actual) (length exp-list))
            (every #'%values-equal-p actual exp-list))))
    (t (equal actual expected))))

(defun %eval-comparison (op actual expected)
  (ecase (%normalize-compare-op op)
    (:= (%values-equal-p actual expected))
    (:/= (not (%values-equal-p actual expected)))
    (:< (and (realp actual) (realp expected) (< actual expected)))
    (:<= (and (realp actual) (realp expected) (<= actual expected)))
    (:> (and (realp actual) (realp expected) (> actual expected)))
    (:>= (and (realp actual) (realp expected) (>= actual expected)))
    (:has-flag
     (let ((target (normalize-symbol-name expected)))
       (and (listp actual)
            (not (null (find target actual
                             :key #'normalize-symbol-name
                             :test #'string-equal))))))
    (:lacks-flag
     (not (%eval-comparison :has-flag actual expected)))))

(defun %step-get (step key &optional default)
  "Read KEY from a JSON hash-table step (checking underscore and hyphen spellings)."
  (if (hash-table-p step)
      (let* ((k-under (substitute #\_ #\- (string-downcase (if (stringp key) key (symbol-name key)))))
             (k-hyph (substitute #\- #\_ k-under)))
        (multiple-value-bind (v1 f1) (gethash k-under step)
          (if f1
              v1
              (multiple-value-bind (v2 f2) (gethash k-hyph step)
                (if f2 v2 default)))))
      default))

(defun %normalize-surface-keyword (surf)
  (cond
    ((null surf) :screen)
    ((keywordp surf) surf)
    ((stringp surf)
     (let ((s (string-downcase surf)))
       (cond
         ((string= s "screen") :screen)
         ((string= s "tileset") :tileset)
         ((string= s "tilemap") :tilemap)
         (t (error 'chroma-error
                   :format-control "Unknown screenshot surface: ~S"
                   :format-arguments (list surf))))))
    (t :screen)))

(defun %default-scenario-screenshot-path (index)
  (namestring
   (merge-pathnames
    (format nil "chroma-scenario-~D-~D.png" (get-universal-time) index)
    (uiop:temporary-directory))))

;;; ---------------------------------------------------------------------------
;;; 3. Step Execution Engine
;;; ---------------------------------------------------------------------------

(defun %boot-cgb-machine (machine &key (max-frames 240) wram-addr (min-ticks 2))
  "Step MACHINE until CGB mode is active and the cartridge is past boot ROM."
  (let ((frames 0))
    (cond
      ((typep machine 'gbc:mock-gbc-machine)
       (gbc:gbc-step-frames machine 4)
       (incf frames 4))
      (t
       (loop repeat (max 1 max-frames) do
         (gbc:gbc-step-frame machine)
         (incf frames)
         (let ((cpu (gbc:gbc-snapshot-cpu machine)))
           (when (and (gbc:cpu-cgb-mode-p cpu)
                      (cond
                        (wram-addr
                         (>= (gbc:gbc-read-u8 machine wram-addr) min-ticks))
                        (t
                         (and (>= frames 12)
                              (or (logbitp 0 (gbc:gbc-read-u8 machine #xFF50))
                                  (>= frames 190))))))
             (return))))
       ;; Warm up a few frames inside cartridge code
       (gbc:gbc-step-frames machine 4)
       (incf frames 4)))
    (values (gbc:cpu-cgb-mode-p (gbc:gbc-snapshot-cpu machine)) frames)))

(defun %parse-lisp-step-args (step)
  "Normalize a Lisp list step like (:assert-struct player hp := 10) into (VALUES OP-KW PLIST)."
  (let ((op (%normalize-step-op (first step)))
        (args (rest step)))
    (values
     op
     (case op
       (:boot-cgb
        (if (and args (keywordp (first args)))
            args
            (list :max-frames (or (first args) 240))))
       (:step-frames
        (if (and args (keywordp (first args)))
            args
            (list :count (or (first args) 1))))
       (:hold
        (if (and args (keywordp (first args)))
            args
            (append (list :buttons (first args)) (rest args))))
       ((:snapshot :restore)
        (if (and args (keywordp (first args)))
            args
            (list :slot (first args))))
       (:screenshot
        (if (and args (keywordp (first args)))
            args
            (append (list :path (first args)) (rest args))))
       (:assert-struct
        (if (and args (keywordp (first args)))
            args
            (destructuring-bind (struct field cmp value) args
              (list :struct struct :field field :op cmp :value value))))
       (:assert-entity-state
        (if (and args (keywordp (first args)))
            args
            (destructuring-bind (entity index state) args
              (list :entity entity :index index :state state))))
       (:assert-oam-count
        args)
       (:assert-frame-cpu
        (if (and args (keywordp (first args)))
            args
            (list :max (first args))))
       (:assert-sp-above
        (if (and args (keywordp (first args)))
            args
            (list :min (first args))))
       (otherwise args)))))

(defun %parse-json-step-args (step)
  "Normalize a JSON hash-table step into (VALUES OP-KW PLIST)."
  (let* ((alt-op (or (%step-get step "type") (%step-get step "step")))
         (raw-op (or alt-op (%step-get step "op"))))
    (unless (and (stringp raw-op) (plusp (length raw-op)))
      (error 'chroma-error :format-control "Scenario step hash-table missing string 'op'."))
    (let ((op (%normalize-step-op raw-op)))
      (values
       op
       (case op
         (:boot-cgb
          (list :max-frames (or (%step-get step "max_frames") 240)
                :wram-addr (%step-get step "wram_addr")
                :min-ticks (or (%step-get step "min_ticks") 2)))
         (:step-frames
          (list :count (or (%step-get step "count") (%step-get step "frames") 1)))
         (:hold
          (list :buttons (%step-get step "buttons")
                :frames (or (%step-get step "frames") (%step-get step "count") 1)))
         ((:snapshot :restore)
          (list :slot (%step-get step "slot")))
         (:screenshot
          (list :path (%step-get step "path")
                :scale (or (%step-get step "scale") 1)
                :surface (%step-get step "surface")))
         (:assert-struct
          (list :struct (%step-get step "struct")
                :field (%step-get step "field")
                :op (or (%step-get step "cmp")
                        (%step-get step "operator")
                        (%step-get step "compare")
                        (%step-get step "comparison")
                        (%step-get step "predicate")
                        (%step-get step "test")
                        (and alt-op (%step-get step "op"))
                        "==")
                :value (%step-get step "value")))
         (:assert-entity-state
          (list :entity (%step-get step "entity")
                :index (or (%step-get step "index") 0)
                :state (%step-get step "state")))
         (:assert-oam-count
          (list :min (%step-get step "min")
                :max (%step-get step "max")
                :no-obscured (%scenario-truthy-p (%step-get step "no_obscured"))))
         (:assert-frame-cpu
          (list :max (or (%step-get step "max") 1.0d0)))
         (:assert-sp-above
          (list :min (or (%step-get step "min") #xDF00)))
         (otherwise nil))))))

(defun %normalize-scenario-step (step)
  (cond
    ((hash-table-p step)
     ;; Note: in JSON, the user prompt specifies:
     ;; {"op":"assert_struct","struct":"player","field":"hp","op":"==","value":10}
     ;;Wait: in JSON an object cannot have duplicate key "op", so clients may pass
     ;; "cmp" / "test" / "predicate" / "comparison" OR if parsed from an alist, "op" for step
     ;; and "cmp" for comparison. We also support "test" cleanly!
     (multiple-value-bind (op plist) (%parse-json-step-args step)
       (when (and (eq op :assert-struct) (%step-get step "test"))
         (setf (getf plist :op) (%step-get step "test")))
       (values op plist)))
    ((consp step) (%parse-lisp-step-args step))
    (t (error 'chroma-error
              :format-control "Invalid scenario step (expected list or hash-table): ~S"
              :format-arguments (list step)))))

(defun %scenario-call-in-slice (thunk)
  (let ((fn (find-symbol "%MCP-CALL-IN-SLICE" :generix.gbc-studio)))
    (if (and fn (fboundp fn))
        (funcall fn thunk)
        (funcall thunk))))

(defun %scenario-step-frames-sliced (machine count)
  (let* ((runner-sym (find-symbol "*MCP-SLICE-RUNNER*" :generix.gbc-studio))
         (slicing-p (and runner-sym (boundp runner-sym) (symbol-value runner-sym)))
         (lim-sym (find-symbol "*GBC-MCP-LIVE-FRAME-SLICE*" :generix.gbc-studio))
         (slice-lim (if (and slicing-p lim-sym (boundp lim-sym))
                        (symbol-value lim-sym)
                        (max 1 count)))
         (rem (max 0 count)))
    (loop while (plusp rem) do
      (let ((chunk (min rem slice-lim)))
        (%scenario-call-in-slice (lambda () (gbc:gbc-step-frames machine chunk)))
        (decf rem chunk)))))

(defun run-scenario-steps (machine program steps)
  "Execute STEPS (a list or vector of Lisp or JSON scenario steps) against live
MACHINE and CHROMA PROGRAM. Never aborts early on assertion failures; returns a
CHROMA-SCENARIO-RESULT summarizing all checks, frames run, screenshots, and failures."
  (let ((step-list (cond
                     ((listp steps) steps)
                     ((vectorp steps) (coerce steps 'list))
                     (t (error 'chroma-error
                               :format-control "STEPS must be a list or vector, got ~S."
                               :format-arguments (list steps)))))
        (checks nil)
        (failures nil)
        (screenshots nil)
        (frames-run 0)
        (shot-index 0))
    (flet ((record-check (op passed-p label &key expected actual detail)
             (let ((entry (list :op op
                                :passed-p (and passed-p t)
                                :label label
                                :expected expected
                                :actual actual
                                :detail detail)))
               (push entry checks)
               (unless passed-p
                 (push (or detail
                           (format nil "~A failed (expected ~S, got ~S)" label expected actual))
                       failures)))))
      (dolist (raw-step step-list)
        (handler-case
            (multiple-value-bind (op args) (%normalize-scenario-step raw-step)
              (case op
                (:boot-cgb
                 (multiple-value-bind (cgb-ok ran)
                     (%scenario-call-in-slice
                      (lambda ()
                        (%boot-cgb-machine machine
                                           :max-frames (or (getf args :max-frames) 240)
                                           :wram-addr (getf args :wram-addr)
                                           :min-ticks (or (getf args :min-ticks) 2))))
                   (incf frames-run ran)
                   (record-check :boot-cgb cgb-ok "boot_cgb"
                                 :expected t :actual cgb-ok
                                 :detail (format nil "CGB mode ~:[NOT active~;active~] after ~D frames"
                                                 cgb-ok ran))))

                (:step-frames
                 (let ((n (max 0 (or (getf args :count) 1))))
                   (%scenario-step-frames-sliced machine n)
                   (incf frames-run n)))

                (:hold
                 (let* ((mask (%parse-scenario-buttons (getf args :buttons)))
                        (n (max 0 (or (getf args :frames) 1)))
                        (prev (%scenario-call-in-slice (lambda () (gbc:gbc-key-mask machine)))))
                   (unwind-protect
                        (progn
                          (%scenario-call-in-slice (lambda () (setf (gbc:gbc-key-mask machine) mask)))
                          (%scenario-step-frames-sliced machine n)
                          (incf frames-run n))
                     (ignore-errors (%scenario-call-in-slice (lambda () (setf (gbc:gbc-key-mask machine) prev)))))))

                (:snapshot
                 (let ((slot (getf args :slot)))
                   (unless slot
                     (error 'chroma-error :format-control ":snapshot requires a slot name."))
                   (%scenario-call-in-slice (lambda () (gbc:gbc-save-state machine (string slot))))))

                (:restore
                 (let ((slot (getf args :slot)))
                   (unless slot
                     (error 'chroma-error :format-control ":restore requires a slot name."))
                   (%scenario-call-in-slice (lambda () (gbc:gbc-load-state machine (string slot))))))

                (:screenshot
                 (incf shot-index)
                 (let* ((out-path (or (getf args :path)
                                      (%default-scenario-screenshot-path shot-index)))
                        (scale (max 1 (min 4 (or (getf args :scale) 1))))
                        (surface (%normalize-surface-keyword (getf args :surface))))
                   (%scenario-call-in-slice
                    (lambda () (gbc:gbc-capture-screen-png machine out-path :surface surface :scale scale)))
                   (push (if (pathnamep out-path) (namestring out-path) out-path) screenshots)))

                (:assert-struct
                 (let* ((sname (getf args :struct))
                        (fname (getf args :field))
                        (cmp (or (getf args :op) :=))
                        (expected (getf args :value))
                        (st (%scenario-call-in-slice (lambda () (chroma-read-struct machine program sname))))
                        (fentry (find (normalize-symbol-name fname)
                                      (getf st :fields)
                                      :key (lambda (e) (normalize-symbol-name (first e)))
                                      :test #'string-equal)))
                   (unless fentry
                     (error 'chroma-error
                            :format-control "Field ~S not found in struct ~S."
                            :format-arguments (list fname sname)))
                   (let* ((actual (getf (rest fentry) :value))
                          (ok (%eval-comparison cmp actual expected))
                          (label (format nil "assert_struct ~A.~A ~A ~S" sname fname cmp expected)))
                     (record-check :assert-struct ok label
                                   :expected expected :actual actual
                                   :detail (unless ok
                                             (format nil "~A: actual=~S (raw=~S)"
                                                     label actual (getf (rest fentry) :raw)))))))

                (:assert-entity-state
                 (let* ((ename (getf args :entity))
                        (idx (or (getf args :index) 0))
                        (expected (getf args :state))
                        (slots (%scenario-call-in-slice
                                (lambda () (chroma-read-entities machine program ename :active-only nil))))
                        (slot (find idx slots :key (lambda (s) (getf s :index)) :test #'eql)))
                   (unless slot
                     (error 'chroma-error
                            :format-control "Entity ~S has no slot index ~S."
                            :format-arguments (list ename idx)))
                   (let* ((actual (getf slot :state))
                          (ok (%values-equal-p actual expected))
                          (label (format nil "assert_entity_state ~A[~D] == ~A" ename idx expected)))
                     (record-check :assert-entity-state ok label
                                   :expected expected :actual actual
                                   :detail (unless ok
                                             (format nil "~A: actual=~S (active=~S)"
                                                     label actual (getf slot :active-p)))))))

                (:assert-oam-count
                 (let* ((sprites (%scenario-call-in-slice (lambda () (gbc:gbc-oam-entries machine))))
                        (visible-list (remove-if-not #'gbc:sprite-visible-p sprites))
                        (vis (length visible-list))
                        (obscured (count-if #'gbc:sprite-obscured-p visible-list))
                        (min-v (getf args :min))
                        (max-v (getf args :max))
                        (no-obs (%scenario-truthy-p (getf args :no-obscured)))
                        (ok (and (or (null min-v) (>= vis min-v))
                                 (or (null max-v) (<= vis max-v))
                                 (or (not no-obs) (zerop obscured))))
                        (label (format nil "assert_oam_count min=~S max=~S no_obscured=~S"
                                       min-v max-v no-obs)))
                   (record-check :assert-oam-count ok label
                                 :expected (list :min min-v :max max-v :no-obscured no-obs)
                                 :actual (list :visible vis :obscured obscured)
                                 :detail (unless ok
                                           (format nil "~A: visible=~D obscured=~D"
                                                   label vis obscured)))))

                (:assert-frame-cpu
                 (let* ((max-cpu (float (or (getf args :max) 1.0d0) 1.0d0))
                        (actual (gbc:cpu-frame-usage
                                 (%scenario-call-in-slice (lambda () (gbc:gbc-snapshot-cpu machine)))))
                        (ok (<= actual max-cpu))
                        (label (format nil "assert_frame_cpu <= ~,3F" max-cpu)))
                   (record-check :assert-frame-cpu ok label
                                 :expected max-cpu :actual actual
                                 :detail (unless ok
                                           (format nil "~A: actual=~,4F" label actual)))))

                (:assert-sp-above
                 (let* ((min-sp (or (getf args :min) #xDF00))
                        (actual (gbc:cpu-sp
                                 (%scenario-call-in-slice (lambda () (gbc:gbc-snapshot-cpu machine)))))
                        (ok (>= actual min-sp))
                        (label (format nil "assert_sp_above $~4,'0X" min-sp)))
                   (record-check :assert-sp-above ok label
                                 :expected min-sp :actual actual
                                 :detail (unless ok
                                           (format nil "~A: actual SP=$~4,'0X" label actual)))))

                (otherwise
                 (record-check op nil (format nil "Unknown scenario op: ~S" op)
                               :detail (format nil "Unknown scenario step op ~S" op)))))
          (error (e)
            (record-check :error nil (format nil "Step error: ~S" raw-step)
                          :detail (princ-to-string e)))))
      (make-chroma-scenario-result
       :passed-p (null failures)
       :checks (nreverse checks)
       :frames-run frames-run
       :screenshots (nreverse screenshots)
       :failures (nreverse failures)))))

(defun run-gbc-scenario (name-or-steps &key machine program)
  "Run a registered scenario by NAME (string/symbol) or an inline sequence of STEPS
against MACHINE and PROGRAM. Returns a CHROMA-SCENARIO-RESULT."
  (multiple-value-bind (steps scenario-prog)
      (cond
        ((or (stringp name-or-steps) (symbolp name-or-steps))
         (let* ((key (string-upcase (normalize-symbol-name name-or-steps)))
                (entry (gethash key *chroma-scenarios*)))
           (unless entry
             (error 'chroma-error
                    :format-control "Unknown GBC scenario: ~S"
                    :format-arguments (list name-or-steps)))
           (values (getf entry :steps) (getf entry :program))))
        ((or (listp name-or-steps) (vectorp name-or-steps))
         (values name-or-steps nil))
        (t
         (error 'chroma-error
                :format-control "Invalid scenario designator: ~S"
                :format-arguments (list name-or-steps))))
    (let* ((m (%resolve-target-machine :machine machine :error-p t))
           (prog (cond
                   (program (%resolve-chroma-program program :rebuild-if-builder nil))
                   (scenario-prog (%resolve-chroma-program scenario-prog :rebuild-if-builder nil))
                   (*active-chroma-program* *active-chroma-program*)
                   (t nil))))
      (run-scenario-steps m prog steps))))
