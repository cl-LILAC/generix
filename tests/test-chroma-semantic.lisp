;;;; Standalone test suite for CHROMA Phase 2B Semantic Struct/Entity Inspector,
;;;; Cycle Profiler, Declarative Scenario Runner & Phase 2B MCP Tools.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-semantic sbcl --noinform --non-interactive --load tests/test-chroma-semantic.lisp
;;;;
;;;; Verifies:
;;;;   1. chroma-read-struct & chroma-write-struct-field across :u8, :s8, :fixed8.8, :enum, :bits
;;;;   2. chroma-read-entities (:active-only t/nil, 8-bit & split 16-bit SoA) & chroma-force-entity-state
;;;;   3. chroma-profile-procs sorted hotspots & cycle percentage summation
;;;;   4. defgbc-scenario, run-gbc-scenario, run-scenario-steps (pass, intentional fail,
;;;;      snapshot/restore, OAM count, SP guard, PNG screenshot)
;;;;   5. All 4 Phase 2B MCP tools via gbc:handle-mcp-json-line and 24 total tools in tools/list

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-chroma-semantic")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-semantic-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-semantic-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-semantic-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-semantic-test-root*))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;; Allow running standalone before Track 4 files are added to generix.asd.
(unless (fboundp 'generix.chroma:run-scenario-steps)
  (load (merge-pathnames "apps/chroma/scenarios.lisp" cl-user::*chroma-semantic-test-root*)))
(unless (fboundp 'generix.chroma:chroma-read-struct)
  (load (merge-pathnames "apps/chroma/semantic-debug.lisp" cl-user::*chroma-semantic-test-root*)))

(defpackage #:generix.chroma-semantic-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:json #:generix.json)))
(in-package #:generix.chroma-semantic-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers & Self-Contained Test Program Builder
;;; ---------------------------------------------------------------------------

(defun jget (obj &rest keys)
  (let ((cur obj))
    (dolist (k keys cur)
      (setf cur (cond
                  ((hash-table-p cur) (gethash k cur))
                  ((and (vectorp cur) (integerp k) (< k (length cur))) (aref cur k))
                  (t nil))))))

(defun rpc-call (server id method &optional params)
  (let* ((req (gbc::%jobj "jsonrpc" "2.0" "id" id "method" method))
         (_ (when params (setf (gethash "params" req) params)))
         (line (gbc::%json-encode req))
         (reply (gbc:handle-mcp-json-line server line)))
    (declare (ignore _))
    (and reply (json:parse-json reply))))

(defun tool-call (server id name &optional args)
  (let ((params (gbc::%jobj "name" name)))
    (when args (setf (gethash "arguments" params) args))
    (rpc-call server id "tools/call" params)))

(defun tool-payload (resp)
  (or (jget resp "result" "structuredContent")
      (let ((text (jget resp "result" "content" 0 "text")))
        (and (stringp text) (ignore-errors (json:parse-json text))))))

(defun read-file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun valid-png-p (path)
  (and (probe-file path)
       (let ((bytes (read-file-octets path)))
         (and (>= (length bytes) 33)
              (equalp (subseq bytes 0 8) #(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A))))))

(defun build-semantic-test-program ()
  "Build a self-contained CHROMA program with typed WRAM struct PLAYER,
SoA entity pool SLIME (pool 4, including 16-bit split :fixed8.8 POS16),
and ROM0 code sections for cycle profiling."
  (let ((prog
          (with-chroma-program (p "SEMANTIC-TEST" :title "SEMTEST")
            ;; WRAM0 struct PLAYER at $C010 (keeps $C000 free for mock frame counter)
            (with-section ("WRAM_PLAYER" :kind :wram0 :fixed-address #xC010)
              (emit-label "PLAYER")
              (emit-label "PLAYER.HP")    (emit-space 1 0)
              (emit-label "PLAYER.VX")    (emit-space 1 0)
              (emit-label "PLAYER.X")     (emit-space 2 0)
              (emit-label "PLAYER.STATE") (emit-space 1 0)
              (emit-label "PLAYER.FLAGS") (emit-space 1 0))
            (push
             (make-chroma-struct-schema
              :name "PLAYER"
              :bank 0
              :base-label "PLAYER"
              :fixed-address #xC010
              :total-size 6
              :fields
              (list
               (make-chroma-field-schema :name "HP" :type :u8 :offset 0 :size 1 :init 10
                                         :label "PLAYER.HP")
               (make-chroma-field-schema :name "VX" :type :s8 :offset 1 :size 1 :init -3
                                         :label "PLAYER.VX")
               (make-chroma-field-schema :name "X" :type :fixed8.8 :offset 2 :size 2 :init 48.5d0
                                         :label "PLAYER.X")
               (make-chroma-field-schema :name "STATE" :type :enum :offset 4 :size 1 :init :idle
                                         :enum-values '((:idle . 0) (:move . 1) (:dash . 2))
                                         :label "PLAYER.STATE")
               (make-chroma-field-schema :name "FLAGS" :type :bits :offset 5 :size 1 :init 0
                                         :bit-names '((:facing-left . 0) (:dashing . 1) (:invuln . 2))
                                         :label "PLAYER.FLAGS")))
             (program-structs p))

            ;; WRAM0 SoA entity pool SLIME (pool 4) at $C040
            (with-section ("WRAM_SLIME" :kind :wram0 :fixed-address #xC040)
              (emit-label "SLIME.ACTIVE")   (emit-space 4 0)
              (emit-label "SLIME.STATE")    (emit-space 4 0)
              (emit-label "SLIME.X")        (emit-space 4 0)
              (emit-label "SLIME.POS16")    (emit-space 4 0)
              (emit-label "SLIME.POS16_HI") (emit-space 4 0))
            (push
             (make-chroma-entity-schema
              :name "SLIME"
              :pool-size 4
              :bank 0
              :fields
              (list
               (make-chroma-field-schema :name "ACTIVE" :type :u8 :offset 0 :size 1 :init 0
                                         :label "SLIME.ACTIVE")
               (make-chroma-field-schema :name "STATE" :type :enum :offset 0 :size 1 :init :patrol
                                         :enum-values '((:patrol . 0) (:hop . 1) (:stun . 2))
                                         :label "SLIME.STATE")
               (make-chroma-field-schema :name "X" :type :u8 :offset 0 :size 1 :init 32
                                         :label "SLIME.X")
               (make-chroma-field-schema :name "POS16" :type :fixed8.8 :offset 0 :size 2 :init 0.0d0
                                         :label "SLIME.POS16" :hi-label "SLIME.POS16_HI"))
              :states
              (list
               (make-chroma-state-schema :name :patrol :id 0)
               (make-chroma-state-schema :name :hop    :id 1)
               (make-chroma-state-schema :name :stun   :id 2))
              :soa-labels '(("ACTIVE" . "SLIME.ACTIVE")
                            ("STATE"  . "SLIME.STATE")
                            ("X"      . "SLIME.X")
                            ("POS16"  . ("SLIME.POS16" . "SLIME.POS16_HI"))))
             (program-entities p))

            ;; Two ROM0 sections at $0150 and $0170 for cycle profiler coverage
            (defproc MainLoop (:bank :rom0 :fixed-address #x0150)
              (dotimes (i 16) (emit-asm :nop))
              (emit-asm :ret))
            (defproc UpdatePlayer (:bank :rom0 :fixed-address #x0170)
              (dotimes (i 16) (emit-asm :nop))
              (emit-asm :ret)))))
    (assemble-program prog)))

(defun seed-test-entity-slots (m)
  "Populate SLIME slots 0 and 2 as active in WRAM ($C040..$C053)."
  ;; ACTIVE @ $C040: slots 0 and 2 active
  (gbc:gbc-write-u8 m #xC040 1)
  (gbc:gbc-write-u8 m #xC041 0)
  (gbc:gbc-write-u8 m #xC042 1)
  (gbc:gbc-write-u8 m #xC043 0)
  ;; STATE @ $C044: slot 0 = :patrol (0), slot 2 = :hop (1)
  (gbc:gbc-write-u8 m #xC044 0)
  (gbc:gbc-write-u8 m #xC046 1)
  ;; X @ $C048: slot 0 = 64, slot 2 = 96
  (gbc:gbc-write-u8 m #xC048 64)
  (gbc:gbc-write-u8 m #xC04A 96)
  ;; POS16 (fixed8.8 split lo @ $C04C, hi @ $C050): slot 0 = 12.5 (#x0C80), slot 2 = 3.25 (#x0340)
  (gbc:gbc-write-u8 m #xC04C #x80)
  (gbc:gbc-write-u8 m #xC050 #x0C)
  (gbc:gbc-write-u8 m #xC04E #x40)
  (gbc:gbc-write-u8 m #xC052 #x03))

(defun struct-field-val (st kw)
  (getf (rest (assoc kw (getf st :fields))) :value))

(defun struct-field-raw (st kw)
  (getf (rest (assoc kw (getf st :fields))) :raw))

;;; ---------------------------------------------------------------------------
;;; 1. Semantic Struct Read & Write Tests
;;; ---------------------------------------------------------------------------

(defun test-struct-read-write (m prog)
  (chroma-write-struct-field m prog 'player 'hp 42)
  (chroma-write-struct-field m prog 'player 'vx -12)
  (chroma-write-struct-field m prog 'player 'x 48.5d0)
  (chroma-write-struct-field m prog 'player 'state :dash)
  (chroma-write-struct-field m prog 'player 'flags '(:facing-left :invuln))

  (let ((st (chroma-read-struct m prog 'player)))
    (check "chroma-read-struct decodes :u8, :s8, :fixed8.8, :enum, and :bits accurately"
           (and (string-equal (getf st :name) "PLAYER")
                (= (getf st :base-address) #xC010)
                (= (getf st :bank) 0)
                (= (struct-field-val st :hp) 42)
                (= (struct-field-val st :vx) -12)
                (= (struct-field-raw st :vx) #xF4)
                (< (abs (- (struct-field-val st :x) 48.5d0)) 1.0d-4)
                (= (struct-field-raw st :x) #x3080)
                (eq (struct-field-val st :state) :dash)
                (= (struct-field-raw st :state) 2)
                (equal (struct-field-val st :flags) '(:facing-left :invuln))
                (= (struct-field-raw st :flags) #x05))))

  ;; Negative fixed8.8 and vector-of-strings bitflags (MCP JSON style)
  (chroma-write-struct-field m prog 'player 'x -2.25d0)
  (chroma-write-struct-field m prog 'player 'flags #("dashing"))
  (let ((st (chroma-read-struct m prog 'player)))
    (check "chroma-write-struct-field handles negative :fixed8.8 and vector :bits values"
           (and (< (abs (- (struct-field-val st :x) -2.25d0)) 1.0d-4)
                (equal (struct-field-val st :flags) '(:dashing))
                (= (struct-field-raw st :flags) #x02))))

  ;; Restore clean baseline values for subsequent tests
  (chroma-write-struct-field m prog 'player 'hp 10)
  (chroma-write-struct-field m prog 'player 'x 48.0d0)
  (chroma-write-struct-field m prog 'player 'state :idle)
  (chroma-write-struct-field m prog 'player 'flags '(:facing-left)))

;;; ---------------------------------------------------------------------------
;;; 2. Semantic Entity Read & State Forcing Tests
;;; ---------------------------------------------------------------------------

(defun test-entity-read-and-force (m prog)
  (seed-test-entity-slots m)
  (let* ((all (chroma-read-entities m prog 'slime :active-only nil))
         (active (chroma-read-entities m prog 'slime :active-only t))
         (s0 (first active))
         (s2 (second active)))
    (check "chroma-read-entities decodes all slots and active-only slots including split 16-bit SoA"
           (and (= (length all) 4)
                (= (length active) 2)
                (= (getf s0 :index) 0)
                (eq (getf s0 :active-p) t)
                (eq (getf s0 :state) :patrol)
                (= (getf (rest (assoc :x (getf s0 :fields))) :value) 64)
                (< (abs (- (getf (rest (assoc :pos16 (getf s0 :fields))) :value) 12.5d0)) 1.0d-4)
                (= (getf s2 :index) 2)
                (eq (getf s2 :state) :hop)
                (< (abs (- (getf (rest (assoc :pos16 (getf s2 :fields))) :value) 3.25d0)) 1.0d-4))))

  (let ((forced0 (chroma-force-entity-state m prog 'slime 0 :hop))
        (forced2 (chroma-force-entity-state m prog 'slime 2 "stun")))
    (let* ((active (chroma-read-entities m prog 'slime :active-only t))
           (s0 (first active))
           (s2 (second active)))
      (check "chroma-force-entity-state updates live SoA STATE bytes immediately"
             (and (eq forced0 :hop)
                  (eq forced2 :stun)
                  (eq (getf s0 :state) :hop)
                  (eq (getf s2 :state) :stun))))))

;;; ---------------------------------------------------------------------------
;;; 3. Per-Proc Cycle Profiler Test
;;; ---------------------------------------------------------------------------

(defun test-cycle-profiler (m prog)
  (gbc:gbc-reset m)
  (let* ((prof (chroma-profile-procs m prog :frames 2 :max-steps 200))
         (hotspots (getf prof :hotspots))
         (pct-sum (reduce #'+ hotspots :key (lambda (h) (getf h :pct)) :initial-value 0.0d0))
         (sorted-p (loop for (a b) on hotspots while b
                         always (>= (getf a :cycles) (getf b :cycles))))
         (names (mapcar (lambda (h) (getf h :section)) hotspots)))
    (check "chroma-profile-procs returns sorted hotspots covering user ROM sections summing to 100%"
           (and (> (getf prof :total-cycles) 0)
                (= (getf prof :total-steps) 200)
                (>= (length hotspots) 2)
                sorted-p
                (member "MAINLOOP" names :test #'string-equal)
                (member "UPDATEPLAYER" names :test #'string-equal)
                (< (abs (- pct-sum 100.0d0)) 1.0d-4)))))

;;; ---------------------------------------------------------------------------
;;; 4. Declarative Scenario Runner Tests
;;; ---------------------------------------------------------------------------

(defgbc-scenario semantic-smoke-scenario ()
  (:boot-cgb :max-frames 10)
  (:step-frames 2)
  (:hold (:right :down) :frames 3)
  (:snapshot "s0")
  (:assert-struct player hp := 10)
  (:assert-struct player x :>= 40.0)
  (:assert-struct player flags :has-flag :facing-left)
  (:assert-entity-state slime 0 :hop)
  (:assert-oam-count :min 1 :max 40 :no-obscured t)
  (:assert-frame-cpu :max 0.95)
  (:assert-sp-above #xDF00)
  (:restore "s0"))

(defun test-scenarios (m prog dir)
  ;; Re-seed clean struct/entity state after profiler reset
  (chroma-write-struct-field m prog 'player 'hp 10)
  (chroma-write-struct-field m prog 'player 'x 48.0d0)
  (chroma-write-struct-field m prog 'player 'flags '(:facing-left))
  (seed-test-entity-slots m)
  (chroma-force-entity-state m prog 'slime 0 :hop)

  ;; Registered scenario pass
  (let ((res (run-gbc-scenario 'semantic-smoke-scenario :machine m :program prog)))
    (check "defgbc-scenario & run-gbc-scenario pass all assertions and track frames run"
           (and (typep res 'chroma-scenario-result)
                (scenario-passed-p res)
                (null (scenario-failures res))
                (>= (length (scenario-checks res)) 8)
                (= (scenario-frames-run res) 9))))

  ;; Snapshot/restore + PNG screenshot step
  (let* ((png-path (namestring (merge-pathnames "scenario-shot.png" dir)))
         (res (run-scenario-steps
               m prog
               `((:snapshot "before-mut")
                 (:step-frames 3)
                 (:screenshot ,png-path :scale 2)
                 (:restore "before-mut")
                 (:assert-sp-above #xDF00)))))
    (check "run-scenario-steps writes valid PNG screenshot and restores snapshots cleanly"
           (and (scenario-passed-p res)
                (valid-png-p png-path)
                (member png-path (scenario-screenshots res) :test #'string=))))

  ;; Intentional failing assertions report structured failures without crashing
  (let ((fail-res (run-scenario-steps
                   m prog
                   '((:assert-struct player hp := 999)
                     (:assert-entity-state slime 0 :patrol)
                     (:assert-oam-count :min 50 :max 60)))))
    (check "run-scenario-steps reports intentional assertion failures cleanly"
           (and (not (scenario-passed-p fail-res))
                (= (length (scenario-failures fail-res)) 3)
                (= (length (scenario-checks fail-res)) 3)))))

;;; ---------------------------------------------------------------------------
;;; 5. Phase 2B MCP Tools (24 Total Tools) Tests
;;; ---------------------------------------------------------------------------

(defun test-phase2b-mcp-tools (m prog dir)
  (register-chroma-mcp-tools)
  (register-chroma-2b-mcp-tools)
  (setf *active-chroma-program* prog)
  (let ((srv (make-instance 'gbc:gbc-mcp-server :machine m)))
    (let* ((listed (rpc-call srv 1 "tools/list"))
           (tools (jget listed "result" "tools"))
           (names (when (vectorp tools)
                    (loop for tool across tools collect (jget tool "name")))))
      (check "tools/list exposes all 26 MCP tools (16 GBC + 2 CDL + 4 CHROMA 2A + 4 CHROMA 2B)"
             (and (>= (length names) 24)
                  (every (lambda (n) (member n names :test #'string=))
                         '("chroma_inspect_struct"
                           "chroma_inspect_entities"
                           "chroma_profile_procs"
                           "chroma_run_scenario")))))

    ;; 1. chroma_inspect_struct (list all, single read, live mutation)
    (let* ((r-all (tool-call srv 2 "chroma_inspect_struct" (gbc::%jobj)))
           (p-all (tool-payload r-all))
           (r-mut (tool-call srv 3 "chroma_inspect_struct"
                             (gbc::%jobj "struct" "player" "field" "hp" "value" 77)))
           (p-mut (tool-payload r-mut))
           (r-bits (tool-call srv 4 "chroma_inspect_struct"
                              (gbc::%jobj "struct" "player" "field" "flags"
                                          "value" #("dashing" "invuln"))))
           (p-bits (tool-payload r-bits)))
      (check "chroma_inspect_struct reads all structs and mutates fields live"
             (and (eq (jget r-all "result" "isError") :false)
                  (= (jget p-all "count") 1)
                  (eq (jget p-mut "mutated") t)
                  (= (jget p-mut "fields" "hp" "value") 77)
                  (equalp (jget p-bits "fields" "flags" "value") #("dashing" "invuln")))))

    ;; 2. chroma_inspect_entities (list all, active_only, force_state)
    (let* ((r-all (tool-call srv 5 "chroma_inspect_entities"
                             (gbc::%jobj "entity" "slime" "active_only" t)))
           (p-all (tool-payload r-all))
           (r-force (tool-call srv 6 "chroma_inspect_entities"
                               (gbc::%jobj "entity" "slime" "index" 0 "force_state" "patrol")))
           (p-force (tool-payload r-force)))
      (check "chroma_inspect_entities inspects active slots and forces entity state live"
             (and (eq (jget r-all "result" "isError") :false)
                  (= (jget p-all "count") 2)
                  (eq (jget p-force "forced") t)
                  (string= (jget p-force "new_state") "patrol")
                  (string= (jget p-force "slots" 0 "state") "patrol"))))

    ;; 3. chroma_profile_procs
    (gbc:gbc-reset m)
    (let* ((r-prof (tool-call srv 7 "chroma_profile_procs"
                              (gbc::%jobj "frames" 1 "max_steps" 150)))
           (p-prof (tool-payload r-prof)))
      (check "chroma_profile_procs returns live hotspot JSON over MCP"
             (and (eq (jget r-prof "result" "isError") :false)
                  (> (jget p-prof "total_cycles") 0)
                  (= (jget p-prof "total_steps") 150)
                  (vectorp (jget p-prof "hotspots"))
                  (> (length (jget p-prof "hotspots")) 0))))

    ;; 4. chroma_run_scenario (inline JSON steps & registered scenario)
    (chroma-write-struct-field m prog 'player 'hp 10)
    (chroma-write-struct-field m prog 'player 'flags '(:facing-left))
    (seed-test-entity-slots m)
    (chroma-force-entity-state m prog 'slime 0 :hop)
    (let* ((shot (namestring (merge-pathnames "mcp-scenario.png" dir)))
           (steps (vector
                   (gbc::%jobj "op" "boot_cgb")
                   (gbc::%jobj "op" "step_frames" "count" 2)
                   (gbc::%jobj "op" "hold" "buttons" #("right") "frames" 2)
                   (gbc::%jobj "op" "assert_struct" "struct" "player" "field" "hp" "cmp" "==" "value" 10)
                   (gbc::%jobj "op" "assert_entity_state" "entity" "slime" "index" 0 "state" "hop")
                   (gbc::%jobj "op" "assert_oam_count" "min" 1 "max" 40 "no_obscured" t)
                   (gbc::%jobj "op" "assert_sp_above" "min" #xDF00)
                   (gbc::%jobj "op" "snapshot" "slot" "s0")
                   (gbc::%jobj "op" "restore" "slot" "s0")
                   (gbc::%jobj "op" "screenshot" "path" shot "scale" 1)))
           (r-inline (tool-call srv 8 "chroma_run_scenario" (gbc::%jobj "steps" steps)))
           (p-inline (tool-payload r-inline))
           (r-named (tool-call srv 9 "chroma_run_scenario"
                               (gbc::%jobj "scenario" "semantic-smoke-scenario")))
           (p-named (tool-payload r-named)))
      (check "chroma_run_scenario runs both inline JSON steps and registered scenarios"
             (and (eq (jget r-inline "result" "isError") :false)
                  (eq (jget p-inline "passed") t)
                  (= (jget p-inline "failure_count") 0)
                  (valid-png-p shot)
                  (eq (jget r-named "result" "isError") :false)
                  (eq (jget p-named "passed") t))))

    ;; Bonus: if Track 3 chroma-slime-arena is loaded, verify its schemas are inspectable
    (when (find-chroma-program "CHROMA-SLIME-ARENA")
      (let* ((arena (chroma-compile-and-load 'chroma-slime-arena :machine m))
             (p-st (chroma-read-struct m arena 'player))
             (slimes (chroma-read-entities m arena 'slime :active-only nil)))
        (check "chroma-slime-arena structs and entity pools inspect cleanly"
               (and (string-equal (getf p-st :name) "PLAYER")
                    (= (length slimes) 4)))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-semantic")
  (let* ((m (gbc:make-mock-gbc-machine))
         (prog (chroma-compile-and-load (build-semantic-test-program) :machine m)))
    (test-struct-read-write m prog)
    (test-entity-read-and-force m prog)
    (test-cycle-profiler m prog)
    (with-temp-dir (dir "generix-chroma-semantic-")
      (test-scenarios m prog dir)
      (test-phase2b-mcp-tools m prog dir))))
