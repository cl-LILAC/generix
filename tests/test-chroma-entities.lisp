;;;; Standalone test suite for CHROMA Phase 2B Track 2:
;;;; GOAL Entities (SoA), State Machines, Far-Call Trampoline, VBlank Queue & OAM Sync.
;;;;
;;;; Depends only on Phase 2A (`generix/chroma`) + `runtime.lisp` + `entities.lisp`
;;;; (does NOT require Track 1 `types-exprs.lisp`).
;;;;
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-entities.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/chroma")
  (dolist (rel '("apps/chroma/runtime.lisp"
                 "apps/chroma/entities.lisp"))
    (load (merge-pathnames rel root))))

(defpackage #:generix.chroma-entities-tests
  (:use #:cl #:generix.test-helpers #:generix.chroma)
  (:local-nicknames (#:gbc #:generix.gbc-studio)))

(in-package #:generix.chroma-entities-tests)

;;; ---------------------------------------------------------------------------
;;; Helper: Run Compiled CHROMA Program on SameBoy (when libsameboy is built)
;;; ---------------------------------------------------------------------------

(defun with-sameboy-program (prog frames fn)
  (let ((m (gbc:make-sameboy-machine :model :cgb-e)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m (program-rom-octets prog) :title (program-title prog))
           (setf (gbc:gbc-symbol-table m) (program-symbol-table prog))
           (gbc:gbc-step-frames m frames)
           (funcall fn m))
      (gbc:gbc-close m))))

(defun sym-addr (prog name)
  (let ((s (gbc:resolve-symbol-by-name (program-symbol-table prog) name)))
    (and s (gbc:sym-address s))))

;;; ---------------------------------------------------------------------------
;;; 1. MBC5 Far-Call Trampoline (Static + Live Nested Banked Execution)
;;; ---------------------------------------------------------------------------

(defun test-far-call-trampoline ()
  (let ((prog
          (with-chroma-program (p "FarCallTest" :title "FARCALL" :mbc :mbc5)
            ;; Calling twice must be idempotent
            (emit-far-call-trampoline)
            (emit-far-call-trampoline)

            (defwram-var wFarResult (1 :bank 0 :fixed-address #xC000))
            (defwram-var wFarRetA   (1 :bank 0 :fixed-address #xC001))
            (defwram-var wFarDone   (1 :bank 0 :fixed-address #xC002))

            (defproc Start (:bank :rom0)
              (asm
                (di)
                (ld :sp #xFFFE)
                (xor-a :a)
                (ldh (:ff00+ hCurrentRomBank) :a)
                (ld (:@ wFarResult) :a)
                (ld (:@ wFarRetA) :a)
                (ld (:@ wFarDone) :a))
              ;; Far-call bank 1 proc (+$20, returns $77 in A)
              (emit-far-call 'Bank1Adder)
              (asm
                (ld (:@ wFarRetA) :a))
              ;; Far-call bank 2 proc (which nests a far-call back to bank 1, then adds $05)
              (emit-far-call 'Bank2Nested)
              (asm
                (ld :a #xAA)
                (ld (:@ wFarDone) :a)
                (local-label .done)
                (jr .done)))

            (defproc Bank1Adder (:bank 1)
              (asm
                (ld :a (:@ wFarResult))
                (add :a #x20)
                (ld (:@ wFarResult) :a)
                (ld :a #x77)
                (ret)))

            (defproc Bank2Nested (:bank 2)
              ;; Nested far call from bank 2 -> bank 1 -> back to bank 2!
              (emit-far-call 'Bank1Adder)
              (asm
                (ld :a (:@ wFarResult))
                (add :a #x05)
                (ld (:@ wFarResult) :a)
                (ret))))))
    (assemble-program prog)
    (let ((tab (program-symbol-table prog)))
      (run-check "emit-far-call-trampoline is idempotent and registers :far-call, ChromaFarCall, and hCurrentRomBank"
        (and (equal (program-far-trampolines prog) '(:far-call))
             (gbc:resolve-symbol-by-name tab "ChromaFarCall")
             (gbc:resolve-symbol-by-name tab "ChromaJumpHL")
             (gbc:resolve-symbol-by-name tab "hCurrentRomBank")
             (= (gbc:sym-bank (gbc:resolve-symbol-by-name tab "ChromaFarCall")) 0)
             (= (gbc:sym-bank (gbc:resolve-symbol-by-name tab "Bank1Adder")) 1)
             (= (gbc:sym-bank (gbc:resolve-symbol-by-name tab "Bank2Nested")) 2)
             (= (length (program-rom-octets prog)) 65536))))

    (when (gbc:sameboy-available-p)
      (with-sameboy-program prog 3
        (lambda (m)
          (run-check "Live SameBoy: nested MBC5 far calls (ROM0 -> Bank1, ROM0 -> Bank2 -> Bank1) preserve return A & restore banks"
            (and (= (gbc:gbc-read-u8 m #xC000) #x45)
                 (= (gbc:gbc-read-u8 m #xC001) #x77)
                 (= (gbc:gbc-read-u8 m #xC002) #xAA))))))))

;;; ---------------------------------------------------------------------------
;;; 2. VBlank Queue (Init, Push with Capacity Clamp, Flush)
;;; ---------------------------------------------------------------------------

(defun test-vblank-queue ()
  (let ((prog
          (with-chroma-program (p "VbqTest" :title "VBQTEST" :mbc :mbc5)
            (define-vblank-queue 'vq :capacity 4 :bank 0)

            (defwram-var wCountBefore (1 :bank 0 :fixed-address #xC010))
            (defwram-var wCountAfter  (1 :bank 0 :fixed-address #xC011))
            (defwram-var wVbqDone     (1 :bank 0 :fixed-address #xC012))
            (defwram-var wTargetBuf   (8 :bank 0 :fixed-address #xC100))

            (defproc Start (:bank :rom0)
              (asm
                (di)
                (ld :sp #xFFFE)
                (xor-a :a)
                (ld (:@ #xC100) :a)
                (ld (:@ #xC101) :a)
                (ld (:@ #xC102) :a)
                (ld (:@ #xC103) :a)
                (ld (:@ #xC104) :a))
              (emit-vblank-queue-init 'vq)
              ;; Push 5 entries into capacity-4 queue (5th must be dropped!)
              (asm (ld :hl #xC100) (ld :a #x11))
              (emit-vblank-queue-push 'vq)
              (asm (ld :hl #xC101) (ld :a #x22))
              (emit-vblank-queue-push 'vq)
              (asm (ld :hl #xC102) (ld :a #x33))
              (emit-vblank-queue-push 'vq)
              (asm (ld :hl #xC103) (ld :a #x44))
              (emit-vblank-queue-push 'vq)
              (asm (ld :hl #xC104) (ld :a #x99))
              (emit-vblank-queue-push 'vq)
              ;; Snapshot count before flush
              (asm
                (ld :a (:@ VQ_COUNT))
                (ld (:@ wCountBefore) :a))
              ;; Flush queue
              (emit-vblank-queue-flush 'vq)
              (asm
                (ld :a (:@ VQ_COUNT))
                (ld (:@ wCountAfter) :a)
                (ld :a #xBB)
                (ld (:@ wVbqDone) :a)
                (local-label .done)
                (jr .done))))))
    (assemble-program prog)
    (let ((tab (program-symbol-table prog)))
      (run-check "define-vblank-queue registers metadata and emits WRAM buffer + INIT/PUSH/FLUSH procs"
        (and (= (length (program-vblank-queues prog)) 1)
             (= (getf (first (program-vblank-queues prog)) :capacity) 4)
             (gbc:resolve-symbol-by-name tab "VQ_COUNT")
             (gbc:resolve-symbol-by-name tab "VQ_DATA")
             (gbc:resolve-symbol-by-name tab "VQ_INIT")
             (gbc:resolve-symbol-by-name tab "VQ_PUSH")
             (gbc:resolve-symbol-by-name tab "VQ_FLUSH"))))

    (when (gbc:sameboy-available-p)
      (with-sameboy-program prog 3
        (lambda (m)
          (run-check "Live SameBoy: VBlank queue clamps at capacity 4, flushes exact bytes, and resets count to 0"
            (and (= (gbc:gbc-read-u8 m #xC010) 4)
                 (= (gbc:gbc-read-u8 m #xC011) 0)
                 (= (gbc:gbc-read-u8 m #xC012) #xBB)
                 (= (gbc:gbc-read-u8 m #xC100) #x11)
                 (= (gbc:gbc-read-u8 m #xC101) #x22)
                 (= (gbc:gbc-read-u8 m #xC102) #x33)
                 (= (gbc:gbc-read-u8 m #xC103) #x44)
                 (= (gbc:gbc-read-u8 m #xC104) #x00))))))))

;;; ---------------------------------------------------------------------------
;;; 3. GOAL DEFENTITY (SoA Layout, State Machine, Jump Tables & OAM Sync)
;;; ---------------------------------------------------------------------------

(defun test-defentity-and-oam-sync ()
  (let ((prog
          (with-chroma-program (p "EntityTest" :title "ENTITIES" :mbc :mbc5)
            (defwram-var wEnterPatrol (1 :bank 0 :fixed-address #xC020))
            (defwram-var wExitPatrol  (1 :bank 0 :fixed-address #xC021))
            (defwram-var wEnterHop    (1 :bank 0 :fixed-address #xC022))
            (defwram-var wExitHop     (1 :bank 0 :fixed-address #xC023))
            (defwram-var wSpawnRet    (4 :bank 0 :fixed-address #xC024))
            (defwram-var wEntDone     (1 :bank 0 :fixed-address #xC028))

            (defentity critter (:pool 3 :bank 0 :code-bank :rom0)
              (x :u8 :init 40)
              (y :u8 :init 64)
              (ticks :u8 :init 0)
              (speed :fixed8.8 :init 1.5)
              (:state :patrol
                (:enter
                  (asm
                    (ld :hl wEnterPatrol)
                    (inc (:hl))))
                (:tick
                  (asm
                    ;; TICKS[C]++
                    (ld :hl CRITTER.TICKS)
                    (ld :b 0)
                    (add :hl :bc)
                    (inc (:hl))
                    ;; X[C] += 2
                    (ld :hl CRITTER.X)
                    (ld :b 0)
                    (add :hl :bc)
                    (ld :a (:hl))
                    (add :a 2)
                    (ld (:hl) :a))
                  (go-state :hop))
                (:exit
                  (asm
                    (ld :hl wExitPatrol)
                    (inc (:hl)))))
              (:state :hop
                (:enter
                  (asm
                    (ld :hl wEnterHop)
                    (inc (:hl))))
                (:tick
                  (asm
                    ;; TICKS[C]++
                    (ld :hl CRITTER.TICKS)
                    (ld :b 0)
                    (add :hl :bc)
                    (inc (:hl))
                    ;; Y[C] -= 4
                    (ld :hl CRITTER.Y)
                    (ld :b 0)
                    (add :hl :bc)
                    (ld :a (:hl))
                    (sub 4)
                    (ld (:hl) :a)))
                (:exit
                  (asm
                    (ld :hl wExitHop)
                    (inc (:hl))))))

            ;; Sync critter slots into OAM slots 2..4 ($FE08..$FE13)
            (emit-entity-oam-sync 'critter :oam-slot-base 2 :tile 5 :palette 3 :flags #x20)

            ;; Also test a fixed8.8 X/Y entity with emit-entity-oam-sync (uses X_HI / Y_HI)
            (defentity bullet (:pool 2 :bank 0 :code-bank :auto)
              (x :fixed8.8 :init 32.5)
              (y :fixed8.8 :init 48.25)
              (:state :fly
                (:tick (asm (nop)))))
            (emit-entity-oam-sync 'bullet :oam-slot-base 10 :tile 9 :palette 2)

            (defproc Start (:bank :rom0)
              (asm
                (di)
                (ld :sp #xFFFE))
              ;; Turn LCD off safely so hardware OAM $FE00..$FE9F is freely writable
              (lcd-off-safe)
              (asm
                (xor-a :a)
                (ld (:@ wEnterPatrol) :a)
                (ld (:@ wExitPatrol) :a)
                (ld (:@ wEnterHop) :a)
                (ld (:@ wExitHop) :a)
                (ld (:@ wEntDone) :a))
              ;; Init pool & spawn 4 times (pool=3 -> returns 0, 1, 2, $FF)
              (emit-entity-init-pool 'critter)
              (emit-entity-spawn 'critter)
              (asm (ld (:@ #xC024) :a))
              (emit-entity-spawn 'critter)
              (asm (ld (:@ #xC025) :a))
              (emit-entity-spawn 'critter)
              (asm (ld (:@ #xC026) :a))
              (emit-entity-spawn 'critter)
              (asm (ld (:@ #xC027) :a))
              ;; Tick 1 (all 3 in :patrol -> X+=2, transition to :hop)
              (emit-entity-tick-all 'critter)
              ;; Tick 2 (all 3 in :hop -> Y-=4)
              (emit-entity-tick-all 'critter)
              ;; Despawn slot 1 (runs :hop :exit, sets ACTIVE[1]=0)
              (asm (ld :c 1))
              (emit-entity-despawn 'critter)
              ;; Sync critters to OAM ($FE08, $FE0C, $FE10)
              (asm (call-sub CRITTER_SYNC_OAM))
              ;; Done sentinel
              (asm
                (ld :a #x55)
                (ld (:@ wEntDone) :a)
                (local-label .done)
                (jr .done))))))
    (assemble-program prog)
    (let* ((schema (find-entity-schema 'critter prog))
           (b-schema (find-entity-schema 'bullet prog))
           (tab (program-symbol-table prog))
           (f-active (find-field-schema schema "ACTIVE"))
           (f-state  (find-field-schema schema "STATE"))
           (f-speed  (find-field-schema schema "SPEED")))
      (run-check "defentity registers schema with implicit ACTIVE/STATE, 16-bit _HI SoA array, and states"
        (and schema
             b-schema
             (= (entity-pool-size schema) 3)
             f-active (string= (field-label f-active) "CRITTER.ACTIVE")
             f-state  (eq (field-type f-state) :enum)
             (equal (field-enum-values f-state) '((:patrol . 0) (:hop . 1)))
             f-speed  (eq (field-type f-speed) :fixed8.8)
             (string= (field-label f-speed) "CRITTER.SPEED")
             (string= (field-hi-label f-speed) "CRITTER.SPEED_HI")
             (= (length (entity-states schema)) 2)))

      (run-check "SoA WRAM arrays are contiguous 3-byte planes and all procs + jump tables exist in symbol table"
        (let ((a-active (sym-addr prog "CRITTER.ACTIVE"))
              (a-state  (sym-addr prog "CRITTER.STATE"))
              (a-x      (sym-addr prog "CRITTER.X"))
              (a-y      (sym-addr prog "CRITTER.Y"))
              (a-ticks  (sym-addr prog "CRITTER.TICKS"))
              (a-spd    (sym-addr prog "CRITTER.SPEED"))
              (a-spd-hi (sym-addr prog "CRITTER.SPEED_HI")))
          (and a-active a-state a-x a-y a-ticks a-spd a-spd-hi
               (= (- a-state a-active) 3)
               (= (- a-x a-state) 3)
               (= (- a-y a-x) 3)
               (= (- a-ticks a-y) 3)
               (= (- a-spd a-ticks) 3)
               (= (- a-spd-hi a-spd) 3)
               (gbc:resolve-symbol-by-name tab "CRITTER_INIT_POOL")
               (gbc:resolve-symbol-by-name tab "CRITTER_SPAWN")
               (gbc:resolve-symbol-by-name tab "CRITTER_DESPAWN")
               (gbc:resolve-symbol-by-name tab "CRITTER_GO_STATE")
               (gbc:resolve-symbol-by-name tab "CRITTER_TICK_ALL")
               (gbc:resolve-symbol-by-name tab "CRITTER_TICK_TABLE")
               (gbc:resolve-symbol-by-name tab "CRITTER_ENTER_TABLE")
               (gbc:resolve-symbol-by-name tab "CRITTER_EXIT_TABLE")
               (gbc:resolve-symbol-by-name tab "CRITTER_SYNC_OAM")
               (gbc:resolve-symbol-by-name tab "BULLET_SYNC_OAM")
               ;; :code-bank :auto keeps bullet procs + tick table in same ROMX bank (>= 1)
               (>= (gbc:sym-bank (gbc:resolve-symbol-by-name tab "BULLET_TICK_ALL")) 1)
               (= (gbc:sym-bank (gbc:resolve-symbol-by-name tab "BULLET_TICK_ALL"))
                  (gbc:sym-bank (gbc:resolve-symbol-by-name tab "BULLET_TICK_TABLE")))))))

    (when (gbc:sameboy-available-p)
      (with-sameboy-program prog 4
        (lambda (m)
          (let ((a-active (sym-addr prog "CRITTER.ACTIVE"))
                (a-state  (sym-addr prog "CRITTER.STATE"))
                (a-x      (sym-addr prog "CRITTER.X"))
                (a-y      (sym-addr prog "CRITTER.Y"))
                (a-ticks  (sym-addr prog "CRITTER.TICKS"))
                (a-spd    (sym-addr prog "CRITTER.SPEED"))
                (a-spd-hi (sym-addr prog "CRITTER.SPEED_HI")))
            (run-check "Live SameBoy: SPAWN returns 0,1,2,$FF and initializes 8-bit + fixed8.8 SoA fields"
              (and (= (gbc:gbc-read-u8 m #xC028) #x55)
                   (= (gbc:gbc-read-u8 m #xC024) 0)
                   (= (gbc:gbc-read-u8 m #xC025) 1)
                   (= (gbc:gbc-read-u8 m #xC026) 2)
                   (= (gbc:gbc-read-u8 m #xC027) #xFF)
                   ;; fixed8.8 1.5 -> lo = $80, hi = $01
                   (= (gbc:gbc-read-u8 m (+ a-spd 0)) #x80)
                   (= (gbc:gbc-read-u8 m (+ a-spd-hi 0)) #x01)
                   (= (gbc:gbc-read-u8 m (+ a-spd 2)) #x80)
                   (= (gbc:gbc-read-u8 m (+ a-spd-hi 2)) #x01)))

            (run-check "Live SameBoy: TICK_ALL, GO_STATE (:exit -> STATE -> :enter), and DESPAWN execute accurately"
              (and (= (gbc:gbc-read-u8 m #xC020) 3)  ; wEnterPatrol (3 spawns)
                   (= (gbc:gbc-read-u8 m #xC021) 3)  ; wExitPatrol  (3 transitions)
                   (= (gbc:gbc-read-u8 m #xC022) 3)  ; wEnterHop    (3 transitions)
                   (= (gbc:gbc-read-u8 m #xC023) 1)  ; wExitHop     (1 despawn of slot 1)
                   (= (gbc:gbc-read-u8 m (+ a-active 0)) 1)
                   (= (gbc:gbc-read-u8 m (+ a-active 1)) 0) ; despawned!
                   (= (gbc:gbc-read-u8 m (+ a-active 2)) 1)
                   (= (gbc:gbc-read-u8 m (+ a-state 0)) 1)
                   (= (gbc:gbc-read-u8 m (+ a-ticks 0)) 2)
                   (= (gbc:gbc-read-u8 m (+ a-x 0)) 42)
                   (= (gbc:gbc-read-u8 m (+ a-y 0)) 60)))

            (run-check "Live SameBoy: CRITTER_SYNC_OAM writes active sprites to OAM and hides despawned slot (Y=0)"
              (and ;; Slot 0 -> OAM $FE08: Y=60, X=42, tile=5, attr=$23
                   (= (gbc:gbc-read-u8 m #xFE08) 60)
                   (= (gbc:gbc-read-u8 m #xFE09) 42)
                   (= (gbc:gbc-read-u8 m #xFE0A) 5)
                   (= (gbc:gbc-read-u8 m #xFE0B) #x23)
                   ;; Slot 1 (despawned) -> OAM $FE0C: Y=0
                   (= (gbc:gbc-read-u8 m #xFE0C) 0)
                   ;; Slot 2 -> OAM $FE10: Y=60, X=42, tile=5, attr=$23
                   (= (gbc:gbc-read-u8 m #xFE10) 60)
                   (= (gbc:gbc-read-u8 m #xFE11) 42)
                   (= (gbc:gbc-read-u8 m #xFE12) 5)
                   (= (gbc:gbc-read-u8 m #xFE13) #x23)))))))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-entities-and-runtime")
  (test-far-call-trampoline)
  (test-vblank-queue)
  (test-defentity-and-oam-sync))
