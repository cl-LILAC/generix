;;;; Standalone test suite for Wave 7 Track 3:
;;;; Contextual LCD Selection Action Strip (`ui-chroma-selection-bar`)
;;;; and 5 Cross-Tool Studio Promotions (`studio-flows.lisp`).
;;;;
;;;; Works both standalone and after integration wires generix.asd.
;;;; Run with:
;;;;   sbcl --noinform --non-interactive --load tests/test-chroma-w7-promotions.lisp

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(let* ((root (make-pathname :name nil :type nil :version nil
                            :directory (butlast (pathname-directory *load-truename*))
                            :defaults *load-truename*)))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system "generix/chroma")
  (let ((sym (find-symbol "UI-CHROMA-SELECTION-BAR" :generix.chroma)))
    (unless (and sym (find-class sym nil))
      (load (merge-pathnames "apps/chroma/studio-flows.lisp" root)))))

(defpackage #:generix.chroma-w7-promotions-tests
  (:use #:cl #:generix.test-helpers #:generix.chroma)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui  #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th  #:generix.theme)))

(in-package #:generix.chroma-w7-promotions-tests)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun u8 (&rest bytes)
  (let ((v (make-array (length bytes) :element-type '(unsigned-byte 8))))
    (loop for b in bytes for i from 0 do (setf (aref v i) b))
    v))

(defun make-test-studio-app ()
  "Create a headless GBC-STUDIO-APP backed by a mock machine with sample ROM/WRAM bytes."
  (let* ((m (gbc:make-mock-gbc-machine))
         (app (make-instance 'gbc:gbc-studio-app :machine m :owns-machine-p nil)))
    ;; Seed a small routine at ROM0 $0150: LD A,$42 ; LD ($C000),A ; RET
    (gbc:gbc-write-region m :rom #x0150 (u8 #x3E #x42 #xEA #x00 #xC0 #xC9))
    ;; Seed a Bank-1 routine at $4020: NOP ; XOR A ; RET
    (gbc:gbc-write-region m :rom #x4020 (u8 #x00 #xAF #xC9))
    ;; Seed WRAM values for RAM->DATA promotion checks
    (gbc:gbc-write-u8 m #xC100 #x2A)
    (gbc:gbc-write-u8 m #xC101 #x63)
    (values app m)))

;;; ---------------------------------------------------------------------------
;;; 1. Selection Bar Summary, Contextual Actions, Click Dispatch & 0-B Idle
;;; ---------------------------------------------------------------------------

(defun test-selection-bar-states-and-clicks ()
  (multiple-value-bind (app m) (make-test-studio-app)
    (let* ((action-log nil)
           (bar (make-instance 'ui-chroma-selection-bar
                               :app app
                               :machine m
                               :on-action (lambda (act obj)
                                            (push (cons act obj) action-log))))
           (root (make-instance 'ui:ui-root :children (list bar)))
           (canvas (cvs:make-rgba-canvas 460 64))
           (theme (th:active-theme)))
      (unwind-protect
           (progn
             (ui:ui-layout root 0 0 460 64)

             ;; 1. Empty selection -> muted hint & no actions
             (setf (gbc:studio-selected-object app) nil)
             (run-check "ui-chroma-selection-bar shows empty-selection hint and NIL actions when nothing selected"
               (and (not (null (search "Click LCD sprite/tile" (selection-bar-summary bar))))
                    (null (selection-bar-actions bar))))

             ;; 2. OAM Sprite selection (unique generated VRAM tile + mock writer provenance -> GEN Writer badge!)
             (let ((gen-tile (make-array 16 :element-type '(unsigned-byte 8)
                                            :initial-contents '(#x5A #xA5 #x3C #xC3 #x11 #x22 #x44 #x88
                                                                #x99 #x66 #x77 #xEE #xAB #xCD #xEF #x13))))
               (gbc:gbc-write-region m :vram (* #x12 16) gen-tile))
             (gbc:gbc-vram-prov-record-mock m 0 #x12 :kind :gdma :pc #x4120 :rom-bank 2 :dma-src #x5000)
             (let ((sp (make-instance 'gbc:gbc-oam-sprite
                                      :index 3 :x 48 :y 64 :tile #x12 :flags #x02 :height 8)))
               (setf (gbc:studio-selected-object app) sp)
               (let ((sum (selection-bar-summary bar))
                     (acts (selection-bar-actions bar)))
                 (run-check "ui-chroma-selection-bar shows sprite provenance summary & 4 contextual sprite buttons"
                   (and (not (null (search "SPR #3" sum)))
                        (not (null (search "4120" sum)))
                        (equal (mapcar #'car acts)
                               '(:edit-spr :edit-pal :inspect-writer :handoff-agent))
                        (equal (mapcar #'cdr acts)
                               '("EDIT SPR" "EDIT PAL" "WRITER/ROM" "AGENT")))))
               ;; Click button 0 (EDIT SPR) & button 3 (AGENT) via real pointer coordinates
               (let ((bx0 (aref (generix.chroma::%sb-btn-x bar) 0))
                     (bx3 (aref (generix.chroma::%sb-btn-x bar) 3)))
                 (ui:ui-handle-pointer bar :press (+ (ui:ui-x bar) bx0 6)
                                       (+ (ui:ui-y bar) 32) 272 0)
                 (ui:ui-handle-pointer bar :press (+ (ui:ui-x bar) bx3 6)
                                       (+ (ui:ui-y bar) 32) 272 0)
                 (run-check "ui-chroma-selection-bar dispatches EDIT SPR and AGENT clicks cleanly"
                   (and (eq (caar action-log) :handoff-agent)
                        (eq (caadr action-log) :edit-spr)
                        (eq (cdar action-log) sp)))))

             ;; 3. VRAM Tile selection
             (let ((tile (make-instance 'gbc:gbc-vram-tile :bank 1 :index #x25 :address #x8250)))
               (setf (gbc:studio-selected-object app) tile)
               (run-check "ui-chroma-selection-bar shows VRAM tile summary & sprite/tile actions"
                 (and (not (null (search "TILE V1:$25" (selection-bar-summary bar))))
                      (equal (mapcar #'car (selection-bar-actions bar))
                             '(:edit-spr :edit-pal :inspect-writer :handoff-agent)))))

             ;; 4. Palette selection
             (let ((pal (make-instance 'gbc:gbc-palette
                                       :kind :obj :index 2
                                       :colors-rgb555 #(#x7FFF #x5AD6 #x294A #x0000))))
               (setf (gbc:studio-selected-object app) pal)
               (run-check "ui-chroma-selection-bar shows palette summary & EDIT PAL / EMIT->CODE buttons"
                 (and (not (null (search "PAL OBJ #2" (selection-bar-summary bar))))
                      (equal (mapcar #'car (selection-bar-actions bar))
                             '(:edit-pal :emit-pal)))))

             ;; 5. Symbol selection + clicking TOGGLE BP adds & removes a live breakpoint!
             (let ((sym (make-instance 'gbc:gbc-symbol :name "UpdatePlayer" :bank 1 :address #x4020)))
               (setf (gbc:studio-selected-object app) sym)
               (let ((acts (selection-bar-actions bar)))
                 (run-check "ui-chroma-selection-bar shows symbol summary & PATCH HERE / OPEN LIFT / TOGGLE BP"
                   (and (not (null (search "UpdatePlayer" (selection-bar-summary bar))))
                        (equal (mapcar #'car acts) '(:patch-here :open-lift :toggle-bp)))))
               (let ((bx-bp (aref (generix.chroma::%sb-btn-x bar) 2)))
                 (ui:ui-handle-pointer bar :press (+ (ui:ui-x bar) bx-bp 6)
                                       (+ (ui:ui-y bar) 32) 272 0)
                 (let ((added-p (not (null (find #x4020 (gbc:gbc-list-breakpoints m) :key #'gbc:bp-address)))))
                   (ui:ui-handle-pointer bar :press (+ (ui:ui-x bar) bx-bp 6)
                                         (+ (ui:ui-y bar) 32) 272 0)
                   (let ((removed-p (null (find #x4020 (gbc:gbc-list-breakpoints m) :key #'gbc:bp-address))))
                     (run-check "Clicking TOGGLE BP on a selected symbol adds and then removes live breakpoint"
                       (and added-p removed-p))))))

             ;; 6. Breakpoint selection
             (let ((bp (gbc:gbc-add-breakpoint m #x0150 :bank 0 :symbol-name "MainEntry")))
               (setf (gbc:studio-selected-object app) bp)
               (run-check "ui-chroma-selection-bar shows breakpoint summary & symbol/bp actions"
                 (and (not (null (search "0150" (selection-bar-summary bar))))
                      (equal (mapcar #'car (selection-bar-actions bar))
                             '(:patch-here :open-lift :toggle-bp)))))

             ;; 7. Render with a real ui-root + verify pixels + STRICTLY 0-B idle render!
             (ui:ui-render root canvas theme root)
             (let* ((n (* 460 64 4))
                    (octs (make-array n :element-type '(unsigned-byte 8)))
                    (sap (cvs:canvas-sap canvas)))
               (dotimes (i n) (setf (aref octs i) (sb-sys:sap-ref-8 sap i)))
               (run-check "ui-chroma-selection-bar renders badge, summary, and buttons to RGBA canvas"
                 (and (>= (ui:ui-w bar) 240)
                      (>= (ui:ui-h bar) 48)
                      (> (distinct-octet-count octs) 3))))

             (loop repeat 8 do
               (generix.chroma::%sb-ensure-cache bar)
               (ui:ui-render bar canvas theme root))
             (sb-ext:gc :full t)
             (sb-impl::run-pending-finalizers)
             (sb-ext:gc :full t)
             (sleep 0.05)
             (let ((c0 (sb-ext:get-bytes-consed)))
               (loop repeat 1024 do
                 (generix.chroma::%sb-ensure-cache bar))
               (let ((cache-bytes (- (sb-ext:get-bytes-consed) c0))
                     (r0 (sb-ext:get-bytes-consed)))
                 (loop repeat 64 do
                   (ui:ui-render bar canvas theme root))
                 (let ((render-bytes (- (sb-ext:get-bytes-consed) r0)))
                   (run-check "ui-chroma-selection-bar allocates strictly 0 B on idle cache checks & idle renders"
                     (and (zerop cache-bytes)
                          (zerop render-bytes)))))))
        (cvs:destroy-rgba-canvas canvas)))))

;;; ---------------------------------------------------------------------------
;;; 2. All 5 Cross-Tool Promotions
;;; ---------------------------------------------------------------------------

(defun test-cross-tool-promotions ()
  (multiple-value-bind (app m) (make-test-studio-app)
    ;; Register a real ui-chroma-rom-patcher widget on APP to verify PATCH target wiring
    (let ((pv (make-instance 'ui-chroma-rom-patcher :id :hack-patch-view :app app :machine m)))
      (ui:ui-register-widget app :hack-patch-view pv)

      ;; 1. RAM -> DATA table promotion
      (let* ((tname "W7TestPlayerHP")
             (schema (chroma-promote-ram-to-data app #xC100 :name tname :type :u8 :rows 2))
             (found (find-table-schema tname))
             (rows (chroma-read-table m schema)))
        (run-check "chroma-promote-ram-to-data registers schema, switches to MAKE deck, and reads live WRAM"
          (and (typep schema 'chroma-table-schema)
               (eq schema found)
               (eq (gbc:studio-deck app) :make)
               (= (length rows) 2)
               (= (cdr (assoc :value (getf (first rows) :fields))) #x2A)
               (= (cdr (assoc :value (getf (second rows) :fields))) #x63)))
        (remhash (string-upcase tname) *chroma-table-schemas*))

      ;; 2. RAM -> Hardware Watchpoint promotion
      (let ((wp (chroma-promote-ram-to-watchpoint app #xC100 :length 2 :flags '(:read :write)
                                                  :symbol-name "wPlayerHP")))
        (run-check "chroma-promote-ram-to-watchpoint adds hardware watchpoint and returns gbc-breakpoint"
          (and (typep wp 'gbc:gbc-breakpoint)
               (eq (gbc:bp-kind wp) :watch)
               (= (gbc:bp-address wp) #xC100)
               (= (gbc:bp-length wp) 2)
               (equal (gbc:bp-flags wp) '(:read :write))
               (string= (gbc:bp-symbol-name wp) "wPlayerHP")
               (not (null (find (gbc:bp-id wp) (gbc:gbc-list-watchpoints m) :key #'gbc:bp-id))))))

      ;; 3. Routine -> HACK -> PATCH promotion
      (let ((res (chroma-promote-routine-to-patch app #x4020 :bank 1 :label "EnemyTick")))
        (run-check "chroma-promote-routine-to-patch sets patcher target & switches to HACK -> :patch"
          (and (= (getf res :address) #x4020)
               (= (getf res :bank) 1)
               (string= (getf res :label) "EnemyTick")
               (eq (gbc:studio-deck app) :hack)
               (= (generix.chroma::%rp-target-address pv) #x4020)
               (= (generix.chroma::%rp-target-bank pv) 1))))

      ;; 4. Routine -> HACK -> CODE promotion
      (let ((code (chroma-promote-routine-to-code app #x0150 :bank 0 :max-insns 12 :label "InitScore")))
        (run-check "chroma-promote-routine-to-code lifts routine to CHROMA Lisp & switches to HACK -> :code"
          (and (stringp code)
               (not (null (search "(defproc InitScore" code)))
               (not (null (search "#x0150" code)))
               (not (null (search "RET" (string-upcase code))))
               (eq (gbc:studio-deck app) :hack))))

      ;; 5. Live Symbol Rename promotion
      (let* ((sym (chroma-rename-symbol-live app #x4020 "HeroJumpRoutine" :bank 1 :kind :code))
             (tab (gbc:gbc-symbol-table m))
             (resolved (and tab (gbc:resolve-symbol-by-name tab "HeroJumpRoutine"))))
        (run-check "chroma-rename-symbol-live updates live machine symbol table & status message"
          (and (typep sym 'gbc:gbc-symbol)
               (string= (gbc:sym-name sym) "HeroJumpRoutine")
               (= (gbc:sym-address sym) #x4020)
               (= (gbc:sym-bank sym) 1)
               resolved
               (= (gbc:sym-address resolved) #x4020)
               (not (null (search "HeroJumpRoutine" (gbc:studio-status-message app))))))))))

;;; ---------------------------------------------------------------------------
;;; Entry Point
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w7-promotions")
  (test-selection-bar-states-and-clicks)
  (test-cross-tool-promotions))
