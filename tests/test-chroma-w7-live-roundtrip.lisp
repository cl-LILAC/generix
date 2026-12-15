;;;; Standalone test suite for Wave 7 Track 2:
;;;; Live LCD -> SPR/PAL Round-Trip & Closed-Loop Commit Bar.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w7-live-roundtrip sbcl --noinform --non-interactive --load tests/test-chroma-w7-live-roundtrip.lisp
;;;;
;;;; Verifies:
;;;;   1. CHROMA-LOAD-SPRITE-INTO-EDITOR for 8x8 OAM sprite, 8x16 OAM sprite (odd tile mask
;;;;      + VRAM bank 1 + real OBJ palette pull), and GBC-VRAM-TILE (+ BG palette pull)
;;;;   2. CHROMA-LOAD-PALETTE-INTO-EDITOR pulling live CGB palette without emulator reset
;;;;   3. Pixel/palette edit -> CHROMA-EDITOR-MODIFIED-P -> CHROMA-REVERT-EDITOR-VRAM (0 reset)
;;;;   4. CHROMA-COMMIT-EDITOR-TO-PATCH for exact ROM match (SPR & PAL) and graceful
;;;;      :COMPRESSED / :NOT-FOUND-IN-ROM fallback
;;;;   5. CHROMA-EMIT-EDITOR-TO-CODE & CHROMA-HANDOFF-EDITOR-TO-AGENT -> HACK -> CODE + clipboard
;;;;   6. UI-CHROMA-COMMIT-BAR layout, render (real UI-ROOT), 4 button clicks, and
;;;;      STRICTLY 0-B idle allocation across 64 repeated idle renders

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w7-live-roundtrip")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME"  . "/.cache")
                                 ("XDG_STATE_HOME"  . "/.local/state")
                                 ("XDG_DATA_HOME"   . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w7-lr-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w7-lr-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w7-lr-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w7-lr-root*))
(asdf:load-system :generix/core)
(asdf:load-system :generix/gbc-studio)
(asdf:load-system :generix/chroma)

;; Standalone conditional load before Track 2 is wired into generix.asd.
(unless (and (find-symbol "CHROMA-LOAD-SPRITE-INTO-EDITOR" :generix.chroma)
             (fboundp (find-symbol "CHROMA-LOAD-SPRITE-INTO-EDITOR" :generix.chroma)))
  (load (merge-pathnames "apps/chroma/live-roundtrip.lisp" cl-user::*chroma-w7-lr-root*)))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w7-live-roundtrip-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th #:generix.theme)))
(in-package #:generix.chroma-w7-live-roundtrip-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun make-tile-bytes (rows)
  (encode-tile-2bpp rows))

(defun concat-u8 (&rest vecs)
  (let* ((total (reduce #'+ vecs :key #'length))
         (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
         (pos 0))
    (dolist (v vecs out)
      (replace out v :start1 pos)
      (incf pos (length v)))))

(defparameter *tile-8x8-rows*
  '("33333333"
    "31111113"
    "31222213"
    "312..213"
    "312..213"
    "31222213"
    "31111113"
    "33333333"))

(defparameter *tile-8x16-top-rows*
  '("..3333.."
    ".311113."
    "31222213"
    "31233213"
    "31222213"
    ".311113."
    "..3333.."
    "...22..."))

(defparameter *tile-8x16-bot-rows*
  '("..2222.."
    ".231132."
    "23111132"
    "23122132"
    ".231132."
    "..2..2.."
    ".33..33."
    "33....33"))

(defparameter *tile-compressed-rows*
  '("1.2.3.1."
    ".3.2.1.3"
    "213.213."
    ".213.213"
    "331122.."
    "..221133"
    "12312312"
    "32132132"))

;;; ---------------------------------------------------------------------------
;;; 1. 8x8 & 8x16 Sprite Load + Real Hardware Palette Pull + VRAM Tile Load
;;; ---------------------------------------------------------------------------

(defun test-sprite-and-palette-load ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (let* ((t8-bytes (make-tile-bytes *tile-8x8-rows*))
                  (t16-top (make-tile-bytes *tile-8x16-top-rows*))
                  (t16-bot (make-tile-bytes *tile-8x16-bot-rows*))
                  (t16-bytes (concat-u8 t16-top t16-bot))
                  (obj3-pal #(#x0000 #x7FFF #x001F #x03E0))
                  (obj2-pal #(#x0000 #x7C00 #x03FF #x7C1F))
                  (bg0-pal  #(#x7FFF #x5AD6 #x294A #x0842))
                  (spr-ed (make-instance 'ui-chroma-metasprite-editor :machine mock)))
             ;; Seed ROM (#x1200) and live VRAM bank 0 tile #x05 with identical 8x8 bytes
             (gbc:gbc-write-region mock :rom #x1200 t8-bytes)
             (chroma-hot-patch-tile mock #x05 t8-bytes :vram-bank 0)
             ;; Seed VRAM bank 1 tiles #x10 & #x11 (32 bytes) for 8x16 sprite
             (chroma-hot-patch-tile mock #x10 t16-top :vram-bank 1)
             (chroma-hot-patch-tile mock #x11 t16-bot :vram-bank 1)
             ;; Seed real hardware OBJ palettes 3 & 2 and BG palette 0
             (chroma-hot-patch-palette mock :obj 3 obj3-pal)
             (chroma-hot-patch-palette mock :obj 2 obj2-pal)
             (chroma-hot-patch-palette mock :bg  0 bg0-pal)

             ;; 1a. Load 8x8 OAM sprite (OBJ pal 3, VRAM bank 0, tile #x05)
             (let* ((sp8 (make-instance 'gbc:gbc-oam-sprite
                                        :index 2 :x 40 :y 48 :tile #x05
                                        :flags #x03 :height 8))
                    (snap8 (chroma-load-sprite-into-editor spr-ed mock sp8))
                    (prov8 (chroma-editor-provenance spr-ed)))
               (check "chroma-load-sprite-into-editor pulls 8x8 VRAM, real OBJ palette, and :exact-rom provenance"
                      (and (eq (getf snap8 :kind) :sprite)
                           (eq (metasprite-editor-size-mode spr-ed) :8x8)
                           (= (generix.chroma::metasprite-editor-tile-base spr-ed) #x05)
                           (= (generix.chroma::metasprite-editor-vram-bank spr-ed) 0)
                           (= (generix.chroma::metasprite-editor-obj-palette spr-ed) 3)
                           (equalp (generix.chroma::metasprite-editor-palette spr-ed) obj3-pal)
                           (equalp (chroma-editor-snapshot-bytes spr-ed) t8-bytes)
                           (not (chroma-editor-modified-p spr-ed))
                           (= (generix.chroma::%metasprite-get-pixel spr-ed 0 0) 3)
                           (= (generix.chroma::%metasprite-get-pixel spr-ed 3 3) 0)
                           (eq (getf prov8 :status) :exact-rom)
                           (= (getf (first (getf prov8 :matches)) :addr) #x1200))))

             ;; 1b. Load 8x16 OAM sprite with odd tile #x11 (masked to #x10), VRAM bank 1, OBJ pal 2
             (let* ((sp16 (make-instance 'gbc:gbc-oam-sprite
                                         :index 5 :x 64 :y 64 :tile #x11
                                         :flags (logior #x08 #x02) :height 16))
                    (snap16 (chroma-load-sprite-into-editor spr-ed mock sp16)))
               (check "chroma-load-sprite-into-editor pulls 8x16 (odd tile masked, bank 1) + real OBJ pal 2"
                      (and (eq (getf snap16 :kind) :sprite)
                           (eq (metasprite-editor-size-mode spr-ed) :8x16)
                           (= (generix.chroma::metasprite-editor-tile-base spr-ed) #x10)
                           (= (generix.chroma::metasprite-editor-vram-bank spr-ed) 1)
                           (= (generix.chroma::metasprite-editor-obj-palette spr-ed) 2)
                           (equalp (generix.chroma::metasprite-editor-palette spr-ed) obj2-pal)
                           (= (length (chroma-editor-snapshot-bytes spr-ed)) 32)
                           (equalp (chroma-editor-snapshot-bytes spr-ed) t16-bytes)
                           (not (chroma-editor-modified-p spr-ed))
                           ;; Top tile pixel (2,0)=3, bottom tile pixel (0,15)=3
                           (= (generix.chroma::%metasprite-get-pixel spr-ed 2 0) 3)
                           (= (generix.chroma::%metasprite-get-pixel spr-ed 0 15) 3))))

             ;; 1c. Load GBC-VRAM-TILE into SPR editor (pulls BG pal 0)
             (let* ((vt (make-instance 'gbc:gbc-vram-tile :bank 0 :index #x05 :address #x8050))
                    (snap-vt (chroma-load-sprite-into-editor spr-ed mock vt)))
               (check "chroma-load-sprite-into-editor supports gbc-vram-tile with BG palette 0 pull"
                      (and (eq (getf snap-vt :kind) :sprite)
                           (eq (metasprite-editor-size-mode spr-ed) :8x8)
                           (equalp (generix.chroma::metasprite-editor-palette spr-ed) bg0-pal)
                           (equalp (chroma-editor-snapshot-bytes spr-ed) t8-bytes))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 2. Edit + Modified Flag + Live Revert (SPR & PAL, Zero Emulator Reset)
;;; ---------------------------------------------------------------------------

(defun test-edit-modified-and-revert ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (gbc:gbc-step-frames mock 5)
           (let* ((fc0 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu mock)))
                  (t8-bytes (make-tile-bytes *tile-8x8-rows*))
                  (spr-ed (make-instance 'ui-chroma-metasprite-editor :machine mock))
                  (pal-ed (make-instance 'ui-chroma-palette-editor :machine mock)))
             (chroma-hot-patch-tile mock #x06 t8-bytes :vram-bank 0)
             (let ((sp (make-instance 'gbc:gbc-oam-sprite :index 0 :tile #x06 :flags 0 :height 8)))
               (chroma-load-sprite-into-editor spr-ed mock sp)
               (let ((mod-initial (chroma-editor-modified-p spr-ed)))
                 ;; Paint pixel (0,0) from 3 -> 1 (live-patches VRAM)
                 (generix.chroma::%metasprite-set-pixel spr-ed 0 0 1)
                 (let ((mod-after-edit (chroma-editor-modified-p spr-ed))
                       (vram-edited (gbc:gbc-read-region mock :vram (* #x06 16) 16))
                       (reverted (chroma-revert-editor-vram spr-ed mock))
                       (mod-after-revert (chroma-editor-modified-p spr-ed))
                       (vram-reverted (gbc:gbc-read-region mock :vram (* #x06 16) 16))
                       (fc1 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu mock))))
                   (check "SPR edit sets modified-p and chroma-revert-editor-vram restores live VRAM with 0 reset"
                          (and (not mod-initial)
                               mod-after-edit
                               (not (equalp vram-edited t8-bytes))
                               reverted
                               (not mod-after-revert)
                               (equalp vram-reverted t8-bytes)
                               (= fc0 fc1))))))

             ;; Palette load -> edit -> modified-p -> revert (0 reset)
             (let ((orig-pal #(#x7FFF #x001F #x03E0 #x7C00)))
               (chroma-hot-patch-palette mock :bg 1 orig-pal)
               (multiple-value-bind (bg-pals obj-pals) (gbc:gbc-palettes mock)
                 (declare (ignore obj-pals))
                 (chroma-load-palette-into-editor pal-ed mock (nth 1 bg-pals))
                 (let ((pmod0 (chroma-editor-modified-p pal-ed))
                       (snap-b (chroma-editor-snapshot-bytes pal-ed)))
                   (generix.chroma::%palette-editor-set-rgb555 pal-ed 1 0 0 31)
                   (let ((pmod1 (chroma-editor-modified-p pal-ed))
                         (reverted (chroma-revert-editor-vram pal-ed mock))
                         (pmod2 (chroma-editor-modified-p pal-ed))
                         (bg1-after (multiple-value-bind (bgs objs) (gbc:gbc-palettes mock)
                                      (declare (ignore objs))
                                      (gbc:palette-colors-rgb555 (nth 1 bgs))))
                         (fc2 (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu mock))))
                     (check "PAL load, edit, modified-p, and live revert preserve 0 reset and exact RGB555 bytes"
                            (and (not pmod0)
                                 (= (length snap-b) 8)
                                 pmod1
                                 reverted
                                 (not pmod2)
                                 (equalp bg1-after orig-pal)
                                 (= fc0 fc2)))))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 3. Commit to Patch (Exact ROM Match & Graceful :COMPRESSED / :NOT-FOUND-IN-ROM)
;;; ---------------------------------------------------------------------------

(defun test-commit-to-patch ()
  (let ((mock (gbc:make-mock-gbc-machine))
        (prev-active *active-chroma-program*))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (let* ((ledger (make-chroma-patch-ledger :rom-name "DEMO"))
                  (spr-ed (make-instance 'ui-chroma-metasprite-editor :machine mock))
                  (pal-ed (make-instance 'ui-chroma-palette-editor :machine mock))
                  (t8-bytes (make-tile-bytes *tile-8x8-rows*))
                  (comp-bytes (make-tile-bytes *tile-compressed-rows*)))
             ;; 3a. Exact ROM match SPR commit
             (gbc:gbc-write-region mock :rom #x1400 t8-bytes)
             (chroma-hot-patch-tile mock #x07 t8-bytes :vram-bank 0)
             (chroma-load-sprite-into-editor
              spr-ed mock (make-instance 'gbc:gbc-oam-sprite :index 1 :tile #x07 :flags 0 :height 8))
             (generix.chroma::%metasprite-set-pixel spr-ed 3 3 2)
             (let* ((edited-bytes (generix.chroma::%lr-editor-current-bytes spr-ed))
                    (res (chroma-commit-editor-to-patch spr-ed ledger mock :label "hero-tweak"))
                    (rom-now (gbc:gbc-read-region mock :rom #x1400 16)))
               (check "chroma-commit-editor-to-patch patches exact ROM match, updates ledger, and clears modified-p"
                      (and (eq (getf res :ok) t)
                           (getf res :entry)
                           (= (length (patch-ledger-entries ledger)) 1)
                           (equalp rom-now edited-bytes)
                           (not (chroma-editor-modified-p spr-ed)))))

             ;; 3b. Compressed VRAM tile (no ROM byte match + recorded GDMA writer) -> graceful :compressed
             (chroma-hot-patch-tile mock #x20 comp-bytes :vram-bank 0)
             (gbc:gbc-vram-prov-record-mock mock 0 #x20 :kind :gdma :pc #x0456 :rom-bank 1 :dma-src #xC200)
             (chroma-load-sprite-into-editor
              spr-ed mock (make-instance 'gbc:gbc-oam-sprite :index 2 :tile #x20 :flags 0 :height 8))
             (generix.chroma::%metasprite-set-pixel spr-ed 0 0 3)
             (let* ((res-c (chroma-commit-editor-to-patch spr-ed ledger mock))
                    (prov-c (getf res-c :provenance)))
               (check "chroma-commit-editor-to-patch returns graceful (:ok nil :reason :compressed) for generated tiles"
                      (and (null (getf res-c :ok))
                           (eq (getf res-c :reason) :compressed)
                           (eq (getf prov-c :status) :compressed)
                           (eq (getf prov-c :writer-kind) :gdma)
                           (= (getf prov-c :writer-pc) #x0456)
                           (= (length (patch-ledger-entries ledger)) 1))))

             ;; 3c. Palette commit: exact ROM match vs not-found-in-rom
             (let* ((pal-orig #(#x1234 #x2345 #x3456 #x4567))
                    (pal-orig-b (generix.chroma::%lr-rgb555-vec->octets8 pal-orig))
                    (pal-unmatched #(#x0111 #x0222 #x0333 #x0444)))
               (gbc:gbc-write-region mock :rom #x1500 pal-orig-b)
               (chroma-hot-patch-palette mock :bg 2 pal-orig)
               (multiple-value-bind (bg-pals objs) (gbc:gbc-palettes mock)
                 (declare (ignore objs))
                 (chroma-load-palette-into-editor pal-ed mock (nth 2 bg-pals)))
               (generix.chroma::%palette-editor-set-rgb555 pal-ed 0 31 31 0)
               (let* ((res-p (chroma-commit-editor-to-patch pal-ed ledger mock :label "bg2-gold"))
                      (rom-pal (gbc:gbc-read-region mock :rom #x1500 8)))
                 (chroma-hot-patch-palette mock :bg 3 pal-unmatched)
                 (multiple-value-bind (bg-pals objs) (gbc:gbc-palettes mock)
                   (declare (ignore objs))
                   (chroma-load-palette-into-editor pal-ed mock (nth 3 bg-pals)))
                 (let ((res-miss (chroma-commit-editor-to-patch pal-ed ledger mock)))
                   (check "chroma-commit-editor-to-patch commits matched ROM palette and reports :not-found-in-rom otherwise"
                          (and (eq (getf res-p :ok) t)
                               (= (aref rom-pal 0) #xFF)
                               (= (aref rom-pal 1) #x03)
                               (= (length (patch-ledger-entries ledger)) 2)
                               (null (getf res-miss :ok))
                               (eq (getf res-miss :reason) :not-found-in-rom))))))))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 4. Emit to Code & Agent Edit-Intent Handoff
;;; ---------------------------------------------------------------------------

(defun test-emit-and-agent-handoff ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (prev-active *active-chroma-program*)
         (had-send (fboundp 'gbc:gbc-studio-send-to-code))
         (orig-send (when had-send (symbol-function 'gbc:gbc-studio-send-to-code)))
         (sent-log nil))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (setf (symbol-function 'gbc:gbc-studio-send-to-code)
                 (lambda (app text)
                   (push (cons app text) sent-log)))
           (let* ((spr-ed (make-instance 'ui-chroma-metasprite-editor :machine mock))
                  (pal-ed (make-instance 'ui-chroma-palette-editor :machine mock))
                  (comp-bytes (make-tile-bytes *tile-compressed-rows*)))
             (chroma-hot-patch-tile mock #x21 comp-bytes :vram-bank 0)
             (gbc:gbc-vram-prov-record-mock mock 0 #x21 :kind :cpu :pc #x0280 :rom-bank 0)
             (chroma-load-sprite-into-editor
              spr-ed mock (make-instance 'gbc:gbc-oam-sprite :index 0 :tile #x21 :flags 0 :height 8))
             (generix.chroma::%metasprite-set-pixel spr-ed 1 1 3)

             (let* ((spr-code (chroma-emit-editor-to-code spr-ed :app :mock-app :machine mock))
                    (pal-code (chroma-emit-editor-to-code pal-ed :app :mock-app :machine mock))
                    (handoff (chroma-handoff-editor-to-agent spr-ed
                                                             :app :mock-app
                                                             :machine mock
                                                             :notes "brighten visor")))
               (check "chroma-emit-editor-to-code & chroma-handoff-editor-to-agent emit to HACK->CODE and copy prompt"
                      (and (stringp spr-code)
                           (search "(deftile" spr-code)
                           (search "(defmetasprite" spr-code)
                           (stringp pal-code)
                           (search "(defpalette" pal-code)
                           (consp handoff)
                           (stringp (getf handoff :prompt))
                           (search "brighten visor" (getf handoff :prompt))
                           (= (length sent-log) 3)
                           (eq (car (first sent-log)) :mock-app)
                           (string= (cdr (first sent-log)) (getf handoff :prompt)))))))
      (if had-send
          (setf (symbol-function 'gbc:gbc-studio-send-to-code) orig-send)
          (fmakunbound 'gbc:gbc-studio-send-to-code))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; 5. UI-CHROMA-COMMIT-BAR Layout, Clicks & Strictly 0-B Idle Render Gate
;;; ---------------------------------------------------------------------------

(defun test-ui-chroma-commit-bar ()
  (let* ((mock (gbc:make-mock-gbc-machine))
         (prev-active *active-chroma-program*)
         (had-send (fboundp 'gbc:gbc-studio-send-to-code))
         (orig-send (when had-send (symbol-function 'gbc:gbc-studio-send-to-code)))
         (sent-count 0)
         (statuses nil)
         (ledger (make-chroma-patch-ledger :rom-name "BAR-TEST"))
         (spr-ed (make-instance 'ui-chroma-metasprite-editor :machine mock))
         (bar (make-instance 'ui-chroma-commit-bar
                             :app :mock-app
                             :machine mock
                             :editor spr-ed
                             :ledger ledger
                             :on-status (lambda (s) (push s statuses))))
         (root (make-instance 'ui:ui-root))
         (canvas (cvs:make-rgba-canvas 560 40))
         (theme (th:active-theme)))
    (unwind-protect
         (progn
           (chroma-compile-and-load 'chroma-demo :machine mock)
           (setf (symbol-function 'gbc:gbc-studio-send-to-code)
                 (lambda (app text)
                   (declare (ignore app text))
                   (incf sent-count)))
           (let ((t8 (make-tile-bytes *tile-8x8-rows*)))
             (gbc:gbc-write-region mock :rom #x1600 t8)
             (chroma-hot-patch-tile mock #x08 t8 :vram-bank 0)
             (chroma-load-sprite-into-editor
              spr-ed mock (make-instance 'gbc:gbc-oam-sprite :index 0 :tile #x08 :flags 0 :height 8)))

           (ui:ui-attach root bar)
           (ui:ui-layout root 0 0 560 32)
           (ui:ui-render root canvas theme root)

           (let ((init-prov (generix.chroma::%cb-cached-prov-str bar))
                 (init-mod (generix.chroma::%cb-cached-mod-p bar)))
             ;; Edit pixel -> render sees VRAM MODIFIED
             (generix.chroma::%metasprite-set-pixel spr-ed 2 2 1)
             (ui:ui-render root canvas theme root)
             (let ((edit-mod (generix.chroma::%cb-cached-mod-p bar)))
               (flet ((click-btn (idx)
                        (multiple-value-bind (bx by bw bh)
                            (generix.chroma::%commit-bar-button-rect bar idx)
                          (ui:ui-handle-pointer bar :press
                                                (+ (ui:ui-x bar) bx (floor bw 2))
                                                (+ (ui:ui-y bar) by (floor bh 2))
                                                272 0))))
                 ;; 1: EMIT->CODE, 2: AGENT PROMPT, 3: REVERT
                 (click-btn 1)
                 (click-btn 2)
                 (click-btn 3)
                 (let ((after-revert-mod (chroma-editor-modified-p spr-ed)))
                   ;; Edit again & click 0: COMMIT->PATCH
                   (generix.chroma::%metasprite-set-pixel spr-ed 2 2 2)
                   (click-btn 0)
                   (let ((after-commit-mod (chroma-editor-modified-p spr-ed))
                         (ledger-len (length (patch-ledger-entries ledger))))
                     (check "ui-chroma-commit-bar renders provenance/status and dispatches all 4 buttons"
                            (and (string= init-prov "ROM $00:$1600")
                                 (null init-mod)
                                 (eq edit-mod t)
                                 (= sent-count 2)
                                 (not after-revert-mod)
                                 (not after-commit-mod)
                                 (= ledger-len 1)
                                 (>= (length statuses) 4))))))))

           ;; STRICTLY 0-B idle allocation across 64 repeated idle renders!
           (loop repeat 8 do
             (ui:ui-render bar canvas theme root))
           (sb-ext:gc :full t)
           (sb-impl::run-pending-finalizers)
           (sb-ext:gc :full t)
           (sleep 0.05)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (loop repeat 64 do
               (ui:ui-render bar canvas theme root))
             (let ((render-bytes (- (sb-ext:get-bytes-consed) b0)))
               (check "ui-chroma-commit-bar allocates STRICTLY 0 B across 64 repeated idle ui-render calls"
                      (zerop render-bytes)))))
      (cvs:destroy-rgba-canvas canvas)
      (if had-send
          (setf (symbol-function 'gbc:gbc-studio-send-to-code) orig-send)
          (fmakunbound 'gbc:gbc-studio-send-to-code))
      (setf *active-chroma-program* prev-active)
      (ignore-errors (gbc:gbc-close mock)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-w7-live-roundtrip")
  (test-sprite-and-palette-load)
  (test-edit-modified-and-revert)
  (test-commit-to-patch)
  (test-emit-and-agent-handoff)
  (test-ui-chroma-commit-bar))
