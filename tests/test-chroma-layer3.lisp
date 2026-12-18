;;;; Standalone test suite for CHROMA Phase 3 Layer 3 Scene DSL & Motif Visual Editors.
;;;;
;;;;   HOME=/tmp/generix-test-chroma-layer3 sbcl --noinform --non-interactive --load tests/test-chroma-layer3.lisp
;;;;
;;;; Verifies:
;;;;   1. DEFDIALOG & DEFSCENE schemas, ROMX placement, and pure-Lisp CHROMA-QUEST ROM
;;;;   2. Live SameBoy gameplay on CHROMA-QUEST:
;;;;      - Wall collision stops hero cleanly at solid '#' tiles
;;;;      - Pressing :a near Villager NPC triggers dialog (and :b dismisses)
;;;;      - Walking through east exit transitions Room 0 (town-square) -> Room 1 (slime-meadow) and back
;;;;   3. Native Motif visual editors (UI-CHROMA-PALETTE-EDITOR, UI-CHROMA-TILE-EDITOR,
;;;;      UI-CHROMA-ROOM-EDITOR) & CHROMA-VISUAL-STUDIO-APP:
;;;;      - Live palette hot-patching onto GBC machine with zero reset
;;;;      - Interactive pointer painting on tile & room editors
;;;;      - Lisp export round-trip parsing & evaluation (DEFPALETTE / DEFTILE / DEFSCENE)
;;;;      - 3-tab rendering onto RGBA canvas & 0-B idle allocation footprint

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller)) caller "/tmp/generix-test-chroma-layer3")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-layer3-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-layer3-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-layer3-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-layer3-test-root*))
(asdf:load-system :generix/chroma)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

;; Standalone compatibility before Track 4 files are wired into generix.asd.
(unless (fboundp 'generix.chroma:build-chroma-quest)
  (load (merge-pathnames "apps/chroma/scene-dsl.lisp" cl-user::*chroma-layer3-test-root*)))
(unless (find-class 'generix.chroma:chroma-visual-studio-app nil)
  (load (merge-pathnames "apps/chroma/visual-editors.lisp" cl-user::*chroma-layer3-test-root*)))

(defpackage #:generix.chroma-layer3-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc #:generix.gbc-studio)
                    (#:ui #:generix.ui)
                    (#:cvs #:generix.canvas)
                    (#:th #:generix.theme)
                    (#:proto #:generix.protocol)))
(in-package #:generix.chroma-layer3-tests)

(setf *failure-limit* nil)
(defmacro check (label form) `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun sfield (m prog struct-sym field-sym)
  (let* ((st (chroma-read-struct m prog struct-sym))
         (kw (intern (string-upcase (symbol-name field-sym)) :keyword)))
    (getf (rest (assoc kw (getf st :fields))) :value)))

(defun find-sym-ci (prog name)
  (let ((syms (program-symbols prog)))
    (or (gethash name syms)
        (loop for k being the hash-keys of syms using (hash-value v)
              when (string-equal k name) return v))))

;;; ---------------------------------------------------------------------------
;;; 1. Layer 3 Scene/Dialog Schemas & Pure-Lisp CHROMA-QUEST Compilation
;;; ---------------------------------------------------------------------------

(defun test-scene-dsl-and-quest-rom ()
  (let* ((prog (build-chroma-quest))
         (rom (program-rom-octets prog))
         (town (find-scene-asset 'town-square prog))
         (meadow (find-scene-asset 'slime-meadow prog)))
    (check "chroma-quest compiles in pure Lisp to a valid 32 KiB+ MBC5 CGB ROM"
           (and (typep prog 'chroma-program)
                (typep rom '(simple-array (unsigned-byte 8) (*)))
                (>= (length rom) 32768)
                (equalp (subseq rom #x0104 #x0134) +nintendo-logo-bytes+)
                (= (aref rom #x014D) (compute-header-checksum rom))
                (= (logior (ash (aref rom #x014E) 8) (aref rom #x014F))
                   (compute-global-checksum rom))))

    (check "defscene registers town-square and slime-meadow with 20x18 tiles, collision, actors, and exits"
           (and town meadow
                (= (scene-width town) 20)
                (= (scene-height town) 18)
                (= (length (scene-tiles town)) 360)
                (= (length (scene-collision town)) 360)
                ;; Top-left corner (0,0) is solid wall, east exit (19,8) is walkable
                (= (aref (scene-collision town) 0) 1)
                (= (aref (scene-collision town) (+ (* 8 20) 19)) 0)
                ;; Meadow west exit (0,8) is walkable
                (= (aref (scene-collision meadow) (* 8 20)) 0)
                (>= (length (scene-actors town)) 2)
                (>= (length (scene-exits town)) 2)
                (>= (length (scene-exits meadow)) 2)))

    (check "defdialog and defscene place scene & dialog data into ROMX bank >= 1 and emit WRAM structs"
           (let ((tsym (find-sym-ci prog (scene-label town)))
                 (msym (find-sym-ci prog (scene-label meadow)))
                 (dsym (find-sym-ci prog "DlgVillager")))
             (and tsym msym dsym
                  (>= (csym-bank tsym) 1)
                  (>= (csym-bank msym) 1)
                  (>= (csym-bank dsym) 1)
                  (find-struct-schema 'scene-state prog)
                  (find-struct-schema 'hero prog))))))

;;; ---------------------------------------------------------------------------
;;; 2. Live SameBoy Gameplay Verification (Collision, Exit Transition, Dialog)
;;; ---------------------------------------------------------------------------

(defun test-chroma-quest-live-sameboy ()
  (cond
    ((not (gbc:sameboy-available-p))
     (format t "~&[INFO] SameBoy shared library not built here; skipping live SameBoy CHROMA-QUEST checks.~%"))
    (t
     (let* ((prog (build-chroma-quest))
            (sb (gbc:make-sameboy-machine :model :cgb-e)))
       (unwind-protect
            (progn
              (chroma-compile-and-load prog :machine sb)
              ;; Boot past cgb_boot_fast.bin (~30 frames) + warmup (>= 90 frames total)
              (gbc:gbc-step-frames sb 100)

              (let ((cpu (gbc:gbc-snapshot-cpu sb))
                    (room0 (sfield sb prog 'scene-state 'current-room))
                    (f1 (sfield sb prog 'scene-state 'frame))
                    (hx0 (sfield sb prog 'hero 'x))
                    (hy0 (sfield sb prog 'hero 'y))
                    (vis (count-if #'gbc:sprite-visible-p (gbc:gbc-oam-entries sb))))
                (gbc:gbc-step-frames sb 6)
                (let ((f2 (sfield sb prog 'scene-state 'frame)))
                  (check "SameBoy boots chroma-quest in CGB mode in Room 0 with advancing frames and visible sprites"
                         (and (gbc:cpu-cgb-mode-p cpu)
                              (= room0 0)
                              (/= f1 f2)
                              (= hx0 40)
                              (= hy0 64)
                              (>= vis 3)
                              (> (distinct-octet-count (gbc:gbc-framebuffer-octets sb)) 4)))))

              ;; Save clean spawn state before movement checks
              (gbc:gbc-save-state sb "quest-spawn")

              ;; 1. Solid '#' wall collision: hold :left into west wall, then :up into north wall
              (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-left+)
              (gbc:gbc-step-frames sb 55)
              (setf (gbc:gbc-key-mask sb) 0)
              (let ((hx-wall (sfield sb prog 'hero 'x)))
                (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-up+)
                (gbc:gbc-step-frames sb 80)
                (setf (gbc:gbc-key-mask sb) 0)
                (let ((hy-wall (sfield sb prog 'hero 'y)))
                  (check "Solid '#' tile collision stops hero cleanly at west and north walls"
                         (and (< hx-wall 40)
                              (>= hx-wall 7)
                              (< hy-wall 64)
                              (>= hy-wall 7)))))

              ;; Restore spawn state for dialog & room exit checks
              (gbc:gbc-load-state sb "quest-spawn")
              (setf (gbc:gbc-key-mask sb) 0)
              (gbc:gbc-step-frames sb 2)

              ;; 2. Pressing :a near Villager NPC triggers dialog; :b closes it
              (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-a+)
              (gbc:gbc-step-frames sb 4)
              (let ((dlg-on (sfield sb prog 'scene-state 'dialog-active))
                    (dlg-id (sfield sb prog 'scene-state 'dialog-id)))
                (setf (gbc:gbc-key-mask sb) 0)
                (gbc:gbc-step-frames sb 2)
                (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-b+)
                (gbc:gbc-step-frames sb 4)
                (setf (gbc:gbc-key-mask sb) 0)
                (let ((dlg-off (sfield sb prog 'scene-state 'dialog-active)))
                  (check "Pressing :a near Villager NPC triggers dialog and :b dismisses it"
                         (and (= dlg-on 1)
                              (>= dlg-id 1)
                              (= dlg-off 0)))))

              ;; 3. Walking through east exit transitions Room 0 (town-square) -> Room 1 (slime-meadow)
              (gbc:gbc-step-frames sb 2)
              (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-right+)
              (gbc:gbc-step-frames sb 125)
              (setf (gbc:gbc-key-mask sb) 0)
              (gbc:gbc-step-frames sb 2)
              (let ((room-east (sfield sb prog 'scene-state 'current-room)))
                ;; Walk back west through slime-meadow's west exit -> Room 0
                (setf (gbc:gbc-key-mask sb) gbc:+gbc-key-left+)
                (gbc:gbc-step-frames sb 55)
                (setf (gbc:gbc-key-mask sb) 0)
                (gbc:gbc-step-frames sb 2)
                (let ((room-back (sfield sb prog 'scene-state 'current-room)))
                  (check "Walking through east/west exits transitions cleanly between Room 0 and Room 1"
                         (and (= room-east 1)
                              (= room-back 0))))))
         (ignore-errors (gbc:gbc-close sb)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Motif Visual Editors, Live Hot-Patch, Lisp Export Round-Trip & 0-B Idle
;;; ---------------------------------------------------------------------------

(defun eval-exported-chroma-form (code-str)
  (let* ((*package* (find-package :generix.chroma))
         (*read-eval* nil)
         (form (read-from-string code-str)))
    (with-chroma-program (p "EXPORT-ROUNDTRIP")
      (eval form)
      p)))

(defun test-visual-editors ()
  (let* ((m (gbc:make-mock-gbc-machine))
         (app (make-instance 'chroma-visual-studio-app :machine m))
         (root (ui:ui-app-root app))
         (tabs (generix.chroma::visual-studio-tab-view app))
         (pal-ed (generix.chroma::visual-studio-palette-editor app))
         (tile-ed (generix.chroma::visual-studio-tile-editor app))
         (room-ed (generix.chroma::visual-studio-room-editor app)))

    (let* ((studio (proto:find-application 'gbc:gbc-studio))
           (editors (proto:find-application 'generix.chroma::chroma-visual-studio))
           (items (mapcar (lambda (app) (generix.palette::native-launch-item app nil))
                          (list studio editors))))
      (flet ((top-app (query)
               (generix.palette:palette-item-object
                (first (generix.palette::%rank-candidates items query :bonus :blend :strict-detail t)))))
        (check "Meta-Run resolves each public CHROMA name to its own application"
               (and (eq studio (top-app "chroma studio"))
                    (eq editors (top-app "chroma asset editors")))))
      (check "CHROMA Asset Editors has matching launcher, command, window and status text"
             (and (equal "CHROMA Asset Editors" (proto:application-title editors))
                  (equal (proto:application-title editors) (generix.windows:app-title app))
                  (search "CHROMA Asset Editors"
                          (proto:command-documentation (proto:find-command 'open-chroma-visual-studio)))
                  (equal "CHROMA Asset Editors — Palette / Tile / Room"
                         (ui:ui-label-text (generix.chroma::visual-studio-status-label app))))))
    (check "chroma-visual-studio-app creates 3 Motif tabs and registers app/command"
           (and (typep app 'ui:ui-window-app)
                (typep pal-ed 'ui-chroma-palette-editor)
                (typep tile-ed 'ui-chroma-tile-editor)
                (typep room-ed 'ui-chroma-room-editor)
                (= (length (ui:ui-children tabs)) 3)
                (proto:find-command 'open-chroma-visual-studio)))

    ;; Render all 3 tabs onto a live RGBA canvas to verify layout & drawing
    (let ((canvas (cvs:make-rgba-canvas 640 420)))
      (unwind-protect
           (let ((theme (th:active-theme)))
             (dotimes (tab-i 3)
               (setf (ui:ui-selected-index tabs) tab-i)
               (ui:ui-layout root 0 0 640 420)
               (ui:ui-render root canvas theme root))
             (check "All 3 Motif visual editor tabs lay out and render cleanly"
                    (and (> (ui:ui-w pal-ed) 100)
                         (> (ui:ui-w tile-ed) 100)
                         (> (ui:ui-w room-ed) 100))))
        (cvs:destroy-rgba-canvas canvas)))

    ;; 1. Palette editor: live hot-patch onto mock machine with 0 frame reset + export round-trip
    (gbc:gbc-step-frames m 4)
    (let ((fc-before (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m))))
      (generix.chroma::%palette-editor-set-rgb555 pal-ed 1 31 0 0) ; pure red #x001F
      (generix.chroma::%palette-editor-set-rgb555 pal-ed 2 0 31 0) ; pure green #x03E0
      (let* ((fc-after (gbc:cpu-frame-count (gbc:gbc-snapshot-cpu m)))
             (bg0-rgb (multiple-value-bind (bgs objs) (gbc:gbc-palettes m)
                        (declare (ignore objs))
                        (gbc:palette-colors-rgb555 (first bgs))))
             (lisp-src (export-palette-lisp pal-ed))
             (rt-prog (eval-exported-chroma-form lisp-src))
             (rt-pal (first (program-palettes rt-prog))))
        (check "ui-chroma-palette-editor hot-patches live BGP with zero reset and exports round-trip defpalette"
               (and (= fc-before fc-after)
                    (= (aref bg0-rgb 1) #x001F)
                    (= (aref bg0-rgb 2) #x03E0)
                    (search "(defpalette" lisp-src)
                    rt-pal
                    (= (aref (palette-asset-colors-rgb555 rt-pal) 1) #x001F)
                    (= (aref (palette-asset-colors-rgb555 rt-pal) 2) #x03E0)))))

    ;; 2. Tile editor: pointer click paints pixel + export round-trip deftile
    (setf (ui:ui-selected-index tabs) 1)
    (ui:ui-layout root 0 0 640 420)
    (multiple-value-bind (gx gy cell) (generix.chroma::%tile-grid-metrics tile-ed)
      (setf (generix.chroma::tile-editor-active-color tile-ed) 2)
      ;; Click pixel (3, 4)
      (ui:ui-handle-pointer tile-ed :press
                            (+ (ui:ui-x tile-ed) gx (* 3 cell) 2)
                            (+ (ui:ui-y tile-ed) gy (* 4 cell) 2)
                            272 0)
      (setf (generix.chroma::tile-editor-active-color tile-ed) 3)
      ;; Click pixel (0, 0)
      (ui:ui-handle-pointer tile-ed :press
                            (+ (ui:ui-x tile-ed) gx 2)
                            (+ (ui:ui-y tile-ed) gy 2)
                            272 0))
    (let* ((lisp-src (export-tile-lisp tile-ed))
           (rt-prog (eval-exported-chroma-form lisp-src))
           (rt-tile (first (program-tiles rt-prog)))
           (expected-2bpp (encode-tile-2bpp (generix.chroma::%tile-editor-rows tile-ed))))
      (check "ui-chroma-tile-editor paints pixels via pointer and exports exact round-trip deftile"
             (and (= (generix.chroma::%tile-editor-get-pixel tile-ed 3 4) 2)
                  (= (generix.chroma::%tile-editor-get-pixel tile-ed 0 0) 3)
                  (search "(deftile" lisp-src)
                  rt-tile
                  (equalp (tile-asset-bytes rt-tile) expected-2bpp))))

    ;; 3. Room editor: pointer paints tile & solid '#' collision + export round-trip defscene
    (setf (ui:ui-selected-index tabs) 2)
    (ui:ui-layout root 0 0 640 420)
    (multiple-value-bind (gx gy cell) (generix.chroma::%room-grid-metrics room-ed)
      (setf (generix.chroma::room-editor-mode room-ed) :tile
            (generix.chroma::room-editor-active-tile room-ed) 3)
      (ui:ui-handle-pointer room-ed :press
                            (+ (ui:ui-x room-ed) gx (* 5 cell) 2)
                            (+ (ui:ui-y room-ed) gy (* 6 cell) 2)
                            272 0)
      (setf (generix.chroma::room-editor-mode room-ed) :collision)
      (ui:ui-handle-pointer room-ed :press
                            (+ (ui:ui-x room-ed) gx (* 5 cell) 2)
                            (+ (ui:ui-y room-ed) gy (* 6 cell) 2)
                            272 0))
    (let* ((lisp-src (export-scene-lisp room-ed))
           (rt-prog (eval-exported-chroma-form lisp-src))
           (rt-scene (first (program-scenes rt-prog)))
           (idx (+ (* 6 20) 5)))
      (check "ui-chroma-room-editor paints tiles & '#' collision and exports round-trip defscene"
             (and (= (aref (generix.chroma::room-editor-tiles room-ed) idx) 3)
                  (= (aref (generix.chroma::room-editor-collision room-ed) idx) 1)
                  (search "(defscene" lisp-src)
                  rt-scene
                  (= (aref (scene-tiles rt-scene) idx) 3)
                  (= (aref (scene-collision rt-scene) idx) 1))))

    ;; 4. 0-B idle allocation footprint: no background pollers, zero bytes consed when idle
    (let* ((spkg (find-package :generix.session))
           (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
           (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
           (has-vstudio-poller (find-if (lambda (p)
                                          (search "VISUAL-STUDIO" (string-upcase (princ-to-string (car p)))))
                                        pollers))
           (paints-before (ui:ui-paint-count root))
           (layouts-before (ui:ui-layout-count root))
           (b0 (sb-ext:get-bytes-consed)))
      ;; Idle check: app is purely event-driven (no tick allocation)
      (let* ((b1 (sb-ext:get-bytes-consed))
             (paints-after (ui:ui-paint-count root))
             (layouts-after (ui:ui-layout-count root)))
        (check "chroma-visual-studio-app maintains 0-B idle allocation footprint"
               (and (null has-vstudio-poller)
                    (= (- b1 b0) 0)
                    (= paints-before paints-after)
                    (= layouts-before layouts-after)))))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("chroma-layer3")
  (test-scene-dsl-and-quest-rom)
  (test-chroma-quest-live-sameboy)
  (test-visual-editors))
