;;;; Standalone headless test suite for Wave 8 Track 4:
;;;;   - CHROMA-STATE-SNAPSHOT, CHROMA-CAPTURE-STATE-SNAPSHOT, CHROMA-DIFF-STATE-SNAPSHOTS
;;;;   - WRAM ($C000-$DFFF) & HRAM ($FF80-$FFFE) delta capture + truncation
;;;;   - VRAM Bank 0 & Bank 1 tile delta detection
;;;;   - OAM sprite move / tile / flag diff detection
;;;;   - UI-CHROMA-STATE-DIFF-VIEW (SNAP A / DIFF NOW / CLEAR, WRAM/VRAM/OAM filter pills,
;;;;     clickable presentation selection, ->DATA / ->WP / ->SPR promotions, strictly 0-B idle render)
;;;;   - MCP Tool #43 `gbc_state_diff` (schema + snap / diff / clear JSON-RPC dispatch)
;;;;
;;;;   HOME=/tmp/generix-test-chroma-w8-state-diff sbcl --noinform --non-interactive \
;;;;     --load tests/test-chroma-w8-state-diff.lisp

(require :sb-posix)

(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 caller
                 "/tmp/generix-test-chroma-w8-state-diff")))
  (ensure-directories-exist (concatenate 'string home "/"))
  (sb-posix:setenv "HOME" home 1)
  (loop for (name . suffix) in '(("XDG_CONFIG_HOME" . "/.config")
                                 ("XDG_CACHE_HOME" . "/.cache")
                                 ("XDG_STATE_HOME" . "/.local/state")
                                 ("XDG_DATA_HOME" . "/.local/share"))
        do (sb-posix:setenv name (concatenate 'string home suffix) 1)))

(require :asdf)

(defvar cl-user::*chroma-w8-sd-test-root*
  (truename (merge-pathnames "../" (make-pathname :name nil :type nil :defaults *load-truename*))))
(uiop:chdir cl-user::*chroma-w8-sd-test-root*)
(setf *default-pathname-defaults* cl-user::*chroma-w8-sd-test-root*)

(asdf:load-asd (merge-pathnames "generix.asd" cl-user::*chroma-w8-sd-test-root*))
(asdf:load-system :generix/chroma)

;; Standalone compatibility before generix.asd wires state-diff.lisp
(let ((sym (find-symbol "CHROMA-CAPTURE-STATE-SNAPSHOT" :generix.chroma)))
  (unless (and sym (fboundp sym))
    (load (merge-pathnames "apps/chroma/state-diff.lisp" cl-user::*chroma-w8-sd-test-root*))))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.chroma-w8-state-diff-tests
  (:use #:cl #:generix.chroma #:generix.test-helpers)
  (:local-nicknames (#:gbc  #:generix.gbc-studio)
                    (#:ui   #:generix.ui)
                    (#:cvs  #:generix.canvas)
                    (#:th   #:generix.theme)
                    (#:json #:generix.json)))
(in-package #:generix.chroma-w8-state-diff-tests)

(setf *failure-limit* nil)

(defmacro check (label form)
  `(run-check ,label ,form))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %make-dummy-rom (&optional (size #x8000))
  (let ((rom (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref rom #x0100) #x00
          (aref rom #x0101) #xC3
          (aref rom #x0102) #x50
          (aref rom #x0103) #x01
          (aref rom #x0150) #xF3)
    rom))

(defun %canvas-non-uniform-p (canvas)
  (let* ((sap (cvs:canvas-sap canvas))
         (n (min 16384 (* (cvs:canvas-width canvas) (cvs:canvas-height canvas) 4)))
         (first-b (sb-sys:sap-ref-8 sap 0)))
    (loop for i from 1 below n
          when (/= (sb-sys:sap-ref-8 sap i) first-b)
            return t)))

(defun %click-node-local (node lx ly)
  (let ((gx (+ (ui:ui-x node) lx))
        (gy (+ (ui:ui-y node) ly)))
    (ui:ui-handle-pointer node :press gx gy 272 0)))

(defun %mcp-call-tool (server id tool-name &rest arg-kvs)
  (let ((args (make-hash-table :test #'equal))
        (params (make-hash-table :test #'equal))
        (req (make-hash-table :test #'equal)))
    (loop for (k v) on arg-kvs by #'cddr
          do (setf (gethash k args) v))
    (setf (gethash "name" params) tool-name
          (gethash "arguments" params) args
          (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) "tools/call"
          (gethash "params" req) params)
    (let* ((line (gbc::%json-encode req))
           (resp-line (gbc:handle-mcp-json-line server line)))
      (and resp-line (json:parse-json resp-line)))))

(defun %mcp-tool-names ()
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs collect (gethash "name" d))))

(defun %find-mcp-tool-def (name)
  (let ((defs (gbc:gbc-mcp-tool-definitions)))
    (loop for d across defs
          when (string= (gethash "name" d) name)
            return d)))

;;; ---------------------------------------------------------------------------
;;; Test Suite
;;; ---------------------------------------------------------------------------

(with-checks ("CHROMA Wave 8 Track 4 — Live WRAM+VRAM+OAM State-Diff Engine, UI & MCP #43")

  ;; -------------------------------------------------------------------------
  ;; 1. Track 4 Package Export Surface
  ;; -------------------------------------------------------------------------
  (let ((expected '("CHROMA-STATE-SNAPSHOT"
                    "CHROMA-CAPTURE-STATE-SNAPSHOT"
                    "CHROMA-DIFF-STATE-SNAPSHOTS"
                    "UI-CHROMA-STATE-DIFF-VIEW"
                    "REGISTER-CHROMA-STATE-DIFF-MCP-TOOLS"
                    "UNREGISTER-CHROMA-STATE-DIFF-MCP-TOOLS")))
    (check "All 6 Wave 8 Track 4 symbols are exported from #:generix.chroma"
           (every (lambda (name)
                    (multiple-value-bind (sym status)
                        (find-symbol name :generix.chroma)
                      (and sym (eq status :external))))
                  expected)))

  ;; -------------------------------------------------------------------------
  ;; 2. WRAM ($C000-$DFFF) & HRAM ($FF80-$FFFE) Delta Capture + Truncation
  ;; -------------------------------------------------------------------------
  (let ((m (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m (%make-dummy-rom) :title "DIFFTEST")
           ;; Seed WRAM and HRAM baseline values
           (gbc:gbc-write-u8 m #xC010 #x10)
           (gbc:gbc-write-u8 m #xC120 #x50)
           (gbc:gbc-write-u8 m #xDFFE #x01)
           (gbc:gbc-write-u8 m #xFF80 #x20)
           (gbc:gbc-write-u8 m #xFFFE #x05)

           (let* ((snap-a (chroma-capture-state-snapshot m :label "Baseline"))
                  (snap-same (chroma-capture-state-snapshot m :label "Same"))
                  (zero-diff (chroma-diff-state-snapshots snap-a snap-same)))
             (check "Identical snapshots produce 0 WRAM, 0 VRAM, 0 OAM deltas and canonical summary"
                    (and (typep snap-a 'chroma-state-snapshot)
                         (= (getf zero-diff :wram-total-count) 0)
                         (= (getf zero-diff :vram-total-count) 0)
                         (= (getf zero-diff :oam-total-count) 0)
                         (null (getf zero-diff :wram-diffs))
                         (null (getf zero-diff :vram-tile-diffs))
                         (null (getf zero-diff :oam-diffs))
                         (string= (getf zero-diff :summary)
                                  "WRAM: 0 Δ · VRAM: 0 tiles · OAM: 0 sprites")))

             ;; Mutate 3 WRAM bytes and 2 HRAM bytes
             (gbc:gbc-write-u8 m #xC010 #x15)  ; delta +5
             (gbc:gbc-write-u8 m #xC120 #x46)  ; delta -10
             (gbc:gbc-write-u8 m #xDFFE #x02)  ; delta +1
             (gbc:gbc-write-u8 m #xFF80 #x23)  ; delta +3
             (gbc:gbc-write-u8 m #xFFFE #x0C)  ; delta +7

             (let* ((snap-b (chroma-capture-state-snapshot m :label "After"))
                    (diff (chroma-diff-state-snapshots snap-a snap-b))
                    (trunc (chroma-diff-state-snapshots snap-a snap-b :max-wram 2))
                    (wdiffs (getf diff :wram-diffs))
                    (d-c010 (find #xC010 wdiffs :key (lambda (d) (getf d :address))))
                    (d-c120 (find #xC120 wdiffs :key (lambda (d) (getf d :address))))
                    (d-dffe (find #xDFFE wdiffs :key (lambda (d) (getf d :address))))
                    (d-ff80 (find #xFF80 wdiffs :key (lambda (d) (getf d :address))))
                    (d-fffe (find #xFFFE wdiffs :key (lambda (d) (getf d :address)))))
               (check "WRAM & HRAM deltas capture exact before/after/delta and snapshot isolation"
                      (and (= (getf diff :wram-total-count) 5)
                           (= (length wdiffs) 5)
                           d-c010 (= (getf d-c010 :before) #x10) (= (getf d-c010 :after) #x15) (= (getf d-c010 :delta) 5)
                           d-c120 (= (getf d-c120 :before) #x50) (= (getf d-c120 :after) #x46) (= (getf d-c120 :delta) -10)
                           d-dffe (= (getf d-dffe :before) #x01) (= (getf d-dffe :after) #x02) (= (getf d-dffe :delta) 1)
                           d-ff80 (= (getf d-ff80 :before) #x20) (= (getf d-ff80 :after) #x23) (= (getf d-ff80 :delta) 3)
                           d-fffe (= (getf d-fffe :before) #x05) (= (getf d-fffe :after) #x0C) (= (getf d-fffe :delta) 7)))
               (check ":max-wram truncates returned WRAM list while preserving :wram-total-count"
                      (and (= (length (getf trunc :wram-diffs)) 2)
                           (= (getf trunc :wram-total-count) 5))))))
      (ignore-errors (gbc:gbc-close m))))

  ;; -------------------------------------------------------------------------
  ;; 3. VRAM Bank 0 & Bank 1 Tile Delta Detection
  ;; -------------------------------------------------------------------------
  (let ((m (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m (%make-dummy-rom) :title "VRAMDIFF")
           (let ((snap-a (chroma-capture-state-snapshot m :label "VRAM-A")))
             ;; Mutate 3 bytes of Bank 0 tile $05 (offset = 5 * 16 = 80)
             (let ((b0 (make-array 3 :element-type '(unsigned-byte 8)
                                     :initial-contents '(#xAA #x55 #xFF))))
               (gbc:gbc-write-region m :vram (* 5 16) b0))
             ;; Mutate all 16 bytes of Bank 1 tile $12 (offset = #x2000 + #x12 * 16)
             (let ((b1 (make-array 16 :element-type '(unsigned-byte 8) :initial-element #xCC)))
               (gbc:gbc-write-region m :vram (+ #x2000 (* #x12 16)) b1))
             ;; Mutate 1 byte of Bank 1 tile 383 (upper tile boundary: offset = #x2000 + 383 * 16 + 15)
             (let ((b2 (make-array 1 :element-type '(unsigned-byte 8) :initial-element #x77)))
               (gbc:gbc-write-region m :vram (+ #x2000 (* 383 16) 15) b2))

             (let* ((snap-b (chroma-capture-state-snapshot m :label "VRAM-B"))
                    (diff (chroma-diff-state-snapshots snap-a snap-b))
                    (trunc (chroma-diff-state-snapshots snap-a snap-b :max-tiles 2))
                    (vdiffs (getf diff :vram-tile-diffs))
                    (t-b0 (find-if (lambda (d)
                                     (and (= (getf d :vram-bank) 0)
                                          (= (getf d :tile-index) 5)))
                                   vdiffs))
                    (t-b1 (find-if (lambda (d)
                                     (and (= (getf d :vram-bank) 1)
                                          (= (getf d :tile-index) #x12)))
                                   vdiffs))
                    (t-b1-hi (find-if (lambda (d)
                                        (and (= (getf d :vram-bank) 1)
                                             (= (getf d :tile-index) 383)))
                                      vdiffs)))
               (check "VRAM Bank 0 & Bank 1 tile diffs report exact bank, index, address, and changed-bytes"
                      (and (= (getf diff :vram-total-count) 3)
                           (= (length vdiffs) 3)
                           t-b0 (= (getf t-b0 :vram-addr) #x8050) (= (getf t-b0 :changed-bytes) 3)
                           t-b1 (= (getf t-b1 :vram-addr) #x8120) (= (getf t-b1 :changed-bytes) 16)
                           t-b1-hi (= (getf t-b1-hi :vram-addr) #x97F0) (= (getf t-b1-hi :changed-bytes) 1)))
               (check ":max-tiles truncates returned VRAM tile list while preserving :vram-total-count"
                      (and (= (length (getf trunc :vram-tile-diffs)) 2)
                           (= (getf trunc :vram-total-count) 3))))))
      (ignore-errors (gbc:gbc-close m))))

  ;; -------------------------------------------------------------------------
  ;; 4. OAM Sprite Move / Tile / Flag Diff Detection
  ;; -------------------------------------------------------------------------
  (let ((m (gbc:make-mock-gbc-machine)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m (%make-dummy-rom) :title "OAMDIFF")
           ;; Seed OAM sprites #0, #2, #7 (OAM byte layout: Y, X, Tile, Flags)
           (gbc:gbc-write-region m :oam (* 0 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                              :initial-contents '(48 64 #x01 #x00)))
           (gbc:gbc-write-region m :oam (* 2 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                              :initial-contents '(80 96 #x02 #x01)))
           (gbc:gbc-write-region m :oam (* 7 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                              :initial-contents '(100 110 #x04 #x20)))
           (let ((snap-a (chroma-capture-state-snapshot m :label "OAM-A")))
             ;; Sprite #0: move X (64->72) and Y (48->52)
             (gbc:gbc-write-region m :oam (* 0 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                                :initial-contents '(52 72 #x01 #x00)))
             ;; Sprite #2: change tile (#x02->#x09)
             (gbc:gbc-write-region m :oam (* 2 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                                :initial-contents '(80 96 #x09 #x01)))
             ;; Sprite #7: change flags (#x20->#x63)
             (gbc:gbc-write-region m :oam (* 7 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                                :initial-contents '(100 110 #x04 #x63)))
             (let* ((snap-b (chroma-capture-state-snapshot m :label "OAM-B"))
                    (diff (chroma-diff-state-snapshots snap-a snap-b))
                    (odiffs (getf diff :oam-diffs))
                    (o0 (find 0 odiffs :key (lambda (d) (getf d :index))))
                    (o2 (find 2 odiffs :key (lambda (d) (getf d :index))))
                    (o7 (find 7 odiffs :key (lambda (d) (getf d :index)))))
               (check "OAM diffs accurately classify move (:x/:y), tile (:tile), and flag (:flags) changes"
                      (and (= (getf diff :oam-total-count) 3)
                           (= (length odiffs) 3)
                           o0 (= (getf o0 :x0) 64) (= (getf o0 :x1) 72)
                              (= (getf o0 :y0) 48) (= (getf o0 :y1) 52)
                              (equal (getf o0 :changes) '(:x :y))
                           o2 (= (getf o2 :tile0) #x02) (= (getf o2 :tile1) #x09)
                              (equal (getf o2 :changes) '(:tile))
                           o7 (= (getf o7 :flags0) #x20) (= (getf o7 :flags1) #x63)
                              (equal (getf o7 :changes) '(:flags))
                           (search "OAM: 3 sprites" (getf diff :summary)))))))
      (ignore-errors (gbc:gbc-close m))))

  ;; -------------------------------------------------------------------------
  ;; 5. UI-CHROMA-STATE-DIFF-VIEW: SNAP A / DIFF NOW / Filters / Promotions / 0-B Idle
  ;; -------------------------------------------------------------------------
  (let* ((m (gbc:make-mock-gbc-machine))
         (root (make-instance 'ui:ui-root))
         (promo-log nil)
         (view (make-instance 'ui-chroma-state-diff-view
                              :app nil
                              :machine m
                              :on-promote (lambda (node kind obj)
                                            (declare (ignore node))
                                            (push (cons kind obj) promo-log))))
         (canvas (cvs:make-rgba-canvas 560 320))
         (theme (th:active-theme)))
    (unwind-protect
         (progn
           (gbc:gbc-load-rom-octets m (%make-dummy-rom) :title "SDWIDGET")
           (gbc:gbc-write-u8 m #xC040 10)
           (gbc:gbc-write-region m :oam (* 1 4) (make-array 4 :element-type '(unsigned-byte 8)
                                                              :initial-contents '(40 50 #x03 #x00)))
           (ui:ui-attach root view)
           (ui:ui-layout root 0 0 560 320)
           (ui:ui-render root canvas theme root)

           (check "ui-chroma-state-diff-view lays out cleanly with real ui-root and renders Motif pixels"
                  (and (typep view 'ui:ui-node)
                       (= (ui:ui-w view) 560)
                       (= (ui:ui-h view) 320)
                       (eq (generix.chroma::state-diff-view-filter view) :wram)
                       (%canvas-non-uniform-p canvas)))

           ;; Click SNAP A (action 0)
           (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-action-rect view 0)
             (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
           (check "Clicking SNAP A captures baseline snapshot on ui-chroma-state-diff-view"
                  (typep (generix.chroma::state-diff-view-snap-a view) 'chroma-state-snapshot))

           ;; Mutate WRAM $C040, VRAM Bank 0 tile 3 (4 bytes), and OAM sprite #1
           (gbc:gbc-write-u8 m #xC040 42)
           (gbc:gbc-write-region m :vram (* 3 16)
                                 (make-array 4 :element-type '(unsigned-byte 8)
                                               :initial-contents '(#x11 #x22 #x33 #x44)))
           (gbc:gbc-write-region m :oam (* 1 4)
                                 (make-array 4 :element-type '(unsigned-byte 8)
                                               :initial-contents '(40 58 #x04 #x00)))

           ;; Click DIFF NOW (action 1)
           (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-action-rect view 1)
             (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
           (ui:ui-render root canvas theme root)
           (let ((diff (generix.chroma::state-diff-view-last-diff view)))
             (check "Clicking DIFF NOW computes WRAM, VRAM, and OAM deltas and updates summary"
                    (and diff
                         (= (getf diff :wram-total-count) 1)
                         (= (getf diff :vram-total-count) 1)
                         (= (getf diff :oam-total-count) 1)
                         (search "WRAM: 1" (generix.chroma::%sd-cached-summary-str view))
                         (= (length (generix.chroma::%sd-cached-wram-rows view)) 1)
                         (= (length (generix.chroma::%sd-cached-vram-rows view)) 1)
                         (= (length (generix.chroma::%sd-cached-oam-rows view)) 1))))

           ;; Promote selected WRAM row ($C040) via ->DATA (promo 0) and ->WP (promo 1)
           (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-promo-rect view 0)
             (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
           (let ((sch (gethash "RAM_C040" *chroma-table-schemas*)))
             (check "Clicking ->DATA promotes selected WRAM address ($C040) to *chroma-table-schemas*"
                    (and (typep sch 'chroma-table-schema)
                         (= (generix.chroma::table-base-address sch) #xC040)
                         (eq (caar promo-log) :data))))

           (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-promo-rect view 1)
             (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
           (let ((wps (gbc:gbc-list-watchpoints m)))
             (check "Clicking ->WP adds write watchpoint at selected WRAM address ($C040)"
                    (and (find #xC040 wps :key #'gbc:bp-address)
                         (eq (caar promo-log) :watchpoint))))

           ;; Switch to VRAM filter pill (pill 1), click row 0, verify live gbc-vram-tile + ->SPR (promo 2)
           (multiple-value-bind (px py pw ph) (generix.chroma::%sd-filter-rect view 1)
             (%click-node-local view (+ px (floor pw 2)) (+ py (floor ph 2))))
           (multiple-value-bind (rx ry rw rh) (generix.chroma::%sd-row-rect view 0)
             (%click-node-local view (+ rx (floor rw 2)) (+ ry (floor rh 2))))
           (let ((sel-tile (generix.chroma::state-diff-view-selected-object view)))
             (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-promo-rect view 2)
               (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (check "VRAM filter pill + row click selects live gbc-vram-tile and promotes via ->SPR"
                    (and (eq (generix.chroma::state-diff-view-filter view) :vram)
                         (typep sel-tile 'gbc:gbc-vram-tile)
                         (= (gbc:tile-bank sel-tile) 0)
                         (= (gbc:tile-index sel-tile) 3)
                         (= (gbc:tile-address sel-tile) #x8030)
                         (eq (caar promo-log) :spr)
                         (eq (cdar promo-log) sel-tile))))

           ;; Switch to OAM filter pill (pill 2), click row 0, verify live gbc-oam-sprite + ->SPR (promo 2)
           (multiple-value-bind (px py pw ph) (generix.chroma::%sd-filter-rect view 2)
             (%click-node-local view (+ px (floor pw 2)) (+ py (floor ph 2))))
           (multiple-value-bind (rx ry rw rh) (generix.chroma::%sd-row-rect view 0)
             (%click-node-local view (+ rx (floor rw 2)) (+ ry (floor rh 2))))
           (let ((sel-spr (generix.chroma::state-diff-view-selected-object view)))
             (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-promo-rect view 2)
               (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
             (check "OAM filter pill + row click selects live gbc-oam-sprite and promotes via ->SPR"
                    (and (eq (generix.chroma::state-diff-view-filter view) :oam)
                         (typep sel-spr 'gbc:gbc-oam-sprite)
                         (= (gbc:sprite-index sel-spr) 1)
                         (= (gbc:sprite-x sel-spr) 58)
                         (= (gbc:sprite-tile sel-spr) #x04)
                         (eq (caar promo-log) :spr)
                         (eq (cdar promo-log) sel-spr))))

           ;; Strictly 0-B Idle ui-render Allocation Gate (with SBCL finalizer flush!)
           (let* ((spkg (find-package :generix.session))
                  (pollers-sym (and spkg (find-symbol "*SESSION-STEP-POLLERS*" spkg)))
                  (pollers (and pollers-sym (boundp pollers-sym) (symbol-value pollers-sym)))
                  (has-sd-poller (find-if (lambda (p)
                                            (search "STATE-DIFF" (string-upcase (princ-to-string (car p)))))
                                          pollers)))
             (loop repeat 8 do (ui:ui-render view canvas theme root))
             (sb-ext:gc :full t)
             (sb-impl::run-pending-finalizers)
             (sb-ext:gc :full t)
             (sleep 0.05)
             (let ((r0 (sb-ext:get-bytes-consed)))
               (loop repeat 64 do (ui:ui-render view canvas theme root))
               (let ((render-bytes (- (sb-ext:get-bytes-consed) r0)))
                 (check (format nil "ui-chroma-state-diff-view allocates strictly 0 B during 64 idle renders (~D B, 0 pollers)"
                                render-bytes)
                        (and (null has-sd-poller)
                             (zerop render-bytes))))))

           ;; Click CLEAR (action 2)
           (multiple-value-bind (bx by bw bh) (generix.chroma::%sd-action-rect view 2)
             (%click-node-local view (+ bx (floor bw 2)) (+ by (floor bh 2))))
           (check "Clicking CLEAR resets snapshots, diff state, and cached rows"
                  (and (null (generix.chroma::state-diff-view-snap-a view))
                       (null (generix.chroma::state-diff-view-last-diff view))
                       (null (generix.chroma::state-diff-view-selected-object view))
                       (zerop (length (generix.chroma::%sd-cached-wram-rows view))))))
      (remhash "RAM_C040" *chroma-table-schemas*)
      (ignore-errors (cvs:destroy-rgba-canvas canvas))
      (ignore-errors (gbc:gbc-close m))))

  ;; -------------------------------------------------------------------------
  ;; 6. MCP Tool #43 `gbc_state_diff` Schema, Count & JSON-RPC Dispatch
  ;; -------------------------------------------------------------------------
  (register-chroma-state-diff-mcp-tools)
  (let* ((defs (gbc:gbc-mcp-tool-definitions))
         (total-before (length defs))
         (names (%mcp-tool-names))
         (sd-def (%find-mcp-tool-def "gbc_state_diff"))
         (schema (and sd-def (gethash "inputSchema" sd-def)))
         (props (and schema (gethash "properties" schema))))
    (check (format nil "register-chroma-state-diff-mcp-tools exposes gbc_state_diff (total = ~D)" total-before)
           (and (>= total-before 42)
                (not (null (member "gbc_state_diff" names :test #'string=)))
                (hash-table-p props)
                (gethash "action" props)
                (gethash "slot" props)
                (gethash "max_wram" props)
                (gethash "max_tiles" props)))

    (let ((m (gbc:make-mock-gbc-machine)))
      (unwind-protect
           (progn
             (gbc:gbc-load-rom-octets m (%make-dummy-rom) :title "SDMCP")
             (gbc:gbc-write-u8 m #xC080 #x20)
             (gbc:gbc-write-region m :oam (* 3 4)
                                   (make-array 4 :element-type '(unsigned-byte 8)
                                                 :initial-contents '(60 70 #x05 #x00)))
             (let* ((srv (make-instance 'gbc:gbc-mcp-server :machine m))
                    ;; 1. snap
                    (r-snap (%mcp-call-tool srv 1 "gbc_state_diff"
                                            "action" "snap"
                                            "slot" "s1"))
                    (res-snap (gethash "result" r-snap))
                    (sc-snap (and res-snap (gethash "structuredContent" res-snap))))
               (check "MCP gbc_state_diff action=\"snap\" captures baseline in named slot"
                      (and res-snap
                           (eq (gethash "isError" res-snap) :false)
                           sc-snap
                           (string= (gethash "action" sc-snap) "snap")
                           (string= (gethash "slot" sc-snap) "s1")
                           (eq (gethash "captured" sc-snap) t)))

               ;; Mutate WRAM $C080, VRAM Bank 1 tile 4, and OAM sprite #3
               (gbc:gbc-write-u8 m #xC080 #x2A)
               (gbc:gbc-write-region m :vram (+ #x2000 (* 4 16))
                                     (make-array 2 :element-type '(unsigned-byte 8)
                                                   :initial-contents '(#xDE #xAD)))
               (gbc:gbc-write-region m :oam (* 3 4)
                                     (make-array 4 :element-type '(unsigned-byte 8)
                                                   :initial-contents '(64 70 #x05 #x40)))

               ;; 2. diff
               (let* ((r-diff (%mcp-call-tool srv 2 "gbc_state_diff"
                                              "action" "diff"
                                              "slot" "s1"
                                              "max_wram" 16
                                              "max_tiles" 8))
                      (res-diff (gethash "result" r-diff))
                      (sc-diff (and res-diff (gethash "structuredContent" res-diff)))
                      (w-arr (and sc-diff (gethash "wram_diffs" sc-diff)))
                      (v-arr (and sc-diff (gethash "vram_tile_diffs" sc-diff)))
                      (o-arr (and sc-diff (gethash "oam_diffs" sc-diff))))
                 (check "MCP gbc_state_diff action=\"diff\" returns exact WRAM, VRAM Bank 1, and OAM deltas"
                        (and res-diff
                             (eq (gethash "isError" res-diff) :false)
                             sc-diff
                             (string= (gethash "action" sc-diff) "diff")
                             (= (gethash "wram_total_count" sc-diff) 1)
                             (= (gethash "vram_total_count" sc-diff) 1)
                             (= (gethash "oam_total_count" sc-diff) 1)
                             (vectorp w-arr) (= (length w-arr) 1)
                             (= (gethash "address" (aref w-arr 0)) #xC080)
                             (= (gethash "delta" (aref w-arr 0)) 10)
                             (vectorp v-arr) (= (length v-arr) 1)
                             (= (gethash "vram_bank" (aref v-arr 0)) 1)
                             (= (gethash "tile_index" (aref v-arr 0)) 4)
                             (= (gethash "changed_bytes" (aref v-arr 0)) 2)
                             (vectorp o-arr) (= (length o-arr) 1)
                             (= (gethash "index" (aref o-arr 0)) 3)
                             (stringp (gethash "summary" sc-diff)))))

               ;; 3. clear
               (let* ((r-clr (%mcp-call-tool srv 3 "gbc_state_diff"
                                             "action" "clear"
                                             "slot" "s1"))
                      (res-clr (gethash "result" r-clr))
                      (sc-clr (and res-clr (gethash "structuredContent" res-clr)))
                      ;; 4. diff after clear must return isError = t
                      (r-miss (%mcp-call-tool srv 4 "gbc_state_diff"
                                              "action" "diff"
                                              "slot" "s1"))
                      (res-miss (gethash "result" r-miss)))
                 (check "MCP gbc_state_diff action=\"clear\" removes slot and subsequent diff reports error"
                        (and res-clr
                             (eq (gethash "isError" res-clr) :false)
                             sc-clr
                             (eq (gethash "cleared" sc-clr) t)
                             res-miss
                             (eq (gethash "isError" res-miss) t))))))
        (ignore-errors (gbc:gbc-close m))))

    ;; Resilient unregister / re-register count check
    (unwind-protect
         (progn
           (unregister-chroma-state-diff-mcp-tools)
           (let ((defs-after (gbc:gbc-mcp-tool-definitions))
                 (names-after (%mcp-tool-names)))
             (check "unregister-chroma-state-diff-mcp-tools decrements tool count by 1 and removes gbc_state_diff"
                    (and (= (length defs-after) (- total-before 1))
                         (null (member "gbc_state_diff" names-after :test #'string=))))))
      (register-chroma-state-diff-mcp-tools))))
