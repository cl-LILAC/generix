;;;; CHROMA Wave 8 Track 4: Live WRAM + VRAM + OAM State-Diff Engine,
;;;; Motif State-Diff Workbench Widget, and MCP Tool #43 (`gbc_state_diff`).
;;;;
;;;; Provides:
;;;;   1. `chroma-state-snapshot`, `chroma-capture-state-snapshot`, and
;;;;      `chroma-diff-state-snapshots`: fresh isolated snapshots of WRAM
;;;;      ($C000-$DFFF, 8 KiB), HRAM ($FF80-$FFFE, 127 B), VRAM Bank 0 & Bank 1
;;;;      (up to 16 KiB, 768 8x8 tiles), and OAM (40 entries), with fast
;;;;      structured delta computation across all three domains.
;;;;   2. `ui-chroma-state-diff-view`: Motif ui-node widget with SNAP A /
;;;;      DIFF NOW / CLEAR toolbar, WRAM / VRAM / OAM filter pills, clickable
;;;;      delta rows selecting live GBC-VRAM-TILE / GBC-OAM-SPRITE presentations,
;;;;      1-click promotions (->DATA, ->WP, ->SPR), and strictly 0-B idle
;;;;      allocation during `ui-render` (zero background pollers).
;;;;   3. `register-chroma-state-diff-mcp-tools` /
;;;;      `unregister-chroma-state-diff-mcp-tools`: auto-registers MCP tool #43
;;;;      (`gbc_state_diff`) supporting `snap`, `diff`, and `clear` actions.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Snapshot Representation & Capture / Diff Engine
;;; ---------------------------------------------------------------------------

(defconstant +sd-wram-base+   #xC000)
(defconstant +sd-wram-size+   8192)
(defconstant +sd-hram-base+   #xFF80)
(defconstant +sd-hram-size+   127)
(defconstant +sd-vram-max+    16384)
(defconstant +sd-vram-bank-sz+ 8192)
(defconstant +sd-tiles-per-bank+ 384)
(defconstant +sd-tile-bytes+  16)
(defconstant +sd-oam-count+   40)
(defconstant +sd-oam-stride+  5)

(defstruct (chroma-state-snapshot (:conc-name state-snapshot-))
  "Immutable snapshot of a GBC machine's WRAM, HRAM, VRAM (Bank 0 & 1), and OAM."
  (label "Snap A" :type string)
  (frame-count 0 :type (unsigned-byte 64))
  (pc 0 :type (unsigned-byte 16))
  (wram (make-array +sd-wram-size+ :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (*)))
  (hram (make-array +sd-hram-size+ :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (*)))
  (vram (make-array 0 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (*)))
  (vram-size 0 :type fixnum)
  ;; Flat 40 * 5 byte table: [x y tile flags height] per OAM slot
  (oam (make-array (* +sd-oam-count+ +sd-oam-stride+)
                   :element-type '(unsigned-byte 8) :initial-element 0)
       :type (simple-array (unsigned-byte 8) (*)))
  (oam-count +sd-oam-count+ :type fixnum)
  (timestamp 0 :type integer))

(defun chroma-capture-state-snapshot (machine &key (label "Snap A"))
  "Capture a fresh isolated CHROMA-STATE-SNAPSHOT of MACHINE's WRAM ($C000-$DFFF),
HRAM ($FF80-$FFFE), VRAM (Bank 0 & Bank 1, up to 16 KiB), and 40 OAM entries."
  (unless (and machine (typep machine 'gbc:gbc-machine) (gbc:gbc-open-p machine))
    (error 'chroma-error
           :format-control "CHROMA-CAPTURE-STATE-SNAPSHOT requires an open GBC:GBC-MACHINE."))
  (let* ((cpu (gbc:gbc-snapshot-cpu machine))
         (wram (make-array +sd-wram-size+ :element-type '(unsigned-byte 8) :initial-element 0))
         (hram (make-array +sd-hram-size+ :element-type '(unsigned-byte 8) :initial-element 0))
         (vsz (min +sd-vram-max+ (max 0 (gbc:gbc-region-size machine :vram))))
         (vram (make-array vsz :element-type '(unsigned-byte 8) :initial-element 0))
         (oam (make-array (* +sd-oam-count+ +sd-oam-stride+)
                          :element-type '(unsigned-byte 8) :initial-element 0))
         (entries (gbc:gbc-oam-entries machine)))
    ;; Read WRAM ($C000-$DFFF) and HRAM ($FF80-$FFFE)
    (gbc:gbc-read-bus-slice-into machine +sd-wram-base+ wram +sd-wram-size+)
    (gbc:gbc-read-bus-slice-into machine +sd-hram-base+ hram +sd-hram-size+)
    ;; Read VRAM (Bank 0 + Bank 1)
    (when (plusp vsz)
      (let ((raw-vram (gbc:gbc-read-region machine :vram 0 vsz)))
        (when (and (vectorp raw-vram) (not (stringp raw-vram)))
          (replace vram raw-vram :end1 (min vsz (length raw-vram))))))
    ;; Copy OAM entries into compact non-aliasing u8 table
    (let ((count 0))
      (dolist (sp entries)
        (let ((idx (gbc:sprite-index sp)))
          (when (and (integerp idx) (<= 0 idx (1- +sd-oam-count+)))
            (let ((base (* idx +sd-oam-stride+)))
              (setf (aref oam (+ base 0)) (logand (gbc:sprite-x sp) #xFF)
                    (aref oam (+ base 1)) (logand (gbc:sprite-y sp) #xFF)
                    (aref oam (+ base 2)) (logand (gbc:sprite-tile sp) #xFF)
                    (aref oam (+ base 3)) (logand (gbc:sprite-flags sp) #xFF)
                    (aref oam (+ base 4)) (logand (gbc:sprite-height sp) #xFF))
              (setf count (max count (1+ idx)))))))
      (make-chroma-state-snapshot
       :label (if (stringp label) label (princ-to-string label))
       :frame-count (if cpu (gbc:cpu-frame-count cpu) 0)
       :pc (if cpu (gbc:cpu-pc cpu) 0)
       :wram wram
       :hram hram
       :vram vram
       :vram-size vsz
       :oam oam
       :oam-count (if (plusp count) count +sd-oam-count+)
       :timestamp (get-universal-time)))))

(defun chroma-diff-state-snapshots (snap-a snap-b &key (max-wram 64) (max-tiles 32))
  "Compute structured WRAM/HRAM, VRAM (Bank 0 & 1 8x8 tiles), and OAM deltas
between SNAP-A and SNAP-B. Returns a plist with :WRAM-DIFFS, :WRAM-TOTAL-COUNT,
:VRAM-TILE-DIFFS, :VRAM-TOTAL-COUNT, :OAM-DIFFS, :OAM-TOTAL-COUNT, and :SUMMARY."
  (unless (and (chroma-state-snapshot-p snap-a) (chroma-state-snapshot-p snap-b))
    (error 'chroma-error
           :format-control "CHROMA-DIFF-STATE-SNAPSHOTS requires two CHROMA-STATE-SNAPSHOT objects."))
  (let* ((max-w (max 0 (if (integerp max-wram) max-wram 64)))
         (max-t (max 0 (if (integerp max-tiles) max-tiles 32)))
         (wram-a (state-snapshot-wram snap-a))
         (wram-b (state-snapshot-wram snap-b))
         (hram-a (state-snapshot-hram snap-a))
         (hram-b (state-snapshot-hram snap-b))
         (vram-a (state-snapshot-vram snap-a))
         (vram-b (state-snapshot-vram snap-b))
         (oam-a  (state-snapshot-oam snap-a))
         (oam-b  (state-snapshot-oam snap-b))
         (wram-diffs nil)
         (wram-total 0)
         (wram-kept 0)
         (vram-diffs nil)
         (vram-total 0)
         (vram-kept 0)
         (oam-diffs nil))
    ;; 1. WRAM ($C000..$DFFF)
    (let ((wlen (min (length wram-a) (length wram-b) +sd-wram-size+)))
      (dotimes (i wlen)
        (let ((b0 (aref wram-a i))
              (b1 (aref wram-b i)))
          (when (/= b0 b1)
            (incf wram-total)
            (when (< wram-kept max-w)
              (push (list :address (+ +sd-wram-base+ i)
                          :before b0
                          :after b1
                          :delta (- b1 b0))
                    wram-diffs)
              (incf wram-kept))))))
    ;; 2. HRAM ($FF80..$FFFE)
    (let ((hlen (min (length hram-a) (length hram-b) +sd-hram-size+)))
      (dotimes (i hlen)
        (let ((b0 (aref hram-a i))
              (b1 (aref hram-b i)))
          (when (/= b0 b1)
            (incf wram-total)
            (when (< wram-kept max-w)
              (push (list :address (+ +sd-hram-base+ i)
                          :before b0
                          :after b1
                          :delta (- b1 b0))
                    wram-diffs)
              (incf wram-kept))))))
    ;; 3. VRAM tiles across Bank 0 (0..383) and Bank 1 (0..383)
    (let ((vlen (min (length vram-a) (length vram-b))))
      (dotimes (vb 2)
        (let ((bank-base (* vb +sd-vram-bank-sz+)))
          (when (<= (+ bank-base +sd-tile-bytes+) vlen)
            (dotimes (ti +sd-tiles-per-bank+)
              (let ((off (+ bank-base (* ti +sd-tile-bytes+))))
                (when (<= (+ off +sd-tile-bytes+) vlen)
                  (let ((changed 0))
                    (dotimes (k +sd-tile-bytes+)
                      (when (/= (aref vram-a (+ off k)) (aref vram-b (+ off k)))
                        (incf changed)))
                    (when (plusp changed)
                      (incf vram-total)
                      (when (< vram-kept max-t)
                        (push (list :vram-bank vb
                                    :tile-index ti
                                    :vram-addr (+ #x8000 (* ti +sd-tile-bytes+))
                                    :changed-bytes changed)
                              vram-diffs)
                        (incf vram-kept)))))))))))
    ;; 4. OAM sprites (0..39)
    (let ((ocnt (min (state-snapshot-oam-count snap-a)
                     (state-snapshot-oam-count snap-b)
                     +sd-oam-count+)))
      (dotimes (i ocnt)
        (let* ((base (* i +sd-oam-stride+))
               (x0 (aref oam-a (+ base 0)))
               (y0 (aref oam-a (+ base 1)))
               (t0 (aref oam-a (+ base 2)))
               (f0 (aref oam-a (+ base 3)))
               (x1 (aref oam-b (+ base 0)))
               (y1 (aref oam-b (+ base 1)))
               (t1 (aref oam-b (+ base 2)))
               (f1 (aref oam-b (+ base 3)))
               (changes nil))
          (when (/= f0 f1) (push :flags changes))
          (when (/= t0 t1) (push :tile changes))
          (when (/= y0 y1) (push :y changes))
          (when (/= x0 x1) (push :x changes))
          (when changes
            (push (list :index i
                        :x0 x0 :y0 y0 :x1 x1 :y1 y1
                        :tile0 t0 :tile1 t1
                        :flags0 f0 :flags1 f1
                        :changes changes)
                  oam-diffs)))))
    (let* ((w-list (nreverse wram-diffs))
           (v-list (nreverse vram-diffs))
           (o-list (nreverse oam-diffs))
           (o-total (length o-list))
           (summary (format nil "WRAM: ~D B | VRAM: ~D tiles | OAM: ~D sprites"
                            wram-total vram-total o-total)))
      (list :snap-a-label (state-snapshot-label snap-a)
            :snap-b-label (state-snapshot-label snap-b)
            :frame-a (state-snapshot-frame-count snap-a)
            :frame-b (state-snapshot-frame-count snap-b)
            :wram-diffs w-list
            :wram-total-count wram-total
            :vram-tile-diffs v-list
            :vram-total-count vram-total
            :oam-diffs o-list
            :oam-total-count o-total
            :summary summary))))

;;; ---------------------------------------------------------------------------
;;; 2. Motif Widget: UI-CHROMA-STATE-DIFF-VIEW (Strictly 0-B Idle)
;;; ---------------------------------------------------------------------------

(defparameter *%sd-action-labels* #("SNAP A" "DIFF NOW" "CLEAR"))
(defparameter *%sd-filter-keys*   #(:wram :vram :oam))
(defparameter *%sd-filter-labels* #("WRAM" "VRAM" "OAM"))
(defparameter *%sd-promo-labels*  #("->DATA" "->WP" "->SPR"))
(defparameter *%sd-col-headers*
  #("ADDR    BEFORE   AFTER    DELTA"
    "BANK   TILE   VRAM ADDR  CHANGED"
    "OAM#  POS (X,Y)           TILE         CHANGES"))
(defparameter *%sd-empty-msgs*
  #("(no WRAM/HRAM deltas - click SNAP A then DIFF NOW)"
    "(no VRAM tile deltas - click SNAP A then DIFF NOW)"
    "(no OAM sprite deltas - click SNAP A then DIFF NOW)"))

(defconstant +sd-color-inc+      #x4AD97AFF)
(defconstant +sd-color-dec+      #xE06C75FF)
(defconstant +sd-color-vram+     #x61AFEFFF)
(defconstant +sd-color-oam+      #xE5C07BFF)
(defconstant +sd-color-row-sel+  #x2A4160FF)
(defconstant +sd-color-row-alt+  #x171E29FF)
(defconstant +sd-color-row-bg+   #x121822FF)
(defconstant +sd-color-banner+   #x1C2534FF)

(defclass ui-chroma-state-diff-view (generix.ui:ui-node)
  ((app                :initarg :app        :initform nil :reader state-diff-view-app)
   (machine            :initarg :machine    :initform nil :accessor state-diff-view-machine)
   (on-promote         :initarg :on-promote :initform nil :accessor state-diff-view-on-promote)
   (on-status          :initarg :on-status  :initform nil :accessor state-diff-view-on-status)
   (snap-a             :initform nil        :accessor state-diff-view-snap-a)
   (snap-b             :initform nil        :accessor state-diff-view-snap-b)
   (last-diff          :initform nil        :accessor state-diff-view-last-diff)
   (active-filter      :initform :wram      :accessor state-diff-view-filter)
   (selected-row       :initform 0          :accessor state-diff-view-selected-row)
   (selected-object    :initform nil        :accessor state-diff-view-selected-object)
   (scroll-offset      :initform 0          :accessor state-diff-view-scroll-offset)
   ;; Pre-formatted cached display state (ONLY mutated on user action -> 0 B in ui-render!)
   (cached-snap-str    :initform "SNAP A: none"
                       :accessor %sd-cached-snap-str)
   (cached-summary-str :initform "WRAM: 0 B | VRAM: 0 tiles | OAM: 0 sprites"
                       :accessor %sd-cached-summary-str)
   (cached-filter-lbls :initform #("WRAM" "VRAM" "OAM")
                       :accessor %sd-cached-filter-lbls)
   (cached-wram-rows   :initform #()        :accessor %sd-cached-wram-rows)
   (cached-wram-cols   :initform #()        :accessor %sd-cached-wram-cols)
   (cached-wram-raw    :initform #()        :accessor %sd-cached-wram-raw)
   (cached-vram-rows   :initform #()        :accessor %sd-cached-vram-rows)
   (cached-vram-raw    :initform #()        :accessor %sd-cached-vram-raw)
   (cached-oam-rows    :initform #()        :accessor %sd-cached-oam-rows)
   (cached-oam-raw     :initform #()        :accessor %sd-cached-oam-raw)
   (status-text        :initform "Click SNAP A, step or play, then DIFF NOW"
                       :accessor state-diff-view-status-text))
  (:default-initargs :focusable-p t :min-w 360 :min-h 240 :weight 1)
  (:documentation "Motif live WRAM + VRAM + OAM State-Diff workbench with
SNAP A / DIFF NOW / CLEAR toolbar, filter pills, clickable presentation selection,
1-click promotions (->DATA, ->WP, ->SPR), and strictly 0-B idle allocation."))

(defun %sd-view-machine (node)
  (or (state-diff-view-machine node)
      (let ((app (state-diff-view-app node)))
        (cond
          ((null app) nil)
          ((typep app 'gbc:gbc-machine) app)
          ((fboundp 'gbc:studio-machine)
           (ignore-errors (gbc:studio-machine app)))
          (t nil)))))

(defun %sd-set-status (node msg)
  (setf (state-diff-view-status-text node) msg)
  (when (state-diff-view-on-status node)
    (funcall (state-diff-view-on-status node) node msg))
  (let ((app (state-diff-view-app node)))
    (when (and app (not (typep app 'gbc:gbc-machine))
               (fboundp '(setf gbc:studio-status-message)))
      (ignore-errors (setf (gbc:studio-status-message app) msg))))
  msg)

(defun %sd-select-studio-object (app obj)
  "Select OBJ on APP when APP is a real GBC:GBC-STUDIO-APP."
  (when (and app (typep app 'gbc:gbc-studio-app) obj)
    (let* ((pkg (find-package :generix.gbc-studio))
           (sel-fn (and pkg (find-symbol "%STUDIO-SELECT-OBJECT" pkg))))
      (if (and sel-fn (fboundp sel-fn))
          (ignore-errors (funcall sel-fn app obj))
          (when (fboundp '(setf gbc:studio-selected-object))
            (ignore-errors (setf (gbc:studio-selected-object app) obj)))))))

(defun %sd-filter-index (kw)
  (case kw
    (:wram 0)
    (:vram 1)
    (:oam  2)
    (otherwise 0)))

(defun %sd-action-rect (node index)
  "Node-local (VALUES x y w h) for top toolbar action button INDEX (0..2 -> SNAP A, DIFF NOW, CLEAR)."
  (declare (ignore node))
  (case index
    (0 (values 8 6 66 20))
    (1 (values 78 6 82 20))
    (otherwise (values 164 6 58 20))))

(defun %sd-filter-rect (node index)
  "Node-local (VALUES x y w h) for filter pill INDEX (0..2 -> WRAM, VRAM, OAM)."
  (let* ((w (max 360 (generix.ui:ui-w node)))
         (pill-w 48)
         (gap 4)
         (total-w (+ (* 3 pill-w) (* 2 gap)))
         (x0 (max 228 (- w total-w 8))))
    (values (+ x0 (* index (+ pill-w gap))) 6 pill-w 20)))

(defun %sd-promo-rect (node index)
  "Node-local (VALUES x y w h) for promotion button INDEX (0..2 -> ->DATA, ->WP, ->SPR)."
  (let* ((w (max 360 (generix.ui:ui-w node)))
         (btn-w 54)
         (gap 4)
         (total-w (+ (* 3 btn-w) (* 2 gap)))
         (x0 (max 186 (- w total-w 8))))
    (values (+ x0 (* index (+ btn-w gap))) 30 btn-w 20)))

(defun %sd-table-bounds (node)
  "Node-local (VALUES tx ty tw th row-y0 row-h visible-rows)."
  (let* ((w (max 200 (generix.ui:ui-w node)))
         (h (max 160 (generix.ui:ui-h node)))
         (tx 8)
         (ty 76)
         (tw (max 120 (- w 16)))
         (th (max 48 (- h ty 24)))
         (row-y0 (+ ty 20))
         (row-h 16)
         (vis (max 0 (floor (- th 22) row-h))))
    (values tx ty tw th row-y0 row-h vis)))

(defun %sd-row-rect (node visible-index)
  "Node-local (VALUES x y w h) for visible table row VISIBLE-INDEX (0-based)."
  (multiple-value-bind (tx ty tw th row-y0 row-h vis) (%sd-table-bounds node)
    (declare (ignore ty th vis))
    (values (+ tx 2) (+ row-y0 (* visible-index row-h)) (max 40 (- tw 4)) row-h)))

(defun %sd-active-raw-vec (node)
  (case (state-diff-view-filter node)
    (:wram (%sd-cached-wram-raw node))
    (:vram (%sd-cached-vram-raw node))
    (:oam  (%sd-cached-oam-raw node))
    (otherwise (%sd-cached-wram-raw node))))

(defun %sd-format-wram-row (d)
  (let* ((addr (getf d :address))
         (b0 (getf d :before))
         (b1 (getf d :after))
         (delta (getf d :delta))
         (region (if (>= addr +sd-hram-base+) "HRAM" "WRAM")))
    (format nil "$~4,'0X  $~2,'0X (~3D)  $~2,'0X (~3D)  ~@D  [~A]"
            addr b0 b0 b1 b1 delta region)))

(defun %sd-format-vram-row (d)
  (format nil "B~D     $~3,'0X    $~4,'0X       ~2D / 16 B"
          (getf d :vram-bank)
          (getf d :tile-index)
          (getf d :vram-addr)
          (getf d :changed-bytes)))

(defun %sd-format-oam-row (d)
  (format nil "#~2,'0D   (~3D,~3D)->(~3D,~3D)  $~2,'0X->$~2,'0X   ~{~A~^,~}"
          (getf d :index)
          (getf d :x0) (getf d :y0)
          (getf d :x1) (getf d :y1)
          (getf d :tile0) (getf d :tile1)
          (mapcar (lambda (k) (string-upcase (symbol-name k)))
                  (getf d :changes))))

(defun %sd-sync-selection-object (node)
  "Resolve and store the live presentation object (or WRAM plist) for the currently selected row."
  (let* ((raw (%sd-active-raw-vec node))
         (len (length raw))
         (idx (state-diff-view-selected-row node))
         (m (%sd-view-machine node))
         (app (state-diff-view-app node)))
    (cond
      ((zerop len)
       (setf (state-diff-view-selected-object node) nil))
      (t
       (when (or (< idx 0) (>= idx len))
         (setf idx 0
               (state-diff-view-selected-row node) 0))
       (let ((entry (aref raw idx)))
         (case (state-diff-view-filter node)
           (:wram
            (setf (state-diff-view-selected-object node) entry))
           (:vram
            (let* ((vb (getf entry :vram-bank))
                   (ti (getf entry :tile-index))
                   (vaddr (getf entry :vram-addr))
                   (pixels (when (and m (gbc:gbc-open-p m))
                             (gbc:gbc-read-region m :vram
                                                  (+ (* vb +sd-vram-bank-sz+)
                                                     (* ti +sd-tile-bytes+))
                                                  +sd-tile-bytes+)))
                   (tile (make-instance 'gbc:gbc-vram-tile
                                        :bank vb
                                        :index ti
                                        :address vaddr
                                        :pixels pixels)))
              (setf (state-diff-view-selected-object node) tile)
              (%sd-select-studio-object app tile)))
           (:oam
            (let* ((oam-idx (getf entry :index))
                   (entries (when (and m (gbc:gbc-open-p m))
                              (gbc:gbc-oam-entries m)))
                   (spr (or (find oam-idx entries :key #'gbc:sprite-index :test #'eql)
                            (make-instance 'gbc:gbc-oam-sprite
                                           :index oam-idx
                                           :x (getf entry :x1)
                                           :y (getf entry :y1)
                                           :tile (getf entry :tile1)
                                           :flags (getf entry :flags1)
                                           :height 8
                                           :oam-addr (+ #xFE00 (* oam-idx 4))))))
              (setf (state-diff-view-selected-object node) spr)
              (%sd-select-studio-object app spr)))))))))

(defun %state-diff-snap-a (node)
  "Capture baseline Snapshot A from NODE's attached machine."
  (let ((m (%sd-view-machine node)))
    (unless (and m (gbc:gbc-open-p m))
      (%sd-set-status node "No open GBC machine for SNAP A")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-snap-a nil))
    (let ((snap (chroma-capture-state-snapshot m :label "Snap A")))
      (setf (state-diff-view-snap-a node) snap
            (state-diff-view-snap-b node) nil
            (%sd-cached-snap-str node)
            (format nil "SNAP A: F~D  PC=$~4,'0X  (WRAM 8K + HRAM 127B + VRAM ~DK + 40 OAM)"
                    (state-snapshot-frame-count snap)
                    (state-snapshot-pc snap)
                    (floor (state-snapshot-vram-size snap) 1024)))
      (%sd-set-status node
                      (format nil "Captured Snap A @ frame ~D (PC=$~4,'0X)"
                              (state-snapshot-frame-count snap)
                              (state-snapshot-pc snap)))
      (generix.ui:ui-invalidate node)
      snap)))

(defun %state-diff-run (node)
  "Capture current Snapshot B and diff against Snapshot A."
  (let ((m (%sd-view-machine node))
        (snap-a (state-diff-view-snap-a node)))
    (unless (and m (gbc:gbc-open-p m))
      (%sd-set-status node "No open GBC machine for DIFF NOW")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-run nil))
    (unless snap-a
      (%sd-set-status node "No baseline - click SNAP A first")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-run nil))
    (let* ((snap-b (chroma-capture-state-snapshot m :label "Live"))
           (diff (chroma-diff-state-snapshots snap-a snap-b))
           (wlist (getf diff :wram-diffs))
           (vlist (getf diff :vram-tile-diffs))
           (olist (getf diff :oam-diffs))
           (w-rows (coerce (mapcar #'%sd-format-wram-row wlist) 'vector))
           (w-cols (coerce (mapcar (lambda (d)
                                     (if (plusp (getf d :delta))
                                         +sd-color-inc+
                                         +sd-color-dec+))
                                   wlist)
                           'vector))
           (w-raw  (coerce wlist 'vector))
           (v-rows (coerce (mapcar #'%sd-format-vram-row vlist) 'vector))
           (v-raw  (coerce vlist 'vector))
           (o-rows (coerce (mapcar #'%sd-format-oam-row olist) 'vector))
           (o-raw  (coerce olist 'vector)))
      (setf (state-diff-view-snap-b node) snap-b
            (state-diff-view-last-diff node) diff
            (state-diff-view-selected-row node) 0
            (state-diff-view-scroll-offset node) 0
            (%sd-cached-summary-str node) (getf diff :summary)
            (%sd-cached-snap-str node)
            (format nil "SNAP A: F~D -> LIVE: F~D  (PC=$~4,'0X)"
                    (state-snapshot-frame-count snap-a)
                    (state-snapshot-frame-count snap-b)
                    (state-snapshot-pc snap-b))
            (%sd-cached-filter-lbls node) *%sd-filter-labels*
            (%sd-cached-wram-rows node) w-rows
            (%sd-cached-wram-cols node) w-cols
            (%sd-cached-wram-raw node)  w-raw
            (%sd-cached-vram-rows node) v-rows
            (%sd-cached-vram-raw node)  v-raw
            (%sd-cached-oam-rows node)  o-rows
            (%sd-cached-oam-raw node)   o-raw)
      (%sd-sync-selection-object node)
      (%sd-set-status node (format nil "Diff complete: ~A" (getf diff :summary)))
      (generix.ui:ui-invalidate node)
      diff)))

(defun %state-diff-clear (node)
  "Reset snapshots, diffs, and cached display rows on NODE."
  (setf (state-diff-view-snap-a node) nil
        (state-diff-view-snap-b node) nil
        (state-diff-view-last-diff node) nil
        (state-diff-view-selected-row node) 0
        (state-diff-view-selected-object node) nil
        (state-diff-view-scroll-offset node) 0
        (%sd-cached-snap-str node) "SNAP A: none"
        (%sd-cached-summary-str node) "WRAM: 0 B | VRAM: 0 tiles | OAM: 0 sprites"
        (%sd-cached-filter-lbls node) #("WRAM" "VRAM" "OAM")
        (%sd-cached-wram-rows node) #()
        (%sd-cached-wram-cols node) #()
        (%sd-cached-wram-raw node)  #()
        (%sd-cached-vram-rows node) #()
        (%sd-cached-vram-raw node)  #()
        (%sd-cached-oam-rows node)  #()
        (%sd-cached-oam-raw node)   #())
  (%sd-set-status node "Cleared state snapshots and diffs")
  (generix.ui:ui-invalidate node)
  t)

(defun %state-diff-select-filter (node filter-kw)
  "Switch active diff filter to :WRAM, :VRAM, or :OAM."
  (setf (state-diff-view-filter node) filter-kw
        (state-diff-view-selected-row node) 0
        (state-diff-view-scroll-offset node) 0)
  (%sd-sync-selection-object node)
  (%sd-set-status node (format nil "Showing ~A state deltas"
                               (string-upcase (symbol-name filter-kw))))
  (generix.ui:ui-invalidate node)
  filter-kw)

(defun %state-diff-select-row (node idx)
  "Select row IDX within the active filter and bind live presentation object."
  (let* ((raw (%sd-active-raw-vec node))
         (len (length raw)))
    (when (and (plusp len) (<= 0 idx (1- len)))
      (setf (state-diff-view-selected-row node) idx)
      (%sd-sync-selection-object node)
      (let ((obj (state-diff-view-selected-object node)))
        (case (state-diff-view-filter node)
          (:wram
           (%sd-set-status node
                           (format nil "Selected WRAM $~4,'0X ($~2,'0X -> $~2,'0X)"
                                   (getf obj :address) (getf obj :before) (getf obj :after))))
          (:vram
           (%sd-set-status node
                           (format nil "Selected VRAM B~D tile $~3,'0X (@ $~4,'0X)"
                                   (gbc:tile-bank obj) (gbc:tile-index obj) (gbc:tile-address obj))))
          (:oam
           (%sd-set-status node
                           (format nil "Selected OAM #~D tile $~2,'0X (@ ~D,~D)"
                                   (gbc:sprite-index obj) (gbc:sprite-tile obj)
                                   (gbc:sprite-x obj) (gbc:sprite-y obj))))))
      (generix.ui:ui-invalidate node)
      (state-diff-view-selected-object node))))

(defun %state-diff-selected-wram-entry (node)
  (when (eq (state-diff-view-filter node) :wram)
    (let ((raw (%sd-cached-wram-raw node))
          (idx (state-diff-view-selected-row node)))
      (when (and (plusp (length raw)) (<= 0 idx (1- (length raw))))
        (aref raw idx)))))

(defun %state-diff-promote-data (node)
  "1-click ->DATA promotion for the currently selected WRAM diff row."
  (let ((entry (%state-diff-selected-wram-entry node)))
    (unless entry
      (%sd-set-status node "Select a WRAM diff row first for ->DATA")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-promote-data nil))
    (let* ((addr (getf entry :address))
           (target (or (state-diff-view-app node) (%sd-view-machine node)))
           (prom-fn (find-symbol "CHROMA-PROMOTE-RAM-TO-DATA" :generix.chroma))
           (schema (if (and prom-fn (fboundp prom-fn))
                       (funcall prom-fn target addr)
                       (let ((sch (make-chroma-table-schema
                                   :name (format nil "RAM_~4,'0X" addr)
                                   :base-address addr
                                   :count 1
                                   :region (if (<= #xC000 addr #xDFFF) :wram :bus)
                                   :bank 0
                                   :fields '((:value :u8)))))
                         (setf (gethash (string-upcase (table-name sch)) *chroma-table-schemas*) sch)
                         sch))))
      (%sd-set-status node (format nil "Promoted $~4,'0X -> DATA table ~A" addr (table-name schema)))
      (when (state-diff-view-on-promote node)
        (funcall (state-diff-view-on-promote node) node :data schema))
      (generix.ui:ui-invalidate node)
      schema)))

(defun %state-diff-promote-wp (node)
  "1-click ->WP watchpoint promotion for the currently selected WRAM diff row."
  (let ((entry (%state-diff-selected-wram-entry node))
        (m (%sd-view-machine node)))
    (unless entry
      (%sd-set-status node "Select a WRAM diff row first for ->WP")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-promote-wp nil))
    (unless (and m (gbc:gbc-open-p m))
      (%sd-set-status node "No open GBC machine for ->WP")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-promote-wp nil))
    (let* ((addr (getf entry :address))
           (target (or (state-diff-view-app node) m))
           (prom-fn (find-symbol "CHROMA-PROMOTE-RAM-TO-WATCHPOINT" :generix.chroma))
           (wp (if (and prom-fn (fboundp prom-fn))
                   (funcall prom-fn target addr)
                   (gbc:gbc-add-watchpoint m addr :length 1 :flags '(:write)))))
      (%sd-set-status node (format nil "Added write watchpoint #~D @ $~4,'0X" (gbc:bp-id wp) addr))
      (when (state-diff-view-on-promote node)
        (funcall (state-diff-view-on-promote node) node :watchpoint wp))
      (generix.ui:ui-invalidate node)
      wp)))

(defun %state-diff-promote-spr (node)
  "1-click ->SPR promotion for the currently selected VRAM tile or OAM sprite diff row."
  (unless (member (state-diff-view-filter node) '(:vram :oam))
    (%sd-set-status node "Select a VRAM tile or OAM sprite row first for ->SPR")
    (generix.ui:ui-invalidate node)
    (return-from %state-diff-promote-spr nil))
  (let ((raw (%sd-active-raw-vec node)))
    (when (zerop (length raw))
      (%sd-set-status node "No VRAM/OAM diff row available for ->SPR")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-promote-spr nil)))
  (let ((cur (state-diff-view-selected-object node)))
    (unless (or (and (eq (state-diff-view-filter node) :vram) (typep cur 'gbc:gbc-vram-tile))
                (and (eq (state-diff-view-filter node) :oam)  (typep cur 'gbc:gbc-oam-sprite)))
      (%sd-sync-selection-object node)))
  (let ((obj (state-diff-view-selected-object node))
        (app (state-diff-view-app node)))
    (unless (and obj (or (typep obj 'gbc:gbc-vram-tile) (typep obj 'gbc:gbc-oam-sprite)))
      (%sd-set-status node "Select a VRAM tile or OAM sprite row first for ->SPR")
      (generix.ui:ui-invalidate node)
      (return-from %state-diff-promote-spr nil))
    (when (and app (typep app 'gbc:gbc-studio-app) (fboundp 'gbc:gbc-studio-open-sprite-in-spr))
      (ignore-errors (gbc:gbc-studio-open-sprite-in-spr app obj)))
    (%sd-set-status node
                    (if (typep obj 'gbc:gbc-oam-sprite)
                        (format nil "Promoted OAM #~D (tile $~2,'0X) -> MAKE -> SPR"
                                (gbc:sprite-index obj) (gbc:sprite-tile obj))
                        (format nil "Promoted VRAM B~D tile $~3,'0X -> MAKE -> SPR"
                                (gbc:tile-bank obj) (gbc:tile-index obj))))
    (when (state-diff-view-on-promote node)
      (funcall (state-diff-view-on-promote node) node :spr obj))
    (generix.ui:ui-invalidate node)
    obj))

(defmethod generix.ui:ui-render ((node ui-chroma-state-diff-view) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (cr-base (generix.theme:bevel-ramp-base cr))
         (cr-hi (generix.theme:bevel-ramp-hi cr))
         (cr-lo (generix.theme:bevel-ramp-lo cr))
         (cr-fg (generix.theme:bevel-ramp-fg cr))
         (ar-base (generix.theme:bevel-ramp-base ar))
         (ar-fg (generix.theme:bevel-ramp-fg ar))
         (flt (state-diff-view-filter node))
         (flt-idx (%sd-filter-index flt))
         (sel-row (state-diff-view-selected-row node))
         (scroll (state-diff-view-scroll-offset node))
         (filter-lbls (%sd-cached-filter-lbls node))
         (rows (case flt
                 (:wram (%sd-cached-wram-rows node))
                 (:vram (%sd-cached-vram-rows node))
                 (:oam  (%sd-cached-oam-rows node))
                 (otherwise (%sd-cached-wram-rows node))))
         (wram-cols (%sd-cached-wram-cols node)))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     cr-hi cr-lo :bevel 2 :sunken-p t)
    ;; 1. Top Toolbar: Action buttons (SNAP A / DIFF NOW / CLEAR)
    (dotimes (i 3)
      (multiple-value-bind (bx by bw bh) (%sd-action-rect node i)
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx bx) (+ dy by) bw bh cr-base cr-hi cr-lo :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (svref *%sd-action-labels* i)
         (+ dx bx 6) (+ dy by 4) cr-fg :font :ui-small)))
    ;; 1b. Filter Pills (WRAM / VRAM / OAM)
    (dotimes (i 3)
      (multiple-value-bind (px py pw ph) (%sd-filter-rect node i)
        (let* ((active-p (= i flt-idx))
               (bg (if active-p ar-base cr-base))
               (pfg (if active-p ar-fg cr-fg)))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph bg cr-hi cr-lo :bevel 1)
          (generix.canvas:canvas-draw-text
           canvas (aref filter-lbls i)
           (+ dx px 8) (+ dy py 4) pfg :font :mono-small))))
    ;; 2. Summary Banner + 1-Click Promotion Buttons (->DATA / ->WP / ->SPR)
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 8) (+ dy 30) (max 40 (- w 16)) 20 +sd-color-banner+)
    (generix.canvas:canvas-draw-text
     canvas (%sd-cached-summary-str node)
     (+ dx 12) (+ dy 34) (generix.theme:theme-syn-num theme) :font :mono-small)
    (dotimes (i 3)
      (multiple-value-bind (bx by bw bh) (%sd-promo-rect node i)
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx bx) (+ dy by) bw bh cr-base cr-hi cr-lo :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (svref *%sd-promo-labels* i)
         (+ dx bx 6) (+ dy by 4) cr-fg :font :mono-small)))
    ;; 3. Baseline Snapshot Info Strip
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 8) (+ dy 54) (max 40 (- w 16)) 18 +sd-color-row-alt+)
    (generix.canvas:canvas-draw-text
     canvas (%sd-cached-snap-str node)
     (+ dx 12) (+ dy 57) fg :font :mono-small)
    ;; 4. Scrollable Diff Table
    (multiple-value-bind (tx ty tw th row-y0 row-h vis) (%sd-table-bounds node)
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx tx) (+ dy ty) tw th +sd-color-row-bg+ cr-hi cr-lo
       :bevel 1 :sunken-p t)
      ;; Column header
      (generix.canvas:canvas-draw-text
       canvas (svref *%sd-col-headers* flt-idx)
       (+ dx tx 6) (+ dy ty 4) (generix.theme:theme-syn-kw theme) :font :mono-bold)
      (generix.canvas:canvas-fill-rect
       canvas (+ dx tx 2) (+ dy row-y0 -2) (max 1 (- tw 4)) 1 cr-lo)
      ;; Rows
      (let ((nrows (length rows)))
        (if (zerop nrows)
            (generix.canvas:canvas-draw-text
             canvas (svref *%sd-empty-msgs* flt-idx)
             (+ dx tx 8) (+ dy row-y0 4) fg :font :mono-small)
            (let ((limit (min vis (max 0 (- nrows scroll)))))
              (dotimes (v limit)
                (let* ((ridx (+ scroll v))
                       (ry (+ dy row-y0 (* v row-h)))
                       (row-bg (cond
                                 ((= ridx sel-row) +sd-color-row-sel+)
                                 ((oddp v) +sd-color-row-alt+)
                                 (t +sd-color-row-bg+)))
                       (row-fg (case flt
                                 (:wram (if (< ridx (length wram-cols))
                                            (aref wram-cols ridx)
                                            fg))
                                 (:vram +sd-color-vram+)
                                 (:oam  +sd-color-oam+)
                                 (otherwise fg))))
                  (generix.canvas:canvas-fill-rect
                   canvas (+ dx tx 2) ry (max 1 (- tw 4)) row-h row-bg)
                  (generix.canvas:canvas-draw-text
                   canvas (aref rows ridx)
                   (+ dx tx 6) (+ ry 2) row-fg :font :mono-small)))))))
    ;; 5. Footer Status Line
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 4) (+ dy h -20) (max 1 (- w 8)) 1 cr-lo)
    (generix.canvas:canvas-draw-text
     canvas (state-diff-view-status-text node)
     (+ dx 8) (+ dy h -16) fg :font :mono-small)))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-state-diff-view) (button (eql 272)))
  (values :select "SNAP A / DIFF NOW / CLEAR, filter WRAM/VRAM/OAM, click row, or promote ->DATA/->WP/->SPR"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-state-diff-view) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; 1. Action buttons: SNAP A, DIFF NOW, CLEAR
      (dotimes (i 3)
        (multiple-value-bind (bx by bw bh) (%sd-action-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (ecase i
              (0 (%state-diff-snap-a node))
              (1 (%state-diff-run node))
              (2 (%state-diff-clear node)))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 2. Filter pills: WRAM, VRAM, OAM
      (dotimes (i 3)
        (multiple-value-bind (px py pw ph) (%sd-filter-rect node i)
          (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
            (%state-diff-select-filter node (svref *%sd-filter-keys* i))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 3. Promotion buttons: ->DATA, ->WP, ->SPR
      (dotimes (i 3)
        (multiple-value-bind (bx by bw bh) (%sd-promo-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (ecase i
              (0 (%state-diff-promote-data node))
              (1 (%state-diff-promote-wp node))
              (2 (%state-diff-promote-spr node)))
            (return-from generix.ui:ui-handle-pointer t))))
      ;; 4. Diff Table rows
      (multiple-value-bind (tx ty tw th row-y0 row-h vis) (%sd-table-bounds node)
        (declare (ignore ty th))
        (when (and (<= tx lx) (< lx (+ tx tw)) (>= ly row-y0) (plusp vis))
          (let* ((vrow (floor (- ly row-y0) row-h))
                 (ridx (+ (state-diff-view-scroll-offset node) vrow))
                 (nrows (length (%sd-active-raw-vec node))))
            (when (and (< vrow vis) (< ridx nrows))
              (%state-diff-select-row node ridx)
              (return-from generix.ui:ui-handle-pointer t))))))))

;;; ---------------------------------------------------------------------------
;;; 3. MCP Tool #43: `gbc_state_diff` (Snap / Diff / Clear)
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-state-diff-mcp-tool-names*
  '("gbc_state_diff"))

(defvar *%mcp-state-diff-snaps*
  (make-hash-table :test #'eq :weakness :key)
  "Weak per-GBC-MACHINE map of slot-name -> CHROMA-STATE-SNAPSHOT for `gbc_state_diff`.")

(defun %sd-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %sd-jbool (v)
  (if v t :false))

(defun %sd-schema-obj (properties &key required)
  (let ((ht (%sd-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %sd-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (values (if found-p v default) found-p))
      (values default nil)))

(defun %sd-machine-slots (machine)
  (or (gethash machine *%mcp-state-diff-snaps*)
      (setf (gethash machine *%mcp-state-diff-snaps*)
            (make-hash-table :test #'equal))))

(defun %mcp-gbc-state-diff (machine args)
  "MCP handler for `gbc_state_diff` (snap / diff / clear)."
  (unless (and machine (gbc:gbc-open-p machine))
    (error "gbc_state_diff requires an open GBC machine."))
  (let* ((raw-action (%sd-arg args "action" nil))
         (action (if (stringp raw-action) (string-downcase raw-action) ""))
         (raw-slot (%sd-arg args "slot" "default"))
         (slot (if (and (stringp raw-slot) (plusp (length raw-slot))) raw-slot "default"))
         (max-wram (%sd-arg args "max_wram" 32))
         (max-tiles (%sd-arg args "max_tiles" 16))
         (slots (%sd-machine-slots machine)))
    (cond
      ((string= action "snap")
       (let ((snap (chroma-capture-state-snapshot machine :label slot)))
         (setf (gethash slot slots) snap)
         (%sd-jobj "action" "snap"
                   "slot" slot
                   "captured" t
                   "frame_count" (state-snapshot-frame-count snap)
                   "pc" (state-snapshot-pc snap)
                   "pc_hex" (format nil "$~4,'0X" (state-snapshot-pc snap))
                   "vram_size" (state-snapshot-vram-size snap)
                   "oam_count" (state-snapshot-oam-count snap))))
      ((string= action "diff")
       (let ((snap-a (gethash slot slots)))
         (unless snap-a
           (error "No snapshot stored in slot ~S — call gbc_state_diff with action=\"snap\" first." slot))
         (let* ((mw (if (and (integerp max-wram) (>= max-wram 0)) max-wram 32))
                (mt (if (and (integerp max-tiles) (>= max-tiles 0)) max-tiles 16))
                (snap-b (chroma-capture-state-snapshot machine :label "live"))
                (diff (chroma-diff-state-snapshots snap-a snap-b :max-wram mw :max-tiles mt))
                (w-arr (coerce
                        (loop for d in (getf diff :wram-diffs)
                              collect (%sd-jobj "address" (getf d :address)
                                                "addr_hex" (format nil "$~4,'0X" (getf d :address))
                                                "before" (getf d :before)
                                                "after" (getf d :after)
                                                "delta" (getf d :delta)))
                        'vector))
                (v-arr (coerce
                        (loop for d in (getf diff :vram-tile-diffs)
                              collect (%sd-jobj "vram_bank" (getf d :vram-bank)
                                                "tile_index" (getf d :tile-index)
                                                "vram_addr" (getf d :vram-addr)
                                                "vram_addr_hex" (format nil "$~4,'0X" (getf d :vram-addr))
                                                "changed_bytes" (getf d :changed-bytes)))
                        'vector))
                (o-arr (coerce
                        (loop for d in (getf diff :oam-diffs)
                              collect (%sd-jobj "index" (getf d :index)
                                                "x0" (getf d :x0) "y0" (getf d :y0)
                                                "x1" (getf d :x1) "y1" (getf d :y1)
                                                "tile0" (getf d :tile0) "tile1" (getf d :tile1)
                                                "flags0" (getf d :flags0) "flags1" (getf d :flags1)
                                                "changes" (coerce
                                                           (mapcar (lambda (k)
                                                                     (string-downcase (symbol-name k)))
                                                                   (getf d :changes))
                                                           'vector)))
                        'vector)))
           (%sd-jobj "action" "diff"
                     "slot" slot
                     "frame_a" (getf diff :frame-a)
                     "frame_b" (getf diff :frame-b)
                     "summary" (getf diff :summary)
                     "wram_total_count" (getf diff :wram-total-count)
                     "wram_diffs" w-arr
                     "vram_total_count" (getf diff :vram-total-count)
                     "vram_tile_diffs" v-arr
                     "oam_total_count" (getf diff :oam-total-count)
                     "oam_diffs" o-arr))))
      ((string= action "clear")
       (if (or (string= slot "*") (string-equal slot "all"))
           (let ((n (hash-table-count slots)))
             (clrhash slots)
             (%sd-jobj "action" "clear"
                       "slot" slot
                       "cleared" t
                       "removed_count" n))
           (let ((existed (not (null (remhash slot slots)))))
             (%sd-jobj "action" "clear"
                       "slot" slot
                       "cleared" (%sd-jbool existed)))))
      (t
       (error "gbc_state_diff requires 'action' to be \"snap\", \"diff\", or \"clear\".")))))

(defun register-chroma-state-diff-mcp-tools ()
  "Register Wave 8 Track 4 MCP Tool #43 (`gbc_state_diff`)."
  (when (fboundp 'gbc:register-gbc-mcp-tool)
    (gbc:register-gbc-mcp-tool
     "gbc_state_diff"
     "Capture a live WRAM+HRAM+VRAM+OAM snapshot (`snap`), diff current hardware state against a stored snapshot (`diff`), or clear stored snapshots (`clear`)."
     (%sd-schema-obj
      (%sd-jobj "action" (%sd-jobj "type" "string"
                                   "enum" #("snap" "diff" "clear")
                                   "description" "Operation: 'snap' captures baseline, 'diff' compares live state against baseline, 'clear' removes stored slot(s).")
                "slot" (%sd-jobj "type" "string" "default" "default"
                                 "description" "Named snapshot slot (default 'default'; use '*' with clear to remove all slots).")
                "max_wram" (%sd-jobj "type" "integer" "minimum" 0 "maximum" 512 "default" 32
                                     "description" "Maximum WRAM/HRAM byte deltas returned in diff.")
                "max_tiles" (%sd-jobj "type" "integer" "minimum" 0 "maximum" 768 "default" 16
                                      "description" "Maximum VRAM tile deltas returned in diff."))
      :required '("action"))
     #'%mcp-gbc-state-diff))
  *%chroma-state-diff-mcp-tool-names*)

(defun unregister-chroma-state-diff-mcp-tools ()
  "Unregister Wave 8 Track 4 MCP Tool #43 (`gbc_state_diff`)."
  (when (fboundp 'gbc:unregister-gbc-mcp-tool)
    (dolist (name *%chroma-state-diff-mcp-tool-names*)
      (gbc:unregister-gbc-mcp-tool name)))
  t)

(when (fboundp 'gbc:register-gbc-mcp-tool)
  (register-chroma-state-diff-mcp-tools))
