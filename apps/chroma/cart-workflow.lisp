;;;; CHROMA Wave 5 Track 3: Hardware Budget HUD, File-Watcher Auto-Hot-Reload,
;;;; and `.gbc` + Single-File `*.chroma.lisp` Cart Exporters.
;;;;
;;;; Provides:
;;;;   1. `compute-chroma-hardware-budget` — ROM, VRAM (768 tiles across Bank 0 & 1),
;;;;      visible OAM sprites (40 max), exact max sprites overlapping any scanline
;;;;      0..143 (respecting LCDC bit 2 8x8 vs 8x16), and CPU%.
;;;;   2. `ui-chroma-budget-strip` — compact horizontal Motif strip with color-coded
;;;;      ROM / VRAM / OAM+LINE / CPU% bars and revision-cached 0-B idle allocation.
;;;;   3. `gbc-file-watcher` — mtime-driven auto-hot-reloader for `.gb`/`.gbc` ROMs
;;;;      (via `gbc-reload-rom` with optional `:preserve-slot`) and `.lisp` CHROMA
;;;;      sources (via `chroma-workbench-eval-and-patch`), allocating 0 B when
;;;;      disabled or between poll intervals.
;;;;   4. `export-chroma-rom-artifact` (`.gbc` + adjacent `.sym` + CRC32) and
;;;;      `export-chroma-single-file-cart` (self-contained, readable, round-trip
;;;;      re-assemblable `*.chroma.lisp` transparent cart).

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Pure-Lisp IEEE 802.3 CRC32 Helper (Zero External Dependencies)
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-crc32-table*
  (let ((tab (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 tab)
      (let ((c n))
        (dotimes (k 8)
          (declare (ignore k))
          (setf c (if (logbitp 0 c)
                      (logxor #xEDB88320 (ash c -1))
                      (ash c -1))))
        (setf (aref tab n) c)))))

(defun %chroma-crc32 (octets)
  "Compute standard IEEE 802.3 CRC32 over an octet sequence."
  (let ((tab *%chroma-crc32-table*)
        (crc #xFFFFFFFF)
        (len (length octets)))
    (declare (type (simple-array (unsigned-byte 32) (256)) tab)
             (type (unsigned-byte 32) crc))
    (dotimes (i len)
      (let ((b (logand (aref octets i) #xFF)))
        (setf crc (logxor (aref tab (logand #xFF (logxor crc b)))
                          (ash crc -8)))))
    (logxor crc #xFFFFFFFF)))

;;; ---------------------------------------------------------------------------
;;; 2. Hardware Budget Computation (`compute-chroma-hardware-budget`)
;;; ---------------------------------------------------------------------------

(defun %count-nonzero-vram-tiles (vram-octets)
  "Count non-zero 16-byte tiles across VRAM Bank 0 ($0000..$17FF, 384 tiles)
and VRAM Bank 1 ($2000..$37FF, 384 tiles). Maximum 768 tiles."
  (let ((len (length vram-octets))
        (used 0))
    (flet ((scan-bank (bank-base)
             (dotimes (tile-idx 384)
               (let ((off (+ bank-base (* tile-idx 16))))
                 (when (<= (+ off 16) len)
                   (when (loop for j from off below (+ off 16)
                               thereis (/= (aref vram-octets j) 0))
                     (incf used)))))))
      (scan-bank 0)
      (when (>= len #x3800)
        (scan-bank #x2000)))
    used))

(defun %compute-oam-and-scanline-stats (machine lcdc)
  "Return (VALUES oam-visible max-scanline-sprites) over scanlines 0..143,
respecting LCDC bit 2 (0 -> 8x8 sprites, 1 -> 8x16 sprites)."
  (let ((obj-h (if (logbitp 2 lcdc) 16 8))
        (oam (gbc:gbc-oam-entries machine))
        (line-counts (make-array 144 :element-type 'fixnum :initial-element 0))
        (visible 0))
    (dolist (sp oam)
      (let* ((sx (- (gbc:sprite-x sp) 8))
             (sy (- (gbc:sprite-y sp) 16)))
        (when (and (> (+ sx 8) 0) (< sx 160)
                   (> (+ sy obj-h) 0) (< sy 144))
          (incf visible)
          (let ((y0 (max 0 sy))
                (y1 (min 144 (+ sy obj-h))))
            (loop for y from y0 below y1 do
              (incf (aref line-counts y)))))))
    (let ((max-line 0))
      (dotimes (y 144)
        (let ((c (aref line-counts y)))
          (when (> c max-line)
            (setf max-line c))))
      (values visible max-line))))

(defun %compute-rom-budget (machine program)
  "Return (VALUES rom-used rom-cap)."
  (let ((prog (or program *active-chroma-program*)))
    (cond
      ((and prog (program-bank-usage prog))
       (let* ((usage (program-bank-usage prog))
              (used (loop for entry in usage sum (or (getf entry :used) 0)))
              (cap (if (program-rom-octets prog)
                       (length (program-rom-octets prog))
                       (loop for entry in usage sum (or (getf entry :capacity) 16384)))))
         (values used (max 32768 cap))))
      ((and prog (program-rom-octets prog))
       (let* ((rom (program-rom-octets prog))
              (cap (max 32768 (length rom)))
              (used (count-if (lambda (b) (/= b #xFF)) rom)))
         (values used cap)))
      ((and machine (gbc:gbc-open-p machine))
       (let* ((sz (gbc:gbc-region-size machine :rom))
              (cap (max 32768 sz))
              (rom (if (plusp sz) (gbc:gbc-read-region machine :rom 0 sz) #()))
              (used (count-if (lambda (b) (/= b #xFF)) rom)))
         (values used cap)))
      (t
       (values 0 32768)))))

(defun compute-chroma-hardware-budget (machine &key program)
  "Compute a Game Boy Color hardware budget summary plist for MACHINE (and optional PROGRAM):
  (:rom-used N :rom-cap C :rom-pct P
   :vram-used T :vram-cap 768 :vram-pct VP
   :oam-visible V :oam-cap 40
   :max-scanline-sprites MS :scanline-cap 10
   :cpu-pct F)"
  (multiple-value-bind (rom-used rom-cap) (%compute-rom-budget machine program)
    (let ((rom-pct (if (plusp rom-cap)
                       (min 100.0d0 (* 100.0d0 (/ (float rom-used 1.0d0) rom-cap)))
                       0.0d0))
          (vram-used 0)
          (vram-cap 768)
          (oam-visible 0)
          (max-scanline 0)
          (cpu-pct 0.0d0))
      (when (and machine (gbc:gbc-open-p machine))
        (let* ((cpu (gbc:gbc-snapshot-cpu machine))
               (vram-sz (gbc:gbc-region-size machine :vram))
               (vram (if (plusp vram-sz) (gbc:gbc-read-region machine :vram 0 vram-sz) #()))
               (raw-cpu (float (or (gbc:cpu-frame-usage cpu) 0.0d0) 1.0d0)))
          (setf vram-used (%count-nonzero-vram-tiles vram))
          (multiple-value-setq (oam-visible max-scanline)
            (%compute-oam-and-scanline-stats machine (gbc:cpu-lcdc cpu)))
          (setf cpu-pct
                (max 0.0d0
                     (min 100.0d0
                          (if (<= raw-cpu 1.0d0) (* raw-cpu 100.0d0) raw-cpu))))))
      (let ((vram-pct (min 100.0d0 (* 100.0d0 (/ (float vram-used 1.0d0) vram-cap)))))
        (list :rom-used rom-used
              :rom-cap rom-cap
              :rom-pct rom-pct
              :vram-used vram-used
              :vram-cap vram-cap
              :vram-pct vram-pct
              :oam-visible oam-visible
              :oam-cap 40
              :max-scanline-sprites max-scanline
              :scanline-cap 10
              :cpu-pct cpu-pct)))))

;;; ---------------------------------------------------------------------------
;;; 3. Motif Widget: UI-CHROMA-BUDGET-STRIP (Revision-Cached, 0-B Idle)
;;; ---------------------------------------------------------------------------

(defconstant +budget-color-teal+    #x28A898FF)
(defconstant +budget-color-amber+   #xE0A030FF)
(defconstant +budget-color-crimson+ #xD84048FF)
(defconstant +budget-track-bg+      #x1E2630FF)

(defclass ui-chroma-budget-strip (generix.ui:ui-node)
  ((app        :initarg :app     :initform nil :reader %budget-strip-app)
   (machine    :initarg :machine :initform nil :accessor %budget-strip-machine)
   (program    :initarg :program :initform nil :accessor %budget-strip-program)
   (dirty-p    :initform t       :accessor %budget-strip-dirty-p)
   (cached-rev :initform -1      :accessor %budget-strip-cached-rev)
   (pcts       :initform (make-array 4 :element-type 'fixnum :initial-element 0)
               :reader %budget-strip-pcts)
   (labels     :initform (make-array 4 :initial-element "")
               :reader %budget-strip-labels))
  (:default-initargs :focusable-p nil :min-w 240 :min-h 32 :weight 0)
  (:documentation "Compact horizontal Motif Hardware Budget HUD strip (ROM / VRAM / OAM+LINE / CPU%) with 0-B idle allocation."))

(defun %budget-strip-target-machine (node)
  (or (%budget-strip-machine node)
      (let ((app (%budget-strip-app node)))
        (and app (fboundp 'gbc:studio-machine) (gbc:studio-machine app)))
      (%editor-resolve-machine nil)))

(defun %budget-strip-current-rev (node)
  (let ((app (%budget-strip-app node)))
    (if app
        (let* ((pkg (find-package :generix.gbc-studio))
               (sym (and pkg (find-symbol "%STUDIO-STATE-REVISION" pkg))))
          (if (and sym (fboundp sym))
              (the fixnum (funcall sym app))
              0))
        0)))

(defun %budget-strip-rebuild-cache (node)
  (let* ((m (%budget-strip-target-machine node))
         (b (compute-chroma-hardware-budget m :program (%budget-strip-program node)))
         (pcts (%budget-strip-pcts node))
         (labels (%budget-strip-labels node))
         (rom-used (getf b :rom-used))
         (rom-cap (getf b :rom-cap))
         (rom-pct (min 100 (max 0 (round (getf b :rom-pct)))))
         (vram-used (getf b :vram-used))
         (vram-pct (min 100 (max 0 (round (getf b :vram-pct)))))
         (oam-vis (getf b :oam-visible))
         (max-line (getf b :max-scanline-sprites))
         (oam-pct (min 100 (max (round (* 100.0d0 (/ oam-vis 40.0d0)))
                                (round (* 100.0d0 (/ max-line 10.0d0))))))
         (cpu-pct (min 100 (max 0 (round (getf b :cpu-pct))))))
    (setf (aref pcts 0) rom-pct
          (aref pcts 1) vram-pct
          (aref pcts 2) oam-pct
          (aref pcts 3) cpu-pct
          (svref labels 0) (format nil "ROM ~DK/~DK"
                                   (ceiling rom-used 1024)
                                   (max 1 (truncate rom-cap 1024)))
          (svref labels 1) (format nil "VRAM ~D/768" vram-used)
          (svref labels 2) (format nil "OAM ~D/40 L~D/10" oam-vis max-line)
          (svref labels 3) (format nil "CPU ~D%" cpu-pct))))

(defun %budget-strip-ensure-cache (node)
  (let ((rev (%budget-strip-current-rev node)))
    (when (or (%budget-strip-dirty-p node)
              (/= (the fixnum rev) (the fixnum (%budget-strip-cached-rev node))))
      (%budget-strip-rebuild-cache node)
      (setf (%budget-strip-cached-rev node) rev
            (%budget-strip-dirty-p node) nil)))
  nil)

(defun %budget-bar-color (pct)
  (declare (type fixnum pct))
  (cond
    ((>= pct 90) +budget-color-crimson+)
    ((>= pct 70) +budget-color-amber+)
    (t +budget-color-teal+)))

(defmethod generix.ui:ui-measure ((node ui-chroma-budget-strip) w h)
  (declare (ignore w h))
  (values 240 32))

(defmethod generix.ui:ui-render ((node ui-chroma-budget-strip) canvas theme root)
  (%budget-strip-ensure-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (pcts (%budget-strip-pcts node))
         (labels (%budget-strip-labels node))
         (pad 4)
         (gap 6)
         (inner-w (max 64 (- w (* 2 pad) (* 3 gap))))
         (cell-w (max 16 (truncate inner-w 4)))
         (bar-y (+ dy (max 16 (- h 10))))
         (bar-h 6))
    (declare (type fixnum dx dy w h pad gap inner-w cell-w bar-y bar-h))
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 1 :sunken-p t)
    (dotimes (i 4)
      (let* ((cx (+ dx pad (* i (+ cell-w gap))))
             (pct (aref pcts i))
             (fill-w (if (zerop pct)
                         0
                         (max 2 (min cell-w (truncate (* cell-w pct) 100)))))
             (col (%budget-bar-color pct)))
        (declare (type fixnum cx pct fill-w))
        (generix.canvas:canvas-draw-text
         canvas (svref labels i) cx (+ dy 3) fg :font :mono-small)
        (generix.canvas:canvas-fill-rect canvas cx bar-y cell-w bar-h +budget-track-bg+)
        (when (plusp fill-w)
          (generix.canvas:canvas-fill-rect canvas cx bar-y fill-w bar-h col))))))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-budget-strip) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272))
    (setf (%budget-strip-dirty-p node) t)
    (generix.ui:ui-invalidate node)
    t))

;;; ---------------------------------------------------------------------------
;;; 4. File-Watcher Auto-Hot-Reload (`gbc-file-watcher`)
;;; ---------------------------------------------------------------------------

(defstruct (%watch-entry (:conc-name %we-))
  (path nil)
  (namestring "" :type string)
  (kind :rom :type keyword)
  (last-mtime 0 :type integer))

(defclass gbc-file-watcher ()
  ((enabled-p       :initarg :enabled-p       :initform nil :accessor watcher-enabled-p)
   (poll-interval-ms :initarg :poll-interval-ms :initform 350 :reader %watcher-poll-interval-ms)
   (interval-ticks  :initarg :interval-ticks  :initform 0   :accessor %watcher-interval-ticks)
   (last-poll-ticks :initform -1              :accessor %watcher-last-poll-ticks)
   (entries         :initform nil             :accessor %watcher-entries)))

(defmethod print-object ((w gbc-file-watcher) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~:[disabled~;enabled~] (~D paths, ~D ms)"
            (watcher-enabled-p w)
            (length (%watcher-entries w))
            (%watcher-poll-interval-ms w))))

(defun make-gbc-file-watcher (&key (enabled-p nil) (poll-interval-ms 350))
  "Create a GBC-FILE-WATCHER polling watched `.gb`/`.gbc` and `.lisp` paths
at POLL-INTERVAL-MS intervals (0 B allocation when disabled or between polls)."
  (let* ((ms (max 0 (if (integerp poll-interval-ms) poll-interval-ms 350)))
         (ticks (truncate (* ms internal-time-units-per-second) 1000)))
    (make-instance 'gbc-file-watcher
                   :enabled-p (and enabled-p t)
                   :poll-interval-ms ms
                   :interval-ticks ticks)))

(defun %detect-watch-kind (path kind)
  (if (eq kind :auto)
      (let ((ext (pathname-type path)))
        (cond
          ((and ext (or (string-equal ext "lisp")
                        (string-equal ext "lsp")
                        (string-equal ext "chroma")))
           :chroma-lisp)
          ((and ext (or (string-equal ext "gb")
                        (string-equal ext "gbc")))
           :rom)
          (t :rom)))
      (ecase kind
        ((:rom :chroma-lisp) kind))))

(defun watcher-watch-path (watcher path &key (kind :auto))
  "Register PATH on WATCHER with KIND (:AUTO, :ROM, or :CHROMA-LISP).
Captures the current FILE-WRITE-DATE so reloading fires only on subsequent saves."
  (let* ((p (pathname path))
         (ns (namestring p))
         (eff-kind (%detect-watch-kind p kind))
         (mtime (or (ignore-errors (file-write-date p)) 0))
         (existing (find ns (%watcher-entries watcher)
                         :key #'%we-namestring :test #'string=)))
    (if existing
        (setf (%we-path existing) p
              (%we-kind existing) eff-kind
              (%we-last-mtime existing) mtime)
        (let ((ent (make-%watch-entry :path p :namestring ns
                                      :kind eff-kind :last-mtime mtime)))
          (setf (%watcher-entries watcher)
                (append (%watcher-entries watcher) (list ent)))))
    (setf (%watcher-last-poll-ticks watcher) -1)
    (list :path ns :kind eff-kind :mtime mtime)))

(defun watcher-unwatch-all (watcher)
  "Remove all watched paths from WATCHER."
  (setf (%watcher-entries watcher) nil
        (%watcher-last-poll-ticks watcher) -1)
  watcher)

(defun %read-utf8-file-string (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf in)
              while (plusp n)
              do (write-string buf out :end n))))))

(defun %watcher-reload-entry (entry machine preserve-slot)
  (let ((p (%we-path entry))
        (ns (%we-namestring entry))
        (kind (%we-kind entry)))
    (ecase kind
      (:rom
       (handler-case
           (progn
             (when (and machine preserve-slot)
               (unless (find (string preserve-slot) (gbc:gbc-list-save-slots machine)
                             :key #'gbc:slot-name :test #'string=)
                 (gbc:gbc-save-state machine preserve-slot)))
             (when machine
               (let ((cur (gbc:gbc-rom-path machine)))
                 (if (and cur (string= (namestring (pathname cur)) ns))
                     (gbc:gbc-reload-rom machine :restore-slot preserve-slot)
                     (progn
                       (gbc:gbc-load-rom machine p)
                       (when preserve-slot
                         (gbc:gbc-load-state machine preserve-slot))))))
             (list :reloaded-path ns :kind :rom :ok t))
         (error (c)
           (list :reloaded-path ns :kind :rom :ok nil :error (princ-to-string c)))))
      (:chroma-lisp
       (handler-case
           (let ((res (if (fboundp 'chroma-workbench-eval-and-patch)
                          (funcall 'chroma-workbench-eval-and-patch
                                   (%read-utf8-file-string p)
                                   :machine machine)
                          (progn (load p) (list :mode :load :ok t)))))
             (list :reloaded-path ns
                   :kind :chroma-lisp
                   :ok (and (getf res :ok t) t)
                   :patch res))
         (error (c)
           (list :reloaded-path ns :kind :chroma-lisp :ok nil :error (princ-to-string c))))))))

(defun watcher-poll (watcher machine &key preserve-slot)
  "Poll WATCHER for modified files. Returns NIL immediately with 0 B allocation
when disabled, empty, or before POLL-INTERVAL-MS has elapsed.
When a watched file's FILE-WRITE-DATE advances, reloads `.gb`/`.gbc` (optionally
preserving PRESERVE-SLOT) or hot-patches `.lisp` via CHROMA-WORKBENCH-EVAL-AND-PATCH,
returning `(:reloaded-path P :kind K :ok T ...)`."
  (unless (and watcher (watcher-enabled-p watcher))
    (return-from watcher-poll nil))
  (let ((entries (%watcher-entries watcher)))
    (when (null entries)
      (return-from watcher-poll nil))
    (let ((now (get-internal-real-time))
          (interval (%watcher-interval-ticks watcher))
          (last (%watcher-last-poll-ticks watcher)))
      (declare (type fixnum interval))
      (when (and (plusp interval)
                 (>= last 0)
                 (< (- now last) interval))
        (return-from watcher-poll nil))
      (setf (%watcher-last-poll-ticks watcher) now))
    (dolist (ent entries nil)
      (let ((mtime (ignore-errors (file-write-date (%we-path ent)))))
        (when (and mtime (> mtime (%we-last-mtime ent)))
          (setf (%we-last-mtime ent) mtime)
          (return (%watcher-reload-entry ent machine preserve-slot)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Cart Exporters: `.gbc` Hardware Artifact & Single-File `*.chroma.lisp`
;;; ---------------------------------------------------------------------------

(defun %resolve-program-for-export (program-or-name)
  (let ((prog (cond
                ((typep program-or-name 'chroma-program) program-or-name)
                (t
                 (let ((found (find-chroma-program program-or-name)))
                   (cond
                     ((typep found 'chroma-program) found)
                     ((functionp found) (funcall found))
                     (t (error 'chroma-error
                               :format-control "Unknown CHROMA program for export: ~S"
                               :format-arguments (list program-or-name)))))))))
    (unless (program-rom-octets prog)
      (assemble-program prog))
    prog))

(defun export-chroma-rom-artifact (program output-gbc-path)
  "Assemble PROGRAM and write the primary hardware `.gbc` ROM + adjacent `.sym` file.
Returns `(:gbc-path P :sym-path S :rom-bytes N :crc32 C :banks B)`."
  (let ((prog (%resolve-program-for-export program)))
    (multiple-value-bind (rp sp) (write-rom-files prog output-gbc-path)
      (let* ((rom (program-rom-octets prog))
             (n (length rom))
             (crc (%chroma-crc32 rom))
             (banks (truncate n +rom-bank-size+)))
        (list :gbc-path (namestring rp)
              :sym-path (namestring sp)
              :rom-bytes n
              :crc32 crc
              :banks banks)))))

(defun %sanitize-cart-lisp-ident (raw)
  (let* ((s (string-downcase (normalize-symbol-name (or raw "chroma-cart"))))
         (clean (with-output-to-string (out)
                  (loop for ch across s do
                    (cond
                      ((or (alphanumericp ch) (char= ch #\-) (char= ch #\_))
                       (write-char ch out))
                      ((or (char= ch #\Space) (char= ch #\.))
                       (write-char #\- out)))))))
    (if (or (zerop (length clean)) (digit-char-p (char clean 0)))
        (concatenate 'string "cart-" clean)
        clean)))

(defun %write-asset-manifest-block (out prog)
  "Write human-readable declarative CHROMA asset snippets (palettes, tiles, scenes, SFX/songs)."
  (when (or (program-palettes prog) (program-tiles prog) (program-scenes prog)
            (program-sfx prog) (program-songs prog))
    (format out "~%;;; ---------------------------------------------------------------------------~%")
    (format out ";;; Declarative Asset Reference (copy/paste into Workbench for live hot-patch)~%")
    (format out ";;; ---------------------------------------------------------------------------~%")
    (format out "#|~%")
    ;; Palettes
    (dolist (pal (program-palettes prog))
      (let ((cols (palette-asset-colors-rgb555 pal)))
        (format out "(defpalette '~A ~S ~D '("
                (palette-asset-name pal) (palette-asset-kind pal) (palette-asset-index pal))
        (dotimes (i (length cols))
          (when (plusp i) (write-char #\Space out))
          (format out "#x~4,'0X" (aref cols i)))
        (format out "))~%")))
    ;; Tiles (decoded to visual 8x8 ASCII art via DECODE-TILE-2BPP!)
    (dolist (ta (program-tiles prog))
      (let* ((bytes (tile-asset-bytes ta))
             (cnt (max 1 (truncate (length bytes) 16))))
        (if (= cnt 1)
            (let ((rows (decode-tile-2bpp bytes)))
              (format out "(deftile '~A~%  '(~{~S~^~%    ~}))~%"
                      (tile-asset-name ta) rows))
            (progn
              (format out "(deftileset '~A~%  '(" (tile-asset-name ta))
              (dotimes (ti cnt)
                (let* ((slice (subseq bytes (* ti 16) (* (1+ ti) 16)))
                       (rows (decode-tile-2bpp slice)))
                  (when (plusp ti) (format out "~%    "))
                  (format out "(~{~S~^ ~})" rows)))
              (format out "))~%")))))
    ;; Scenes
    (dolist (sc (program-scenes prog))
      (format out "(defscene ~A (:width ~D :height ~D)~%  ;; ~D actors, ~D triggers, ~D dialogs~%)~%"
              (scene-name sc) (scene-width sc) (scene-height sc)
              (length (scene-actors sc))
              (length (scene-triggers sc))
              (length (scene-dialogs sc))))
    ;; SFX
    (dolist (sfx (program-sfx prog))
      (format out "(def-sfx ~A (:channel ~S) ;; regs: ~S)~%"
              (sfx-asset-name sfx) (sfx-asset-channel sfx) (sfx-asset-regs sfx)))
    ;; Songs
    (dolist (song (program-songs prog))
      (format out ";; Song ~A: ~S by ~S (ticks/row=~D, ~D patterns)~%"
              (song-asset-name song) (song-asset-title song) (song-asset-artist song)
              (song-asset-ticks-per-row song) (length (song-asset-patterns song))))
    (format out "|#~%")))

(defun %write-section-bytes-form (out rom rom-off len)
  "Write LEN bytes from ROM starting at ROM-OFF as compact 16-byte (emit-bytes ...) calls."
  (loop for pos from 0 below len by 16
        for chunk-end = (min len (+ pos 16))
        do (write-string "    (emit-bytes" out)
           (loop for i from pos below chunk-end do
             (format out " #x~2,'0X" (aref rom (+ rom-off i))))
           (format out ")~%")))

(defun export-chroma-single-file-cart (program output-lisp-path)
  "Write a self-contained, human-readable single-file `*.chroma.lisp` transparent cart
containing header metadata, decoded asset snippets (palettes/tiles/scenes/SFX/songs),
and a round-trip re-assemblable `defchroma-program` reproducing the exact `.gbc` ROM.
Returns (VALUES pathname source-string)."
  (let* ((prog (%resolve-program-for-export program))
         (rom (program-rom-octets prog))
         (rom-len (length rom))
         (banks (truncate rom-len +rom-bank-size+))
         (crc (%chroma-crc32 rom))
         (cart-ident (%sanitize-cart-lisp-ident (program-name prog)))
         (user-entry-p (some (lambda (s)
                               (and (eq (section-kind s) :rom0)
                                    (eql (section-resolved-address s) #x0100)))
                             (program-sections prog)))
         (source
           (with-output-to-string (out)
             (format out ";;;; ==========================================================================~%")
             (format out ";;;; CHROMA Single-File Transparent Cart: ~A~%" (program-name prog))
             (format out ";;;; Title: ~A | Mode: ~S | MBC: ~S | RAM: ~D B~%"
                     (program-title prog) (program-cgb-mode prog)
                     (program-mbc prog) (program-ram-size prog))
             (format out ";;;; ROM: ~D bytes (~D banks) | CRC32: #x~8,'0X~%"
                     rom-len banks crc)
             (format out ";;;; Assets: ~D palettes, ~D tilesets, ~D scenes, ~D SFX, ~D songs~%"
                     (length (program-palettes prog))
                     (length (program-tiles prog))
                     (length (program-scenes prog))
                     (length (program-sfx prog))
                     (length (program-songs prog)))
             (format out ";;;; ==========================================================================~%~%")
             (format out "(in-package #:generix.chroma)~%")
             (%write-asset-manifest-block out prog)
             (format out "~%(defchroma-program ~A~%" cart-ident)
             (format out "    (:title ~S :cgb-mode ~S :mbc ~S :ram-size ~D)~%"
                     (program-title prog)
                     (program-cgb-mode prog)
                     (program-mbc prog)
                     (program-ram-size prog))
             ;; Preserve exact entry stub at $0100 if auto-emitted by linker
             (unless user-entry-p
               (format out "~%  (with-section (\"ChromaCartEntryPoint\" :kind :rom0 :bank 0 :fixed-address #x0100)~%")
               (format out "    (emit-bytes #x~2,'0X #x~2,'0X #x~2,'0X #x~2,'0X))~%"
                       (aref rom #x0100) (aref rom #x0101)
                       (aref rom #x0102) (aref rom #x0103)))
             ;; Emit every section at its exact resolved bank & address with labels & exact bytes
             (let ((max-romx-emitted 0))
               (dolist (sec (program-sections prog))
                 (let ((kind (section-kind sec))
                       (bank (section-resolved-bank sec))
                       (addr (section-resolved-address sec))
                       (len (section-byte-length sec)))
                   (format out "~%  (with-section (~S :kind ~S :bank ~D :fixed-address #x~4,'0X)~%"
                           (section-name sec) kind bank addr)
                   (cond
                     ((member kind '(:rom0 :romx))
                      (when (and (eq kind :romx) (> bank max-romx-emitted))
                        (setf max-romx-emitted bank))
                      ;; Emit section labels at their exact intra-section offsets interleaved with bytes
                      (let ((rom-base (if (zerop bank) addr (+ (* bank +rom-bank-size+) (- addr #x4000))))
                            (pc addr)
                            (emitted-up-to 0))
                        (loop for item across (section-items sec) do
                          (etypecase item
                            (chroma-label
                             (let ((off (- pc addr)))
                               (when (> off emitted-up-to)
                                 (%write-section-bytes-form out rom (+ rom-base emitted-up-to)
                                                            (- off emitted-up-to))
                                 (setf emitted-up-to off)))
                             (if (label-local-p item)
                                 (format out "    (emit-local-label ~S)~%" (label-name item))
                                 (format out "    (emit-label ~S)~%" (label-name item))))
                            (chroma-insn  (incf pc (insn-size item)))
                            (chroma-bytes (incf pc (length (bytes-data item))))
                            (chroma-word  (incf pc 2))
                            (chroma-space (incf pc (max 0 (space-count item))))
                            (chroma-align (setf pc (%align-up pc (align-boundary item))))))
                        (when (> len emitted-up-to)
                          (%write-section-bytes-form out rom (+ rom-base emitted-up-to)
                                                     (- len emitted-up-to)))))
                     (t
                      ;; Non-ROM section (WRAM0/WRAMX/HRAM/VRAM/SRAM): emit labels & spaces
                      (let ((pc addr))
                        (loop for item across (section-items sec) do
                          (etypecase item
                            (chroma-label
                             (if (label-local-p item)
                                 (format out "    (emit-local-label ~S)~%" (label-name item))
                                 (format out "    (emit-label ~S)~%" (label-name item))))
                            (chroma-space
                             (let ((cnt (max 0 (space-count item))))
                               (format out "    (emit-space ~D ~D)~%" cnt (space-fill item))
                               (incf pc cnt)))
                            (chroma-bytes
                             (let ((n (length (bytes-data item))))
                               (format out "    (emit-space ~D 0)~%" n)
                               (incf pc n)))
                            (chroma-word
                             (format out "    (emit-space 2 0)~%")
                             (incf pc 2))
                            (chroma-insn
                             (format out "    (emit-space ~D 0)~%" (insn-size item))
                             (incf pc (insn-size item)))
                            (chroma-align
                             (let ((aligned (%align-up pc (align-boundary item))))
                               (when (> aligned pc)
                                 (format out "    (emit-space ~D 0)~%" (- aligned pc)))
                               (setf pc aligned))))))))
                   (format out "  )~%")))
               ;; Preserve exact bank count if ROM has empty trailing banks (> 32 KiB)
               (when (and (> banks 2) (< max-romx-emitted (1- banks)))
                 (let* ((last-b (1- banks))
                        (b-off (* last-b +rom-bank-size+)))
                   (format out "~%  (with-section (\"ChromaCartBankPad\" :kind :romx :bank ~D :fixed-address #x4000)~%"
                           last-b)
                   (format out "    (emit-bytes #x~2,'0X))~%" (aref rom b-off)))))
             (format out ")~%"))))
    (let ((out-path (pathname output-lisp-path)))
      (ensure-directories-exist out-path)
      (with-open-file (stream out-path :direction :output :if-exists :supersede
                                       :external-format :utf-8)
        (write-string source stream))
      (values out-path source))))
