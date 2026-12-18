;;;; Native Generix Motif Visual Editors, Live VRAM Tile/Tilemap Hot-Patching,
;;;; and Workbench Eval-and-Patch Bridge for CHROMA Phase 3 / Wave 4:
;;;;   - CHROMA-HOT-PATCH-TILE            (16-byte 2bpp VRAM bank 0/1 zero-reset patch)
;;;;   - CHROMA-HOT-PATCH-TILEMAP         (20x18 $9800/$9C00 + bank-1 attrs zero-reset patch)
;;;;   - CHROMA-WORKBENCH-EVAL-AND-PATCH  (targeted zero-reset eval bridge for Workbench)
;;;;   - UI-CHROMA-PALETTE-EDITOR         (4 RGB555 swatches + R5/G5/B5 live hot-patch)
;;;;   - UI-CHROMA-TILE-EDITOR            (8x8 2bpp painter + tile-index/vram-bank live hot-patch)
;;;;   - UI-CHROMA-ROOM-EDITOR            (20x18 tilemap & '#' collision live hot-patch)
;;;;   - CHROMA-VISUAL-STUDIO-APP + OPEN-CHROMA-VISUAL-STUDIO (3-tab Motif app, 0 B idle)

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Color, Formatting & Live VRAM Hot-Patch Primitives
;;; ---------------------------------------------------------------------------

(defun %rgb555->rgba32 (rgb555)
  "Convert 15-bit GBC RGB555 into Generix canvas 0xRRGGBBAA."
  (let* ((r5 (ldb (byte 5 0) rgb555))
         (g5 (ldb (byte 5 5) rgb555))
         (b5 (ldb (byte 5 10) rgb555))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (logior (ash r 24) (ash g 16) (ash b 8) #xFF)))

(defun %rgb555-r5 (c) (ldb (byte 5 0) c))
(defun %rgb555-g5 (c) (ldb (byte 5 5) c))
(defun %rgb555-b5 (c) (ldb (byte 5 10) c))

(defun %make-rgb555 (r5 g5 b5)
  (logior (max 0 (min 31 r5))
          (ash (max 0 (min 31 g5)) 5)
          (ash (max 0 (min 31 b5)) 10)))

(defun %tile-id->scene-char (tid)
  (case tid
    (0 #\.)
    (3 #\#)
    (4 #\+)
    (5 #\~)
    (6 #\T)
    (otherwise
     (if (<= 0 tid 9)
         (code-char (+ (char-code #\0) tid))
         #\.))))

(defparameter *%room-tile-rgba*
  #(#x2D3C52FF  ; 0: floor
    #xF0D050FF  ; 1: hero/gold
    #x40D070FF  ; 2: actor/slime
    #xB88858FF  ; 3: solid wall
    #x687C98FF  ; 4: cobblestone path
    #xE078B0FF  ; 5: flower/accent
    #x387848FF  ; 6: tree/pillar
    #x8090A8FF) ; 7: extra
  "Preview RGBA colors for tile indices 0..7 in UI-CHROMA-ROOM-EDITOR.")

(defparameter *%digit-labels-0-3* #("0" "1" "2" "3"))

(defun %editor-resolve-machine (explicit-machine)
  "Resolve EXPLICIT-MACHINE or the live machine attached to GBC:*ACTIVE-GBC-STUDIO*."
  (or explicit-machine
      (and (boundp 'gbc:*active-gbc-studio*)
           gbc:*active-gbc-studio*
           (fboundp 'gbc:studio-machine)
           (gbc:studio-machine gbc:*active-gbc-studio*))))

(defun %notify-studio-after-hot-patch (machine status-msg)
  "Bump revision and sync active CHROMA Studio UI if it owns MACHINE."
  (let ((st (and (boundp 'gbc:*active-gbc-studio*) gbc:*active-gbc-studio*)))
    (when (and st (fboundp 'gbc:studio-machine) (eq machine (gbc:studio-machine st)))
      (%refresh-studio-ui st status-msg))))

(defun %coerce-tile-bytes16 (bytes16)
  "Normalize BYTES16 (16-byte sequence or 8 ASCII row strings) to a 16-byte u8 vector."
  (cond
    ((and (listp bytes16) (= (length bytes16) 8) (every #'stringp bytes16))
     (encode-tile-2bpp bytes16))
    ((and (typep bytes16 '(simple-array (unsigned-byte 8) (*)))
          (= (length bytes16) 16))
     bytes16)
    ((and (or (listp bytes16) (vectorp bytes16))
          (not (stringp bytes16))
          (= (length bytes16) 16))
     (let ((out (make-array 16 :element-type '(unsigned-byte 8))))
       (if (listp bytes16)
           (loop for b in bytes16 for i from 0
                 do (setf (aref out i) (logand b #xFF)))
           (dotimes (i 16)
             (setf (aref out i) (logand (aref bytes16 i) #xFF))))
       out))
    (t
     (error 'chroma-error
            :format-control "CHROMA-HOT-PATCH-TILE expects 16 bytes (or 8 ASCII row strings), got ~S."
            :format-arguments (list bytes16)))))

(defun chroma-hot-patch-tile (machine tile-index bytes16 &key (vram-bank 0))
  "Write 16 bytes of 2bpp tile data directly into MACHINE's VRAM BANK (0 or 1)
at TILE-INDEX (0..383; offset = bank * #x2000 + tile-index * 16) via
GBC:GBC-WRITE-REGION with ZERO emulator reset. Returns the 16 written bytes."
  (unless (and (integerp tile-index) (<= 0 tile-index 383))
    (error 'chroma-error
           :format-control "tile-index must be an integer in 0..383, got ~S."
           :format-arguments (list tile-index)))
  (unless (and (integerp vram-bank) (<= 0 vram-bank 1))
    (error 'chroma-error
           :format-control "vram-bank must be 0 or 1, got ~S."
           :format-arguments (list vram-bank)))
  (let* ((octets (%coerce-tile-bytes16 bytes16))
         (offset (+ (* vram-bank #x2000) (* tile-index 16))))
    (gbc:gbc-write-region machine :vram offset octets)
    (%notify-studio-after-hot-patch
     machine
     (format nil "Hot-patched VRAM tile #$~2,'0X (bank ~D)" tile-index vram-bank))
    octets))

(defun %coerce-tilemap-360 (data label)
  "Normalize a 20x18 tilemap/attribute sequence (360 ints or 18 row strings) to 360 u8 bytes."
  (cond
    ((and (typep data '(simple-array (unsigned-byte 8) (*)))
          (= (length data) 360))
     data)
    ((and (listp data) (= (length data) 18) (every #'stringp data))
     (%parse-scene-tiles data 20 18 nil))
    ((and (or (listp data) (vectorp data))
          (not (stringp data))
          (= (length data) 360))
     (let ((out (make-array 360 :element-type '(unsigned-byte 8))))
       (if (listp data)
           (loop for v in data for i from 0
                 do (setf (aref out i) (logand v #xFF)))
           (dotimes (i 360)
             (setf (aref out i) (logand (aref data i) #xFF))))
       out))
    (t
     (error 'chroma-error
            :format-control "~A expects 360 bytes (20x18) or 18 row strings, got ~S."
            :format-arguments (list label data)))))

(defun chroma-hot-patch-tilemap (machine tiles-20x18 &key (map-base #x9800) (vram-bank 0) attrs-20x18)
  "Write a 20x18 BG tilemap (strided by 32 bytes/row) directly into MACHINE's VRAM
at MAP-BASE (#x9800 or #x9C00) in VRAM-BANK (0 or 1), plus optional ATTRS-20X18
CGB BG attributes into VRAM bank 1 at MAP-BASE, with ZERO emulator reset.
Returns the total number of bytes written (360 or 720)."
  (unless (member map-base '(#x9800 #x9C00))
    (error 'chroma-error
           :format-control "map-base must be #x9800 or #x9C00, got ~S."
           :format-arguments (list map-base)))
  (unless (and (integerp vram-bank) (<= 0 vram-bank 1))
    (error 'chroma-error
           :format-control "vram-bank must be 0 or 1, got ~S."
           :format-arguments (list vram-bank)))
  (let* ((tiles (%coerce-tilemap-360 tiles-20x18 "tiles-20x18"))
         (attrs (when attrs-20x18 (%coerce-tilemap-360 attrs-20x18 "attrs-20x18")))
         (base-off (- map-base #x8000))
         (row-buf (make-array 20 :element-type '(unsigned-byte 8)))
         (written 0))
    ;; Write 18 rows of 20 tile bytes (stride 32 bytes/row in VRAM)
    (dotimes (y 18)
      (replace row-buf tiles :start2 (* y 20) :end2 (+ (* y 20) 20))
      (incf written
            (gbc:gbc-write-region machine :vram
                                  (+ (* vram-bank #x2000) base-off (* y 32))
                                  row-buf)))
    ;; Write optional 18 rows of 20 CGB attribute bytes into VRAM bank 1
    (when attrs
      (dotimes (y 18)
        (replace row-buf attrs :start2 (* y 20) :end2 (+ (* y 20) 20))
        (incf written
              (gbc:gbc-write-region machine :vram
                                    (+ #x2000 base-off (* y 32))
                                    row-buf))))
    (%notify-studio-after-hot-patch
     machine
     (format nil "Hot-patched 20x18 tilemap @$~4,'0X (~D B)" map-base written))
    written))

;;; ---------------------------------------------------------------------------
;;; 2. Workbench Eval-and-Patch Bridge (Zero-Reset Targeted Patching)
;;; ---------------------------------------------------------------------------

(defun %unwrap-quoted (form)
  (if (and (consp form) (eq (car form) 'quote) (consp (cdr form)) (null (cddr form)))
      (second form)
      form))

(defun %resolve-tile-index-by-name (tile-name &optional (program *active-chroma-program*))
  "Resolve TILE-NAME to a 0-based tile index in PROGRAM-TILES if present, else 0."
  (if (and program tile-name)
      (let ((target (normalize-symbol-name tile-name))
            (offset 0))
        (dolist (asset (program-tiles program) 0)
          (when (string-equal (tile-asset-name asset) target)
            (return-from %resolve-tile-index-by-name (logand offset #xFF)))
          (incf offset (max 1 (tile-asset-count asset)))))
      0))

(defun %scene-default-attrs (tiles bg-palette)
  "Build 360-byte CGB BG attribute array matching ChromaLoadScene (walls -> pal 2)."
  (let ((attrs (make-array 360 :element-type '(unsigned-byte 8)
                               :initial-element (logand bg-palette 7))))
    (dotimes (i 360 attrs)
      (let ((tid (aref tiles i)))
        (when (or (= tid 3) (= tid 6))
          (setf (aref attrs i) 2))))))

(defun %workbench-eval-single-form (form machine)
  (cond
    ;; 1. (defpalette name kind index colors ...) -> zero-reset CGB palette hot-patch
    ((%head-named-p form "DEFPALETTE")
     (destructuring-bind (name kind index colors &rest rest) (cdr form)
       (declare (ignore rest))
       (let* ((m (%resolve-target-machine :machine machine :error-p t))
              (clean-name (normalize-symbol-name (%unwrap-quoted name)))
              (resolved-kind (if (or (keywordp kind) (stringp kind)) kind (eval kind)))
              (resolved-index (if (integerp index) index (eval index)))
              (resolved-colors (%eval-color-list-arg colors))
              (bytes (chroma-hot-patch-palette m resolved-kind resolved-index resolved-colors)))
         (list :mode :palette
               :ok t
               :name clean-name
               :kind (%normalize-palette-kind resolved-kind)
               :index resolved-index
               :bytes bytes))))

    ;; 2. (deftile name rows &key bank tile-index vram-bank) -> zero-reset VRAM tile hot-patch
    ((%head-named-p form "DEFTILE")
     (destructuring-bind (name rows &rest keys) (cdr form)
       (let* ((m (%resolve-target-machine :machine machine :error-p t))
              (clean-name (normalize-symbol-name (%unwrap-quoted name)))
              (resolved-rows (%unwrap-quoted rows))
              (bytes16 (%coerce-tile-bytes16
                        (if (and (consp resolved-rows)
                                 (member (car resolved-rows) '(list vector)))
                            (eval resolved-rows)
                            resolved-rows)))
              (explicit-idx (getf keys :tile-index))
              (tile-index (if (integerp explicit-idx)
                              explicit-idx
                              (%resolve-tile-index-by-name clean-name)))
              (vram-bank (or (getf keys :vram-bank) 0)))
         (chroma-hot-patch-tile m tile-index bytes16 :vram-bank vram-bank)
         ;; Keep matching tile asset in *active-chroma-program* in sync if single-tile
         (when *active-chroma-program*
           (dolist (ta (program-tiles *active-chroma-program*))
             (when (and (string-equal (tile-asset-name ta) clean-name)
                        (= (length (tile-asset-bytes ta)) 16))
               (replace (tile-asset-bytes ta) bytes16))))
         (list :mode :tile
               :ok t
               :name clean-name
               :tile-index tile-index
               :vram-bank vram-bank
               :bytes bytes16))))

    ;; 3. (defscene name (...) ...) -> zero-reset 20x18 tilemap + attrs (+ WRAM collision) hot-patch
    ((%head-named-p form "DEFSCENE")
     (let* ((m (%resolve-target-machine :machine machine :error-p t))
            (opts (third form))
            (bg-pal (or (and (listp opts) (getf opts :bg-palette)) 0))
            (map-base (or (and (listp opts) (getf opts :map-base)) #x9800))
            (clean-opts (if (and (listp opts) (getf opts :map-base))
                            (loop for (k v) on opts by #'cddr
                                  unless (eq k :map-base) collect k and collect v)
                            opts))
            (eval-form (if (eq clean-opts opts)
                           form
                           (list* (first form) (second form) clean-opts (cdddr form))))
            (tmp (with-chroma-program (p "WORKBENCH-SCENE-PATCH")
                   (eval eval-form)))
            (scene (first (program-scenes tmp))))
       (unless scene
         (error 'chroma-error
                :format-control "DEFSCENE form produced no CHROMA-SCENE-ASSET: ~S"
                :format-arguments (list form)))
       (let* ((attrs (%scene-default-attrs (scene-tiles scene) bg-pal))
              (written (chroma-hot-patch-tilemap m (scene-tiles scene)
                                                 :map-base map-base
                                                 :vram-bank 0
                                                 :attrs-20x18 attrs)))
         ;; Live-patch active collision cache in WRAM0 if running a Layer 3 scene program
         (when *active-chroma-program*
           (let ((coll-sym (%lookup-symbol "wSceneCollBuf"
                                           (program-symbols *active-chroma-program*) nil)))
             (when coll-sym
               (let ((base (csym-address coll-sym))
                     (coll (scene-collision scene)))
                 (dotimes (i (min 360 (length coll)))
                   (gbc:gbc-write-u8 m (+ base i) (aref coll i))))))
           (let ((existing (find-scene-asset (scene-name scene) *active-chroma-program*)))
             (when existing
               (setf (scene-tiles existing) (copy-seq (scene-tiles scene))
                     (scene-collision existing) (copy-seq (scene-collision scene))))))
         (list :mode :tilemap
               :ok t
               :name (scene-name scene)
               :map-base map-base
               :bytes-written written))))

    ;; 4. (defproc / defdata ...) -> try zero-reset ROM hot-patch, else fallback to full reload
    ((or (%head-named-p form "DEFPROC") (%head-named-p form "DEFDATA"))
     (let* ((m (%resolve-target-machine :machine machine :error-p t))
            (prog *active-chroma-program*)
            (res (chroma-eval-form form :machine m :program prog)))
       (cond
         ((eq (getf res :action) :section-patched)
          (list :mode :section
                :ok t
                :section (getf res :section)
                :rom-offset (getf res :rom-offset)
                :bank (getf res :bank)
                :address (getf res :address)
                :byte-length (getf res :byte-length)))
         ((and prog (find-chroma-program (program-name prog)))
          (let ((reloaded (chroma-compile-and-load (program-name prog) :machine m)))
            (list :mode :full
                  :ok t
                  :reloaded t
                  :section (getf res :section)
                  :name (program-name reloaded)
                  :rom-bytes (length (program-rom-octets reloaded)))))
         (t
          (list :mode :full
                :ok nil
                :reload-required t
                :section (getf res :section)
                :message (or (getf res :message)
                             "Replacement section exceeds slot capacity; full reload required."))))))

    ;; 5. (defchroma-program ...) -> compile and load full ROM
    ((%head-named-p form "DEFCHROMA-PROGRAM")
     (let* ((m (%resolve-target-machine :machine machine :error-p t))
            (res (chroma-eval-form form :machine m)))
       (list :mode :full
             :ok t
             :name (getf res :name)
             :title (getf res :title)
             :rom-bytes (getf res :rom-bytes)
             :compile-time-ms (getf res :compile-time-ms))))

    ;; 6. General CHROMA expression
    (t
     (let ((res (chroma-eval-form form :machine machine :program *active-chroma-program*)))
       (list :mode :eval
             :ok t
             :value (getf res :value))))))

(defun chroma-workbench-eval-and-patch (source-string &key machine)
  "Read and evaluate a CHROMA form (or multi-form source string) in package
#:GENERIX.CHROMA and apply the most targeted zero-reset live patch possible onto
MACHINE (or GBC:*ACTIVE-GBC-STUDIO*'s machine):
  - DEFPALETTE        -> CHROMA-HOT-PATCH-PALETTE   (:mode :palette)
  - DEFTILE           -> CHROMA-HOT-PATCH-TILE      (:mode :tile)
  - DEFSCENE          -> CHROMA-HOT-PATCH-TILEMAP   (:mode :tilemap)
  - DEFPROC / DEFDATA -> CHROMA-HOT-PATCH-SECTION   (:mode :section, fallback :full)
  - DEFCHROMA-PROGRAM -> CHROMA-COMPILE-AND-LOAD    (:mode :full)
Returns a plist (:MODE ... :OK T ...)."
  (let* ((m (%editor-resolve-machine machine))
         (*package* (find-package :generix.chroma))
         (*%chroma-eval-machine* m))
    (cond
      ((stringp source-string)
       (let ((forms (%read-chroma-forms-safe source-string)))
         (unless forms
           (error 'chroma-error :format-control "No CHROMA forms found in SOURCE-STRING."))
         (let ((last-res nil))
           (dolist (f forms last-res)
             (setf last-res (%workbench-eval-single-form f m))))))
      (t
       (%workbench-eval-single-form source-string m)))))

;;; ---------------------------------------------------------------------------
;;; 3. Widget 1: UI-CHROMA-PALETTE-EDITOR
;;; ---------------------------------------------------------------------------

(defclass ui-chroma-palette-editor (generix.ui:ui-node)
  ((palette-name    :initarg :palette-name    :initform "EditPalette"
                    :accessor palette-editor-name)
   (palette-kind    :initarg :palette-kind    :initform :bg
                    :accessor palette-editor-kind)
   (palette-index   :initarg :palette-index   :initform 0
                    :accessor palette-editor-index)
   (colors          :initarg :colors
                    :initform (make-array 4 :element-type '(unsigned-byte 16)
                                            :initial-contents '(#x7FFF #x5AD6 #x294A #x0842))
                    :accessor palette-editor-colors)
   (selected-swatch :initarg :selected-swatch :initform 0
                    :accessor palette-editor-selected-swatch)
   (live-patch-p    :initarg :live-patch-p    :initform t
                    :accessor palette-editor-live-patch-p)
   (live-machine    :initarg :machine         :initform nil
                    :accessor palette-editor-machine)
   (on-change       :initarg :on-change       :initform nil
                    :accessor palette-editor-on-change))
  (:default-initargs :focusable-p t :min-w 340 :min-h 190 :weight 1)
  (:documentation "Interactive Motif CGB 4-color RGB555 palette editor with live hot-patch."))

(defun %palette-editor-target-machine (ed)
  (%editor-resolve-machine (palette-editor-machine ed)))

(defun %palette-editor-apply-live (ed)
  "Push current 4 RGB555 colors live into the attached or active CHROMA Studio machine."
  (when (palette-editor-live-patch-p ed)
    (let ((m (%palette-editor-target-machine ed)))
      (when (and m (gbc:gbc-open-p m))
        (ignore-errors
          (chroma-hot-patch-palette m
                                    (palette-editor-kind ed)
                                    (palette-editor-index ed)
                                    (palette-editor-colors ed))))))
  (when (palette-editor-on-change ed)
    (funcall (palette-editor-on-change ed) ed))
  (generix.ui:ui-invalidate ed)
  ed)

(defun %palette-editor-set-rgb555 (ed swatch-idx r5 g5 b5)
  (let ((idx (max 0 (min 3 swatch-idx))))
    (setf (aref (palette-editor-colors ed) idx) (%make-rgb555 r5 g5 b5)
          (palette-editor-selected-swatch ed) idx)
    (%palette-editor-apply-live ed)))

(defun %palette-editor-adjust-channel (ed channel delta)
  (let* ((idx (palette-editor-selected-swatch ed))
         (cur (aref (palette-editor-colors ed) idx))
         (r5 (%rgb555-r5 cur))
         (g5 (%rgb555-g5 cur))
         (b5 (%rgb555-b5 cur)))
    (ecase channel
      (:r (incf r5 delta))
      (:g (incf g5 delta))
      (:b (incf b5 delta)))
    (%palette-editor-set-rgb555 ed idx r5 g5 b5)))

(defun %palette-swatch-rect (node idx)
  (let* ((pad 10)
         (gap 8)
         (avail (max 160 (- (generix.ui:ui-w node) (* 2 pad) (* 3 gap))))
         (sw (max 36 (floor avail 4)))
         (sh 44))
    (values (+ pad (* idx (+ sw gap))) 28 sw sh)))

(defun %palette-bar-rect (node ch-idx)
  (let* ((pad 10)
         (lbl-w 56)
         (bar-w (max 96 (- (generix.ui:ui-w node) (* 2 pad) lbl-w 44))))
    (values (+ pad lbl-w) (+ 88 (* ch-idx 28)) bar-w 18)))

(defmethod generix.ui:ui-render ((node ui-chroma-palette-editor) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (sel (palette-editor-selected-swatch node))
         (cols (palette-editor-colors node))
         (cur (aref cols sel))
         (r5 (%rgb555-r5 cur))
         (g5 (%rgb555-g5 cur))
         (b5 (%rgb555-b5 cur)))
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    (generix.canvas:canvas-draw-text
     canvas
     (format nil "~A  (~A #~D)  C~D: ~A ($~4,'0X)"
             (palette-editor-name node)
             (string-upcase (symbol-name (palette-editor-kind node)))
             (palette-editor-index node)
             sel (%rgb555->hex cur) cur)
     (+ dx 10) (+ dy 8) (generix.theme:theme-syn-def theme) :font :mono-small)
    ;; 4 color swatches
    (dotimes (i 4)
      (multiple-value-bind (sx sy sw sh) (%palette-swatch-rect node i)
        (let ((px (+ dx sx))
              (py (+ dy sy))
              (c (aref cols i)))
          (generix.canvas:canvas-fill-bevel-rect
           canvas px py sw sh (%rgb555->rgba32 c)
           (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
           :bevel 2)
          (when (= i sel)
            (generix.canvas:canvas-stroke-rect
             canvas (- px 2) (- py 2) (+ sw 4) (+ sh 4) 2
             (generix.theme:theme-warn-fg theme)))
          (generix.canvas:canvas-draw-text
           canvas (aref *%digit-labels-0-3* i) (+ px 4) (+ py 4)
           (if (> (+ (%rgb555-r5 c) (%rgb555-g5 c) (%rgb555-b5 c)) 45)
               #x101018FF #xF8F8FFFF)
           :font :mono-bold))))
    ;; R5 / G5 / B5 horizontal channel sliders
    (let ((vals (vector r5 g5 b5))
          (lbls #("R5:" "G5:" "B5:"))
          (bar-cols #(#xE84040FF #x40D858FF #x4888F8FF)))
      (dotimes (ch 3)
        (multiple-value-bind (bx by bw bh) (%palette-bar-rect node ch)
          (let* ((px (+ dx bx))
                 (py (+ dy by))
                 (v (svref vals ch))
                 (fill-w (floor (* bw v) 31)))
            (generix.canvas:canvas-draw-text
             canvas (svref lbls ch) (+ dx 10) (+ py 2)
             (generix.theme:theme-well-fg theme) :font :mono-small)
            (generix.canvas:canvas-fill-bevel-rect
             canvas px py bw bh #x18202CFF
             (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
             :bevel 1 :sunken-p t)
            (when (plusp fill-w)
              (generix.canvas:canvas-fill-rect
               canvas (+ px 1) (+ py 1) (max 1 (- fill-w 2)) (max 1 (- bh 2))
               (svref bar-cols ch)))
            (generix.canvas:canvas-draw-text
             canvas (format nil "~2D" v) (+ px bw 8) (+ py 2)
             (generix.theme:theme-syn-num theme) :font :mono-small)))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-palette-editor) (button (eql 272)))
  (values :edit "Click swatch to select or R5/G5/B5 bar to live-patch CGB palette"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-palette-editor) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; Check 4 swatches
      (dotimes (i 4)
        (multiple-value-bind (sx sy sw sh) (%palette-swatch-rect node i)
          (when (and (<= sx lx) (< lx (+ sx sw)) (<= sy ly) (< ly (+ sy sh)))
            (setf (palette-editor-selected-swatch node) i)
            (generix.ui:ui-invalidate node)
            (return-from generix.ui:ui-handle-pointer t))))
      ;; Check R5/G5/B5 bars
      (dotimes (ch 3)
        (multiple-value-bind (bx by bw bh) (%palette-bar-rect node ch)
          (when (and (<= bx lx) (<= lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (let* ((val (max 0 (min 31 (round (* (- lx bx) 31) (max 1 bw)))))
                   (sel (palette-editor-selected-swatch node))
                   (cur (aref (palette-editor-colors node) sel))
                   (r5 (if (= ch 0) val (%rgb555-r5 cur)))
                   (g5 (if (= ch 1) val (%rgb555-g5 cur)))
                   (b5 (if (= ch 2) val (%rgb555-b5 cur))))
              (%palette-editor-set-rgb555 node sel r5 g5 b5)
              (return-from generix.ui:ui-handle-pointer t))))))))

(defun export-palette-lisp (source)
  "Export a UI-CHROMA-PALETTE-EDITOR or CHROMA-PALETTE-ASSET as copy-pasteable
CHROMA source using (DEFPALETTE ...)."
  (multiple-value-bind (name kind index rgb-vec)
      (etypecase source
        (ui-chroma-palette-editor
         (values (palette-editor-name source)
                 (palette-editor-kind source)
                 (palette-editor-index source)
                 (palette-editor-colors source)))
        (chroma-palette-asset
         (values (palette-asset-name source)
                 (palette-asset-kind source)
                 (palette-asset-index source)
                 (coerce (palette-asset-colors-rgb555 source) 'vector))))
    (let ((hexes (loop for i from 0 below (length rgb-vec)
                       collect (%rgb555->hex (aref rgb-vec i)))))
      (format nil "(defpalette '~A ~S ~D~%  '(~{~S~^ ~})~%  :bank :rom0)"
              (normalize-symbol-name name) kind index hexes))))

;;; ---------------------------------------------------------------------------
;;; 4. Widget 2: UI-CHROMA-TILE-EDITOR (With Live VRAM Hot-Patch)
;;; ---------------------------------------------------------------------------

(defclass ui-chroma-tile-editor (generix.ui:ui-node)
  ((tile-name       :initarg :tile-name    :initform "EditTile"
                    :accessor tile-editor-name)
   (pixels          :initarg :pixels
                    :initform (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
                    :accessor tile-editor-pixels)
   (active-color    :initarg :active-color :initform 3
                    :accessor tile-editor-active-color)
   (preview-palette :initarg :palette
                    :initform (make-array 4 :element-type '(unsigned-byte 16)
                                            :initial-contents '(#x7FFF #x5AD6 #x294A #x0842))
                    :accessor tile-editor-palette)
   (live-patch-p    :initarg :live-patch-p :initform t
                    :accessor tile-editor-live-patch-p)
   (tile-index      :initarg :tile-index   :initform 0
                    :accessor tile-editor-tile-index)
   (vram-bank       :initarg :vram-bank    :initform 0
                    :accessor tile-editor-vram-bank)
   (live-machine    :initarg :machine      :initform nil
                    :accessor tile-editor-machine)
   (on-change       :initarg :on-change    :initform nil
                    :accessor tile-editor-on-change))
  (:default-initargs :focusable-p t :min-w 320 :min-h 220 :weight 1)
  (:documentation "Interactive Motif 8x8 2bpp Game Boy tile painter with live VRAM hot-patch."))

(defun %tile-editor-rows (ed)
  (let ((pxs (tile-editor-pixels ed)))
    (loop for y from 0 below 8
          collect (let ((row (make-string 8)))
                    (dotimes (x 8 row)
                      (setf (char row x) (char ".123" (logand (aref pxs (+ (* y 8) x)) 3))))))))

(defun %tile-editor-encode-2bpp (ed)
  "Encode ED's 8x8 pixel buffer into 16 bytes of Game Boy 2bpp planar tile data."
  (let ((pxs (tile-editor-pixels ed))
        (out (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y 8 out)
      (let ((lo 0) (hi 0))
        (dotimes (x 8)
          (let ((c (logand (aref pxs (+ (* y 8) x)) 3))
                (bit-pos (- 7 x)))
            (when (logbitp 0 c) (setf lo (logior lo (ash 1 bit-pos))))
            (when (logbitp 1 c) (setf hi (logior hi (ash 1 bit-pos))))))
        (setf (aref out (* y 2)) lo
              (aref out (1+ (* y 2))) hi)))))

(defun %tile-editor-apply-live (ed)
  "Push ED's 8x8 2bpp tile directly into live VRAM bank 0/1 when LIVE-PATCH-P is true."
  (when (tile-editor-live-patch-p ed)
    (let ((m (%editor-resolve-machine (tile-editor-machine ed))))
      (when (and m (gbc:gbc-open-p m))
        (ignore-errors
          (chroma-hot-patch-tile m
                                 (max 0 (min 255 (tile-editor-tile-index ed)))
                                 (%tile-editor-encode-2bpp ed)
                                 :vram-bank (max 0 (min 1 (tile-editor-vram-bank ed))))))))
  ed)

(defun %tile-editor-set-pixel (ed px py color-idx)
  (when (and (<= 0 px 7) (<= 0 py 7))
    (setf (aref (tile-editor-pixels ed) (+ (* py 8) px)) (logand color-idx 3))
    (%tile-editor-apply-live ed)
    (when (tile-editor-on-change ed)
      (funcall (tile-editor-on-change ed) ed))
    (generix.ui:ui-invalidate ed))
  ed)

(defun %tile-editor-get-pixel (ed px py)
  (aref (tile-editor-pixels ed) (+ (* py 8) px)))

(defun %tile-grid-metrics (node)
  (let* ((cell (max 14 (min 24 (floor (- (min (generix.ui:ui-w node) (generix.ui:ui-h node)) 44) 8)))))
    (values 12 28 cell)))

(defun %tile-selector-rect (node idx)
  (multiple-value-bind (gx gy cell) (%tile-grid-metrics node)
    (let ((sx (+ gx (* 8 cell) 18))
          (sy (+ gy (* idx 30))))
      (values sx sy 68 24))))

(defmethod generix.ui:ui-render ((node ui-chroma-tile-editor) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (pxs (tile-editor-pixels node))
         (pal (tile-editor-palette node))
         (acol (tile-editor-active-color node)))
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    (generix.canvas:canvas-draw-text
     canvas
     (format nil "Tile: ~A [#$~2,'0X B~D ~:[OFF~;LIVE~]]  Brush: ~D (~C)"
             (tile-editor-name node)
             (tile-editor-tile-index node)
             (tile-editor-vram-bank node)
             (tile-editor-live-patch-p node)
             acol (char ".123" acol))
     (+ dx 12) (+ dy 8) (generix.theme:theme-syn-def theme) :font :mono-small)
    (multiple-value-bind (gx gy cell) (%tile-grid-metrics node)
      ;; 8x8 pixel canvas
      (dotimes (py 8)
        (dotimes (px 8)
          (let* ((ci (logand (aref pxs (+ (* py 8) px)) 3))
                 (rgba (%rgb555->rgba32 (aref pal ci)))
                 (rx (+ dx gx (* px cell)))
                 (ry (+ dy gy (* py cell))))
            (generix.canvas:canvas-fill-rect canvas rx ry cell cell rgba)
            (generix.canvas:canvas-stroke-rect canvas rx ry cell cell 1 #x384250FF))))
      ;; 4 color index selector swatches
      (dotimes (c 4)
        (multiple-value-bind (sx sy sw sh) (%tile-selector-rect node c)
          (let ((px (+ dx sx))
                (py (+ dy sy)))
            (generix.canvas:canvas-fill-bevel-rect
             canvas px py sw sh (%rgb555->rgba32 (aref pal c))
             (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
             :bevel 1)
            (when (= c acol)
              (generix.canvas:canvas-stroke-rect
               canvas (- px 2) (- py 2) (+ sw 4) (+ sh 4) 2
               (generix.theme:theme-warn-fg theme)))
            (generix.canvas:canvas-draw-text
             canvas (format nil "C~D (~C)" c (char ".123" c))
             (+ px 8) (+ py 5)
             (if (> c 1) #xF8F8FFFF #x101018FF) :font :mono-small))))
      ;; Live 4x preview (32x32) below selectors
      (let ((pvx (+ dx gx (* 8 cell) 18))
            (pvy (+ dy gy 128)))
        (generix.canvas:canvas-stroke-rect
         canvas (- pvx 1) (- pvy 1) 34 34 1 (generix.theme:bevel-ramp-hi cr))
        (dotimes (py 8)
          (dotimes (px 8)
            (let* ((ci (logand (aref pxs (+ (* py 8) px)) 3))
                   (rgba (%rgb555->rgba32 (aref pal ci))))
              (generix.canvas:canvas-fill-rect
               canvas (+ pvx (* px 4)) (+ pvy (* py 4)) 4 4 rgba))))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-tile-editor) (button (eql 272)))
  (values :edit "Click 8x8 pixel to paint (live-patching VRAM) or select color index 0..3"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-tile-editor) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (or (= button 272) (= button 273)))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; Color index selector 0..3
      (when (= button 272)
        (dotimes (c 4)
          (multiple-value-bind (sx sy sw sh) (%tile-selector-rect node c)
            (when (and (<= sx lx) (< lx (+ sx sw)) (<= sy ly) (< ly (+ sy sh)))
              (setf (tile-editor-active-color node) c)
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; 8x8 pixel grid
      (multiple-value-bind (gx gy cell) (%tile-grid-metrics node)
        (let ((px (floor (- lx gx) cell))
              (py (floor (- ly gy) cell)))
          (when (and (<= 0 px 7) (<= 0 py 7))
            (%tile-editor-set-pixel node px py (if (= button 273) 0 (tile-editor-active-color node)))
            (return-from generix.ui:ui-handle-pointer t)))))))

(defun export-tile-lisp (source)
  "Export a UI-CHROMA-TILE-EDITOR or CHROMA-TILE-ASSET as copy-pasteable
CHROMA source using (DEFTILE ...) and ASCII art."
  (multiple-value-bind (name rows)
      (etypecase source
        (ui-chroma-tile-editor
         (values (tile-editor-name source) (%tile-editor-rows source)))
        (chroma-tile-asset
         (values (tile-asset-name source)
                 (decode-tile-2bpp (subseq (tile-asset-bytes source) 0 (min 16 (length (tile-asset-bytes source))))))))
    (with-output-to-string (out)
      (format out "(deftile '~A~%  '(" (normalize-symbol-name name))
      (loop for row in rows for i from 0
            do (when (plusp i) (format out "~%    "))
               (format out "~S" row))
      (format out ")~%  :bank :rom0)"))))

;;; ---------------------------------------------------------------------------
;;; 5. Widget 3: UI-CHROMA-ROOM-EDITOR (With Live Tilemap Hot-Patch)
;;; ---------------------------------------------------------------------------

(defclass ui-chroma-room-editor (generix.ui:ui-node)
  ((room-name    :initarg :room-name    :initform "custom-room"
                 :accessor room-editor-name)
   (width        :initarg :width        :initform 20
                 :reader room-editor-width)
   (height       :initarg :height       :initform 18
                 :reader room-editor-height)
   (tiles        :initarg :tiles
                 :initform (make-array 360 :element-type '(unsigned-byte 8) :initial-element 0)
                 :accessor room-editor-tiles)
   (collision    :initarg :collision
                 :initform (make-array 360 :element-type '(unsigned-byte 8) :initial-element 0)
                 :accessor room-editor-collision)
   (actors       :initarg :actors       :initform nil :accessor room-editor-actors)
   (triggers     :initarg :triggers     :initform nil :accessor room-editor-triggers)
   (mode         :initarg :mode         :initform :tile :accessor room-editor-mode)
   (active-tile  :initarg :active-tile  :initform 3 :accessor room-editor-active-tile)
   (bg-palette   :initarg :bg-palette   :initform 0 :accessor room-editor-bg-palette)
   (live-patch-p :initarg :live-patch-p :initform t :accessor room-editor-live-patch-p)
   (map-base     :initarg :map-base     :initform #x9800 :accessor room-editor-map-base)
   (live-machine :initarg :machine      :initform nil :accessor room-editor-machine)
   (on-change    :initarg :on-change    :initform nil :accessor room-editor-on-change))
  (:default-initargs :focusable-p t :min-w 320 :min-h 290 :weight 1)
  (:documentation "Interactive Motif 20x18 tilemap & '#' collision painter with live VRAM hot-patch."))

(defun %room-editor-apply-live (ed &optional tx ty)
  "Push painted room tilemap (or single cell / WRAM collision byte) live to VRAM."
  (when (room-editor-live-patch-p ed)
    (let ((m (%editor-resolve-machine (room-editor-machine ed))))
      (when (and m (gbc:gbc-open-p m))
        (ignore-errors
          (case (room-editor-mode ed)
            (:tile
             (chroma-hot-patch-tilemap m (room-editor-tiles ed)
                                       :map-base (room-editor-map-base ed)
                                       :vram-bank 0))
            (:collision
             (when (and tx ty *active-chroma-program*)
               (let ((coll-sym (%lookup-symbol "wSceneCollBuf"
                                               (program-symbols *active-chroma-program*) nil)))
                 (when coll-sym
                   (let ((idx (+ (* ty (room-editor-width ed)) tx)))
                     (gbc:gbc-write-u8 m (+ (csym-address coll-sym) idx)
                                       (aref (room-editor-collision ed) idx))))))))))))
  ed)

(defun %room-editor-paint-cell (ed tx ty)
  (let ((w (room-editor-width ed))
        (h (room-editor-height ed)))
    (when (and (<= 0 tx (1- w)) (<= 0 ty (1- h)))
      (let ((idx (+ (* ty w) tx)))
        (ecase (room-editor-mode ed)
          (:tile
           (setf (aref (room-editor-tiles ed) idx)
                 (logand (room-editor-active-tile ed) #xFF)))
          (:collision
           (setf (aref (room-editor-collision ed) idx)
                 (if (zerop (aref (room-editor-collision ed) idx)) 1 0)))))
      (%room-editor-apply-live ed tx ty)
      (when (room-editor-on-change ed)
        (funcall (room-editor-on-change ed) ed))
      (generix.ui:ui-invalidate ed)))
  ed)

(defun %room-editor-load-scene (ed scene)
  (setf (room-editor-name ed) (scene-name scene)
        (room-editor-tiles ed) (copy-seq (scene-tiles scene))
        (room-editor-collision ed) (copy-seq (scene-collision scene))
        (room-editor-actors ed) (copy-list (scene-actors scene))
        (room-editor-triggers ed) (copy-list (scene-triggers scene)))
  (generix.ui:ui-invalidate ed)
  ed)

(defun %room-grid-metrics (node)
  (let* ((w (room-editor-width node))
         (h (room-editor-height node))
         (cell (max 8 (min 18 (floor (- (generix.ui:ui-w node) 24) w)
                           (floor (- (generix.ui:ui-h node) 40) h)))))
    (values 12 28 cell)))

(defmethod generix.ui:ui-render ((node ui-chroma-room-editor) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (rw (room-editor-width node))
         (rh (room-editor-height node))
         (tiles (room-editor-tiles node))
         (coll (room-editor-collision node)))
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    (generix.canvas:canvas-draw-text
     canvas
     (format nil "Room: ~A [$~4,'0X ~:[OFF~;LIVE~]] Mode:~A Tile:~D (~C)"
             (room-editor-name node)
             (room-editor-map-base node)
             (room-editor-live-patch-p node)
             (string-upcase (symbol-name (room-editor-mode node)))
             (room-editor-active-tile node)
             (%tile-id->scene-char (room-editor-active-tile node)))
     (+ dx 12) (+ dy 8) (generix.theme:theme-syn-def theme) :font :mono-small)
    (multiple-value-bind (gx gy cell) (%room-grid-metrics node)
      (dotimes (ty rh)
        (dotimes (tx rw)
          (let* ((idx (+ (* ty rw) tx))
                 (tid (aref tiles idx))
                 (solid-p (not (zerop (aref coll idx))))
                 (rgba (svref *%room-tile-rgba* (logand tid 7)))
                 (rx (+ dx gx (* tx cell)))
                 (ry (+ dy gy (* ty cell))))
            (generix.canvas:canvas-fill-rect canvas rx ry cell cell rgba)
            (generix.canvas:canvas-stroke-rect canvas rx ry cell cell 1 #x242C38FF)
            (when solid-p
              (generix.canvas:canvas-stroke-rect
               canvas (+ rx 1) (+ ry 1) (max 1 (- cell 2)) (max 1 (- cell 2)) 1
               #xF05050FF)))))
      ;; Actor & trigger markers
      (dolist (a (room-editor-actors node))
        (let* ((tx (ash (or (getf a :x) 0) -3))
               (ty (ash (or (getf a :y) 0) -3))
               (rx (+ dx gx (* tx cell) 2))
               (ry (+ dy gy (* ty cell) 2)))
          (when (and (<= 0 tx (1- rw)) (<= 0 ty (1- rh)))
            (generix.canvas:canvas-fill-rect
             canvas rx ry (max 4 (- cell 4)) (max 4 (- cell 4)) #x40F080FF))))
      (dolist (tr (room-editor-triggers node))
        (let* ((tx (or (getf tr :x) 0))
               (ty (or (getf tr :y) 0))
               (rx (+ dx gx (* tx cell) 2))
               (ry (+ dy gy (* ty cell) 2)))
          (when (and (<= 0 tx (1- rw)) (<= 0 ty (1- rh)))
            (generix.canvas:canvas-stroke-rect
             canvas rx ry (max 4 (- cell 4)) (max 4 (- cell 4)) 1
             (if (eq (getf tr :kind) :exit) #x40D8F8FF #xF8D840FF))))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-room-editor) (button (eql 272)))
  (values :edit "Click 20x18 tile to paint (live-patching VRAM) or toggle solid '#' collision"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-room-editor) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      (multiple-value-bind (gx gy cell) (%room-grid-metrics node)
        (let ((tx (floor (- lx gx) cell))
              (ty (floor (- ly gy) cell)))
          (when (and (<= 0 tx (1- (room-editor-width node)))
                     (<= 0 ty (1- (room-editor-height node))))
            (%room-editor-paint-cell node tx ty)
            (return-from generix.ui:ui-handle-pointer t)))))))

(defun export-scene-lisp (source)
  "Export a UI-CHROMA-ROOM-EDITOR or CHROMA-SCENE-ASSET as copy-pasteable
CHROMA source using (DEFSCENE ...)."
  (multiple-value-bind (name w h tiles coll actors triggers bg-pal)
      (etypecase source
        (ui-chroma-room-editor
         (values (room-editor-name source)
                 (room-editor-width source)
                 (room-editor-height source)
                 (room-editor-tiles source)
                 (room-editor-collision source)
                 (room-editor-actors source)
                 (room-editor-triggers source)
                 (room-editor-bg-palette source)))
        (chroma-scene-asset
         (values (scene-name source)
                 (scene-width source)
                 (scene-height source)
                 (scene-tiles source)
                 (scene-collision source)
                 (scene-actors source)
                 (scene-triggers source)
                 0)))
    (with-output-to-string (out)
      (format out "(defscene ~A (:width ~D :height ~D :bank :auto :bg-palette ~D)~%"
              (string-downcase (normalize-symbol-name name)) w h bg-pal)
      (format out "  (:tiles~%   (")
      (dotimes (ty h)
        (when (plusp ty) (format out "~%    "))
        (let ((row (make-string w)))
          (dotimes (tx w)
            (setf (char row tx) (%tile-id->scene-char (aref tiles (+ (* ty w) tx)))))
          (format out "~S" row)))
      (format out "))~%  (:collision~%   (")
      (dotimes (ty h)
        (when (plusp ty) (format out "~%    "))
        (let ((row (make-string w)))
          (dotimes (tx w)
            (setf (char row tx) (if (zerop (aref coll (+ (* ty w) tx))) #\. #\#)))
          (format out "~S" row)))
      (format out "))")
      (dolist (a actors)
        (format out "~%  (:actor ~A :x ~D :y ~D :tile ~D :palette ~D~@[ :dialog ~A~] :behavior ~S)"
                (string-downcase (normalize-symbol-name (getf a :name)))
                (or (getf a :x) 64) (or (getf a :y) 64)
                (or (getf a :tile) 2) (or (getf a :palette) 1)
                (getf a :dialog) (or (getf a :behavior) :idle)))
      (dolist (tr triggers)
        (case (getf tr :kind)
          (:exit
           (format out "~%  (:trigger :x ~D :y ~D :exit ~A :spawn-x ~D :spawn-y ~D)"
                   (or (getf tr :x) 0) (or (getf tr :y) 0)
                   (string-downcase (normalize-symbol-name (getf tr :exit)))
                   (or (getf tr :spawn-x) 40) (or (getf tr :spawn-y) 64)))
          (:dialog
           (format out "~%  (:trigger :x ~D :y ~D :dialog ~A)"
                   (or (getf tr :x) 0) (or (getf tr :y) 0)
                   (getf tr :dialog)))))
      (format out ")"))))

;;; ---------------------------------------------------------------------------
;;; 6. CHROMA-VISUAL-STUDIO-APP (3-Tab Motif App, 0-B Idle Allocation)
;;; ---------------------------------------------------------------------------

(defclass chroma-visual-studio-app (generix.ui:ui-window-app)
  ((palette-editor :initform nil :accessor visual-studio-palette-editor)
   (tile-editor    :initform nil :accessor visual-studio-tile-editor)
   (room-editor    :initform nil :accessor visual-studio-room-editor)
   (tab-view       :initform nil :accessor visual-studio-tab-view)
   (status-label   :initform nil :accessor visual-studio-status-label)
   (last-export    :initform ""  :accessor visual-studio-last-export))
  (:default-initargs :title "CHROMA Asset Editors")
  (:documentation "Native 3-tab Motif visual asset editor (Palette, Tile, Room) with 0 B idle allocation."))

(defun %vstudio-set-status (app text)
  (let ((lbl (visual-studio-status-label app)))
    (when lbl
      (setf (generix.ui:ui-label-text lbl) text)
      (generix.ui:ui-invalidate lbl))))

(defmethod initialize-instance :after ((app chroma-visual-studio-app) &key machine)
  (let* ((status-lbl (make-instance 'generix.ui:ui-label
                                    :id :chroma-vstudio-status
                                    :text "CHROMA Asset Editors — Palette / Tile / Room"
                                    :font :mono-small))
         (pal-ed (make-instance 'ui-chroma-palette-editor
                                :id :chroma-palette-editor
                                :machine machine
                                :on-change (lambda (ed)
                                             (%vstudio-set-status
                                              app
                                              (format nil "Live-patched ~A #~D"
                                                      (palette-editor-kind ed)
                                                      (palette-editor-index ed))))))
         (tile-ed (make-instance 'ui-chroma-tile-editor
                                 :id :chroma-tile-editor
                                 :machine machine
                                 :palette (palette-editor-colors pal-ed)
                                 :on-change (lambda (ed)
                                              (%vstudio-set-status
                                               app
                                               (format nil "Tile ~A #$~2,'0X B~D (~:[OFF~;LIVE~])"
                                                       (tile-editor-name ed)
                                                       (tile-editor-tile-index ed)
                                                       (tile-editor-vram-bank ed)
                                                       (tile-editor-live-patch-p ed))))))
         (room-ed (make-instance 'ui-chroma-room-editor
                                 :id :chroma-room-editor
                                 :machine machine
                                 :on-change (lambda (ed)
                                              (%vstudio-set-status
                                               app
                                               (format nil "Room ~A ($~4,'0X ~A ~:[OFF~;LIVE~])"
                                                       (room-editor-name ed)
                                                       (room-editor-map-base ed)
                                                       (room-editor-mode ed)
                                                       (room-editor-live-patch-p ed)))))))
    (setf (visual-studio-status-label app) status-lbl
          (visual-studio-palette-editor app) pal-ed
          (visual-studio-tile-editor app) tile-ed
          (visual-studio-room-editor app) room-ed)
    (flet ((btn (label fn)
             (make-instance 'generix.ui:ui-button
                            :label label
                            :action (lambda (b) (declare (ignore b)) (funcall fn)))))
      (let* ((pal-bar
               (make-instance
                'generix.ui:ui-hstack :gap 4
                :children
                (list (btn "BG/OBJ" (lambda ()
                                      (setf (palette-editor-kind pal-ed)
                                            (if (eq (palette-editor-kind pal-ed) :bg) :obj :bg))
                                      (%palette-editor-apply-live pal-ed)))
                      (btn "PAL-" (lambda ()
                                    (setf (palette-editor-index pal-ed)
                                          (mod (1- (palette-editor-index pal-ed)) 8))
                                    (%palette-editor-apply-live pal-ed)))
                      (btn "PAL+" (lambda ()
                                    (setf (palette-editor-index pal-ed)
                                          (mod (1+ (palette-editor-index pal-ed)) 8))
                                    (%palette-editor-apply-live pal-ed)))
                      (btn "R+" (lambda () (%palette-editor-adjust-channel pal-ed :r 2)))
                      (btn "G+" (lambda () (%palette-editor-adjust-channel pal-ed :g 2)))
                      (btn "B+" (lambda () (%palette-editor-adjust-channel pal-ed :b 2)))
                      (btn "EXPORT" (lambda ()
                                      (setf (visual-studio-last-export app) (export-palette-lisp pal-ed))
                                      (%vstudio-set-status app "Exported CHROMA (defpalette ...)"))))))
             (pal-tab
               (make-instance 'generix.ui:ui-vstack :padding 6 :gap 6
                              :children (list pal-bar pal-ed)))
             (tile-bar
               (make-instance
                'generix.ui:ui-hstack :gap 4
                :children
                (list (btn "C0" (lambda () (setf (tile-editor-active-color tile-ed) 0) (generix.ui:ui-invalidate tile-ed)))
                      (btn "C1" (lambda () (setf (tile-editor-active-color tile-ed) 1) (generix.ui:ui-invalidate tile-ed)))
                      (btn "C2" (lambda () (setf (tile-editor-active-color tile-ed) 2) (generix.ui:ui-invalidate tile-ed)))
                      (btn "C3" (lambda () (setf (tile-editor-active-color tile-ed) 3) (generix.ui:ui-invalidate tile-ed)))
                      (btn "T-" (lambda ()
                                  (setf (tile-editor-tile-index tile-ed)
                                        (mod (1- (tile-editor-tile-index tile-ed)) 256))
                                  (generix.ui:ui-invalidate tile-ed)))
                      (btn "T+" (lambda ()
                                  (setf (tile-editor-tile-index tile-ed)
                                        (mod (1+ (tile-editor-tile-index tile-ed)) 256))
                                  (generix.ui:ui-invalidate tile-ed)))
                      (btn "B0/1" (lambda ()
                                    (setf (tile-editor-vram-bank tile-ed)
                                          (logxor (tile-editor-vram-bank tile-ed) 1))
                                    (generix.ui:ui-invalidate tile-ed)))
                      (btn "LIVE" (lambda ()
                                    (setf (tile-editor-live-patch-p tile-ed)
                                          (not (tile-editor-live-patch-p tile-ed)))
                                    (generix.ui:ui-invalidate tile-ed)))
                      (btn "CLEAR" (lambda ()
                                     (fill (tile-editor-pixels tile-ed) 0)
                                     (%tile-editor-apply-live tile-ed)
                                     (generix.ui:ui-invalidate tile-ed)))
                      (btn "EXPORT" (lambda ()
                                      (setf (visual-studio-last-export app) (export-tile-lisp tile-ed))
                                      (%vstudio-set-status app "Exported CHROMA (deftile ...)"))))))
             (tile-tab
               (make-instance 'generix.ui:ui-vstack :padding 6 :gap 6
                              :children (list tile-bar tile-ed)))
             (room-bar
               (make-instance
                'generix.ui:ui-hstack :gap 4
                :children
                (list (btn "TILE/SOLID" (lambda ()
                                          (setf (room-editor-mode room-ed)
                                                (if (eq (room-editor-mode room-ed) :tile) :collision :tile))
                                          (generix.ui:ui-invalidate room-ed)))
                      (btn "FLOOR" (lambda () (setf (room-editor-active-tile room-ed) 0
                                                    (room-editor-mode room-ed) :tile)
                                     (generix.ui:ui-invalidate room-ed)))
                      (btn "WALL"  (lambda () (setf (room-editor-active-tile room-ed) 3
                                                    (room-editor-mode room-ed) :tile)
                                     (generix.ui:ui-invalidate room-ed)))
                      (btn "PATH"  (lambda () (setf (room-editor-active-tile room-ed) 4
                                                    (room-editor-mode room-ed) :tile)
                                     (generix.ui:ui-invalidate room-ed)))
                      (btn "$98/$9C" (lambda ()
                                       (setf (room-editor-map-base room-ed)
                                             (if (= (room-editor-map-base room-ed) #x9800) #x9C00 #x9800))
                                       (generix.ui:ui-invalidate room-ed)))
                      (btn "LIVE" (lambda ()
                                    (setf (room-editor-live-patch-p room-ed)
                                          (not (room-editor-live-patch-p room-ed)))
                                    (generix.ui:ui-invalidate room-ed)))
                      (btn "EXPORT" (lambda ()
                                      (setf (visual-studio-last-export app) (export-scene-lisp room-ed))
                                      (%vstudio-set-status app "Exported CHROMA (defscene ...)"))))))
             (room-tab
               (make-instance 'generix.ui:ui-vstack :padding 6 :gap 6
                              :children (list room-bar room-ed)))
             (tabs
               (make-instance 'generix.ui:ui-tab-view
                              :id :chroma-vstudio-tabs
                              :titles '("Palette" "Tile" "Room")
                              :selected-index 0
                              :weight 1
                              :children (list pal-tab tile-tab room-tab))))
        (setf (visual-studio-tab-view app) tabs)
        (generix.ui:ui-attach
         (generix.ui:ui-app-root app)
         (make-instance 'generix.ui:ui-vstack
                        :padding 6 :gap 5
                        :children (list tabs (make-instance 'generix.ui:ui-divider) status-lbl)))))))

(proto:define-application chroma-visual-studio (:title "CHROMA Asset Editors" :default-activity :dev)
  "Use CHROMA Asset Editors for Game Boy Color palettes, 8x8 tiles and 20x18 rooms."
  (make-instance 'chroma-visual-studio-app))

(proto:define-command open-chroma-visual-studio ((object proto:presentation-object)) ()
  "Open CHROMA Asset Editors to edit palettes, tiles and rooms."
  (declare (ignore object))
  (let* ((spkg (find-package :generix.session))
         (asym (and spkg (find-symbol "*ACTIVE-SESSION*" spkg)))
         (session (and asym (boundp asym) (symbol-value asym))))
    (if session
        (let* ((eng-fn (find-symbol "SESSION-ENGINE" spkg))
               (wins-fn (find-symbol "SESSION-NATIVE-WINDOWS" spkg))
               (window (generix.windows:launch-application
                        'chroma-visual-studio (funcall eng-fn session))))
          (when (and wins-fn (fboundp `(setf ,wins-fn)))
            (funcall (fdefinition `(setf ,wins-fn))
                     (cons window (funcall wins-fn session))
                     session))
          (when (proto:find-command 'generix.session:focus-window)
            (proto:invoke-command 'generix.session:focus-window
                                  (generix.windows:window-entry window)))
          window)
        (make-instance 'chroma-visual-studio-app))))
