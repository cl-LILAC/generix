;;;; CHROMA Wave 7 Track 3: Contextual LCD Selection Action Strip & Cross-Tool Promotions.
;;;;
;;;; Provides:
;;;;   1. `ui-chroma-selection-bar` (+ `selection-bar-summary`, `selection-bar-actions`) —
;;;;      compact two-line Motif strip right beneath the live LCD displaying the selected
;;;;      object badge, live ROM provenance (via Track 1 `chroma-resolve-selection-provenance`
;;;;      when loaded), and context-sensitive clickable action buttons, with strictly
;;;;      0 B allocation during idle `ui-render`.
;;;;   2. Five cross-tool promotion flows working cleanly with both a real `gbc:gbc-studio-app`
;;;;      and headless/mock apps or bare `gbc:gbc-machine` instances:
;;;;        - `chroma-promote-ram-to-data`
;;;;        - `chroma-promote-ram-to-watchpoint`
;;;;        - `chroma-promote-routine-to-patch`
;;;;        - `chroma-promote-routine-to-code`
;;;;        - `chroma-rename-symbol-live`

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. App / Machine / Studio Navigation Helpers (Headless- & Track-Safe)
;;; ---------------------------------------------------------------------------

(defun %sf-studio-app-p (app)
  "True when APP is a real GBC:GBC-STUDIO-APP instance."
  (and app (typep app 'gbc:gbc-studio-app)))

(defun %sf-app-machine (app)
  "Extract a GBC:GBC-MACHINE from APP (real studio app, mock app, or bare machine)."
  (cond
    ((null app) nil)
    ((typep app 'gbc:gbc-machine) app)
    ((fboundp 'gbc:studio-machine)
     (ignore-errors (gbc:studio-machine app)))
    (t nil)))

(defun %sf-app-selected-object (app)
  "Read the currently selected object from APP if available."
  (when (and app (not (typep app 'gbc:gbc-machine)) (fboundp 'gbc:studio-selected-object))
    (ignore-errors (gbc:studio-selected-object app))))

(defun %sf-set-status (app msg)
  "Update status message on APP when supported."
  (when (and app (not (typep app 'gbc:gbc-machine))
             (fboundp '(setf gbc:studio-status-message)))
    (ignore-errors (setf (gbc:studio-status-message app) msg)))
  msg)

(defun %sf-bump-and-sync (app)
  "Bump studio state revision and trigger a UI sync when APP is a real GBC-STUDIO-APP."
  (when (%sf-studio-app-p app)
    (let* ((pkg (find-package :generix.gbc-studio))
           (bump (and pkg (find-symbol "%STUDIO-BUMP-REVISION" pkg)))
           (sync (and pkg (find-symbol "%STUDIO-SYNC" pkg))))
      (when (and bump (fboundp bump))
        (ignore-errors (funcall bump app)))
      (when (and sync (fboundp sync))
        (ignore-errors (funcall sync app))))))

(defun %sf-widget (app id)
  "Look up named widget ID on APP when APP is a real GBC-STUDIO-APP."
  (when (%sf-studio-app-p app)
    (ignore-errors (generix.ui:ui-widget app id))))

(defun %sf-select-make-tab (app tab)
  "Switch APP to MAKE deck and select TAB (:SPR :PAL :MAP :SFX :UGE :DATA)."
  (when (%sf-studio-app-p app)
    (cond
      ((fboundp 'gbc:gbc-studio-select-make-tab)
       (funcall 'gbc:gbc-studio-select-make-tab app tab))
      (t
       (when (fboundp 'gbc:gbc-studio-select-deck)
         (funcall 'gbc:gbc-studio-select-deck app :make))
       (let* ((pkg (find-package :generix.gbc-studio))
              (tabs-var (and pkg (find-symbol "*STUDIO-MAKE-TABS*" pkg)))
              (tab-acc (and pkg (find-symbol "%STUDIO-ACTIVE-MAKE-TAB" pkg)))
              (idx (if (and tabs-var (boundp tabs-var))
                       (position tab (symbol-value tabs-var))
                       (position tab '(:spr :pal :map :sfx :uge :data))))
              (mtabs (%sf-widget app :maker-tabs)))
         (when (and tab-acc (fboundp (list 'setf tab-acc)))
           (ignore-errors (funcall (fdefinition (list 'setf tab-acc)) tab app)))
         (when (and mtabs idx (/= idx (generix.ui:ui-selected-index mtabs)))
           (setf (generix.ui:ui-selected-index mtabs) idx)))
       (%sf-bump-and-sync app))))
  tab)

(defun %sf-select-hack-tab (app tab)
  "Switch APP to HACK deck and select TAB (:CODE :LIFT :PATCH :DIFF)."
  (when (and (%sf-studio-app-p app) (fboundp 'gbc:gbc-studio-select-hack-tab))
    (funcall 'gbc:gbc-studio-select-hack-tab app tab))
  tab)

(defun %sf-send-to-code (app text &key (name "*chroma*"))
  "Send CHROMA Lisp TEXT into APP's HACK -> CODE embedded editor when available."
  (when (and app (not (typep app 'gbc:gbc-machine))
             (fboundp 'gbc:gbc-studio-send-to-code))
    (ignore-errors (funcall 'gbc:gbc-studio-send-to-code app text :name name)))
  text)

(defun %sf-sanitize-proc-ident (raw)
  "Turn RAW string/symbol into a clean CHROMA procedure identifier."
  (let* ((s (if (stringp raw) raw (princ-to-string raw)))
         (clean (with-output-to-string (out)
                  (loop for ch across s do
                    (cond
                      ((or (alphanumericp ch) (char= ch #\_) (char= ch #\-))
                       (write-char ch out))
                      ((or (char= ch #\Space) (char= ch #\.) (char= ch #\:))
                       (write-char #\_ out)))))))
    (cond
      ((zerop (length clean)) "LiftedRoutine")
      ((digit-char-p (char clean 0)) (concatenate 'string "R_" clean))
      (t clean))))

(defun %sf-format-palette-chroma (pal)
  "Format a GBC:GBC-PALETTE into a clean CHROMA (defpalette ...) snippet."
  (let* ((kind (gbc:palette-kind pal))
         (idx (gbc:palette-index pal))
         (cols (gbc:palette-colors-rgb555 pal))
         (pname (format nil "~A_PAL_~D" (string-upcase (symbol-name kind)) idx)))
    (with-output-to-string (out)
      (format out ";;;; CHROMA Palette Export (~A #~D)~%"
              (string-upcase (symbol-name kind)) idx)
      (format out "(in-package #:generix.chroma)~%~%")
      (format out "(defpalette '~A ~S ~D '(" pname kind idx)
      (dotimes (i (length cols))
        (when (plusp i) (write-char #\Space out))
        (format out "#x~4,'0X" (aref cols i)))
      (format out "))~%"))))

;;; ---------------------------------------------------------------------------
;;; 2. Cross-Tool Promotions (5 Exported Functions)
;;; ---------------------------------------------------------------------------

(defun chroma-promote-ram-to-data (app address &key (name nil) (type :u8) (rows 1))
  "Promote RAM address ADDRESS into a live CHROMA-TABLE-SCHEMA registered in
*CHROMA-TABLE-SCHEMAS*, switch APP to MAKE -> :DATA (when APP is a real studio app),
update status message, and return the created schema."
  (let* ((addr (logand address #xFFFF))
         (cnt (max 1 (if (and (integerp rows) (plusp rows)) rows 1)))
         (tname (if (and name (plusp (length (normalize-symbol-name name))))
                    (normalize-symbol-name name)
                    (format nil "RAM_~4,'0X" addr)))
         (region (cond
                   ((<= #xC000 addr #xDFFF) :wram)
                   ((< addr #x8000) :rom)
                   (t :bus)))
         (schema (make-chroma-table-schema
                  :name tname
                  :base-address addr
                  :count cnt
                  :region region
                  :bank 0
                  :fields (list (list :value (or type :u8))))))
    (setf (gethash (string-upcase (table-name schema)) *chroma-table-schemas*) schema)
    (when (%sf-studio-app-p app)
      (%sf-select-make-tab app :data)
      (let ((dv (%sf-widget app :make-data-view)))
        (when dv
          (let* ((pkg (find-package :generix.chroma))
                 (sel-acc (and pkg (find-symbol "DATA-INSPECTOR-SELECTED-TABLE" pkg)))
                 (dirty-acc (and pkg (find-symbol "%DI-DIRTY-P" pkg))))
            (when (and sel-acc (fboundp (list 'setf sel-acc)))
              (ignore-errors (funcall (fdefinition (list 'setf sel-acc)) tname dv)))
            (when (and dirty-acc (fboundp (list 'setf dirty-acc)))
              (ignore-errors (funcall (fdefinition (list 'setf dirty-acc)) t dv)))
            (generix.ui:ui-invalidate dv)))))
    (%sf-set-status app (format nil "Promoted $~4,'0X (~S x ~D) -> MAKE -> DATA table ~A"
                                addr (or type :u8) cnt tname))
    (%sf-bump-and-sync app)
    schema))

(defun chroma-promote-ram-to-watchpoint (app address &key (length 1) (flags '(:write)) (symbol-name nil))
  "Add a hardware memory watchpoint on APP's machine at ADDRESS via GBC:GBC-ADD-WATCHPOINT,
update APP's status message, and return the GBC:GBC-BREAKPOINT."
  (let ((m (%sf-app-machine app)))
    (unless m
      (error 'chroma-error
             :format-control "CHROMA-PROMOTE-RAM-TO-WATCHPOINT requires an attached GBC machine."))
    (let* ((addr (logand address #xFFFF))
           (len (max 1 (if (and (integerp length) (plusp length)) length 1)))
           (eff-flags (or flags '(:write)))
           (eff-sym (or symbol-name
                        (let ((symtab (gbc:gbc-symbol-table m)))
                          (when (and symtab (fboundp 'gbc:resolve-address))
                            (multiple-value-bind (sym off)
                                (gbc:resolve-address symtab addr)
                              (when (and sym (eql off 0))
                                (gbc:sym-name sym)))))))
           (wp (gbc:gbc-add-watchpoint m addr
                                       :length len
                                       :flags eff-flags
                                       :symbol-name eff-sym)))
      (%sf-set-status app (format nil "Added watchpoint #~D @ $~4,'0X (~D B, ~{~A~^/~})~@[ [~A]~]"
                                  (gbc:bp-id wp) addr len eff-flags eff-sym))
      (%sf-bump-and-sync app)
      wp)))

(defun chroma-promote-routine-to-patch (app address &key (bank -1) label)
  "Configure APP's HACK -> PATCH widget (if present) to target (ADDRESS, BANK),
switch APP to HACK -> :PATCH, update status message, and return `(:address ADDR :bank BANK :label LABEL)`."
  (let* ((addr (logand address #xFFFF))
         (m (%sf-app-machine app))
         (eff-bank (cond
                     ((< addr #x4000) 0)
                     ((and (integerp bank) (>= bank 1)) bank)
                     ((and (< addr #x8000) m (gbc:gbc-open-p m))
                      (max 1 (gbc:cpu-rom-bank (gbc:gbc-snapshot-cpu m))))
                     ((< addr #x8000) 1)
                     (t (if (and (integerp bank) (>= bank 0)) bank 0)))))
    (when (%sf-studio-app-p app)
      (let ((pv (%sf-widget app :hack-patch-view)))
        (when (and pv (typep pv 'ui-chroma-rom-patcher))
          (setf (%rp-target-address pv) addr
                (%rp-target-bank pv) eff-bank
                (%rp-dirty-p pv) t)
          (when label
            (setf (%rp-cached-status pv)
                  (format nil "Target set: ~A ($~2,'0X:$~4,'0X)" label eff-bank addr)))
          (generix.ui:ui-invalidate pv)))
      (%sf-select-hack-tab app :patch))
    (%sf-set-status app (format nil "Opened HACK -> PATCH @ $~2,'0X:$~4,'0X~@[ (~A)~]"
                                eff-bank addr label))
    (%sf-bump-and-sync app)
    (list :address addr :bank eff-bank :label label)))

(defun %sf-disassemble-routine-lines (machine addr eff-bank max-insns)
  "Disassemble/lift up to MAX-INSNS instructions at (ADDR, EFF-BANK) on MACHINE.
Returns (VALUES byte-size sm83-lines chroma-lines)."
  (cond
    ((null machine)
     (values 0 nil nil))
    ((and (< addr #x8000) (gbc:gbc-open-p machine))
     (let* ((rom-sz (gbc:gbc-region-size machine :rom))
            (rom (if (plusp rom-sz) (gbc:gbc-read-region machine :rom 0 rom-sz) #()))
            (rom-off (if (< addr #x4000) addr (+ (* eff-bank #x4000) (- addr #x4000))))
            (symtab (gbc:gbc-symbol-table machine)))
       (cond
         ((or (zerop (length rom)) (>= rom-off (length rom)))
          (values 0 nil nil))
         ((and (fboundp '%hl-disassemble-routine-preview)
               (fboundp '%hl-build-label-coords))
          (let ((coords (%hl-build-label-coords symtab)))
            (%hl-disassemble-routine-preview rom rom-off addr eff-bank (length rom)
                                             symtab coords :max-insns max-insns)))
         (t
          ;; Direct SM83 fallback if hack-lifter internals are unavailable
          (let ((pos rom-off)
                (pc addr)
                (sm83 nil)
                (chroma nil)
                (total 0))
            (flet ((reader (a)
                     (let ((idx (+ rom-off (logand (- a addr) #xFFFF))))
                       (if (and (<= 0 idx) (< idx (length rom))) (aref rom idx) 0))))
              (loop repeat max-insns
                    while (< pos (length rom))
                    do (let* ((op (aref rom pos))
                              (insn (gbc:disassemble-instruction #'reader pc
                                                                 :bank eff-bank
                                                                 :symbol-table symtab))
                              (ilen (max 1 (min (- (length rom) pos) (gbc:insn-length insn)))))
                         (push (gbc:format-instruction insn) sm83)
                         (push (with-output-to-string (s)
                                 (write-string "(db" s)
                                 (dotimes (i ilen)
                                   (format s " #x~2,'0X" (aref rom (+ pos i))))
                                 (write-char #\) s))
                               chroma)
                         (incf pos ilen)
                         (incf pc ilen)
                         (incf total ilen)
                         (when (member op '(#xC9 #xD9 #xC3 #xE9))
                           (return)))))
            (values total (nreverse sm83) (nreverse chroma)))))))
    ((gbc:gbc-open-p machine)
     ;; Bus-mapped code (WRAM/HRAM >= $8000)
     (let ((pc addr)
           (symtab (gbc:gbc-symbol-table machine))
           (sm83 nil)
           (chroma nil)
           (total 0))
       (flet ((reader (a) (gbc:gbc-read-u8 machine (logand a #xFFFF))))
         (loop repeat max-insns
               do (let* ((op (reader pc))
                         (insn (gbc:disassemble-instruction #'reader pc
                                                            :bank eff-bank
                                                            :symbol-table symtab))
                         (ilen (max 1 (gbc:insn-length insn))))
                    (push (gbc:format-instruction insn) sm83)
                    (push (with-output-to-string (s)
                            (write-string "(db" s)
                            (dotimes (i ilen)
                              (format s " #x~2,'0X" (reader (+ pc i))))
                            (write-char #\) s))
                          chroma)
                    (incf pc ilen)
                    (incf total ilen)
                    (when (member op '(#xC9 #xD9 #xC3 #xE9))
                      (return)))))
       (values total (nreverse sm83) (nreverse chroma))))
    (t
     (values 0 nil nil))))

(defun chroma-promote-routine-to-code (app address &key (bank -1) (max-insns 24) label)
  "Disassemble/lift up to MAX-INSNS instructions at (ADDRESS, BANK) into clean
CHROMA Layer 1 Lisp text, send it to HACK -> CODE via GBC:GBC-STUDIO-SEND-TO-CODE,
and return the generated string."
  (let* ((addr (logand address #xFFFF))
         (m (%sf-app-machine app))
         (eff-bank (cond
                     ((< addr #x4000) 0)
                     ((and (integerp bank) (>= bank 1)) bank)
                     ((and (< addr #x8000) m (gbc:gbc-open-p m))
                      (max 1 (gbc:cpu-rom-bank (gbc:gbc-snapshot-cpu m))))
                     ((< addr #x8000) 1)
                     (t (if (and (integerp bank) (>= bank 0)) bank 0))))
         (sym-name (when (and (null label) m (gbc:gbc-symbol-table m)
                              (fboundp 'gbc:resolve-address))
                     (multiple-value-bind (sym off)
                         (gbc:resolve-address (gbc:gbc-symbol-table m) addr :bank eff-bank)
                       (when (and sym (eql off 0))
                         (gbc:sym-name sym)))))
         (eff-label (or label sym-name (format nil "Routine_~2,'0X_~4,'0X" eff-bank addr)))
         (proc-id (%sf-sanitize-proc-ident eff-label))
         (limit (max 1 (if (and (integerp max-insns) (plusp max-insns)) max-insns 24))))
    (multiple-value-bind (byte-sz sm83-lines chroma-lines)
        (%sf-disassemble-routine-lines m addr eff-bank limit)
      (let ((code
              (with-output-to-string (out)
                (format out ";;;; CHROMA Routine Lift: ~A ($~2,'0X:$~4,'0X, ~D bytes, ~D insns)~%"
                        eff-label eff-bank addr byte-sz (length chroma-lines))
                (format out "(in-package #:generix.chroma)~%~%")
                (format out "(defproc ~A (:bank ~S :fixed-address #x~4,'0X)~%"
                        proc-id (if (zerop eff-bank) :rom0 eff-bank) addr)
                (format out "  (asm~%")
                (if chroma-lines
                    (loop for cf in chroma-lines
                          for sm in sm83-lines
                          do (format out "    ~34A ;; ~A~%" cf sm))
                    (format out "    ;; (no bytes available at $~2,'0X:$~4,'0X)~%" eff-bank addr))
                (format out "  ))~%"))))
        (%sf-send-to-code app code :name (format nil "*~A*" proc-id))
        (%sf-set-status app (format nil "Lifted ~A ($~2,'0X:$~4,'0X, ~D insns) -> HACK -> CODE"
                                    eff-label eff-bank addr (length chroma-lines)))
        (%sf-bump-and-sync app)
        code))))

(defun chroma-rename-symbol-live (app address new-name &key (bank -1) (kind :label))
  "Rename or annotate symbol at (ADDRESS, BANK) directly in APP's live machine
symbol table via CHROMA-ANNOTATE-SYMBOL, update APP status message, and return the GBC:GBC-SYMBOL."
  (let ((m (%sf-app-machine app)))
    (unless m
      (error 'chroma-error
             :format-control "CHROMA-RENAME-SYMBOL-LIVE requires an attached GBC machine."))
    (let ((sym (chroma-annotate-symbol m address new-name :bank bank :kind kind)))
      (%sf-set-status app (format nil "Renamed symbol @ $~4,'0X -> ~A"
                                  (gbc:sym-address sym) (gbc:sym-name sym)))
      (%sf-bump-and-sync app)
      sym)))

;;; ---------------------------------------------------------------------------
;;; 3. Contextual LCD Selection Action Strip (`ui-chroma-selection-bar`, 0-B Idle)
;;; ---------------------------------------------------------------------------

(defconstant +sb-max-buttons+ 6)
(defconstant +sb-badge-teal+  #x229C8CFF)
(defconstant +sb-badge-amber+ #xD89828FF)
(defconstant +sb-badge-muted+ #x3A4454FF)

(defparameter *%sb-studio-rev-fn* nil)

(defun %sb-get-studio-rev (app)
  (if (and app (typep app 'gbc:gbc-studio-app))
      (let ((fn (or *%sb-studio-rev-fn*
                    (let* ((pkg (find-package :generix.gbc-studio))
                           (sym (and pkg (find-symbol "%STUDIO-STATE-REVISION" pkg))))
                      (when (and sym (fboundp sym))
                        (setf *%sb-studio-rev-fn* (symbol-function sym)))))))
        (if fn
            (the fixnum (funcall fn app))
            0))
      0))

(defclass ui-chroma-selection-bar (generix.ui:ui-node)
  ((app               :initarg :app             :initform nil :reader %sb-app)
   (machine           :initarg :machine         :initform nil :accessor %sb-machine)
   (on-action         :initarg :on-action       :initform nil :accessor %sb-on-action)
   (selected-object   :initarg :selected-object :initform nil :accessor %sb-explicit-selection)
   ;; Revision-cached state for strictly 0 B idle ui-render!
   (dirty-p           :initform t               :accessor %sb-dirty-p)
   (last-sel          :initform :%unset         :accessor %sb-last-sel)
   (last-rev          :initform -1              :accessor %sb-last-rev)
   (cached-prov       :initform nil             :accessor %sb-cached-prov)
   (cached-badge-kind :initform :muted          :accessor %sb-cached-badge-kind)
   (cached-badge-str  :initform "SELECT"        :accessor %sb-cached-badge-str)
   (cached-summary    :initform "Click LCD sprite/tile · Double-click to edit in SPR"
                      :accessor %sb-cached-summary)
   (cached-detail     :initform "Click LCD sprite/tile · Double-click to edit in SPR"
                      :accessor %sb-cached-detail)
   (cached-actions    :initform nil             :accessor %sb-cached-actions)
   ;; Pre-allocated flat button layout vectors (0 B during idle ui-render)
   (btn-count         :initform 0               :accessor %sb-btn-count)
   (btn-actions       :initform (make-array +sb-max-buttons+ :initial-element nil)
                      :reader %sb-btn-actions)
   (btn-labels        :initform (make-array +sb-max-buttons+ :initial-element "")
                      :reader %sb-btn-labels)
   (btn-x             :initform (make-array +sb-max-buttons+ :element-type 'fixnum :initial-element 0)
                      :reader %sb-btn-x)
   (btn-w             :initform (make-array +sb-max-buttons+ :element-type 'fixnum :initial-element 0)
                      :reader %sb-btn-w))
  (:default-initargs :focusable-p nil :min-w 240 :min-h 48 :weight 0)
  (:documentation "Compact two-line contextual LCD selection action strip placed beneath the LCD.
Displays selected object badge, live ROM provenance, and contextual action buttons with 0 B idle render."))

(defun %sb-resolve-machine (node)
  (or (%sb-machine node)
      (%sf-app-machine (%sb-app node))))

(defun %sb-current-selection (node)
  (let ((app (%sb-app node)))
    (if (and app (typep app 'gbc:gbc-studio-app))
        (gbc:studio-selected-object app)
        (%sb-explicit-selection node))))

(defun %sb-fallback-provenance (machine sel)
  "Lightweight provenance fallback when Track 1 `chroma-resolve-selection-provenance` is not loaded."
  (cond
    ((typep sel 'gbc:gbc-oam-sprite)
     (let* ((vb (gbc:sprite-vram-bank sel))
            (ti (if (= (gbc:sprite-height sel) 16)
                    (logand (gbc:sprite-tile sel) #xFE)
                    (gbc:sprite-tile sel)))
            (vaddr (+ #x8000 (* ti 16)))
            (wr (when (and machine (fboundp 'gbc:gbc-vram-prov-entry))
                  (ignore-errors (gbc:gbc-vram-prov-entry machine vb ti)))))
       (if (and wr (getf wr :valid-p))
           (list :status :compressed
                 :vram-bank vb :tile-index ti :vram-addr vaddr
                 :writer-valid-p t
                 :writer-kind (getf wr :kind)
                 :writer-pc (getf wr :pc)
                 :writer-bank (getf wr :rom-bank)
                 :summary (format nil "SPR #~D T$~2,'0X · GEN Writer $~2,'0X:$~4,'0X"
                                  (gbc:sprite-index sel) ti
                                  (or (getf wr :rom-bank) 0) (or (getf wr :pc) 0)))
           (list :status :unknown
                 :vram-bank vb :tile-index ti :vram-addr vaddr
                 :summary (format nil "SPR #~D T$~2,'0X PAL ~D (VRAM $~4,'0X)"
                                  (gbc:sprite-index sel) ti
                                  (gbc:sprite-palette-index sel) vaddr)))))
    ((typep sel 'gbc:gbc-vram-tile)
     (let* ((vb (gbc:tile-bank sel))
            (ti (gbc:tile-index sel))
            (vaddr (gbc:tile-address sel))
            (wr (when (and machine (fboundp 'gbc:gbc-vram-prov-entry))
                  (ignore-errors (gbc:gbc-vram-prov-entry machine vb ti)))))
       (if (and wr (getf wr :valid-p))
           (list :status :compressed
                 :vram-bank vb :tile-index ti :vram-addr vaddr
                 :writer-valid-p t
                 :writer-kind (getf wr :kind)
                 :writer-pc (getf wr :pc)
                 :writer-bank (getf wr :rom-bank)
                 :summary (format nil "TILE V~D:$~2,'0X · GEN Writer $~2,'0X:$~4,'0X"
                                  vb ti (or (getf wr :rom-bank) 0) (or (getf wr :pc) 0)))
           (list :status :unknown
                 :vram-bank vb :tile-index ti :vram-addr vaddr
                 :summary (format nil "TILE V~D:$~2,'0X (VRAM $~4,'0X)" vb ti vaddr)))))
    ((typep sel 'gbc:gbc-palette)
     (list :status :palette
           :kind (gbc:palette-kind sel)
           :index (gbc:palette-index sel)
           :summary (format nil "PAL ~A #~D"
                            (string-upcase (symbol-name (gbc:palette-kind sel)))
                            (gbc:palette-index sel))))
    ((typep sel 'gbc:gbc-symbol)
     (list :status :symbol
           :name (gbc:sym-name sel)
           :bank (gbc:sym-bank sel)
           :address (gbc:sym-address sel)
           :summary (format nil "SYM ~A ($~2,'0X:$~4,'0X)"
                            (gbc:sym-name sel) (max 0 (gbc:sym-bank sel)) (gbc:sym-address sel))))
    ((typep sel 'gbc:gbc-breakpoint)
     (list :status :breakpoint
           :id (gbc:bp-id sel)
           :address (gbc:bp-address sel)
           :bank (gbc:bp-bank sel)
           :summary (format nil "BP #~D ~A $~4,'0X"
                            (gbc:bp-id sel)
                            (string-upcase (symbol-name (gbc:bp-kind sel)))
                            (gbc:bp-address sel))))
    (t nil)))

(defun %sb-resolve-provenance (machine sel)
  (cond
    ((null sel) nil)
    ((and machine (fboundp 'chroma-resolve-selection-provenance))
     (or (ignore-errors (funcall 'chroma-resolve-selection-provenance machine sel))
         (%sb-fallback-provenance machine sel)))
    (t
     (%sb-fallback-provenance machine sel))))

(defun %sb-compute-badge-and-summary (sel prov)
  "Return (VALUES badge-kind badge-str summary-str) for SEL and provenance plist PROV."
  (when (null sel)
    (return-from %sb-compute-badge-and-summary
      (values :muted "LCD" "Click LCD sprite/tile · Double-click to edit in SPR")))
  (let ((status (getf prov :status))
        (matches (getf prov :matches)))
    (cond
      ((typep sel 'gbc:gbc-oam-sprite)
       (let ((prefix (format nil "SPR #~D T$~2,'0X P~D"
                             (gbc:sprite-index sel)
                             (gbc:sprite-tile sel)
                             (gbc:sprite-palette-index sel))))
         (case status
           (:exact-rom
            (let ((m0 (first matches)))
              (values :teal
                      (format nil "ROM $~2,'0X:$~4,'0X"
                              (or (getf m0 :bank) 0) (or (getf m0 :addr) 0))
                      (format nil "~A · ROM $~2,'0X:$~4,'0X"
                              prefix (or (getf m0 :bank) 0) (or (getf m0 :addr) 0)))))
           (:multi-rom
            (let ((m0 (first matches))
                  (extra (max 1 (1- (length matches)))))
              (values :teal
                      (format nil "ROM $~2,'0X:$~4,'0X (+~D)"
                              (or (getf m0 :bank) 0) (or (getf m0 :addr) 0) extra)
                      (format nil "~A · ROM $~2,'0X:$~4,'0X (+~D)"
                              prefix (or (getf m0 :bank) 0) (or (getf m0 :addr) 0) extra))))
           (:compressed
            (values :amber
                    (format nil "GEN · Writer $~2,'0X:$~4,'0X"
                            (or (getf prov :writer-bank) 0) (or (getf prov :writer-pc) 0))
                    (format nil "~A · GEN · Writer $~2,'0X:$~4,'0X"
                            prefix (or (getf prov :writer-bank) 0) (or (getf prov :writer-pc) 0))))
           (otherwise
            (values :muted
                    (format nil "VRAM V~D:$~2,'0X"
                            (gbc:sprite-vram-bank sel) (gbc:sprite-tile sel))
                    (format nil "~A · VRAM $~4,'0X"
                            prefix (+ #x8000 (* (gbc:sprite-tile sel) 16))))))))
      ((typep sel 'gbc:gbc-vram-tile)
       (let ((prefix (format nil "TILE V~D:$~2,'0X" (gbc:tile-bank sel) (gbc:tile-index sel))))
         (case status
           (:exact-rom
            (let ((m0 (first matches)))
              (values :teal
                      (format nil "ROM $~2,'0X:$~4,'0X"
                              (or (getf m0 :bank) 0) (or (getf m0 :addr) 0))
                      (format nil "~A · ROM $~2,'0X:$~4,'0X"
                              prefix (or (getf m0 :bank) 0) (or (getf m0 :addr) 0)))))
           (:multi-rom
            (let ((m0 (first matches))
                  (extra (max 1 (1- (length matches)))))
              (values :teal
                      (format nil "ROM $~2,'0X:$~4,'0X (+~D)"
                              (or (getf m0 :bank) 0) (or (getf m0 :addr) 0) extra)
                      (format nil "~A · ROM $~2,'0X:$~4,'0X (+~D)"
                              prefix (or (getf m0 :bank) 0) (or (getf m0 :addr) 0) extra))))
           (:compressed
            (values :amber
                    (format nil "GEN · Writer $~2,'0X:$~4,'0X"
                            (or (getf prov :writer-bank) 0) (or (getf prov :writer-pc) 0))
                    (format nil "~A · GEN · Writer $~2,'0X:$~4,'0X"
                            prefix (or (getf prov :writer-bank) 0) (or (getf prov :writer-pc) 0))))
           (otherwise
            (values :muted
                    (format nil "VRAM $~4,'0X" (gbc:tile-address sel))
                    (format nil "~A · VRAM $~4,'0X" prefix (gbc:tile-address sel)))))))
      ((typep sel 'gbc:gbc-palette)
       (let ((kstr (string-upcase (symbol-name (gbc:palette-kind sel))))
             (idx (gbc:palette-index sel)))
         (values :teal
                 (format nil "PAL ~A #~D" kstr idx)
                 (format nil "PAL ~A #~D · Live CGB CRAM" kstr idx))))
      ((typep sel 'gbc:gbc-symbol)
       (let ((b (max 0 (gbc:sym-bank sel)))
             (a (gbc:sym-address sel)))
         (values :teal
                 (format nil "SYM $~2,'0X:$~4,'0X" b a)
                 (format nil "SYM ~A ($~2,'0X:$~4,'0X)" (gbc:sym-name sel) b a))))
      ((typep sel 'gbc:gbc-breakpoint)
       (let ((kstr (string-upcase (symbol-name (gbc:bp-kind sel)))))
         (values :amber
                 (format nil "BP #~D" (gbc:bp-id sel))
                 (format nil "BP #~D ~A $~4,'0X~@[ (~A)~]"
                         (gbc:bp-id sel) kstr (gbc:bp-address sel) (gbc:bp-symbol-name sel)))))
      (t
       (values :muted "LCD" "Click LCD sprite/tile · Double-click to edit in SPR")))))

(defun %sb-actions-for-object (sel)
  "Return the contextual `(action-kw . label)` alist for SEL."
  (cond
    ((or (typep sel 'gbc:gbc-oam-sprite)
         (typep sel 'gbc:gbc-vram-tile))
     '((:edit-spr       . "EDIT SPR")
       (:edit-pal       . "EDIT PAL")
       (:inspect-writer . "WRITER/ROM")
       (:handoff-agent  . "AGENT")))
    ((typep sel 'gbc:gbc-palette)
     '((:edit-pal . "EDIT PAL")
       (:emit-pal . "EMIT->CODE")))
    ((or (typep sel 'gbc:gbc-symbol)
         (typep sel 'gbc:gbc-breakpoint))
     '((:patch-here . "PATCH HERE")
       (:open-lift  . "OPEN LIFT")
       (:toggle-bp  . "TOGGLE BP")))
    (t nil)))

(defun %sb-compute-detail-line (sel)
  "Non-redundant metadata displayed beside the provenance badge pill in UI-RENDER."
  (cond
    ((typep sel 'gbc:gbc-oam-sprite)
     (format nil "OAM #~D · T$~2,'0X (~Dx~D) · P~D · V~D"
             (gbc:sprite-index sel) (gbc:sprite-tile sel)
             8 (gbc:sprite-height sel)
             (gbc:sprite-palette-index sel) (gbc:sprite-vram-bank sel)))
    ((typep sel 'gbc:gbc-vram-tile)
     (format nil "Tile V~D:$~2,'0X · VRAM $~4,'0X"
             (gbc:tile-bank sel) (gbc:tile-index sel) (gbc:tile-address sel)))
    ((typep sel 'gbc:gbc-palette)
     "Live CGB CRAM · Click EDIT PAL to tune RGB555")
    ((typep sel 'gbc:gbc-symbol)
     (format nil "~A" (gbc:sym-name sel)))
    ((typep sel 'gbc:gbc-breakpoint)
     (format nil "~A $~4,'0X~@[ (~A)~]"
             (string-upcase (symbol-name (gbc:bp-kind sel)))
             (gbc:bp-address sel) (gbc:bp-symbol-name sel)))
    (t
     "Click LCD sprite/tile · Double-click to edit in SPR")))

(defun %sb-rebuild-cache (node sel rev)
  (let* ((m (%sb-resolve-machine node))
         (prov (%sb-resolve-provenance m sel))
         (actions (%sb-actions-for-object sel)))
    (multiple-value-bind (bkind bstr sstr) (%sb-compute-badge-and-summary sel prov)
      (setf (%sb-last-sel node) sel
            (%sb-last-rev node) rev
            (%sb-dirty-p node) nil
            (%sb-cached-prov node) prov
            (%sb-cached-badge-kind node) bkind
            (%sb-cached-badge-str node) bstr
            (%sb-cached-summary node) sstr
            (%sb-cached-detail node) (%sb-compute-detail-line sel)
            (%sb-cached-actions node) actions))
    ;; Pre-populate flat button layout vectors (so ui-render allocates 0 B!)
    (let ((bacts (%sb-btn-actions node))
          (blbls (%sb-btn-labels node))
          (bxs (%sb-btn-x node))
          (bws (%sb-btn-w node))
          (x 6)
          (cnt 0))
      (dolist (pair actions)
        (when (< cnt +sb-max-buttons+)
          (let* ((lbl (cdr pair))
                 (bw (max 56 (+ 14 (* 7 (length lbl))))))
            (setf (svref bacts cnt) (car pair)
                  (svref blbls cnt) lbl
                  (aref bxs cnt) x
                  (aref bws cnt) bw)
            (incf x (+ bw 5))
            (incf cnt))))
      (setf (%sb-btn-count node) cnt))))

(defun %sb-ensure-cache (node)
  "Refresh NODE's cached summary & action buttons ONLY when selection or studio revision changed.
Allocates strictly 0 B when state is unchanged."
  (let ((sel (%sb-current-selection node))
        (rev (%sb-get-studio-rev (%sb-app node))))
    (declare (type fixnum rev))
    (when (or (%sb-dirty-p node)
              (not (eq sel (%sb-last-sel node)))
              (/= rev (the fixnum (%sb-last-rev node))))
      (%sb-rebuild-cache node sel rev)))
  nil)

(defun selection-bar-summary (bar)
  "Return the cached summary string currently displayed by UI-CHROMA-SELECTION-BAR."
  (%sb-ensure-cache bar)
  (%sb-cached-summary bar))

(defun selection-bar-actions (bar)
  "Return the list of active `(action-kw . label)` pairs for UI-CHROMA-SELECTION-BAR."
  (%sb-ensure-cache bar)
  (%sb-cached-actions bar))

(defun %sb-resolve-palette-for-selection (machine sel)
  "Resolve a GBC:GBC-PALETTE from SEL (palette directly, or sprite's OBJ pal / BG pal 0)."
  (cond
    ((typep sel 'gbc:gbc-palette) sel)
    ((null machine) nil)
    ((typep sel 'gbc:gbc-oam-sprite)
     (multiple-value-bind (bgs objs) (gbc:gbc-palettes machine)
       (declare (ignore bgs))
       (nth (gbc:sprite-palette-index sel) objs)))
    ((typep sel 'gbc:gbc-vram-tile)
     (multiple-value-bind (bgs objs) (gbc:gbc-palettes machine)
       (declare (ignore objs))
       (first bgs)))
    (t nil)))

(defun %sb-dispatch-action (node action-kw)
  "Execute contextual action ACTION-KW for NODE's selected object."
  (%sb-ensure-cache node)
  (let* ((app (%sb-app node))
         (m (%sb-resolve-machine node))
         (sel (%sb-last-sel node))
         (prov (%sb-cached-prov node))
         (target (or app m)))
    (case action-kw
      (:edit-spr
       (cond
         ((and (%sf-studio-app-p app) (fboundp 'gbc:gbc-studio-open-sprite-in-spr))
          (funcall 'gbc:gbc-studio-open-sprite-in-spr app sel))
         ((%sf-studio-app-p app)
          (%sf-select-make-tab app :spr)
          (let ((ed (%sf-widget app :make-spr-view)))
            (when (and ed m (fboundp 'chroma-load-sprite-into-editor))
              (funcall 'chroma-load-sprite-into-editor ed m sel))))))
      (:edit-pal
       (let ((pal (%sb-resolve-palette-for-selection m sel)))
         (when pal
           (cond
             ((and (%sf-studio-app-p app) (fboundp 'gbc:gbc-studio-open-palette-in-pal))
              (funcall 'gbc:gbc-studio-open-palette-in-pal app pal))
             ((%sf-studio-app-p app)
              (%sf-select-make-tab app :pal)
              (let ((ed (%sf-widget app :make-pal-view)))
                (when (and ed m (fboundp 'chroma-load-palette-into-editor))
                  (funcall 'chroma-load-palette-into-editor ed m pal))))))))
      (:inspect-writer
       (let ((matches (getf prov :matches)))
         (cond
           (matches
            (let ((m0 (first matches)))
              (chroma-promote-routine-to-patch
               target (or (getf m0 :addr) 0)
               :bank (or (getf m0 :bank) 0)
               :label "Tile ROM Match")))
           ((getf prov :writer-valid-p)
            (let ((wpc (or (getf prov :writer-pc) 0))
                  (wbank (or (getf prov :writer-bank) 0)))
              (when (%sf-studio-app-p app)
                (%sf-select-hack-tab app :lift))
              (%sf-set-status app (format nil "VRAM writer routine @ $~2,'0X:$~4,'0X (~A)"
                                          wbank wpc (or (getf prov :writer-kind) :cpu)))))
           (t
            (when (%sf-studio-app-p app)
              (%sf-select-hack-tab app :lift))))))
      (:handoff-agent
       (let* ((pkt (if (and m (fboundp 'chroma-build-edit-intent-packet))
                       (funcall 'chroma-build-edit-intent-packet m :object sel :provenance prov)
                       (let ((txt (format nil ";;;; CHROMA Edit-Intent Handoff~%;;;; ~A~%"
                                          (%sb-cached-summary node))))
                         (list :packet (list :summary (%sb-cached-summary node) :provenance prov)
                               :chroma-code txt
                               :prompt txt))))
              (text (or (getf pkt :prompt) (getf pkt :chroma-code) (%sb-cached-summary node))))
         (%sf-send-to-code app text :name "*agent-handoff*")
         (when (fboundp 'chroma-copy-to-clipboard)
           (ignore-errors (funcall 'chroma-copy-to-clipboard text)))
         (%sf-set-status app "Prepared Agent Edit-Intent packet -> HACK -> CODE + clipboard")))
      (:emit-pal
       (when (typep sel 'gbc:gbc-palette)
         (let ((code (%sf-format-palette-chroma sel)))
           (%sf-send-to-code app code :name "*chroma-palette*")
           (%sf-set-status app (format nil "Emitted ~A #~D -> HACK -> CODE"
                                       (gbc:palette-kind sel) (gbc:palette-index sel))))))
      (:patch-here
       (cond
         ((typep sel 'gbc:gbc-symbol)
          (chroma-promote-routine-to-patch target (gbc:sym-address sel)
                                           :bank (gbc:sym-bank sel)
                                           :label (gbc:sym-name sel)))
         ((typep sel 'gbc:gbc-breakpoint)
          (chroma-promote-routine-to-patch target (gbc:bp-address sel)
                                           :bank (gbc:bp-bank sel)
                                           :label (gbc:bp-symbol-name sel)))))
      (:open-lift
       (when (%sf-studio-app-p app)
         (%sf-select-hack-tab app :lift))
       (cond
         ((typep sel 'gbc:gbc-symbol)
          (%sf-set-status app (format nil "Opened HACK -> LIFT for ~A ($~4,'0X)"
                                      (gbc:sym-name sel) (gbc:sym-address sel))))
         ((typep sel 'gbc:gbc-breakpoint)
          (%sf-set-status app (format nil "Opened HACK -> LIFT for BP #~D ($~4,'0X)"
                                      (gbc:bp-id sel) (gbc:bp-address sel))))))
      (:toggle-bp
       (when m
         (cond
           ((typep sel 'gbc:gbc-breakpoint)
            (if (eq (gbc:bp-kind sel) :watch)
                (gbc:gbc-remove-watchpoint m (gbc:bp-id sel))
                (gbc:gbc-remove-breakpoint m (gbc:bp-id sel)))
            (%sf-set-status app (format nil "Removed BP #~D @ $~4,'0X"
                                        (gbc:bp-id sel) (gbc:bp-address sel))))
           ((typep sel 'gbc:gbc-symbol)
            (let* ((addr (gbc:sym-address sel))
                   (existing (find addr (gbc:gbc-list-breakpoints m) :key #'gbc:bp-address)))
              (if existing
                  (progn
                    (gbc:gbc-remove-breakpoint m (gbc:bp-id existing))
                    (%sf-set-status app (format nil "Removed BP @ ~A ($~4,'0X)"
                                                (gbc:sym-name sel) addr)))
                  (let ((bp (gbc:gbc-add-breakpoint m addr
                                                    :bank (gbc:sym-bank sel)
                                                    :symbol-name (gbc:sym-name sel))))
                    (%sf-set-status app (format nil "Added BP #~D @ ~A ($~4,'0X)"
                                                (gbc:bp-id bp) (gbc:sym-name sel) addr))))))))))
    (when (%sb-on-action node)
      (funcall (%sb-on-action node) action-kw sel))
    (setf (%sb-dirty-p node) t)
    (generix.ui:ui-invalidate node)
    action-kw))

(defmethod generix.ui:ui-measure ((node ui-chroma-selection-bar) w h)
  (declare (ignore w h))
  (values 240 48))

(defmethod generix.ui:ui-render ((node ui-chroma-selection-bar) canvas theme root)
  (%sb-ensure-cache node)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (hi (generix.theme:bevel-ramp-hi cr))
         (lo (generix.theme:bevel-ramp-lo cr))
         (btn-bg (generix.theme:bevel-ramp-base cr))
         (btn-fg (generix.theme:bevel-ramp-fg cr))
         (bkind (%sb-cached-badge-kind node))
         (badge-col (case bkind
                      (:teal +sb-badge-teal+)
                      (:amber +sb-badge-amber+)
                      (otherwise +sb-badge-muted+)))
         (bstr (%sb-cached-badge-str node))
         (badge-w (min (max 44 (+ 10 (* 7 (length bstr)))) (max 44 (- w 16))))
         (cnt (%sb-btn-count node))
         (blbls (%sb-btn-labels node))
         (bxs (%sb-btn-x node))
         (bws (%sb-btn-w node)))
    (declare (type fixnum dx dy w h badge-w cnt))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme) hi lo :bevel 1 :sunken-p t)
    ;; Line 1: Provenance badge pill + non-redundant detail text
    (generix.canvas:canvas-fill-rect canvas (+ dx 6) (+ dy 4) badge-w 15 badge-col)
    (generix.canvas:canvas-draw-text
     canvas bstr (+ dx 11) (+ dy 5) #xFFFFFFFF :font :mono-small)
    (generix.canvas:canvas-draw-text
     canvas (%sb-cached-detail node) (+ dx 12 badge-w) (+ dy 5) fg :font :mono-small)
    ;; Line 2: Context-sensitive Motif action buttons (pre-laid-out, 0 B consing!)
    (if (zerop cnt)
        (generix.canvas:canvas-draw-text
         canvas "Select a sprite, tile, palette, symbol, or breakpoint for actions"
         (+ dx 6) (+ dy 25) #x8894A4FF :font :mono-small)
        (dotimes (i cnt)
          (let ((bx (aref bxs i))
                (bw (aref bws i)))
            (declare (type fixnum bx bw))
            (when (< (+ bx bw) (- w 4))
              (generix.canvas:canvas-fill-bevel-rect
               canvas (+ dx bx) (+ dy 23) bw 20 btn-bg hi lo :bevel 1)
              (generix.canvas:canvas-draw-text
               canvas (svref blbls i) (+ dx bx 6) (+ dy 26) btn-fg :font :mono-small)))))))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-selection-bar) (button (eql 272)))
  (values :edit "Click contextual action button for the currently selected LCD/debugger object"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-selection-bar) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (%sb-ensure-cache node)
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node)))
          (cnt (%sb-btn-count node))
          (bacts (%sb-btn-actions node))
          (bxs (%sb-btn-x node))
          (bws (%sb-btn-w node)))
      (declare (type fixnum lx ly cnt))
      (when (and (<= 23 ly) (< ly 45))
        (dotimes (i cnt)
          (let ((bx (aref bxs i))
                (bw (aref bws i)))
            (declare (type fixnum bx bw))
            (when (and (<= bx lx) (< lx (+ bx bw)))
              (%sb-dispatch-action node (svref bacts i))
              (return-from generix.ui:ui-handle-pointer t)))))))
  nil)
