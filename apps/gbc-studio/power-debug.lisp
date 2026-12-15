;;;; Emulator Power Debugger for Generix GBC Studio (Wave 4 Track 4).
;;;;
;;;; Provides:
;;;;   1. PPU Layer Visibility Toggles (BG / OBJ / Window) over SameBoy's
;;;;      additive ABI v1 shim (`gx_gbc_set_layer_mask` / `gx_gbc_get_layer_mask`)
;;;;      with clean fallback on MOCK-GBC-MACHINE.
;;;;   2. Cheat-Engine-style RAM Search (`gbc-ram-search`) for :U8 and :U16
;;;;      across WRAM ($C000..$DFFF) + optional HRAM ($FF80..$FFFE) with all
;;;;      8 filter predicates (:equal :not-equal :greater :less :changed
;;;;      :unchanged :increased :decreased).
;;;;   3. Live RAM Watch list (`gbc-ram-watch`).
;;;;   4. Fast-Forward rate helpers (`*gbc-fast-forward-rates*`,
;;;;      `gbc-fast-forward-multiplier`).
;;;;   5. Motif `ui-gbc-ram-search-view` widget with BG/OBJ/WIN toggle pills,
;;;;      RAM Search controls, live candidate & watch rows, and 0-B idle render.
;;;;   6. MCP tools `gbc_ram_search` and `gbc_ppu_layers` (auto-registered).

(in-package #:generix.gbc-studio)

;;; ---------------------------------------------------------------------------
;;; 1. PPU Layer Visibility Toggles (SameBoy FFI + Mock Fallback)
;;; ---------------------------------------------------------------------------

(defconstant +gbc-layer-bg+     1)
(defconstant +gbc-layer-obj+    2)
(defconstant +gbc-layer-window+ 4)
(defconstant +gbc-layer-all+    7)

(sb-alien:define-alien-routine ("gx_gbc_set_layer_mask" %gx-gbc-set-layer-mask)
    sb-alien:void
  (ctx sb-sys:system-area-pointer)
  (mask (sb-alien:unsigned 32)))

(sb-alien:define-alien-routine ("gx_gbc_get_layer_mask" %gx-gbc-get-layer-mask)
    (sb-alien:unsigned 32)
  (ctx sb-sys:system-area-pointer))

(defun %layer-foreign-available-p ()
  "True when libgenerix_gbc.so exports the additive Wave 4 PPU layer symbols."
  (and (fboundp '%ensure-sameboy-library)
       (funcall '%ensure-sameboy-library)
       (not (null (ignore-errors (sb-sys:find-foreign-symbol-address "gx_gbc_set_layer_mask"))))))

(defvar *%machine-layer-masks*
  (make-hash-table :test #'eq :weakness :key)
  "Weak per-machine PPU layer mask storage for mock machines & pre-rebuild fallback.")

(defgeneric gbc-layer-mask (machine)
  (:documentation "Return the 3-bit PPU layer visibility mask (+GBC-LAYER-BG+/OBJ/WINDOW)."))

(defgeneric (setf gbc-layer-mask) (mask machine)
  (:documentation "Set the 3-bit PPU layer visibility mask (+GBC-LAYER-BG+/OBJ/WINDOW)."))

(defmethod gbc-layer-mask ((m gbc-machine))
  (gethash m *%machine-layer-masks* +gbc-layer-all+))

(defmethod (setf gbc-layer-mask) (mask (m gbc-machine))
  (let ((clamped (logand mask +gbc-layer-all+)))
    (setf (gethash m *%machine-layer-masks*) clamped)))

(defmethod gbc-layer-mask ((m sameboy-machine))
  (let ((h (and (fboundp '%sameboy-handle) (funcall '%sameboy-handle m))))
    (if (and h (%layer-foreign-available-p))
        (%gx-gbc-get-layer-mask h)
        (gethash m *%machine-layer-masks* +gbc-layer-all+))))

(defmethod (setf gbc-layer-mask) (mask (m sameboy-machine))
  (let ((clamped (logand mask +gbc-layer-all+))
        (h (and (fboundp '%sameboy-handle) (funcall '%sameboy-handle m))))
    (setf (gethash m *%machine-layer-masks*) clamped)
    (when (and h (%layer-foreign-available-p))
      (%gx-gbc-set-layer-mask h clamped))
    clamped))

(defun %layer-designator->bit (layer)
  (cond
    ((integerp layer) (logand layer +gbc-layer-all+))
    ((or (eq layer :bg) (and (stringp layer) (string-equal layer "bg")))
     +gbc-layer-bg+)
    ((or (eq layer :obj) (eq layer :sprites)
         (and (stringp layer) (or (string-equal layer "obj") (string-equal layer "sprites"))))
     +gbc-layer-obj+)
    ((or (eq layer :window) (eq layer :win)
         (and (stringp layer) (or (string-equal layer "window") (string-equal layer "win"))))
     +gbc-layer-window+)
    (t (error "Unknown GBC PPU layer ~S (expected :bg, :obj, or :window)" layer))))

(defun gbc-toggle-layer (machine layer)
  "Toggle PPU LAYER (:BG, :OBJ, or :WINDOW) on MACHINE and return the updated layer mask."
  (let* ((bit (%layer-designator->bit layer))
         (next (logxor (gbc-layer-mask machine) bit)))
    (setf (gbc-layer-mask machine) next)))

;;; ---------------------------------------------------------------------------
;;; 2. Cheat-Engine-Style RAM Search (:U8 / :U16 over WRAM + Optional HRAM)
;;; ---------------------------------------------------------------------------

(defconstant +gbc-hram-start+ #xFF80)
(defconstant +gbc-hram-end+   #xFFFE)

(defclass gbc-ram-search ()
  ((width          :initarg :width          :initform :u8    :reader ram-search-width)
   (start          :initarg :start          :initform #xC000 :reader %ram-search-start)
   (end            :initarg :end            :initform #xDFFF :reader %ram-search-end)
   (include-hram-p :initarg :include-hram-p :initform t      :reader %ram-search-include-hram-p)
   (addresses      :initform (make-array 0 :element-type '(unsigned-byte 16))
                   :accessor %ram-search-addresses)
   (values         :initform (make-array 0 :element-type '(unsigned-byte 16))
                   :accessor %ram-search-values)
   (prev-values    :initform (make-array 0 :element-type '(unsigned-byte 16))
                   :accessor %ram-search-prev-values)
   (count          :initform 0              :accessor %ram-search-count :reader ram-search-count)
   (initialized-p  :initform nil            :accessor %ram-search-initialized-p)
   (scratch-main   :initform nil            :accessor %ram-search-scratch-main)
   (scratch-hram   :initform (make-array 127 :element-type '(unsigned-byte 8) :initial-element 0)
                   :reader %ram-search-scratch-hram)))

(defmethod print-object ((s gbc-ram-search) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~A $~4,'0X..$~4,'0X (~D candidates)"
            (ram-search-width s) (%ram-search-start s) (%ram-search-end s) (ram-search-count s))))

(defun %normalize-ram-width (width)
  (cond
    ((or (eq width :u8) (eql width 1) (eql width 8)
         (and (stringp width) (string-equal width "u8")))
     :u8)
    ((or (eq width :u16) (eql width 2) (eql width 16)
         (and (stringp width) (string-equal width "u16")))
     :u16)
    (t (error "Invalid RAM width ~S (expected :u8 or :u16)" width))))

(defun make-gbc-ram-search (&key (width :u8) (start #xC000) (end #xDFFF) (include-hram-p t))
  "Create a GBC-RAM-SEARCH covering [START..END] (default WRAM $C000..$DFFF) plus
optional HRAM ($FF80..$FFFE) for :U8 or :U16 values."
  (let* ((w (%normalize-ram-width width))
         (lo (logand start #xFFFF))
         (hi (logand end #xFFFF)))
    (when (> lo hi)
      (rotatef lo hi))
    (make-instance 'gbc-ram-search
                   :width w
                   :start lo
                   :end hi
                   :include-hram-p (and include-hram-p t))))

(defun %ram-search-read-slices (search machine)
  "Read main [start..end] and optional HRAM [$FF80..$FFFE] slices into scratch buffers."
  (let* ((lo (%ram-search-start search))
         (hi (%ram-search-end search))
         (main-len (1+ (- hi lo)))
         (main-buf (%ram-search-scratch-main search))
         (hram-buf (%ram-search-scratch-hram search))
         (use-hram (and (%ram-search-include-hram-p search)
                        (or (< hi +gbc-hram-start+) (> lo +gbc-hram-end+)))))
    (unless (and main-buf (= (length main-buf) main-len))
      (setf main-buf (make-array main-len :element-type '(unsigned-byte 8) :initial-element 0)
            (%ram-search-scratch-main search) main-buf))
    (gbc-read-bus-slice-into machine lo main-buf main-len)
    (when use-hram
      (gbc-read-bus-slice-into machine +gbc-hram-start+ hram-buf 127))
    (values main-buf (if use-hram hram-buf nil))))

(defun %ram-search-read-value-from-slices (addr width lo hi main-buf hram-buf)
  (declare (type fixnum addr lo hi)
           (type (simple-array (unsigned-byte 8) (*)) main-buf))
  (cond
    ((<= lo addr hi)
     (let ((off (- addr lo)))
       (if (eq width :u8)
           (aref main-buf off)
           (logior (aref main-buf off)
                   (ash (aref main-buf (1+ off)) 8)))))
    ((and hram-buf (<= +gbc-hram-start+ addr +gbc-hram-end+))
     (let ((off (- addr +gbc-hram-start+)))
       (if (eq width :u8)
           (aref hram-buf off)
           (logior (aref hram-buf off)
                   (ash (aref hram-buf (1+ off)) 8)))))
    (t 0)))

(defun ram-search-reset (search machine)
  "Initialize SEARCH with all candidate addresses from MACHINE's current WRAM (+ optional HRAM).
Returns the initial candidate count."
  (multiple-value-bind (main-buf hram-buf) (%ram-search-read-slices search machine)
    (let* ((w (ram-search-width search))
           (lo (%ram-search-start search))
           (hi (%ram-search-end search))
           (step-end (if (eq w :u16) (1- hi) hi))
           (main-cnt (max 0 (1+ (- step-end lo))))
           (hram-end (if (eq w :u16) (1- +gbc-hram-end+) +gbc-hram-end+))
           (hram-cnt (if hram-buf (max 0 (1+ (- hram-end +gbc-hram-start+))) 0))
           (total (+ main-cnt hram-cnt))
           (addrs (make-array total :element-type '(unsigned-byte 16)))
           (vals  (make-array total :element-type '(unsigned-byte 16)))
           (prevs (make-array total :element-type '(unsigned-byte 16)))
           (idx 0))
      (loop for addr from lo to step-end
            for v = (%ram-search-read-value-from-slices addr w lo hi main-buf hram-buf)
            do (setf (aref addrs idx) addr
                     (aref vals idx) v
                     (aref prevs idx) v)
               (incf idx))
      (when hram-buf
        (loop for addr from +gbc-hram-start+ to hram-end
              for v = (%ram-search-read-value-from-slices addr w lo hi main-buf hram-buf)
              do (setf (aref addrs idx) addr
                       (aref vals idx) v
                       (aref prevs idx) v)
                 (incf idx)))
      (setf (%ram-search-addresses search) addrs
            (%ram-search-values search) vals
            (%ram-search-prev-values search) prevs
            (%ram-search-count search) idx
            (%ram-search-initialized-p search) t)
      idx)))

(defun %normalize-ram-search-op (op)
  (cond
    ((member op '(:equal :not-equal :greater :less :changed :unchanged :increased :decreased))
     op)
    ((or (stringp op) (symbolp op))
     (let ((s (string-downcase (if (stringp op) op (symbol-name op)))))
       (cond
         ((or (string= s "equal") (string= s "==") (string= s "=")) :equal)
         ((or (string= s "not-equal") (string= s "not_equal") (string= s "!=") (string= s "/=")) :not-equal)
         ((or (string= s "greater") (string= s ">")) :greater)
         ((or (string= s "less") (string= s "<")) :less)
         ((or (string= s "changed") (string= s "chg")) :changed)
         ((or (string= s "unchanged") (string= s "same")) :unchanged)
         ((or (string= s "increased") (string= s "inc")) :increased)
         ((or (string= s "decreased") (string= s "dec")) :decreased)
         (t (error "Unknown RAM search op ~S" op)))))
    (t (error "Unknown RAM search op ~S" op))))

(defun ram-search-filter (search machine op &optional value)
  "Filter SEARCH candidates against MACHINE's live RAM using OP:
  :equal :not-equal :greater :less (comparing current value against VALUE)
  :changed :unchanged :increased :decreased (comparing current value against previous snapshot).
Returns the narrowed candidate count."
  (let ((norm-op (%normalize-ram-search-op op)))
    (when (and (member norm-op '(:equal :not-equal :greater :less))
               (not (integerp value)))
      (error "RAM search op ~S requires an integer VALUE, got ~S" norm-op value))
    (unless (%ram-search-initialized-p search)
      (ram-search-reset search machine))
    (multiple-value-bind (main-buf hram-buf) (%ram-search-read-slices search machine)
      (let* ((w (ram-search-width search))
             (lo (%ram-search-start search))
             (hi (%ram-search-end search))
             (addrs (%ram-search-addresses search))
             (vals (%ram-search-values search))
             (prevs (%ram-search-prev-values search))
             (cnt (%ram-search-count search))
             (target (if (integerp value)
                         (logand value (if (eq w :u8) #xFF #xFFFF))
                         0))
             (out 0))
        (dotimes (i cnt)
          (let* ((addr (aref addrs i))
                 (prev (aref vals i))
                 (cur (%ram-search-read-value-from-slices addr w lo hi main-buf hram-buf))
                 (keep (ecase norm-op
                         (:equal     (= cur target))
                         (:not-equal (/= cur target))
                         (:greater   (> cur target))
                         (:less      (< cur target))
                         (:changed   (/= cur prev))
                         (:unchanged (= cur prev))
                         (:increased (> cur prev))
                         (:decreased (< cur prev)))))
            (when keep
              (setf (aref addrs out) addr
                    (aref prevs out) prev
                    (aref vals out) cur)
              (incf out))))
        (setf (%ram-search-count search) out)
        out))))

(defun ram-search-results (search &key (limit 64))
  "Return up to LIMIT candidate plists `(:address A :value V :prev P)` from SEARCH."
  (let* ((cnt (%ram-search-count search))
         (n (if (and limit (>= limit 0)) (min cnt limit) cnt))
         (addrs (%ram-search-addresses search))
         (vals (%ram-search-values search))
         (prevs (%ram-search-prev-values search)))
    (loop for i from 0 below n
          collect (list :address (aref addrs i)
                        :value (aref vals i)
                        :prev (aref prevs i)))))

;;; ---------------------------------------------------------------------------
;;; 3. Live RAM Watch List (`gbc-ram-watch`)
;;; ---------------------------------------------------------------------------

(defclass gbc-ram-watch ()
  ((entries :initform nil :accessor %ram-watch-entries)))

(defmethod print-object ((w gbc-ram-watch) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~D watched addresses" (length (%ram-watch-entries w)))))

(defun make-gbc-ram-watch ()
  "Create an empty GBC-RAM-WATCH tracker."
  (make-instance 'gbc-ram-watch))

(defun ram-watch-add (watch address &key label (width :u8))
  "Add or update ADDRESS in WATCH with optional LABEL and WIDTH (:U8 or :U16)."
  (let* ((addr (logand address #xFFFF))
         (w (%normalize-ram-width width))
         (lbl (if (and label (plusp (length (string label))))
                  (string label)
                  (format nil "$~4,'0X" addr)))
         (existing (find addr (%ram-watch-entries watch)
                         :key (lambda (e) (getf e :address))
                         :test #'=)))
    (if existing
        (progn
          (setf (getf existing :label) lbl
                (getf existing :width) w)
          existing)
        (let ((entry (list :address addr :label lbl :width w)))
          (setf (%ram-watch-entries watch)
                (append (%ram-watch-entries watch) (list entry)))
          entry))))

(defun ram-watch-remove (watch address)
  "Remove ADDRESS from WATCH. Returns T if an entry was removed, NIL otherwise."
  (let* ((addr (logand address #xFFFF))
         (before (length (%ram-watch-entries watch))))
    (setf (%ram-watch-entries watch)
          (remove addr (%ram-watch-entries watch)
                  :key (lambda (e) (getf e :address))
                  :test #'=))
    (< (length (%ram-watch-entries watch)) before)))

(defun ram-watch-entries (watch)
  "Return a fresh list of watch entry plists `(:address A :label L :width W)`."
  (mapcar #'copy-list (%ram-watch-entries watch)))

(defun ram-watch-read-all (watch machine)
  "Read live values for all entries in WATCH from MACHINE.
Returns a list of plists `(:address A :label L :width W :value V)`."
  (loop for entry in (%ram-watch-entries watch)
        for addr = (getf entry :address)
        for w = (getf entry :width)
        for val = (if (eq w :u16)
                      (gbc-read-u16 machine addr)
                      (gbc-read-u8 machine addr))
        collect (list :address addr
                      :label (getf entry :label)
                      :width w
                      :value val)))

;;; ---------------------------------------------------------------------------
;;; 4. Fast-Forward Rate Helpers
;;; ---------------------------------------------------------------------------

(defparameter *gbc-fast-forward-rates* #(1 2 4)
  "Supported GBC Studio fast-forward step multipliers.")

(defvar *%machine-ff-rates*
  (make-hash-table :test #'eq :weakness :key)
  "Weak per-machine fast-forward multiplier table (values in *GBC-FAST-FORWARD-RATES*).")

(defun %normalize-ff-rate (rate)
  (cond
    ((integerp rate)
     (cond
       ((<= rate 1) 1)
       ((<= rate 2) 2)
       (t 4)))
    ((or (null rate) (eq rate :normal) (eq rate :1x)) 1)
    ((eq rate :2x) 2)
    ((or (eq rate :4x) (eq rate :fast)) 4)
    (t 1)))

(defun gbc-fast-forward-multiplier (machine-or-rate)
  "Return the active fast-forward multiplier (1, 2, or 4) for MACHINE-OR-RATE.
Accepts a GBC-MACHINE, GBC-STUDIO-APP, integer rate, or keyword (:1x/:2x/:4x/:normal)."
  (cond
    ((typep machine-or-rate 'gbc-machine)
     (gethash machine-or-rate *%machine-ff-rates* 1))
    ((and (boundp '*active-gbc-studio*)
          (typep machine-or-rate 'gbc-studio-app))
     (let ((m (studio-machine machine-or-rate)))
       (if m (gethash m *%machine-ff-rates* 1) 1)))
    (t (%normalize-ff-rate machine-or-rate))))

(defun (setf gbc-fast-forward-multiplier) (rate machine-or-app)
  (let* ((norm (%normalize-ff-rate rate))
         (m (if (typep machine-or-app 'gbc-machine)
                machine-or-app
                (and (typep machine-or-app 'gbc-studio-app)
                     (studio-machine machine-or-app)))))
    (when m
      (setf (gethash m *%machine-ff-rates*) norm))
    norm))

;;; ---------------------------------------------------------------------------
;;; 5. Motif Widget: UI-GBC-RAM-SEARCH-VIEW (0-B Idle Allocation)
;;; ---------------------------------------------------------------------------

(defconstant +pd-max-cand-rows+  10)
(defconstant +pd-max-watch-rows+ 6)

(defparameter *pd-layer-pill-labels* #("BG" "OBJ" "WIN"))
(defparameter *pd-layer-pill-bits*   #(1 2 4))
(defparameter *pd-action-btn-labels* #("RESET" "CHG" "INC" "DEC" "=="))
(defparameter *pd-action-btn-ops*    #(:reset :changed :increased :decreased :unchanged))

(defclass ui-gbc-ram-search-view (ui-node)
  ((app               :initarg :app     :initform nil :reader %pd-view-app)
   (machine           :initarg :machine :initform nil :accessor %pd-view-machine)
   (search            :initarg :search  :initform nil :accessor %pd-view-search)
   (watch             :initarg :watch   :initform nil :accessor %pd-view-watch)
   (dirty-p           :initform t       :accessor %pd-view-dirty-p)
   (cached-rev        :initform -1      :accessor %pd-view-cached-rev)
   (cached-layer-mask :initform +gbc-layer-all+ :accessor %pd-view-layer-mask)
   (cached-summary    :initform "RAM Search: idle (click RESET)" :accessor %pd-view-summary)
   (cached-cand-count :initform 0       :accessor %pd-view-cand-count)
   (cached-cand-lines :initform (make-array +pd-max-cand-rows+ :initial-element "")
                      :reader %pd-view-cand-lines)
   (cached-cand-addrs :initform (make-array +pd-max-cand-rows+ :element-type 'fixnum :initial-element 0)
                      :reader %pd-view-cand-addrs)
   (cached-watch-count :initform 0      :accessor %pd-view-watch-count)
   (cached-watch-lines :initform (make-array +pd-max-watch-rows+ :initial-element "")
                       :reader %pd-view-watch-lines)
   (cached-watch-addrs :initform (make-array +pd-max-watch-rows+ :element-type 'fixnum :initial-element 0)
                       :reader %pd-view-watch-addrs))
  (:default-initargs :focusable-p t :min-w 260 :min-h 240 :weight 1)
  (:documentation "Motif Power Debugger widget with PPU BG/OBJ/WIN toggle pills, RAM Search controls, live candidates & watch rows, and 0-B idle render."))

(defmethod initialize-instance :after ((node ui-gbc-ram-search-view) &key)
  (unless (%pd-view-search node)
    (setf (%pd-view-search node) (make-gbc-ram-search)))
  (unless (%pd-view-watch node)
    (setf (%pd-view-watch node) (make-gbc-ram-watch))))

(defun %pd-view-active-machine (node)
  (or (%pd-view-machine node)
      (let ((app (%pd-view-app node)))
        (and app (fboundp 'studio-machine) (funcall 'studio-machine app)))))

(defun %pd-view-current-rev (node)
  (let ((app (%pd-view-app node)))
    (if (and app (fboundp '%studio-state-revision))
        (funcall '%studio-state-revision app)
        0)))

(defun %pd-view-rebuild-cache (node)
  "Recompute cached strings & layer mask ONLY when state revision or user interaction changes."
  (let* ((m (%pd-view-active-machine node))
         (srch (%pd-view-search node))
         (watch (%pd-view-watch node))
         (cand-lines (%pd-view-cand-lines node))
         (cand-addrs (%pd-view-cand-addrs node))
         (watch-lines (%pd-view-watch-lines node))
         (watch-addrs (%pd-view-watch-addrs node)))
    (setf (%pd-view-layer-mask node)
          (if (and m (gbc-open-p m)) (gbc-layer-mask m) +gbc-layer-all+))
    (setf (%pd-view-summary node)
          (if (%ram-search-initialized-p srch)
              (format nil "Search (~A): ~D candidates"
                      (ram-search-width srch) (ram-search-count srch))
              (format nil "Search (~A): press RESET to scan WRAM+HRAM"
                      (ram-search-width srch))))
    ;; Candidate rows
    (let* ((res (ram-search-results srch :limit +pd-max-cand-rows+))
           (n 0))
      (dolist (row res)
        (when (< n +pd-max-cand-rows+)
          (let ((addr (getf row :address))
                (val (getf row :value))
                (prev (getf row :prev)))
            (setf (aref cand-addrs n) addr
                  (svref cand-lines n)
                  (if (eq (ram-search-width srch) :u16)
                      (format nil "$~4,'0X  val=$~4,'0X (~D)  prev=$~4,'0X" addr val val prev)
                      (format nil "$~4,'0X  val=$~2,'0X (~3D)  prev=$~2,'0X" addr val val prev)))
            (incf n))))
      (setf (%pd-view-cand-count node) n))
    ;; Watch rows
    (let ((n 0))
      (when (and m (gbc-open-p m))
        (dolist (row (ram-watch-read-all watch m))
          (when (< n +pd-max-watch-rows+)
            (let ((addr (getf row :address))
                  (lbl (getf row :label))
                  (val (getf row :value))
                  (w (getf row :width)))
              (setf (aref watch-addrs n) addr
                    (svref watch-lines n)
                    (if (eq w :u16)
                        (format nil "~A ($~4,'0X) = $~4,'0X (~D)" lbl addr val val)
                        (format nil "~A ($~4,'0X) = $~2,'0X (~D)" lbl addr val val)))
              (incf n)))))
      (setf (%pd-view-watch-count node) n))))

(defun %pd-view-ensure-cache (node)
  (let ((rev (%pd-view-current-rev node)))
    (when (or (%pd-view-dirty-p node)
              (/= (the fixnum rev) (the fixnum (%pd-view-cached-rev node))))
      (%pd-view-rebuild-cache node)
      (setf (%pd-view-cached-rev node) rev
            (%pd-view-dirty-p node) nil)))
  nil)

(defmethod ui-measure ((node ui-gbc-ram-search-view) w h)
  (declare (ignore w h))
  (values 260 240))

(defmethod ui-render ((node ui-gbc-ram-search-view) canvas theme root)
  (%pd-view-ensure-cache node)
  (let* ((dx (ui-draw-x node root))
         (dy (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (cr (theme-chrome-ramp theme))
         (ar (theme-active-ramp theme))
         (pad 6)
         (mask (%pd-view-layer-mask node))
         (y (+ dy pad)))
    (declare (type fixnum dx dy w h pad mask y))
    ;; Outer sunken Motif panel
    (paint-bevel canvas dx dy w h (theme-well-base theme)
                 (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                 :bevel 2 :sunken-p t)
    (with-widget-clip (canvas (+ dx 2) (+ dy 2) (max 0 (- w 4)) (max 0 (- h 4)))
      ;; Row 1: PPU Layer Toggle Pills (BG / OBJ / WIN)
      (canvas-draw-text canvas "PPU:" (+ dx pad) (+ y 4) (theme-syn-kw theme) :font :ui-small)
      (dotimes (i 3)
        (let* ((px (+ dx pad 38 (* i 54)))
               (pw 48)
               (ph 20)
               (bit (svref *pd-layer-pill-bits* i))
               (on-p (logtest mask bit))
               (pill-bg (if on-p (theme-ok-bg theme) (bevel-ramp-base cr)))
               (pill-fg (if on-p (auto-contrast-fg pill-bg) (theme-chrome-muted-fg theme))))
          (paint-bevel canvas px y pw ph
                       pill-bg
                       (if on-p (bevel-ramp-hi ar) (bevel-ramp-hi cr))
                       (if on-p (bevel-ramp-lo ar) (bevel-ramp-lo cr))
                       :bevel 1 :sunken-p (not on-p))
          (canvas-draw-text canvas (svref *pd-layer-pill-labels* i)
                            (+ px 10) (+ y 3) pill-fg :font :mono-small)))
      ;; Wave 7 cross-tool RAM promotion pills (->DATA / ->WP)
      (when (> w 320)
        (let ((x-data (+ dx pad 204))
              (x-wp   (+ dx pad 264)))
          (paint-bevel canvas x-data y 54 20
                       (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                       :bevel 1 :sunken-p nil)
          (canvas-draw-text canvas "->DATA" (+ x-data 4) (+ y 3) (bevel-ramp-fg cr) :font :mono-small)
          (paint-bevel canvas x-wp y 44 20
                       (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                       :bevel 1 :sunken-p nil)
          (canvas-draw-text canvas "->WP" (+ x-wp 6) (+ y 3) (bevel-ramp-fg cr) :font :mono-small)))
      (incf y 26)
      ;; Row 2: RAM Search Control Buttons (RESET / CHG / INC / DEC / ==)
      (dotimes (i 5)
        (let* ((bx (+ dx pad (* i 50)))
               (bw 46)
               (bh 20))
          (paint-bevel canvas bx y bw bh
                       (bevel-ramp-base cr) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                       :bevel 1 :sunken-p nil)
          (canvas-draw-text canvas (svref *pd-action-btn-labels* i)
                            (+ bx 5) (+ y 3) (bevel-ramp-fg cr) :font :mono-small)))
      (incf y 26)
      ;; Row 3: Cached summary
      (canvas-draw-text canvas (%pd-view-summary node) (+ dx pad) y
                        (theme-warn-fg theme) :font :mono-small)
      (incf y 16)
      ;; Candidates list
      (let ((cand-lines (%pd-view-cand-lines node))
            (cand-cnt (%pd-view-cand-count node)))
        (dotimes (i cand-cnt)
          (when (< (+ y 14) (+ dy h -4))
            (canvas-draw-text canvas (svref cand-lines i) (+ dx pad 2) y
                              (theme-well-fg theme) :font :mono-small)
            (incf y 14))))
      ;; Watch section
      (when (< (+ y 18) (+ dy h -4))
        (incf y 4)
        (canvas-draw-text canvas "Watch:" (+ dx pad) y (theme-syn-kw theme) :font :ui-small)
        (incf y 15)
        (let ((watch-lines (%pd-view-watch-lines node))
              (watch-cnt (%pd-view-watch-count node)))
          (dotimes (i watch-cnt)
            (when (< (+ y 14) (+ dy h -4))
              (canvas-draw-text canvas (svref watch-lines i) (+ dx pad 2) y
                                (theme-ok-fg theme) :font :mono-small)
              (incf y 14))))))))

(defmethod ui-handle-pointer ((node ui-gbc-ram-search-view) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let* ((lx (- x (ui-x node)))
           (ly (- y (ui-y node)))
           (pad 6)
           (m (%pd-view-active-machine node))
           (srch (%pd-view-search node))
           (watch (%pd-view-watch node)))
      (when (and m (gbc-open-p m))
        ;; Row 1: PPU Layer Toggle Pills (y in [6..26))
        (when (and (<= pad ly) (< ly (+ pad 20)))
          (dotimes (i 3)
            (let ((px (+ pad 38 (* i 54))))
              (when (and (<= px lx) (< lx (+ px 48)))
                (gbc-toggle-layer m (svref *pd-layer-pill-bits* i))
                (setf (%pd-view-dirty-p node) t)
                (ui-invalidate node)
                (return-from ui-handle-pointer t))))
          ;; Wave 7 cross-tool promotion buttons: ->DATA and ->WP
          (let* ((app (%pd-view-app node))
                 (target-addr (cond
                                ((plusp (%pd-view-watch-count node))
                                 (aref (%pd-view-watch-addrs node) 0))
                                ((plusp (%pd-view-cand-count node))
                                 (aref (%pd-view-cand-addrs node) 0))
                                (t nil)))
                 (x-data (+ pad 204))
                 (x-wp   (+ pad 264)))
            (when (and app target-addr)
              (cond
                ((and (<= x-data lx) (< lx (+ x-data 54)))
                 (let* ((pkg (find-package :generix.chroma))
                        (fn (and pkg (find-symbol "CHROMA-PROMOTE-RAM-TO-DATA" pkg))))
                   (when (and fn (fboundp fn))
                     (funcall (fdefinition fn) app target-addr :type (ram-search-width srch))))
                 (return-from ui-handle-pointer t))
                ((and (<= x-wp lx) (< lx (+ x-wp 44)))
                 (let* ((pkg (find-package :generix.chroma))
                        (fn (and pkg (find-symbol "CHROMA-PROMOTE-RAM-TO-WATCHPOINT" pkg))))
                   (when (and fn (fboundp fn))
                     (funcall (fdefinition fn) app target-addr
                              :length (if (eq (ram-search-width srch) :u16) 2 1))))
                 (return-from ui-handle-pointer t))))))
        ;; Row 2: RAM Search Action Buttons (y in [32..52))
        (let ((row2 (+ pad 26)))
          (when (and (<= row2 ly) (< ly (+ row2 20)))
            (dotimes (i 5)
              (let ((bx (+ pad (* i 50))))
                (when (and (<= bx lx) (< lx (+ bx 46)))
                  (let ((op (svref *pd-action-btn-ops* i)))
                    (if (eq op :reset)
                        (ram-search-reset srch m)
                        (ram-search-filter srch m op)))
                  (setf (%pd-view-dirty-p node) t)
                  (ui-invalidate node)
                  (return-from ui-handle-pointer t))))))
        ;; Candidate rows (click to add to watch)
        (let ((cand-y (+ pad 68))
              (cand-cnt (%pd-view-cand-count node)))
          (when (and (plusp cand-cnt)
                     (<= cand-y ly)
                     (< ly (+ cand-y (* cand-cnt 14))))
            (let* ((idx (floor (- ly cand-y) 14))
                   (addr (aref (%pd-view-cand-addrs node) idx)))
              (ram-watch-add watch addr :width (ram-search-width srch))
              (setf (%pd-view-dirty-p node) t)
              (ui-invalidate node)
              (return-from ui-handle-pointer t))))))))

;;; ---------------------------------------------------------------------------
;;; 6. MCP Tools: `gbc_ram_search` & `gbc_ppu_layers`
;;; ---------------------------------------------------------------------------

(defvar *%mcp-ram-searches*
  (make-hash-table :test #'eq :weakness :key)
  "Weak per-machine GBC-RAM-SEARCH instances for stateful `gbc_ram_search` MCP sessions.")

(defun %pd-jobj (&rest pairs)
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash (if (stringp k) k (string-downcase (symbol-name k))) ht) v))
    ht))

(defun %pd-jarr (&rest elements)
  (coerce elements 'vector))

(defun %pd-jbool (val)
  (if val t :false))

(defun %pd-schema-obj (props &key required)
  (let ((ht (%pd-jobj "type" "object" "properties" props)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %pd-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (if (and found-p (not (null v))) v default))
      default))

(defun %pd-arg-present-p (args key)
  (and (hash-table-p args)
       (multiple-value-bind (v found-p) (gethash key args)
         (declare (ignore v))
         found-p)))

(defun %pd-json-bool-true-p (val)
  (and val (not (eq val :false))))

(defun %tool-gbc-ram-search (m args)
  (let* ((action-str (string-downcase (string (%pd-arg args "action" "results"))))
         (width-arg (%pd-arg args "width" nil))
         (limit (%pd-arg args "limit" 64))
         (srch (gethash m *%mcp-ram-searches*)))
    (cond
      ((string= action-str "reset")
       (let* ((w (%normalize-ram-width (or width-arg :u8)))
              (start (%pd-arg args "start" #xC000))
              (end (%pd-arg args "end" #xDFFF))
              (inc-hram (if (%pd-arg-present-p args "include_hram")
                            (%pd-json-bool-true-p (gethash "include_hram" args))
                            t)))
         (setf srch (make-gbc-ram-search :width w :start start :end end :include-hram-p inc-hram)
               (gethash m *%mcp-ram-searches*) srch)
         (ram-search-reset srch m)))
      ((string= action-str "filter")
       (unless srch
         (setf srch (make-gbc-ram-search :width (%normalize-ram-width (or width-arg :u8)))
               (gethash m *%mcp-ram-searches*) srch)
         (ram-search-reset srch m))
       (let ((op (%pd-arg args "op" nil))
             (val (%pd-arg args "value" nil)))
         (unless op
           (error "gbc_ram_search action='filter' requires 'op'."))
         (ram-search-filter srch m op val)))
      ((string= action-str "results")
       (unless srch
         (setf srch (make-gbc-ram-search :width (%normalize-ram-width (or width-arg :u8)))
               (gethash m *%mcp-ram-searches*) srch)
         (ram-search-reset srch m)))
      (t
       (error "Unknown gbc_ram_search action ~S (expected reset|filter|results)" action-str)))
    (let* ((res (ram-search-results srch :limit (if (integerp limit) limit 64)))
           (arr (coerce
                 (mapcar (lambda (row)
                           (let ((addr (getf row :address)))
                             (%pd-jobj "address" addr
                                       "address_hex" (format nil "$~4,'0X" addr)
                                       "value" (getf row :value)
                                       "prev" (getf row :prev))))
                         res)
                 'vector)))
      (%pd-jobj "action" action-str
                "width" (string-downcase (symbol-name (ram-search-width srch)))
                "count" (ram-search-count srch)
                "results" arr))))

(defun %tool-gbc-ppu-layers (m args)
  (let ((mask (gbc-layer-mask m))
        (changed nil))
    (when (%pd-arg-present-p args "bg")
      (setf mask (if (%pd-json-bool-true-p (gethash "bg" args))
                     (logior mask +gbc-layer-bg+)
                     (logand mask (lognot +gbc-layer-bg+)))
            changed t))
    (when (%pd-arg-present-p args "obj")
      (setf mask (if (%pd-json-bool-true-p (gethash "obj" args))
                     (logior mask +gbc-layer-obj+)
                     (logand mask (lognot +gbc-layer-obj+)))
            changed t))
    (when (%pd-arg-present-p args "window")
      (setf mask (if (%pd-json-bool-true-p (gethash "window" args))
                     (logior mask +gbc-layer-window+)
                     (logand mask (lognot +gbc-layer-window+)))
            changed t))
    (when changed
      (setf (gbc-layer-mask m) mask))
    (let ((final (gbc-layer-mask m)))
      (%pd-jobj "mask" final
                "bg" (%pd-jbool (logtest final +gbc-layer-bg+))
                "obj" (%pd-jbool (logtest final +gbc-layer-obj+))
                "window" (%pd-jbool (logtest final +gbc-layer-window+))))))

(defun register-gbc-power-debug-mcp-tools ()
  "Register Wave 4 Power Debugger MCP tools (`gbc_ram_search`, `gbc_ppu_layers`)."
  (when (fboundp 'register-gbc-mcp-tool)
    (funcall 'register-gbc-mcp-tool
             "gbc_ram_search"
             "Cheat-Engine-style RAM search over WRAM ($C000..$DFFF) and HRAM ($FF80..$FFFE): reset snapshot, filter candidates (:equal/:not-equal/:greater/:less/:changed/:unchanged/:increased/:decreased), or read current results."
             (%pd-schema-obj
              (%pd-jobj "action" (%pd-jobj "type" "string"
                                           "enum" (%pd-jarr "reset" "filter" "results")
                                           "default" "results"
                                           "description" "Operation: reset, filter, or results.")
                        "op" (%pd-jobj "type" "string"
                                       "enum" (%pd-jarr "equal" "not-equal" "greater" "less"
                                                        "changed" "unchanged" "increased" "decreased")
                                       "description" "Comparison operator when action='filter'.")
                        "value" (%pd-jobj "type" "integer"
                                          "description" "Target value for equal/not-equal/greater/less filters.")
                        "width" (%pd-jobj "type" "string"
                                          "enum" (%pd-jarr "u8" "u16")
                                          "default" "u8"
                                          "description" "Candidate width (u8 or u16).")
                        "start" (%pd-jobj "type" "integer" "default" #xC000
                                          "description" "Start address for reset (default $C000).")
                        "end" (%pd-jobj "type" "integer" "default" #xDFFF
                                        "description" "End address for reset (default $DFFF).")
                        "include_hram" (%pd-jobj "type" "boolean" "default" t
                                                 "description" "Include HRAM $FF80..$FFFE on reset.")
                        "limit" (%pd-jobj "type" "integer" "minimum" 1 "maximum" 512 "default" 64
                                          "description" "Maximum candidate rows to return.")))
             #'%tool-gbc-ram-search)
    (funcall 'register-gbc-mcp-tool
             "gbc_ppu_layers"
             "Query or toggle Game Boy Color PPU rendering layers (BG, OBJ sprites, Window)."
             (%pd-schema-obj
              (%pd-jobj "bg" (%pd-jobj "type" "boolean"
                                       "description" "Enable (true) or disable (false) background rendering.")
                        "obj" (%pd-jobj "type" "boolean"
                                        "description" "Enable (true) or disable (false) sprite/OBJ rendering.")
                        "window" (%pd-jobj "type" "boolean"
                                           "description" "Enable (true) or disable (false) window layer bit.")))
             #'%tool-gbc-ppu-layers))
  '("gbc_ram_search" "gbc_ppu_layers"))

(defun unregister-gbc-power-debug-mcp-tools ()
  "Unregister Wave 4 Power Debugger MCP tools."
  (when (fboundp 'unregister-gbc-mcp-tool)
    (funcall 'unregister-gbc-mcp-tool "gbc_ram_search")
    (funcall 'unregister-gbc-mcp-tool "gbc_ppu_layers"))
  t)

(when (fboundp 'register-gbc-mcp-tool)
  (register-gbc-power-debug-mcp-tools))
