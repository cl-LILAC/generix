;;;; Lockstep ROM Diff Workbench (`DIFF`) & Wave 6 ROM-Hacking MCP Tools
;;;; for CHROMA (Wave 6 Track 4).
;;;;
;;;; Provides:
;;;;   - CHROMA-DIFF-ROM-VS-SOURCE: dumps live ROM + compiles CHROMA source into
;;;;     temporary .gbc files without clobbering *ACTIVE-CHROMA-PROGRAM*, runs
;;;;     GBC:GBC-LOCKSTEP-DIFF, and cleans up temp files in UNWIND-PROTECT.
;;;;   - UI-CHROMA-LOCKSTEP-VIEW: Motif ui-node with 30F/60F/120F/240F frame
;;;;     presets, SNAP BASE / RUN DIFF / DIFF LIFTED actions, color-coded
;;;;     IDENTICAL / DIVERGED / IDLE banner, framebuffer hashes, ROM/CPU/WRAM
;;;;     diff tables, and strictly 0-B idle allocation.
;;;;   - REGISTER-CHROMA-HACK-MCP-TOOLS / UNREGISTER-CHROMA-HACK-MCP-TOOLS:
;;;;     auto-registers `chroma_patch_rom` and `chroma_verify_lift` (40 total
;;;;     MCP tools), resolving Track 2/3 functions dynamically via FBOUNDP with
;;;;     self-contained fallbacks so load order is always safe.

(in-package #:generix.chroma)

;;; ---------------------------------------------------------------------------
;;; 1. Isolated CHROMA Source Compilation & Lockstep ROM Diff Engine
;;; ---------------------------------------------------------------------------

(defvar *%ls-temp-counter* 0
  "Monotonic counter for unique temporary lockstep .gbc file paths.")

(defun %ls-read-live-rom (machine)
  "Read the full live ROM byte vector from MACHINE."
  (unless (and machine (gbc:gbc-open-p machine))
    (error 'chroma-error :format-control "Lockstep diff requires an open GBC machine."))
  (let ((sz (gbc:gbc-region-size machine :rom)))
    (unless (plusp sz)
      (error 'chroma-error :format-control "No ROM loaded on GBC machine."))
    (gbc:gbc-read-region machine :rom 0 sz)))

(defun %ls-write-octets (path octets)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output
                            :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out))
  path)

(defun %ls-read-file-octets (path)
  (with-open-file (in path :direction :input :element-type '(unsigned-byte 8))
    (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(defun %ls-read-file-string (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((buf (make-string (file-length in))))
      (let ((n (read-sequence buf in)))
        (if (= n (length buf)) buf (subseq buf 0 n))))))

(defun %ls-fnv1a-32 (octets)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((h #x811C9DC5))
    (declare (type (unsigned-byte 32) h))
    (loop for i from 0 below (length octets)
          do (setf h (logand (* (logxor h (aref octets i)) #x01000193) #xFFFFFFFF)))
    h))

(defun %ls-compile-chroma-source-isolated (chroma-source)
  "Compile CHROMA-SOURCE (Lisp source string, pathname, chroma-program, or raw u8 ROM)
into a (simple-array (unsigned-byte 8) (*)) ROM vector WITHOUT clobbering
*ACTIVE-CHROMA-PROGRAM*, *CURRENT-PROGRAM*, *CURRENT-SECTION*, or *CHROMA-PROGRAMS*."
  (cond
    ;; Already raw ROM octets
    ((typep chroma-source '(simple-array (unsigned-byte 8) (*)))
     chroma-source)
    ;; Already a CHROMA-PROGRAM instance
    ((typep chroma-source 'chroma-program)
     (let ((*active-chroma-program* *active-chroma-program*)
           (*current-program* nil)
           (*current-section* nil))
       (unless (program-rom-octets chroma-source)
         (assemble-program chroma-source))
       (program-rom-octets chroma-source)))
    ;; Pathname (.gb/.gbc raw ROM or .lisp CHROMA source)
    ((pathnamep chroma-source)
     (let ((ext (string-downcase (or (pathname-type chroma-source) ""))))
       (if (member ext '("gb" "gbc") :test #'string=)
           (%ls-read-file-octets chroma-source)
           (%ls-compile-chroma-source-isolated (%ls-read-file-string chroma-source)))))
    ;; String (either CHROMA Lisp source text or an existing file path)
    ((stringp chroma-source)
     (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) chroma-source)))
       (when (and (plusp (length trimmed))
                  (not (char= (char trimmed 0) #\())
                  (not (char= (char trimmed 0) #\;))
                  (ignore-errors (probe-file trimmed)))
         (return-from %ls-compile-chroma-source-isolated
           (%ls-compile-chroma-source-isolated (pathname trimmed)))))
     ;; Evaluate Lisp forms cleanly in isolated dynamic state
     (let ((saved-active *active-chroma-program*)
           (saved-prog-keys (make-hash-table :test #'equal))
           (defined-builder nil)
           (last-val nil))
       (maphash (lambda (k v) (setf (gethash k saved-prog-keys) v)) *chroma-programs*)
       (unwind-protect
            (let ((*active-chroma-program* saved-active)
                  (*current-program* nil)
                  (*current-section* nil)
                  (*package* (find-package :generix.chroma)))
              (with-input-from-string (in chroma-source)
                (loop for form = (read in nil :%ls-eof%)
                      until (eq form :%ls-eof%)
                      do (when (and (consp form)
                                    (symbolp (car form))
                                    (string-equal (symbol-name (car form)) "DEFCHROMA-PROGRAM")
                                    (symbolp (second form)))
                           (setf defined-builder (second form)))
                         (setf last-val (eval form))))
              (let ((prog (cond
                            ((typep last-val 'chroma-program) last-val)
                            ((and defined-builder (fboundp defined-builder))
                             (funcall defined-builder))
                            (t
                             (error 'chroma-error
                                    :format-control "CHROMA source did not define or return a CHROMA-PROGRAM.")))))
                (unless (typep prog 'chroma-program)
                  (error 'chroma-error
                         :format-control "Expected CHROMA-PROGRAM from source, got ~S."
                         :format-arguments (list prog)))
                (unless (program-rom-octets prog)
                  (assemble-program prog))
                (let* ((rom (program-rom-octets prog))
                       (copy (make-array (length rom) :element-type '(unsigned-byte 8))))
                  (replace copy rom)
                  copy)))
         ;; Restore *active-chroma-program* and remove temporary *chroma-programs* entries
         (setf *active-chroma-program* saved-active)
         (let ((to-remove nil))
           (maphash (lambda (k v)
                      (declare (ignore v))
                      (multiple-value-bind (old-v existed-p) (gethash k saved-prog-keys)
                        (if existed-p
                            (setf (gethash k *chroma-programs*) old-v)
                            (push k to-remove))))
                    *chroma-programs*)
           (dolist (k to-remove)
             (remhash k *chroma-programs*))))))
    (t
     (error 'chroma-error
            :format-control "Unsupported CHROMA-SOURCE for lockstep diff: ~S"
            :format-arguments (list chroma-source)))))

(defun chroma-diff-rom-vs-source (machine chroma-source &key (frames 30) input-schedule (model nil))
  "Dump MACHINE's current ROM to a temporary .gbc file, compile CHROMA-SOURCE
into a second temporary .gbc file (without clobbering *ACTIVE-CHROMA-PROGRAM*),
run GBC:GBC-LOCKSTEP-DIFF across FRAMES frames, clean up both temp files in
UNWIND-PROTECT, and return the full lockstep diff plist."
  (let* ((rom-a (%ls-read-live-rom machine))
         (rom-b (%ls-compile-chroma-source-isolated chroma-source))
         (pid (ignore-errors (sb-posix:getpid)))
         (seq (incf *%ls-temp-counter*))
         (path-a (pathname (format nil "/tmp/chroma-lockstep-~A-~D-a.gbc" (or pid 0) seq)))
         (path-b (pathname (format nil "/tmp/chroma-lockstep-~A-~D-b.gbc" (or pid 0) seq)))
         (eff-model (or model (gbc:gbc-model machine) :cgb-e)))
    (unwind-protect
         (progn
           (%ls-write-octets path-a rom-a)
           (%ls-write-octets path-b rom-b)
           (gbc:gbc-lockstep-diff path-a path-b
                                  :frames frames
                                  :input-schedule input-schedule
                                  :model eff-model))
      (ignore-errors (when (probe-file path-a) (delete-file path-a)))
      (ignore-errors (when (probe-file path-b) (delete-file path-b))))))

;;; ---------------------------------------------------------------------------
;;; 2. Motif Widget: UI-CHROMA-LOCKSTEP-VIEW (Strictly 0-B Idle)
;;; ---------------------------------------------------------------------------

(defparameter *%ls-preset-frames* #(30 60 120 240))
(defparameter *%ls-preset-labels* #("30F" "60F" "120F" "240F"))
(defparameter *%ls-action-labels* #("SNAP BASE" "RUN DIFF" "DIFF LIFTED"))

(defconstant +ls-color-identical+ #x22A848FF)
(defconstant +ls-color-diverged+  #xC8323CFF)
(defconstant +ls-color-idle+      #x4E5968FF)

(defclass ui-chroma-lockstep-view (generix.ui:ui-node)
  ((app                :initarg :app     :initform nil :reader lockstep-view-app)
   (machine            :initarg :machine :initform nil :accessor lockstep-view-machine)
   (frames             :initarg :frames  :initform 60  :accessor lockstep-view-frames)
   (on-diff            :initarg :on-diff :initform nil :accessor lockstep-view-on-diff)
   (baseline-rom       :initform nil     :accessor lockstep-view-baseline-rom)
   (last-diff          :initform nil     :accessor lockstep-view-last-diff)
   (verdict            :initform :idle   :accessor lockstep-view-verdict)
   ;; Pre-formatted cached strings (ONLY mutated on user action -> 0 B during ui-render & idle!)
   (cached-verdict-str :initform "IDLE"
                       :accessor %ls-cached-verdict-str)
   (cached-base-str    :initform "BASE: none"
                       :accessor %ls-cached-base-str)
   (cached-hash-str    :initform "FB A: --------  FB B: --------  ROM DIFFS: 0"
                       :accessor %ls-cached-hash-str)
   (cached-summary-str :initform "FRAMES: 0  BACKEND: --  CPU: 0  WRAM: 0"
                       :accessor %ls-cached-summary-str)
   (cached-cpu-lines   :initform #()     :accessor %ls-cached-cpu-lines)
   (cached-wram-lines  :initform #()     :accessor %ls-cached-wram-lines)
   (status-text        :initform "Click SNAP BASE or DIFF LIFTED to verify ROM equivalence"
                       :accessor lockstep-view-status-text))
  (:default-initargs :focusable-p t :min-w 360 :min-h 240 :weight 1)
  (:documentation "Motif Lockstep ROM Diff workbench with 30F/60F/120F/240F presets,
SNAP BASE, RUN DIFF, DIFF LIFTED, color-coded verdict banner, and 0-B idle allocation."))

(defun %ls-view-machine (node)
  (or (lockstep-view-machine node)
      (let ((app (lockstep-view-app node)))
        (when (and app (fboundp 'gbc:studio-machine))
          (gbc:studio-machine app)))
      (and (fboundp '%editor-resolve-machine)
           (%editor-resolve-machine nil))))

(defun %lockstep-preset-rect (node index)
  "Node-local (VALUES x y w h) for frame preset button INDEX (0..3 -> 30F, 60F, 120F, 240F)."
  (let* ((w (max 280 (generix.ui:ui-w node)))
         (btn-w 42)
         (gap 4)
         (total-w (+ (* 4 btn-w) (* 3 gap)))
         (x0 (max 116 (- w total-w 8))))
    (values (+ x0 (* index (+ btn-w gap))) 6 btn-w 20)))

(defun %lockstep-action-rect (node index)
  "Node-local (VALUES x y w h) for action button INDEX (0..2 -> SNAP BASE, RUN DIFF, DIFF LIFTED)."
  (let* ((pad 8)
         (gap 6)
         (w (max 240 (generix.ui:ui-w node)))
         (btn-w (max 68 (floor (- w (* 2 pad) (* 2 gap)) 3))))
    (values (+ pad (* index (+ btn-w gap))) 30 btn-w 22)))

(defun %ls-apply-diff-result (node diff &optional (label "Diff"))
  "Update NODE's verdict and pre-formatted display strings from DIFF plist."
  (let* ((eq-p (not (null (getf diff :equal-p))))
         (backend (or (getf diff :backend) :mock))
         (rom-diffs (or (getf diff :rom-diff-count) 0))
         (frames-run (or (getf diff :frames-run) 0))
         (first-diff (getf diff :first-diff-frame))
         (fb-a (or (getf diff :framebuffer-hash-a) 0))
         (fb-b (or (getf diff :framebuffer-hash-b) 0))
         (cpu-diffs (getf diff :cpu-diffs))
         (wram-count (or (getf diff :wram-diff-count) 0))
         (wram-diffs (getf diff :wram-diffs))
         ;; On :mock backend (no SM83 execution), surface ROM byte diffs as DIVERGED
         (effective-diverged-p (or (not eq-p)
                                   (and (eq backend :mock) (plusp rom-diffs))))
         (verdict (if effective-diverged-p :diverged :identical))
         (verdict-str (cond
                        ((not eq-p)
                         (format nil "DIVERGED @ F~D" (or first-diff frames-run)))
                        ((and (eq backend :mock) (plusp rom-diffs))
                         (format nil "DIVERGED (ROM: ~D B)" rom-diffs))
                        ((plusp rom-diffs)
                         "IDENTICAL (REFACTORED)")
                        (t "IDENTICAL")))
         (cpu-vec (coerce (loop for d in cpu-diffs
                                collect (format nil "~A: $~4,'0X vs $~4,'0X"
                                                (string-upcase (symbol-name (getf d :field)))
                                                (getf d :a) (getf d :b)))
                          'vector))
         (wram-vec (coerce (loop for d in wram-diffs
                                 collect (format nil "$~4,'0X: $~2,'0X vs $~2,'0X"
                                                 (+ #xC000 (logand (getf d :offset) #x1FFF))
                                                 (getf d :a) (getf d :b)))
                           'vector)))
    (setf (lockstep-view-last-diff node) diff
          (lockstep-view-verdict node) verdict
          (%ls-cached-verdict-str node) verdict-str
          (%ls-cached-hash-str node)
          (format nil "FB A: $~8,'0X  FB B: $~8,'0X  ROM DIFFS: ~D" fb-a fb-b rom-diffs)
          (%ls-cached-summary-str node)
          (format nil "FRAMES: ~D  BACKEND: ~A  CPU: ~D  WRAM: ~D"
                  frames-run (string-upcase (symbol-name backend))
                  (length cpu-diffs) wram-count)
          (%ls-cached-cpu-lines node) cpu-vec
          (%ls-cached-wram-lines node) wram-vec
          (lockstep-view-status-text node)
          (format nil "~A: ~A (~DF, ROM ~D B diff)" label verdict-str frames-run rom-diffs))
    (when (lockstep-view-on-diff node)
      (funcall (lockstep-view-on-diff node) node diff))
    (generix.ui:ui-invalidate node)
    diff))

(defun %lockstep-view-snap-base (node)
  "Capture current machine ROM octets as baseline A."
  (let ((m (%ls-view-machine node)))
    (unless (and m (gbc:gbc-open-p m))
      (setf (lockstep-view-status-text node) "No open GBC machine for SNAP BASE")
      (generix.ui:ui-invalidate node)
      (return-from %lockstep-view-snap-base nil))
    (let* ((rom (%ls-read-live-rom m))
           (copy (make-array (length rom) :element-type '(unsigned-byte 8))))
      (replace copy rom)
      (let ((h (%ls-fnv1a-32 copy)))
        (setf (lockstep-view-baseline-rom node) copy
              (%ls-cached-base-str node) (format nil "BASE: ~D B ($~8,'0X)" (length copy) h)
              (lockstep-view-status-text node)
              (format nil "Snapped baseline ROM (~D B, hash $~8,'0X)" (length copy) h))
        (generix.ui:ui-invalidate node)
        copy))))

(defun %lockstep-view-run-diff (node)
  "Lockstep-diff snapped baseline ROM A against live current ROM B."
  (let ((m (%ls-view-machine node))
        (base (lockstep-view-baseline-rom node)))
    (unless (and m (gbc:gbc-open-p m))
      (setf (lockstep-view-status-text node) "No open GBC machine for RUN DIFF")
      (generix.ui:ui-invalidate node)
      (return-from %lockstep-view-run-diff nil))
    (unless base
      (setf (lockstep-view-status-text node) "No baseline snapped — click SNAP BASE first")
      (generix.ui:ui-invalidate node)
      (return-from %lockstep-view-run-diff nil))
    (let* ((cur (%ls-read-live-rom m))
           (diff (gbc:gbc-lockstep-diff base cur
                                        :frames (lockstep-view-frames node)
                                        :model (gbc:gbc-model m))))
      (%ls-apply-diff-result node diff "RUN DIFF"))))

(defun %lockstep-view-diff-lifted (node &key (stage 2))
  "Lift active ROM at STAGE (default 2), compile in isolation, and lockstep-diff vs live ROM."
  (let ((m (%ls-view-machine node)))
    (unless (and m (gbc:gbc-open-p m))
      (setf (lockstep-view-status-text node) "No open GBC machine for DIFF LIFTED")
      (generix.ui:ui-invalidate node)
      (return-from %lockstep-view-diff-lifted nil))
    (let* ((rom (%ls-read-live-rom m))
           (raw-cdl (gbc:gbc-cdl-snapshot m))
           (cdl (if (plusp (length raw-cdl))
                    raw-cdl
                    (make-array (length rom) :element-type '(unsigned-byte 8) :initial-element 0)))
           (src (gbc:lift-rom-to-chroma rom cdl
                                        :program-name "lockstep-lifted-rom"
                                        :symbol-table (gbc:gbc-symbol-table m)
                                        :stage stage))
           (diff (chroma-diff-rom-vs-source m src :frames (lockstep-view-frames node))))
      (%ls-apply-diff-result node diff (format nil "DIFF LIFTED S~D" stage)))))

(defmethod generix.ui:ui-render ((node ui-chroma-lockstep-view) canvas theme root)
  (let* ((dx (generix.ui:ui-draw-x node root))
         (dy (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (cr (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (fg (generix.theme:theme-well-fg theme))
         (cur-frames (lockstep-view-frames node))
         (verdict (lockstep-view-verdict node))
         (banner-col (case verdict
                       (:identical +ls-color-identical+)
                       (:diverged  +ls-color-diverged+)
                       (otherwise  +ls-color-idle+)))
         (cpu-lines (%ls-cached-cpu-lines node))
         (wram-lines (%ls-cached-wram-lines node)))
    ;; Outer sunken Motif well
    (generix.canvas:canvas-fill-bevel-rect
     canvas dx dy w h (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
     :bevel 2 :sunken-p t)
    ;; 1. Header + Frame Preset Pills (30F / 60F / 120F / 240F)
    (generix.canvas:canvas-draw-text
     canvas "LOCKSTEP DIFF" (+ dx 8) (+ dy 9) (generix.theme:theme-syn-kw theme) :font :ui-small)
    (dotimes (i 4)
      (multiple-value-bind (px py pw ph) (%lockstep-preset-rect node i)
        (let* ((active-p (= cur-frames (svref *%ls-preset-frames* i)))
               (bg (if active-p
                       (generix.theme:bevel-ramp-base ar)
                       (generix.theme:bevel-ramp-base cr)))
               (bfg (if active-p
                        (generix.theme:bevel-ramp-fg ar)
                        (generix.theme:bevel-ramp-fg cr))))
          (generix.canvas:canvas-fill-bevel-rect
           canvas (+ dx px) (+ dy py) pw ph bg
           (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
           :bevel 1)
          (generix.canvas:canvas-draw-text
           canvas (svref *%ls-preset-labels* i) (+ dx px 6) (+ dy py 3) bfg :font :mono-small))))
    ;; 2. Action buttons (SNAP BASE / RUN DIFF / DIFF LIFTED)
    (dotimes (i 3)
      (multiple-value-bind (bx by bw bh) (%lockstep-action-rect node i)
        (generix.canvas:canvas-fill-bevel-rect
         canvas (+ dx bx) (+ dy by) bw bh (generix.theme:bevel-ramp-base cr)
         (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
         :bevel 1)
        (generix.canvas:canvas-draw-text
         canvas (svref *%ls-action-labels* i)
         (+ dx bx 6) (+ dy by 4) (generix.theme:bevel-ramp-fg cr) :font :ui-small)))
    ;; 3. Color-coded Verdict Banner
    (let ((bw (max 40 (- w 16))))
      (generix.canvas:canvas-fill-bevel-rect
       canvas (+ dx 8) (+ dy 58) bw 22 banner-col
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1)
      (generix.canvas:canvas-draw-text
       canvas (%ls-cached-verdict-str node) (+ dx 14) (+ dy 62) #xFFFFFFFF :font :mono-bold)
      (when (> w 260)
        (generix.canvas:canvas-draw-text
         canvas (%ls-cached-base-str node) (+ dx (max 150 (- w 190))) (+ dy 63)
         #xF0F4F8FF :font :mono-small)))
    ;; 4. Framebuffer Hash & Summary Readout
    (generix.canvas:canvas-fill-rect canvas (+ dx 8) (+ dy 84) (max 40 (- w 16)) 36 #x181F2AFF)
    (generix.canvas:canvas-draw-text
     canvas (%ls-cached-hash-str node) (+ dx 14) (+ dy 88) fg :font :mono-small)
    (generix.canvas:canvas-draw-text
     canvas (%ls-cached-summary-str node) (+ dx 14) (+ dy 104)
     (generix.theme:theme-syn-num theme) :font :mono-small)
    ;; 5. Side-by-Side CPU & WRAM Diff Tables
    (let* ((tbl-y (+ dy 126))
           (tbl-h (max 36 (- h 126 24)))
           (gap 8)
           (col-w (max 80 (floor (- w 16 gap) 2)))
           (lx (+ dx 8))
           (rx (+ dx 8 col-w gap))
           (row-h 15)
           (max-rows (max 0 (floor (- tbl-h 20) row-h))))
      ;; Left: CPU Diffs
      (generix.canvas:canvas-fill-bevel-rect
       canvas lx tbl-y col-w tbl-h #x141A24FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas "CPU DIFFS" (+ lx 6) (+ tbl-y 4) (generix.theme:theme-syn-kw theme) :font :mono-bold)
      (if (zerop (length cpu-lines))
          (generix.canvas:canvas-draw-text
           canvas "(none)" (+ lx 6) (+ tbl-y 20) fg :font :mono-small)
          (dotimes (i (min max-rows (length cpu-lines)))
            (generix.canvas:canvas-draw-text
             canvas (aref cpu-lines i) (+ lx 6) (+ tbl-y 20 (* i row-h))
             (generix.theme:theme-warn-fg theme) :font :mono-small)))
      ;; Right: WRAM Diffs
      (generix.canvas:canvas-fill-bevel-rect
       canvas rx tbl-y col-w tbl-h #x141A24FF
       (generix.theme:bevel-ramp-hi cr) (generix.theme:bevel-ramp-lo cr)
       :bevel 1 :sunken-p t)
      (generix.canvas:canvas-draw-text
       canvas "WRAM DIFFS" (+ rx 6) (+ tbl-y 4) (generix.theme:theme-syn-def theme) :font :mono-bold)
      (if (zerop (length wram-lines))
          (generix.canvas:canvas-draw-text
           canvas "(none)" (+ rx 6) (+ tbl-y 20) fg :font :mono-small)
          (dotimes (i (min max-rows (length wram-lines)))
            (generix.canvas:canvas-draw-text
             canvas (aref wram-lines i) (+ rx 6) (+ tbl-y 20 (* i row-h))
             (generix.theme:theme-warn-fg theme) :font :mono-small))))
    ;; 6. Footer status line
    (generix.canvas:canvas-fill-rect
     canvas (+ dx 4) (+ dy h -20) (max 1 (- w 8)) 1 (generix.theme:bevel-ramp-lo cr))
    (generix.canvas:canvas-draw-text
     canvas (lockstep-view-status-text node) (+ dx 8) (+ dy h -16) fg :font :mono-small)))

(defmethod generix.ui:ui-pointer-action ((node ui-chroma-lockstep-view) (button (eql 272)))
  (values :select "Click frame preset (30F-240F), SNAP BASE, RUN DIFF, or DIFF LIFTED"))

(defmethod generix.ui:ui-handle-pointer ((node ui-chroma-lockstep-view) phase x y button mods)
  (declare (ignore mods))
  (when (and (eq phase :press) (= button 272))
    (let ((lx (- x (generix.ui:ui-x node)))
          (ly (- y (generix.ui:ui-y node))))
      ;; Frame presets (30F, 60F, 120F, 240F)
      (dotimes (i 4)
        (multiple-value-bind (px py pw ph) (%lockstep-preset-rect node i)
          (when (and (<= px lx) (< lx (+ px pw)) (<= py ly) (< ly (+ py ph)))
            (let ((f (svref *%ls-preset-frames* i)))
              (setf (lockstep-view-frames node) f
                    (lockstep-view-status-text node) (format nil "Lockstep horizon set to ~D frames" f))
              (generix.ui:ui-invalidate node)
              (return-from generix.ui:ui-handle-pointer t)))))
      ;; Action buttons (SNAP BASE, RUN DIFF, DIFF LIFTED)
      (dotimes (i 3)
        (multiple-value-bind (bx by bw bh) (%lockstep-action-rect node i)
          (when (and (<= bx lx) (< lx (+ bx bw)) (<= by ly) (< ly (+ by bh)))
            (ecase i
              (0 (%lockstep-view-snap-base node))
              (1 (%lockstep-view-run-diff node))
              (2 (%lockstep-view-diff-lifted node :stage 2)))
            (return-from generix.ui:ui-handle-pointer t)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Wave 6 ROM-Hacking MCP Tools: chroma_patch_rom & chroma_verify_lift
;;;    (Brings total MCP tools to 40; resolves Track 2/3 dynamically via FBOUNDP)
;;; ---------------------------------------------------------------------------

(defparameter *%chroma-hack-mcp-tool-names*
  '("chroma_patch_rom" "chroma_verify_lift"))

(defvar *%mcp-hack-ledgers*
  (make-hash-table :test #'eq :weakness :key)
  "Per-GBC-MACHINE patch ledger table for chroma_patch_rom.")

(defun %ls-jobj (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun %ls-jarr (&rest elems)
  (coerce elems 'vector))

(defun %ls-jbool (v)
  (if v t :false))

(defun %ls-schema-obj (properties &key required)
  (let ((ht (%ls-jobj "type" "object" "properties" properties)))
    (when required
      (setf (gethash "required" ht) (coerce required 'vector)))
    ht))

(defun %ls-arg (args key &optional default)
  (if (hash-table-p args)
      (multiple-value-bind (v found-p) (gethash key args)
        (values (if found-p v default) found-p))
      (values default nil)))

(defun %ls-find-fn (name)
  "Look up symbol NAME in #:generix.chroma and return its symbol if FBOUNDP, else NIL."
  (let ((sym (find-symbol name :generix.chroma)))
    (when (and sym (fboundp sym))
      sym)))

(defun %ls-resolve-address-arg (machine addr-arg)
  "Resolve integer, hex string ('$0150'/'0x0150'), or symbol name to (VALUES addr bank-or-nil)."
  (cond
    ((integerp addr-arg)
     (values (logand addr-arg #xFFFF) nil))
    ((stringp addr-arg)
     (let ((s (string-trim '(#\Space #\Tab #\Return #\Newline) addr-arg)))
       (cond
         ((and (plusp (length s)) (char= (char s 0) #\$))
          (values (parse-integer s :start 1 :radix 16) nil))
         ((and (>= (length s) 2) (string-equal (subseq s 0 2) "0x"))
          (values (parse-integer s :start 2 :radix 16) nil))
         ((and (plusp (length s))
               (every (lambda (c) (digit-char-p c 16)) s)
               (<= (length s) 4))
          (let ((tab (and machine (gbc:gbc-symbol-table machine))))
            (or (when (and tab (fboundp 'gbc:resolve-symbol-by-name))
                  (let ((sym (gbc:resolve-symbol-by-name tab s)))
                    (when sym (values (gbc:sym-address sym) (gbc:sym-bank sym)))))
                (values (parse-integer s :radix 16) nil))))
         (t
          ;; Symbol name lookup in machine symbol table or *active-chroma-program*
          (let ((tab (and machine (gbc:gbc-symbol-table machine))))
            (when (and tab (fboundp 'gbc:resolve-symbol-by-name))
              (let ((sym (gbc:resolve-symbol-by-name tab s)))
                (when sym
                  (return-from %ls-resolve-address-arg
                    (values (gbc:sym-address sym) (gbc:sym-bank sym)))))))
          (when (and *active-chroma-program* (fboundp '%sym-address))
            (multiple-value-bind (a b) (%sym-address *active-chroma-program* s)
              (when a
                (return-from %ls-resolve-address-arg (values a b)))))
          (error 'chroma-error
                 :format-control "Could not resolve patch address or symbol: ~S"
                 :format-arguments (list addr-arg))))))
    (t
     (error 'chroma-error
            :format-control "Invalid patch address ~S (expected integer, hex string, or symbol)."
            :format-arguments (list addr-arg)))))

;; Minimal standalone fallback patcher/IPS codec used only if Track 3 (rom-patcher.lisp)
;; is not yet loaded in the Lisp image.
(defstruct (%ls-fallback-ledger (:conc-name %fl-))
  (next-id 1 :type fixnum)
  (entries nil :type list))

(defun %ls-fallback-assemble-patch (spec)
  "Fallback assembler for hex strings ('00 3E 63') or CHROMA SM83 Lisp ('(nop) (ret)')."
  (let* ((fn (%ls-find-fn "CHROMA-ASSEMBLE-PATCH-SPEC")))
    (when fn
      (return-from %ls-fallback-assemble-patch (funcall fn spec))))
  (cond
    ((typep spec '(simple-array (unsigned-byte 8) (*))) spec)
    ((stringp spec)
     (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) spec)))
       (if (and (plusp (length trimmed)) (char= (char trimmed 0) #\())
           ;; CHROMA SM83 S-expr sequence
           (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                                    :adjustable t :fill-pointer 0)))
             (let ((*package* (find-package :generix.chroma)))
               (with-input-from-string (in trimmed)
                 (loop for form = (read in nil :%eof%)
                       until (eq form :%eof%)
                       do (let* ((rewritten (if (fboundp '%rewrite-asm-form)
                                                (%rewrite-asm-form form)
                                                form))
                                 (insn (apply #'encode-sm83 (car rewritten) (cdr rewritten))))
                            (loop for b across (insn-bytes insn)
                                  do (vector-push-extend (logand b #xFF) out))))))
             (let ((res (make-array (length out) :element-type '(unsigned-byte 8))))
               (replace res out)
               res))
           ;; Hex byte tokens (separated by spaces/commas, optional $ or 0x)
           (let ((bytes nil)
                 (n (length trimmed))
                 (i 0))
             (loop while (< i n) do
               (loop while (and (< i n) (member (char trimmed i) '(#\Space #\Tab #\, #\; #\Newline #\Return)))
                     do (incf i))
               (when (< i n)
                 (let ((start i))
                   (loop while (and (< i n) (not (member (char trimmed i) '(#\Space #\Tab #\, #\; #\Newline #\Return))))
                         do (incf i))
                   (let* ((tok (subseq trimmed start i))
                          (hex (cond ((and (> (length tok) 1) (char= (char tok 0) #\$))
                                      (subseq tok 1))
                                     ((and (> (length tok) 2) (string-equal (subseq tok 0 2) "0x"))
                                      (subseq tok 2))
                                     (t tok))))
                     (push (logand (parse-integer hex :radix 16) #xFF) bytes)))))
             (let* ((rev (nreverse bytes))
                    (vec (make-array (length rev) :element-type '(unsigned-byte 8))))
               (loop for b in rev for k from 0 do (setf (aref vec k) b))
               vec)))))
    (t
     (error 'chroma-error :format-control "Unsupported patch spec: ~S" :format-arguments (list spec)))))

(defun %ls-fallback-write-ips (entries path)
  "Write standard IPS file from enabled :ROM patch entries."
  (let ((buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (ch (coerce "PATCH" 'list))
      (vector-push-extend (char-code ch) buf))
    (dolist (e entries)
      (when (and (getf e :enabled-p) (eq (getf e :region) :rom))
        (let* ((off (getf e :rom-offset))
               (bytes (getf e :patched-bytes))
               (len (length bytes)))
          (when (plusp len)
            (vector-push-extend (ldb (byte 8 16) off) buf)
            (vector-push-extend (ldb (byte 8 8) off) buf)
            (vector-push-extend (ldb (byte 8 0) off) buf)
            (vector-push-extend (ldb (byte 8 8) len) buf)
            (vector-push-extend (ldb (byte 8 0) len) buf)
            (loop for b across bytes do (vector-push-extend b buf))))))
    (dolist (ch (coerce "EOF" 'list))
      (vector-push-extend (char-code ch) buf))
    (let ((out (make-array (length buf) :element-type '(unsigned-byte 8))))
      (replace out buf)
      (%ls-write-octets (pathname path) out)
      (values (pathname path) (length out)))))

(defun %ls-get-machine-ledger (machine)
  (or (gethash machine *%mcp-hack-ledgers*)
      (let* ((mk (%ls-find-fn "MAKE-CHROMA-PATCH-LEDGER"))
             (ledger (if mk
                         (funcall mk :rom-name (or (gbc:gbc-rom-title machine) ""))
                         (make-%ls-fallback-ledger))))
        (setf (gethash machine *%mcp-hack-ledgers*) ledger)
        ledger)))

(defun %ls-ledger-entries (ledger)
  (let ((fn (%ls-find-fn "PATCH-LEDGER-ENTRIES")))
    (if (and fn (not (typep ledger '%ls-fallback-ledger)))
        (funcall fn ledger)
        (%fl-entries ledger))))

(defun %ls-apply-patch (ledger machine addr patch-spec &key label (bank -1))
  (let ((apply-fn (%ls-find-fn "CHROMA-APPLY-ROM-PATCH")))
    (if (and apply-fn (not (typep ledger '%ls-fallback-ledger)))
        (funcall apply-fn ledger machine addr patch-spec :label label :bank bank)
        ;; Standalone fallback when Track 3 rom-patcher.lisp is not loaded
        (let* ((bytes (%ls-fallback-assemble-patch patch-spec))
               (len (length bytes))
               (region (if (< addr #x8000) :rom :bus))
               (eff-bank (cond ((< addr #x4000) 0)
                               ((< addr #x8000) (if (>= bank 1) bank 1))
                               (t 0)))
               (rom-off (cond ((< addr #x4000) addr)
                              ((< addr #x8000) (+ (* eff-bank #x4000) (- addr #x4000)))
                              (t addr)))
               (orig (if (eq region :rom)
                         (gbc:gbc-read-region machine :rom rom-off len)
                         (let ((o (make-array len :element-type '(unsigned-byte 8))))
                           (dotimes (i len o)
                             (setf (aref o i) (gbc:gbc-read-u8 machine (logand (+ addr i) #xFFFF))))))))
          (if (eq region :rom)
              (gbc:gbc-write-region machine :rom rom-off bytes)
              (dotimes (i len)
                (gbc:gbc-write-u8 machine (logand (+ addr i) #xFFFF) (aref bytes i))))
          (let* ((id (%fl-next-id ledger))
                 (entry (list :id id
                              :label (or label (format nil "patch_~D" id))
                              :address addr
                              :bank eff-bank
                              :rom-offset rom-off
                              :region region
                              :original-bytes orig
                              :patched-bytes bytes
                              :enabled-p t
                              :asm-text (if (stringp patch-spec) patch-spec ""))))
            (incf (%fl-next-id ledger))
            (setf (%fl-entries ledger) (append (%fl-entries ledger) (list entry)))
            entry)))))

(defun %ls-revert-all (ledger machine)
  (let ((rev-fn (%ls-find-fn "CHROMA-REVERT-ALL-PATCHES")))
    (if (and rev-fn (not (typep ledger '%ls-fallback-ledger)))
        (funcall rev-fn ledger machine)
        (progn
          (dolist (e (reverse (%fl-entries ledger)))
            (when (getf e :enabled-p)
              (let ((orig (getf e :original-bytes))
                    (region (getf e :region))
                    (off (getf e :rom-offset))
                    (addr (getf e :address)))
                (if (eq region :rom)
                    (gbc:gbc-write-region machine :rom off orig)
                    (dotimes (i (length orig))
                      (gbc:gbc-write-u8 machine (logand (+ addr i) #xFFFF) (aref orig i)))))
              (setf (getf e :enabled-p) nil)))
          t))))

(defun %ls-export-ips (ledger path)
  (let ((ips-fn (%ls-find-fn "WRITE-IPS-PATCH-FILE")))
    (if (and ips-fn (not (typep ledger '%ls-fallback-ledger)))
        (funcall ips-fn ledger path)
        (%ls-fallback-write-ips (%fl-entries ledger) path))))

(defun %mcp-chroma-patch-rom (machine args)
  (let* ((ledger (%ls-get-machine-ledger machine))
         (revert-raw (%ls-arg args "revert_all" nil))
         (revert-p (and revert-raw (not (eq revert-raw :false))))
         (ips-path (%ls-arg args "export_ips_path" nil))
         (addr-arg (%ls-arg args "address" nil))
         (patch-arg (%ls-arg args "patch" nil))
         (bank-arg (%ls-arg args "bank" -1))
         (label-arg (%ls-arg args "label" nil)))
    (cond
      (revert-p
       (%ls-revert-all ledger machine)
       (%ls-jobj "reverted" t
                 "patched" :false
                 "patch_count" (count-if (lambda (e) (getf e :enabled-p))
                                         (%ls-ledger-entries ledger))))
      ((and (stringp ips-path) (plusp (length ips-path)) (null patch-arg))
       (multiple-value-bind (written-path nbytes) (%ls-export-ips ledger ips-path)
         (%ls-jobj "exported" t
                   "ips_path" (namestring written-path)
                   "ips_bytes" nbytes
                   "patch_count" (length (%ls-ledger-entries ledger)))))
      (t
       (when (null addr-arg)
         (error "chroma_patch_rom requires 'address' (unless revert_all or export_ips_path is used)."))
       (when (null patch-arg)
         (error "chroma_patch_rom requires 'patch' (hex byte string or CHROMA SM83 Lisp)."))
       (multiple-value-bind (addr sym-bank) (%ls-resolve-address-arg machine addr-arg)
         (let* ((eff-bank (if (and (integerp bank-arg) (>= bank-arg 0))
                              bank-arg
                              (if (and sym-bank (>= sym-bank 0)) sym-bank -1)))
                (entry (%ls-apply-patch ledger machine addr patch-arg
                                        :label label-arg :bank eff-bank))
                (orig (getf entry :original-bytes))
                (patched (getf entry :patched-bytes))
                (res (%ls-jobj "patched" t
                               "id" (getf entry :id)
                               "label" (or (getf entry :label) "")
                               "address" (getf entry :address)
                               "address_hex" (format nil "$~4,'0X" (getf entry :address))
                               "bank" (getf entry :bank)
                               "rom_offset" (getf entry :rom-offset)
                               "byte_count" (length patched)
                               "original_bytes" (coerce orig 'vector)
                               "patched_bytes" (coerce patched 'vector)
                               "patch_count" (length (%ls-ledger-entries ledger)))))
           (when (and (stringp ips-path) (plusp (length ips-path)))
             (multiple-value-bind (written-path nbytes) (%ls-export-ips ledger ips-path)
               (setf (gethash "ips_path" res) (namestring written-path)
                     (gethash "ips_bytes" res) nbytes)))
           res))))))

(defun %ls-fallback-verify-lift (machine &key (stage 2))
  "Built-in Stage-1/Stage-2 lift round-trip verifier used when Track 2 hack-lifter.lisp
is not loaded in the image."
  (let* ((rom (%ls-read-live-rom machine))
         (raw-cdl (gbc:gbc-cdl-snapshot machine))
         (cdl (if (plusp (length raw-cdl))
                  raw-cdl
                  (make-array (length rom) :element-type '(unsigned-byte 8) :initial-element 0)))
         (src (gbc:lift-rom-to-chroma rom cdl
                                      :program-name "mcp-verified-lift"
                                      :symbol-table (gbc:gbc-symbol-table machine)
                                      :stage stage))
         (rebuilt (%ls-compile-chroma-source-isolated src))
         (la (length rom))
         (lb (length rebuilt))
         (common (min la lb))
         (diff-count (abs (- la lb)))
         (first-diff nil))
    (loop for i from 0 below common
          when (/= (aref rom i) (aref rebuilt i))
            do (unless first-diff (setf first-diff i))
               (incf diff-count))
    (when (and (null first-diff) (/= la lb))
      (setf first-diff common))
    (list :equal-p (and (= la lb) (zerop diff-count))
          :rom-bytes la
          :diff-count diff-count
          :first-diff-offset first-diff
          :stage stage
          :source src)))

(defun %mcp-chroma-verify-lift (machine args)
  (let* ((stage-raw (%ls-arg args "stage" 2))
         (stage (if (eql stage-raw 1) 1 2))
         (ls-frames-raw (%ls-arg args "lockstep_frames" 0))
         (ls-frames (if (and (integerp ls-frames-raw) (> ls-frames-raw 0)) ls-frames-raw 0))
         (inc-raw (%ls-arg args "include_source" nil))
         (include-source (and inc-raw (not (eq inc-raw :false))))
         (t2-fn (%ls-find-fn "CHROMA-VERIFY-LIFT-ROUNDTRIP"))
         (verify (if t2-fn
                     (funcall t2-fn machine :stage stage)
                     (%ls-fallback-verify-lift machine :stage stage)))
         (src (getf verify :source))
         (res (%ls-jobj "equal" (%ls-jbool (getf verify :equal-p))
                        "rom_bytes" (getf verify :rom-bytes)
                        "diff_count" (getf verify :diff-count)
                        "first_diff_offset" (getf verify :first-diff-offset)
                        "stage" (or (getf verify :stage) stage))))
    (when (and include-source (stringp src))
      (setf (gethash "source" res) src))
    (when (plusp ls-frames)
      (let ((diff (chroma-diff-rom-vs-source machine src :frames ls-frames)))
        (setf (gethash "lockstep_frames" res) (getf diff :frames-run)
              (gethash "lockstep_equal" res) (%ls-jbool (getf diff :equal-p))
              (gethash "lockstep_first_diff_frame" res) (getf diff :first-diff-frame)
              (gethash "framebuffer_equal" res) (%ls-jbool (getf diff :framebuffer-equal-p))
              (gethash "framebuffer_hash_a" res) (format nil "$~8,'0X" (getf diff :framebuffer-hash-a))
              (gethash "framebuffer_hash_b" res) (format nil "$~8,'0X" (getf diff :framebuffer-hash-b))
              (gethash "wram_diff_count" res) (getf diff :wram-diff-count)
              (gethash "rom_diff_count" res) (getf diff :rom-diff-count))))
    res))

(defun register-chroma-hack-mcp-tools ()
  "Register Wave 6 Track 4 ROM-hacking MCP tools (`chroma_patch_rom`, `chroma_verify_lift`)."
  (when (fboundp 'gbc:register-gbc-mcp-tool)
    (gbc:register-gbc-mcp-tool
     "chroma_patch_rom"
     "Live-patch the running GBC ROM or RAM using hex bytes or CHROMA SM83 Lisp instructions on a per-machine revertible ledger, optionally reverting all patches or exporting a standard .ips file."
     (%ls-schema-obj
      (%ls-jobj "address" (%ls-jobj "description" "Target 16-bit integer address, hex string ('$0150'/'0x0150'), or symbol name.")
                "patch" (%ls-jobj "type" "string"
                                  "description" "Hex byte string (e.g. '00 00 3E 63') or CHROMA SM83 Lisp (e.g. '(nop) (ld :a #x63) (ret)').")
                "bank" (%ls-jobj "type" "integer" "default" -1
                                 "description" "Optional ROMX bank number (-1 = auto).")
                "label" (%ls-jobj "type" "string"
                                  "description" "Optional human-readable label for the patch ledger entry.")
                "revert_all" (%ls-jobj "type" "boolean" "default" :false
                                       "description" "When true, revert all applied patches on this machine.")
                "export_ips_path" (%ls-jobj "type" "string"
                                            "description" "Optional output path to export enabled ROM patches as a standard .ips file.")))
     #'%mcp-chroma-patch-rom)

    (gbc:register-gbc-mcp-tool
     "chroma_verify_lift"
     "Lift the active ROM to CHROMA Layer 1 Lisp (Stage 1 or Stage 2), re-assemble in isolation, verify bit-for-bit byte equality, and optionally run a lockstep emulation diff."
     (%ls-schema-obj
      (%ls-jobj "stage" (%ls-jobj "type" "integer" "enum" (%ls-jarr 1 2) "default" 2
                                  "description" "CDL lifter stage: 1 (deterministic raw) or 2 (symbolic hardware I/O & routines).")
                "lockstep_frames" (%ls-jobj "type" "integer" "minimum" 0 "maximum" 600 "default" 0
                                            "description" "Optional frame count (>0) to also run a lockstep execution diff against the live ROM.")
                "include_source" (%ls-jobj "type" "boolean" "default" :false
                                           "description" "When true, include the lifted CHROMA Lisp source text in the response.")))
     #'%mcp-chroma-verify-lift))
  *%chroma-hack-mcp-tool-names*)

(defun unregister-chroma-hack-mcp-tools ()
  "Unregister Wave 6 Track 4 ROM-hacking MCP tools."
  (when (fboundp 'gbc:unregister-gbc-mcp-tool)
    (dolist (name *%chroma-hack-mcp-tool-names*)
      (gbc:unregister-gbc-mcp-tool name)))
  t)

(when (fboundp 'gbc:register-gbc-mcp-tool)
  (register-chroma-hack-mcp-tools))
