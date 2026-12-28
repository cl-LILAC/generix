(in-package #:generix.editor)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

;;; The editing core below is shared by the standalone Lisp Editor and by the
;;; Workbench's Code and Notes views. These names are exported here because the
;;; package definition lists only the original editor.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*editor-line-wrap* editor-line-wrap-p *editor-multi-click-ms* *wrap-marker*
            buffer-syntax buffer-mark buffer-scroll-row buffer-extra-row-line buffer-redo
            buffer-selection-bounds buffer-selection-text buffer-delete-selection
            buffer-clear-selection buffer-select-word buffer-select-line
            buffer-word-left buffer-word-right buffer-kill-word-backward buffer-kill-word-forward
            buffer-kill-word-rubout buffer-kill-to-eol buffer-kill-to-bol
            line-wrap-starts buffer-line-rows buffer-display-rows buffer-cursor-row
            buffer-row-position buffer-reveal-cursor buffer-scroll-by
            editor-core editor-handle-key editor-chords-p editor-host-action editor-ex-command
            editor-selection-range editor-copy editor-cut editor-paste
            editor-pointer-press editor-pointer-drag editor-pointer-release editor-dragging-p
            editor-mode-label editor-minibuffer-prompt editor-wrap-cols
            *editor-min-font-size* *editor-max-font-size* *editor-default-font-size*
            editor-font-size editor-effective-font-size editor-set-font-size
            editor-zoom-in editor-zoom-out editor-zoom-reset editor-zoom-percent
            editor-font-spec editor-gutter-font-spec
            editor-trigger-eval-spark editor-trigger-save-flash editor-spark-active-p editor-spark-alpha
            editor-spark-line-p editor-spark-rgba editor-spark-tint editor-spark-tick editor-eval-feedback
            buffer-toggle-markdown-checkbox buffer-word-count
            buffer-language buffer-syntax-engine buffer-save-as editor-decorate-spans
            *editor-spark-now-fn* *editor-spark-rgba* *editor-save-flash-rgba* *editor-spark-peak*)))

;;; ---------------------------------------------------------------------------
;;; 1. Editor Buffer (CLOS class: Adjustable Line Vector + Undo + Sandbox Mode)
;;; ---------------------------------------------------------------------------

(defclass editor-buffer ()
  ((name         :initarg :name         :initform "*scratch*" :accessor buffer-name)
   (pathname     :initarg :pathname     :initform nil         :accessor buffer-pathname)
   ;; An appending journal writer or a second editor may race a source buffer.
   (world-source :initarg :world-source :initform nil :accessor %world-source)
   ;; A host may have read only part of the file. Keep its proof of a
   ;; complete visit with the buffer, independent of any view's edit mode.
   (save-check :initarg :save-check :initform nil :reader %save-check)
   (lines        :initarg :lines                              :accessor buffer-lines)
   (cursor-line  :initarg :cursor-line  :initform 0           :accessor buffer-cursor-line)
   (cursor-col   :initarg :cursor-col   :initform 0           :accessor buffer-cursor-col)
   (scroll-line  :initarg :scroll-line  :initform 0           :accessor buffer-scroll-line)
   (scroll-col   :initarg :scroll-col   :initform 0           :accessor buffer-scroll-col)
   (modified-p   :initarg :modified-p   :initform nil         :accessor buffer-modified-p)
   (revision           :initform 0 :accessor buffer-revision)
   (undo-stack         :initform nil                                :accessor %buffer-undo-stack)
   (redo-stack         :initform nil                                :accessor %buffer-redo-stack)
   ;; The other end of a mouse or Shift selection, as (LINE . COL), or NIL.
   ;; The selection runs from the mark to the cursor and excludes its far end.
   (mark               :initform nil                                :accessor buffer-mark)
   ;; With soft wrap the view starts SCROLL-ROW visual rows into SCROLL-LINE.
   (scroll-row         :initform 0                                  :accessor buffer-scroll-row)
   (goal-col           :initform nil                                :accessor %buffer-goal-col)
   ;; A view may show one extra display row (a result chip) below this line.
   (extra-row-line     :initform nil                                :accessor buffer-extra-row-line)
   (syntax             :initarg :syntax :initform :lisp             :accessor buffer-syntax)
   (syntax-engine      :initform nil                                :accessor %buffer-syntax-engine)
   (visual-anchor-line :initform 0                                  :accessor %buffer-visual-anchor-line)
   (visual-anchor-col  :initform 0                                  :accessor %buffer-visual-anchor-col)
   (package-name       :initarg :package-name :initform "CL-USER"   :accessor buffer-package-name)
   (sandbox-mode :initarg :sandbox-mode :initform :bare       :accessor buffer-sandbox-mode)
   ;; The eval spark: the lines it lights, when it ends and how long it lasts.
   ;; SPARK-UNTIL-MS is 0 when there is none.
   (spark-start-line     :initform 0   :accessor %buffer-spark-start-line)
   (spark-end-line       :initform 0   :accessor %buffer-spark-end-line)
   (spark-until-ms       :initform 0   :accessor %buffer-spark-until-ms)
   (spark-duration-ms    :initform 1   :accessor %buffer-spark-duration-ms)
   (spark-rgba           :initform nil :accessor %buffer-spark-rgba)
   ;; Per-buffer soft-wrap, syntax-span, and search-count caches (all NIL-init for CLOS reload safety).
   (wrap-cache-cols      :initform nil :accessor %buffer-wrap-cache-cols)
   (wrap-cache-table     :initform nil :accessor %buffer-wrap-cache-table)
   (syntax-cache-syntax  :initform nil :accessor %buffer-syntax-cache-syntax)
   (syntax-cache-theme   :initform nil :accessor %buffer-syntax-cache-theme)
   (syntax-cache-tgen    :initform nil :accessor %buffer-syntax-cache-tgen)
   (syntax-cache-table   :initform nil :accessor %buffer-syntax-cache-table)
   (search-count-rev     :initform nil :accessor %buffer-search-count-rev)
   (search-count-pattern :initform nil :accessor %buffer-search-count-pattern)
   (search-count-value   :initform 0   :accessor %buffer-search-count-value))
  (:documentation "Editable text buffer backed by an adjustable line vector with per-buffer sandbox mode."))

;;; ---------------------------------------------------------------------------
;;; 1b. The eval spark
;;; ---------------------------------------------------------------------------

;;; Evaluating a form lights its lines with a warm glow that fades away, the way
;;; SLIME flashes the region it sends. The spark is four numbers on the buffer.
;;; A view reads its strength when it paints and tints the rows it covers; a host
;;; asks EDITOR-SPARK-TICK on each step whether to paint again. A buffer with no
;;; spark costs one comparison and allocates nothing.

(defconstant +spark-ticks-per-ms+ (max 1 (floor internal-time-units-per-second 1000)))

(defun spark-clock-ms ()
  (values (truncate (get-internal-real-time) +spark-ticks-per-ms+)))

(defvar *editor-spark-now-fn* 'spark-clock-ms
  "A function of no arguments that returns the time in whole milliseconds.")

(defparameter *editor-spark-rgba* #xFFC24AFF "The warm gold of the eval spark.")
(defparameter *editor-save-flash-rgba* #x52D17AFF "The crisp emerald of the save/sync flash.")
(defparameter *editor-spark-peak* 120
  "How strongly a new spark tints its lines: 0 leaves them alone, 255 paints them gold.")

(defun editor-trigger-eval-spark (buf start-line &optional (end-line start-line) (duration-ms 220)
                                      (rgba *editor-spark-rgba*) (sound :eval))
  "Light the lines START-LINE to END-LINE of BUF, zero-based and inclusive, with
a glow that fades over DURATION-MS, and play SOUND. Returns BUF."
  (let* ((last (max 0 (1- (length (buffer-lines buf)))))
         (start (max 0 (min start-line end-line last)))
         (end (max start (min (max start-line end-line) last)))
         (duration (max 1 (floor duration-ms))))
    (setf (%buffer-spark-start-line buf) start
          (%buffer-spark-end-line buf) end
          (%buffer-spark-duration-ms buf) duration
          (%buffer-spark-rgba buf) rgba
          (%buffer-spark-until-ms buf) (+ (funcall *editor-spark-now-fn*) duration))
    (when sound (generix.jewel:jewel-sound sound))
    buf))

(defun editor-trigger-save-flash (buf &optional (duration-ms 200))
  "Briefly flash the visible lines of BUF with an emerald save edge glow."
  (let ((n (length (buffer-lines buf))))
    (editor-trigger-eval-spark buf 0 (max 0 (1- n)) duration-ms *editor-save-flash-rgba* :click)))

(defun editor-spark-rgba (buf)
  "Active glow color for BUF (defaults to *EDITOR-SPARK-RGBA*)."
  (or (%buffer-spark-rgba buf) *editor-spark-rgba*))

(defun editor-spark-active-p (buf)
  "True while BUF's eval spark is still glowing."
  (let ((until (%buffer-spark-until-ms buf)))
    (and (plusp until) (< (funcall *editor-spark-now-fn*) until))))

(defun editor-spark-alpha (buf)
  "The strength of BUF's eval spark now, from *EDITOR-SPARK-PEAK* down to 0. It
falls with the square of the time left, so the glow ends without a visible step."
  (let ((until (%buffer-spark-until-ms buf)))
    (if (plusp until)
        (let ((left (- until (funcall *editor-spark-now-fn*)))
              (duration (%buffer-spark-duration-ms buf)))
          (if (plusp left)
              (let ((left (min left duration)))
                (values (floor (* *editor-spark-peak* left left) (* duration duration))))
              0))
        0)))

(defun editor-spark-line-p (buf line)
  "True when the zero-based LINE is one that BUF's eval spark lights."
  (<= (%buffer-spark-start-line buf) line (%buffer-spark-end-line buf)))

(defun editor-spark-tint (base-rgba alpha &optional (glow-rgba *editor-spark-rgba*))
  "BASE-RGBA with GLOW-RGBA laid over it at the strength ALPHA of 255."
  (let ((gold (or glow-rgba *editor-spark-rgba*)))
    (flet ((mix (shift)
             (let ((base (ldb (byte 8 shift) base-rgba)))
               (+ base (round (* (- (ldb (byte 8 shift) gold) base) alpha) 255)))))
      (logior (ash (mix 24) 24) (ash (mix 16) 16) (ash (mix 8) 8) (ldb (byte 8 0) base-rgba)))))

(defun editor-spark-tick (buf)
  "Ask once per step whether BUF must be painted again for its eval spark: true
on every step while it glows and once more when it has ended, to wipe it."
  (let ((until (%buffer-spark-until-ms buf)))
    (when (plusp until)
      (when (>= (funcall *editor-spark-now-fn*) until)
        (setf (%buffer-spark-until-ms buf) 0))
      t)))

(defun editor-eval-feedback (buf start-line &optional (end-line start-line))
  "What the desktop does when lines of BUF are evaluated: the eval spark with
its sound, and a pulse of the Front Panel's lambda light."
  (editor-trigger-eval-spark buf start-line end-line)
  (generix.jewel:jewel-pulse-lambda :eval)
  buf)

(defun %string->lines-vector (text)
  (let ((vec (make-array 16 :adjustable t :fill-pointer 0)))
    (if (or (null text) (zerop (length text)))
        (vector-push-extend "" vec)
        (let ((start 0)
              (len (length text)))
          (loop for i from 0 below len do
            (when (char= (char text i) #\Newline)
              (vector-push-extend (subseq text start i) vec)
              (setf start (1+ i))))
          (when (<= start len)
            (vector-push-extend (subseq text start len) vec))))
    (when (zerop (length vec))
      (vector-push-extend "" vec))
    vec))

(defun %detect-buffer-package (lines)
  "Scan top of LINES for (in-package ...) and return uppercase package name, or CL-USER."
  (loop for i from 0 below (min 30 (length lines))
        for line = (string-trim '(#\Space #\Tab) (aref lines i))
        when (and (>= (length line) 12)
                  (string-equal "(in-package " (subseq line 0 12)))
          do (let* ((rest (string-trim '(#\Space #\Tab #\) #\# #\: #\' #\")
                                       (subseq line 12)))
                    (end (or (position-if (lambda (c) (member c '(#\Space #\Tab #\) #\"))) rest)
                             (length rest))))
               (when (> end 0)
                 (return-from %detect-buffer-package (string-upcase (subseq rest 0 end))))))
  "CL-USER")

(defun %repo-file-p (path)
  (when path
    (let* ((pstr (namestring path))
           (asd (ignore-errors
                  (if (generix.world:packaged-p)
                      (or (generix.world:working-root) (generix.world:generation-root))
                      (asdf:system-source-directory :generix)))))
      (and asd (search (namestring asd) pstr)))))

(defun %detect-buffer-syntax (name pathname lines)
  "Determine buffer language keyword from PATHNAME, NAME, and first line."
  (let ((first-line (when (and lines (plusp (length lines))) (aref lines 0))))
    (cond
      ((and pathname (member (pathname-type pathname) '("md" "markdown" "txt") :test #'equalp))
       :markdown)
      (pathname
       (let ((lang (generix.syntax:detect-language pathname first-line)))
         (if (eq lang :plain) :plain lang)))
      (t
       (let ((lang (generix.syntax:detect-language name first-line)))
         (if (eq lang :plain) :lisp lang))))))

(defun make-editor-buffer (&key (name "*scratch*") pathname (text "") sandbox-mode syntax save-check)
  "Create an editor buffer, inferring SYNTAX from PATHNAME or NAME.
Optional SAVE-CHECK is called with the destination and the last successfully
visited or saved text. Signal an error there to reject the write."
  (let* ((lines (%string->lines-vector text))
         (pkg (%detect-buffer-package lines))
         (smode (or sandbox-mode
                    (if (or (%repo-file-p pathname)
                            (and (>= (length pkg) 7) (string-equal "GENERIX" (subseq pkg 0 7))))
                        :generix
                        :bare))))
    (make-instance 'editor-buffer
                   :name name
                   :pathname pathname
                   :save-check (when save-check (cons save-check text))
                   :world-source (when (and pathname (generix.world:packaged-p))
                                   (let ((work (ignore-errors (generix.world:working-root))))
                                     (and work (uiop:subpathp pathname work)
                                          (cons work (and (probe-file pathname) text)))))
                   :lines lines
                   :package-name pkg
                   :syntax (or syntax (%detect-buffer-syntax name pathname lines))
                   :sandbox-mode smode)))

(defparameter *editor-undo-limit* 256
  "Maximum number of undo records retained per buffer.")

(defparameter *editor-redo-limit* 256
  "Maximum number of redo records retained per buffer.")

;; Named vector-backed structs are compact and live-reload safe under SBCL.
(defstruct (%undo-delta (:type vector) :named)
  (start 0 :type fixnum)
  (old-lines #())
  (new-count 0 :type fixnum)
  (pre-line 0 :type fixnum)
  (pre-col 0 :type fixnum)
  (post-line 0 :type fixnum)
  (post-col 0 :type fixnum))

(defstruct (%undo-group (:type vector) :named)
  (deltas nil)
  (pre-line 0 :type fixnum)
  (pre-col 0 :type fixnum)
  (post-line 0 :type fixnum)
  (post-col 0 :type fixnum))

(defvar *undo-group-buf* nil
  "Buffer currently accumulating primitive deltas inside %WITH-SINGLE-UNDO.")

(defvar *undo-group-deltas* nil
  "Cons cell whose CAR accumulates primitive undo deltas in reverse order.")

(defun %copy-lines-slice (lines start count)
  "Copy COUNT line references starting at START from LINES into a fresh simple-vector."
  (declare (type fixnum start count))
  (if (zerop count)
      #()
      (let ((out (make-array count)))
        (dotimes (i count out)
          (setf (aref out i) (aref lines (+ start i)))))))

(defun %splice-lines! (lines start remove-count insert-vec)
  "Replace REMOVE-COUNT elements of adjustable vector LINES at START with INSERT-VEC.
Returns a simple-vector of the displaced elements."
  (declare (type fixnum start remove-count))
  (let* ((old-n (length lines))
         (ins-n (length insert-vec))
         (removed (%copy-lines-slice lines start remove-count))
         (delta (- ins-n remove-count))
         (new-n (+ old-n delta)))
    (declare (type fixnum old-n ins-n delta new-n))
    (cond
      ((plusp delta)
       (when (< (array-dimension lines 0) new-n)
         (adjust-array lines (max new-n (* 2 (max 16 (array-dimension lines 0))))))
       (setf (fill-pointer lines) new-n)
       (loop for k fixnum from (1- old-n) downto (+ start remove-count)
             do (setf (aref lines (+ k delta)) (aref lines k))))
      ((minusp delta)
       (let ((shrink (- delta)))
         (declare (type fixnum shrink))
         (loop for k fixnum from (+ start remove-count) below old-n
               do (setf (aref lines (- k shrink)) (aref lines k)))
         (loop for k fixnum from new-n below old-n
               do (setf (aref lines k) nil))
         (setf (fill-pointer lines) new-n))))
    (dotimes (i ins-n)
      (setf (aref lines (+ start i)) (aref insert-vec i)))
    removed))

(defun %cap-stack! (stack limit)
  "Truncate STACK in place to at most LIMIT entries without consing."
  (when (and stack (plusp limit))
    (let ((tail (nthcdr (1- limit) stack)))
      (when tail (setf (cdr tail) nil))))
  stack)

(defun %begin-buffer-edit (buf)
  "Advance revision and clear transient selection/goal-column state before an edit."
  (incf (buffer-revision buf))
  (setf (buffer-mark buf) nil
        (%buffer-goal-col buf) nil))

(defun %finish-buffer-edit (buf start old-lines new-count pre-line pre-col)
  "Record a compact line-range undo delta for BUF after mutating lines and cursor."
  (declare (type fixnum start new-count pre-line pre-col))
  (when (< start 30)
    (setf (buffer-package-name buf) (%detect-buffer-package (buffer-lines buf))))
  (let ((delta (make-%undo-delta :start start
                                 :old-lines old-lines
                                 :new-count new-count
                                 :pre-line pre-line
                                 :pre-col pre-col
                                 :post-line (buffer-cursor-line buf)
                                 :post-col (buffer-cursor-col buf))))
    (if (eq *undo-group-buf* buf)
        (push delta (car *undo-group-deltas*))
        (progn
          (setf (%buffer-redo-stack buf) nil)
          (push delta (%buffer-undo-stack buf))
          (%cap-stack! (%buffer-undo-stack buf) *editor-undo-limit*)))
    delta))

(defun %call-with-single-undo (buf thunk)
  (if (eq *undo-group-buf* buf)
      (funcall thunk)
      (let ((pre-line (buffer-cursor-line buf))
            (pre-col (buffer-cursor-col buf))
            (holder (list nil)))
        (unwind-protect
             (let ((*undo-group-buf* buf)
                   (*undo-group-deltas* holder))
               (funcall thunk))
          (let ((deltas (car holder)))
            (when deltas
              (setf (%buffer-redo-stack buf) nil)
              (let ((rec (if (null (cdr deltas))
                             (let ((d (car deltas)))
                               (setf (%undo-delta-pre-line d) pre-line
                                     (%undo-delta-pre-col d) pre-col
                                     (%undo-delta-post-line d) (buffer-cursor-line buf)
                                     (%undo-delta-post-col d) (buffer-cursor-col buf))
                               d)
                             (make-%undo-group :deltas deltas
                                               :pre-line pre-line
                                               :pre-col pre-col
                                               :post-line (buffer-cursor-line buf)
                                               :post-col (buffer-cursor-col buf)))))
                (push rec (%buffer-undo-stack buf))
                (%cap-stack! (%buffer-undo-stack buf) *editor-undo-limit*))))))))

(defmacro %with-single-undo ((buf) &body body)
  "Run BODY's edits of BUF as one undo record."
  `(%call-with-single-undo ,buf (lambda () ,@body)))

(defun %apply-undo-record (buf rec)
  "Apply REC (delta, group, or legacy snapshot) to BUF and return its inverse record."
  (incf (buffer-revision buf))
  (setf (buffer-mark buf) nil
        (%buffer-goal-col buf) nil
        (buffer-modified-p buf) t)
  (cond
    ((%undo-delta-p rec)
     (let* ((start (%undo-delta-start rec))
            (old-lines (%undo-delta-old-lines rec))
            (new-count (%undo-delta-new-count rec))
            (pre-line (%undo-delta-pre-line rec))
            (pre-col (%undo-delta-pre-col rec))
            (post-line (%undo-delta-post-line rec))
            (post-col (%undo-delta-post-col rec))
            (displaced (%splice-lines! (buffer-lines buf) start new-count old-lines)))
       (setf (buffer-cursor-line buf) pre-line
             (buffer-cursor-col buf) pre-col)
       (when (< start 30)
         (setf (buffer-package-name buf) (%detect-buffer-package (buffer-lines buf))))
       (make-%undo-delta :start start
                         :old-lines displaced
                         :new-count (length old-lines)
                         :pre-line post-line
                         :pre-col post-col
                         :post-line pre-line
                         :post-col pre-col)))
    ((%undo-group-p rec)
     (let ((inv-deltas nil)
           (min-start most-positive-fixnum)
           (lines (buffer-lines buf)))
       (dolist (d (%undo-group-deltas rec))
         (let* ((start (%undo-delta-start d))
                (old-lines (%undo-delta-old-lines d))
                (new-count (%undo-delta-new-count d))
                (displaced (%splice-lines! lines start new-count old-lines)))
           (when (< start min-start) (setf min-start start))
           (push (make-%undo-delta :start start
                                   :old-lines displaced
                                   :new-count (length old-lines)
                                   :pre-line (%undo-delta-post-line d)
                                   :pre-col (%undo-delta-post-col d)
                                   :post-line (%undo-delta-pre-line d)
                                   :post-col (%undo-delta-pre-col d))
                 inv-deltas)))
       (setf (buffer-cursor-line buf) (%undo-group-pre-line rec)
             (buffer-cursor-col buf) (%undo-group-pre-col rec))
       (when (< min-start 30)
         (setf (buffer-package-name buf) (%detect-buffer-package lines)))
       (make-%undo-group :deltas inv-deltas
                         :pre-line (%undo-group-post-line rec)
                         :pre-col (%undo-group-post-col rec)
                         :post-line (%undo-group-pre-line rec)
                         :post-col (%undo-group-pre-col rec))))
    ((consp rec)
     ;; Legacy full-buffer snapshot fallback across live CLOS hot-reload.
     (destructuring-bind (old-lines line col) rec
       (let* ((cur-lines (buffer-lines buf))
              (displaced (%copy-lines-slice cur-lines 0 (length cur-lines)))
              (cur-l (buffer-cursor-line buf))
              (cur-c (buffer-cursor-col buf)))
         (setf (buffer-lines buf) old-lines
               (buffer-cursor-line buf) line
               (buffer-cursor-col buf) col
               (buffer-package-name buf) (%detect-buffer-package old-lines))
         (make-%undo-delta :start 0
                           :old-lines displaced
                           :new-count (length old-lines)
                           :pre-line cur-l
                           :pre-col cur-c
                           :post-line line
                           :post-col col))))))

(defun buffer-undo (buf)
  "Restore the previous buffer state via compact delta and retain the inverse for redo."
  (when (%buffer-undo-stack buf)
    (let ((inv (%apply-undo-record buf (pop (%buffer-undo-stack buf)))))
      (push inv (%buffer-redo-stack buf))
      (%cap-stack! (%buffer-redo-stack buf) *editor-redo-limit*)
      t)))

(defun buffer-redo (buf)
  "Reapply the edit that the last BUFFER-UNDO took back."
  (when (%buffer-redo-stack buf)
    (let ((inv (%apply-undo-record buf (pop (%buffer-redo-stack buf)))))
      (push inv (%buffer-undo-stack buf))
      (%cap-stack! (%buffer-undo-stack buf) *editor-undo-limit*)
      t)))

(defun buffer-toggle-markdown-checkbox (buf &optional (line (buffer-cursor-line buf)))
  "Toggle a Markdown task checkbox (- [ ] <-> - [x]) on LINE of BUF. Returns T if toggled."
  (let* ((lines (buffer-lines buf))
         (idx (max 0 (min (1- (length lines)) line)))
         (text (aref lines idx))
         (len (length text))
         (indent (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) text) len)))
    (when (and (<= (+ indent 5) len)
               (find (char text indent) "-*+")
               (char= (char text (1+ indent)) #\Space)
               (char= (char text (+ indent 2)) #\[)
               (char= (char text (+ indent 4)) #\])
               (find (char text (+ indent 3)) " xX"))
      (let ((pre-l (buffer-cursor-line buf))
            (pre-c (buffer-cursor-col buf))
            (old (vector text))
            (copy (copy-seq text)))
        (%begin-buffer-edit buf)
        (setf (char copy (+ indent 3))
              (if (char= (char text (+ indent 3)) #\Space) #\x #\Space)
              (aref lines idx) copy
              (buffer-modified-p buf) t)
        (%finish-buffer-edit buf idx old 1 pre-l pre-c))
      t)))

(defun buffer-word-count (buf)
  "Count whitespace-separated words across BUF."
  (let ((count 0) (lines (buffer-lines buf)))
    (dotimes (i (length lines) count)
      (let ((s (aref lines i)) (in-word nil))
        (dotimes (j (length s))
          (let ((ws (member (char s j) '(#\Space #\Tab #\Return #\Newline))))
            (cond ((and (not ws) (not in-word)) (incf count) (setf in-word t))
                  (ws (setf in-word nil)))))))))

(defun buffer-text (buf)
  "Join the lines of BUF into a string, preserving intervening newlines."
  (with-output-to-string (out)
    (let ((lines (buffer-lines buf)))
      (dotimes (i (length lines))
        (when (> i 0) (write-char #\Newline out))
        (write-string (aref lines i) out)))))

(defun %write-buffer (buf new-path if-exists)
  (let* ((path (or new-path (buffer-pathname buf)))
         (state (%world-source buf))
         (target (when (and path (generix.world:packaged-p))
                   (or (probe-file path)
                       (let* ((absolute (merge-pathnames path))
                              (dir (uiop:pathname-directory-pathname absolute)))
                         (merge-pathnames (uiop:enough-pathname absolute dir) (truename dir))))))
         (work (when target (ignore-errors (generix.world:working-root)))))
    (unless path
      (error "Buffer ~A has no file path; use :w <path>" (buffer-name buf)))
    (let ((check (%save-check buf)))
      (when check (funcall (car check) path (cdr check))))
    (let ((text (buffer-text buf)))
      (cond
        ((and target (uiop:subpathp target (generix.world:generation-root)))
         (error "Read-only generation. Fork World, then reopen the definition."))
        ((and state (equal (pathname path) (buffer-pathname buf)))
         (generix.world::replace-source (car state) (enough-namestring path (car state))
                                        (cdr state) text)
         (setf (cdr state) text))
        ((and work (uiop:subpathp target work))
         ;; Save As may create a source, never clobber another open document or
         ;; a journal appended since the user visited a different pathname.
         (generix.world::replace-source work (enough-namestring target work) nil text)
         (setf path target (%world-source buf) (cons work text)))
        (t
         (with-open-file (out path :direction :output :if-exists if-exists :if-does-not-exist :create
                                   :external-format :utf-8)
           (write-string text out))
         (setf (%world-source buf) nil)))
      (when (%save-check buf) (setf (cdr (%save-check buf)) text)))
    (setf (buffer-pathname buf) (pathname path)
          (buffer-name buf) (file-namestring (pathname path))
          (buffer-modified-p buf) nil)
    path))

(defun buffer-save (buf &optional new-path)
  "Write BUF to NEW-PATH or its visited file as UTF-8. Clear the dirty flag after success."
  (%write-buffer buf new-path :supersede))

(defun buffer-save-as (buf path)
  "Create a new UTF-8 file and have BUF visit it. Refuse existing destinations.
Resolve a relative name against the Lisp working directory, as for :e."
  (let* ((absolute (merge-pathnames (if (stringp path) (sb-ext:parse-native-namestring path) path)
                                    (truename ".")))
         (dir (uiop:pathname-directory-pathname absolute)))
    (unless (and (pathname-name absolute) (not (wild-pathname-p absolute)))
      (error "Supply a new file name."))
    (when (probe-file absolute)
      (error "Destination exists. Use :w to save the visited file or supply a new name."))
    ;; Resolve the directory, leaving the final component for exclusive
    ;; creation. A failed open must not retarget BUF or clear its edits.
    (%write-buffer buf (merge-pathnames (uiop:enough-pathname absolute dir) (truename dir)) :error)))

(defun %clamp-cursor (buf &optional (insert-p nil))
  (let* ((lines (buffer-lines buf))
         (max-l (max 0 (1- (length lines))))
         (cl (max 0 (min max-l (buffer-cursor-line buf))))
         (llen (length (aref lines cl)))
         (max-c (if insert-p llen (max 0 (1- llen)))))
    (setf (buffer-cursor-line buf) cl
          (buffer-cursor-col buf) (max 0 (min max-c (buffer-cursor-col buf))))))

(defmethod present-object ((buf editor-buffer))
  (values 'presentation-object
          (format nil "#<BUFFER ~S L~D:~D ~S>"
                  (buffer-name buf) (1+ (buffer-cursor-line buf))
                  (buffer-cursor-col buf) (buffer-sandbox-mode buf))))

(defmethod inspect-object ((buf editor-buffer) pane)
  (pane-text-line pane (format nil "BUFFER:   ~S~A" (buffer-name buf)
                               (if (buffer-modified-p buf) " [modified]" ""))
                  :color #xBB9AF7FF)
  (pane-text-line pane (format nil "PATH:     ~A" (or (buffer-pathname buf) "<scratch>")))
  (pane-text-line pane (format nil "PACKAGE:  ~A   LINES: ~D   CURSOR: L~D:~D"
                               (buffer-package-name buf)
                               (length (buffer-lines buf))
                               (1+ (buffer-cursor-line buf))
                               (buffer-cursor-col buf))
                  :color #x7DCFFFFF)
  (pane-text-line pane (format nil "SANDBOX:  ~S (Layer 2 worker)" (buffer-sandbox-mode buf))
                  :color #x9ECE6AFF)
  (pane-divider pane)
  (pane-pill-row
   pane
   (list (list "[TOGGLE SANDBOX]" buf 'presentation-object #xE0AF68FF
               (lambda (h e)
                 (declare (ignore h e))
                 (setf (buffer-sandbox-mode buf)
                       (if (eq (buffer-sandbox-mode buf) :generix) :bare :generix))))
         (list "[SAVE]" buf 'presentation-object #x9ECE6AFF
               (lambda (h e)
                 (declare (ignore h e))
                 (when (buffer-pathname buf) (buffer-save buf)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Lightweight Lisp Scanner (Syntax Coloring, Paren Match, Top-Level Form, Indent)
;;; ---------------------------------------------------------------------------

(defparameter *lisp-definers*
  '("defun" "defmethod" "defgeneric" "defclass" "defstruct" "defmacro"
    "defvar" "defparameter" "defconstant" "defpackage" "in-package"
    "define-protocol" "define-command" "define-presentation-type"
    "define-setting" "define-application" "define-keymap"
    ;; CHROMA GBC DSL definers
    "defchroma-program" "defproc" "definterrupt" "defdata" "defpalette"
    "deftile" "deftileset" "defmap" "defmetasprite" "defblob"
    "defwram" "defwram-var" "defhram-var" "defentity" "defscene"
    "defdialog" "def-sfx" "def-song" "defdata-table" "defgbc-scenario"))

(defparameter *lisp-specials*
  '("let" "let*" "if" "when" "unless" "cond" "case" "ecase" "typecase"
    "loop" "dolist" "dotimes" "lambda" "flet" "labels" "progn" "block"
    "return" "return-from" "unwind-protect" "handler-case" "handler-bind"
    "setf" "setq" "values" "multiple-value-bind" "destructuring-bind"
    "declare" "and" "or" "not" "t" "nil" "eval-when"
    ;; CHROMA GBC DSL special forms
    "goal" "go-state" "with-chroma-program" "with-section"
    "wait-vblank" "lcd-off" "lcd-on" "emit-oam-dma-routine"
    "import-uge-song" "org" "db" "dw" "ds" "lbl"))

(defun %make-keyword-set (words)
  (let ((ht (make-hash-table :test #'equalp :size (max 16 (* 2 (length words))))))
    (dolist (w words ht)
      (setf (gethash w ht) t))))

(defparameter *lisp-definers-table* (%make-keyword-set *lisp-definers*))
(defparameter *lisp-specials-table* (%make-keyword-set *lisp-specials*))

(defun %sym-char-p (ch)
  (and (not (member ch '(#\Space #\Tab #\( #\) #\" #\; #\' #\` #\, #\@)))
       (graphic-char-p ch)))

(defun %number-token-p (tok)
  (and (> (length tok) 0)
       (or (digit-char-p (char tok 0))
           (and (> (length tok) 1)
                (member (char tok 0) '(#\- #\+ #\#))
                (or (digit-char-p (char tok 1))
                    (member (char tok 1) '(#\x #\X #\b #\B)))))))

(defun %number-range-p (line start end)
  (declare (type fixnum start end))
  (let ((len (- end start)))
    (and (> len 0)
         (let ((c0 (char line start)))
           (or (digit-char-p c0)
               (and (> len 1)
                    (or (char= c0 #\-) (char= c0 #\+) (char= c0 #\#))
                    (let ((c1 (char line (1+ start))))
                      (or (digit-char-p c1)
                          (char= c1 #\x) (char= c1 #\X)
                          (char= c1 #\b) (char= c1 #\B)))))))))

(defun %scan-lisp-line (line &optional (theme (active-theme)))
  "Tokenize LINE into a list of (START END RGBA) spans using THEME's live syntax palette."
  (let ((len (length line))
        (i 0)
        (spans '())
        (c-com (theme-syn-com theme))
        (c-str (theme-syn-str theme))
        (c-def (theme-syn-def theme))
        (c-kw  (theme-syn-kw theme))
        (c-num (theme-syn-num theme))
        (c-fg  (theme-well-fg theme))
        (def-ht *lisp-definers-table*)
        (spc-ht *lisp-specials-table*))
    (loop while (< i len) do
      (let ((ch (char line i)))
        (cond
          ((or (char= ch #\Space) (char= ch #\Tab))
           (incf i))
          ((char= ch #\;)
           (push (list i len c-com) spans)
           (setf i len))
          ((char= ch #\")
           (let ((start i))
             (incf i)
             (loop while (< i len) do
               (let ((c (char line i)))
                 (incf i)
                 (cond ((char= c #\\) (when (< i len) (incf i)))
                       ((char= c #\") (return)))))
             (push (list start i c-str) spans)))
          ((or (char= ch #\() (char= ch #\)))
           (push (list i (1+ i) c-kw) spans)
           (incf i))
          ((or (char= ch #\') (char= ch #\`) (char= ch #\,) (char= ch #\@))
           (push (list i (1+ i) c-num) spans)
           (incf i))
          (t
           (let ((start i))
             (loop while (and (< i len) (%sym-char-p (char line i))) do (incf i))
             (when (= i start) (incf i)) ; control character outside a token
             (let* ((tlen (- i start))
                    (c0 (char line start))
                    (col (cond
                           ((char= c0 #\:) c-kw)
                           ((and (<= 1 tlen 24) (alpha-char-p c0))
                            (let ((tok (subseq line start i)))
                              (cond
                                ((gethash tok def-ht) c-def)
                                ((gethash tok spc-ht) c-kw)
                                (t c-fg))))
                           ((%number-range-p line start i) c-num)
                           (t c-fg))))
               (push (list start i col) spans)))))))
    (nreverse spans)))

(defun %find-matching-paren (lines cur-line cur-col)
  "If cursor sits on (or just after) '(' or ')', return (VALUES MATCH-LINE MATCH-COL)."
  (let* ((nlines (length lines))
         (line (aref lines cur-line))
         (llen (length line))
         (col (cond ((and (< cur-col llen) (member (char line cur-col) '(#\( #\)))) cur-col)
                    ((and (> cur-col 0) (<= cur-col llen)
                          (member (char line (1- cur-col)) '(#\( #\))))
                     (1- cur-col))
                    (t nil))))
    (when col
      (let ((ch (char line col)))
        (if (char= ch #\()
            ;; Scan forward
            (let ((depth 0) (in-str nil))
              (loop for l from cur-line below (min nlines (+ cur-line 120)) do
                (let* ((s (aref lines l))
                       (sl (length s))
                       (c0 (if (= l cur-line) col 0)))
                  (loop for c from c0 below sl do
                    (let ((cc (char s c)))
                      (cond
                        (in-str
                         (cond ((char= cc #\\) (incf c))
                               ((char= cc #\") (setf in-str nil))))
                        ((char= cc #\;) (return))
                        ((char= cc #\") (setf in-str t))
                        ((char= cc #\() (incf depth))
                        ((char= cc #\))
                         (decf depth)
                         (when (zerop depth)
                           (return-from %find-matching-paren (values l c))))))))))
            ;; Scan backward
            (let ((depth 0))
              (loop for l from cur-line downto (max 0 (- cur-line 120)) do
                (let* ((s (aref lines l))
                       (c-end (if (= l cur-line) col (1- (length s))))
                       (in-str nil)
                       (limit (length s)))
                  ;; Strip comment tail cleanly by finding first unquoted ;
                  (loop for k from 0 below (length s) do
                    (let ((kc (char s k)))
                      (cond (in-str (cond ((char= kc #\\) (incf k))
                                          ((char= kc #\") (setf in-str nil))))
                            ((char= kc #\") (setf in-str t))
                            ((char= kc #\;) (setf limit k) (return)))))
                  (setf in-str nil)
                  (loop for c from (min c-end (1- limit)) downto 0 do
                    (let ((cc (char s c)))
                      (cond
                        ((char= cc #\") (setf in-str (not in-str)))
                        (in-str nil)
                        ((char= cc #\)) (incf depth))
                        ((char= cc #\()
                         (decf depth)
                         (when (zerop depth)
                           (return-from %find-matching-paren (values l c))))))))))))))
  (values nil nil))

(defun %compute-lisp-indent (lines prev-line-idx)
  "Compute Lisp-aware indentation in spaces for a new line inserted after PREV-LINE-IDX."
  (let ((stack '())
        (in-str nil)
        (start (max 0 (- prev-line-idx 24))))
    (loop for l from start to prev-line-idx do
      (let* ((s (aref lines l))
             (sl (length s)))
        (loop for c from 0 below sl do
          (let ((cc (char s c)))
            (cond
              (in-str
               (cond ((char= cc #\\) (incf c))
                     ((char= cc #\") (setf in-str nil))))
              ((char= cc #\;) (return))
              ((char= cc #\") (setf in-str t))
              ((char= cc #\()
               (push c stack))
              ((char= cc #\))
               (when stack (pop stack))))))))
    (if stack (+ (car stack) 2) 0)))

(defun %symbol-name-at-point (lines cur-line cur-col)
  (let* ((s (aref lines cur-line))
         (len (length s)))
    (when (> len 0)
      (let ((c (min cur-col (1- len))))
        (when (%sym-char-p (char s c))
          (let ((a c) (b c))
            (loop while (and (> a 0) (%sym-char-p (char s (1- a)))) do (decf a))
            (loop while (and (< (1+ b) len) (%sym-char-p (char s (1+ b)))) do (incf b))
            (subseq s a (1+ b))))))))

(defun %resolve-symbol-for-jump (sym-str buf-pkg-name)
  (when (and sym-str (> (length sym-str) 0))
    (let* ((clean (string-trim '(#\' #\# #\:) sym-str))
           (colon (position #\: clean :from-end t))
           (pkg-part (when colon (string-trim '(#\:) (subseq clean 0 colon))))
           (name-part (string-upcase (if colon (subseq clean (1+ colon)) clean))))
      (or (and pkg-part (> (length pkg-part) 0)
               (let ((p (find-package (string-upcase pkg-part))))
                 (and p (find-symbol name-part p))))
          (loop for pname in (list buf-pkg-name "GENERIX.SESSION" "GENERIX.PROTOCOL"
                                   "GENERIX.TIER1" "GENERIX.THEME" "GENERIX.FRONT-PANEL"
                                   "GENERIX.WINDOWS" "GENERIX.APPS"
                                   "GENERIX.EDITOR" "GENERIX.SHELL" "GENERIX.PALETTE"
                                   "GENERIX.SETTINGS" "GENERIX.WORKER" "GENERIX.ISOLATION"
                                   "GENERIX.HAL" "GENERIX.CANVAS" "CL-USER")
                for p = (and pname (find-package (string-upcase pname)))
                for sym = (and p (find-symbol name-part p))
                when (and sym (or (fboundp sym) (find-class sym nil)
                                  (find-protocol sym) (find-command sym)
                                  (find-application sym)))
                  return sym)))))

(defun %find-symbol-source-location (sym)
  "Return (VALUES PATHNAME DEFINITION-NAME) for SYM via SB-INTROSPECT."
  (when (symbolp sym)
    (let* ((sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :function)))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :macro))))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :generic-function))))
           (sources (or sources (ignore-errors (sb-introspect:find-definition-sources-by-name sym :class))))
           (src (first sources))
           (path (and src (generix.world:resolve-source
                           (sb-introspect:definition-source-pathname src)))))
      (when (and path (probe-file path))
        (values path (symbol-name sym))))))

;;; ---------------------------------------------------------------------------
;;; 2b. Markdown spans, soft wrap, selections and word editing
;;; ---------------------------------------------------------------------------
;;;
;;; Everything here works on a buffer alone, so the standalone editor and the
;;; Workbench views lay out, select and edit text in exactly the same way.

(defun %scan-markdown-line (line &optional (theme (active-theme)))
  "Colour a line of prose: headings, quotes, list markers, `code` and [[links]]."
  (let* ((len (length line))
         (fg (theme-well-fg theme))
         (indent (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line) len)))
    (cond
      ((= indent len) nil)
      ((char= (char line indent) #\#) (list (list indent len (theme-syn-def theme))))
      ((char= (char line indent) #\>) (list (list indent len (theme-syn-com theme))))
      ((and (<= (+ indent 3) len) (string= "```" line :start2 indent :end2 (+ indent 3)))
       (list (list indent len (theme-muted-fg theme))))
      (t
       (let ((spans nil) (plain indent) (i indent))
         (flet ((emit (start end colour)
                  (when (< plain start) (push (list plain start fg) spans))
                  (push (list start end colour) spans)
                  (setf plain end i end)))
           ;; A list marker: -, * or + followed by a space (and optional [ ]/[x] checkbox), or digits and a dot.
           (let ((digits (or (position-if-not #'digit-char-p line :start indent) len)))
             (cond ((and (find (char line indent) "-*+") (< (1+ indent) len)
                         (char= (char line (1+ indent)) #\Space))
                    (emit indent (1+ indent) (theme-syn-kw theme))
                    (when (and (<= (+ indent 5) len)
                               (char= (char line (+ indent 2)) #\[)
                               (char= (char line (+ indent 4)) #\])
                               (find (char line (+ indent 3)) " xX"))
                      (let ((checked (not (char= (char line (+ indent 3)) #\Space))))
                        (emit (+ indent 2) (+ indent 5)
                              (if checked (theme-ok-fg theme) (theme-warn-fg theme))))))
                   ((and (> digits indent) (< digits len) (char= (char line digits) #\.))
                    (emit indent (1+ digits) (theme-syn-kw theme)))))
           (loop while (< i len) do
             (let ((ch (char line i)))
               (cond
                 ((char= ch #\`)
                  (let ((close (position #\` line :start (1+ i))))
                    (if close (emit i (1+ close) (theme-syn-str theme)) (incf i))))
                 ((and (char= ch #\[) (< (1+ i) len) (char= (char line (1+ i)) #\[))
                  (let ((close (search "]]" line :start2 (+ i 2))))
                    (if close (emit i (+ close 2) (theme-syn-kw theme)) (incf i))))
                 ((char= ch #\[)
                  (let* ((close (position #\] line :start (1+ i)))
                         (paren (and close (< (1+ close) len) (char= (char line (1+ close)) #\()
                                     (position #\) line :start (1+ close)))))
                    (if paren (emit i (1+ paren) (theme-syn-kw theme)) (incf i))))
                 (t (incf i))))))
         (when (< plain len) (push (list plain len fg) spans))
         (nreverse spans))))))

;;; Soft wrap. A long line is shown on several visual rows. A row ends after
;;; the last space that fits; a token longer than the row is cut at the edge.

(define-setting :editor-line-wrap boolean t
  "Wrap long lines at the edge of the editor instead of scrolling sideways. Applies to the Lisp Editor and to the Workbench's Code and Notes.")

(defparameter *editor-min-font-size* 9
  "Minimum editor font pixel size.")
(defparameter *editor-max-font-size* 28
  "Maximum editor font pixel size.")
(defparameter *editor-default-font-size* 13
  "Default editor font pixel size (100% zoom).")

(define-setting :editor-font-size integer 13
  "Base font size in pixels for the Lisp Editor and the Workbench's Code and Notes views (9..28).")

(defun %clamp-editor-font-size (px)
  (max *editor-min-font-size* (min *editor-max-font-size* (round px))))

(defun %default-editor-font-size ()
  (let ((val (and (find-setting :editor-font-size) (setting-value :editor-font-size))))
    (if (integerp val) (%clamp-editor-font-size val) *editor-default-font-size*)))

(defvar *editor-line-wrap* :setting
  "T or NIL overrides the :EDITOR-LINE-WRAP setting; :SETTING follows it.")

(defvar *wrap-marker* "↪"
  "Shown in the line-number gutter on every visual row after the first of a wrapped line.")

(defun editor-line-wrap-p ()
  "Return the effective soft-wrap preference for editor views."
  (if (eq *editor-line-wrap* :setting)
      (and (find-setting :editor-line-wrap) (setting-value :editor-line-wrap) t)
      (and *editor-line-wrap* t)))

(declaim (inline %blank-char-p))
(defun %blank-char-p (ch) (or (char= ch #\Space) (char= ch #\Tab)))

(defun %wrap-break (line start cols)
  "Where the visual row after the one beginning at START begins, or NIL when
that row is the last. COLS NIL means no wrapping."
  (let ((len (length line)))
    (when (and cols (> (- len start) cols))
      (let* ((limit (+ start cols))
             ;; A space exactly at the edge hangs past it and ends the row.
             (space (loop for i from (min limit (1- len)) above start
                          when (%blank-char-p (char line i)) return i))
             (next (if space (1+ space) limit)))
        (when (< next len) next)))))

(defun line-wrap-starts (line cols)
  "The column at which each visual row of LINE begins. Always starts with 0."
  (cons 0 (loop for start = (%wrap-break line 0 cols) then (%wrap-break line start cols)
                while start collect start)))

(defun %text-rows (line cols)
  (if cols
      (loop for start = 0 then next
            for next = (%wrap-break line start cols)
            count t while next)
      1))

(defparameter *single-row-starts* #(0)
  "Shared zero-allocation wrap-starts vector for lines that fit on one visual row.")

(defparameter *editor-wrap-cache-limit* 4096
  "Maximum number of wrapped line entries cached per buffer.")

(defun %compute-wrap-starts-vec (line cols)
  (let ((first-break (%wrap-break line 0 cols)))
    (if (null first-break)
        *single-row-starts*
        (let ((acc (list first-break 0)))
          (loop for start = (%wrap-break line first-break cols) then (%wrap-break line start cols)
                while start do (push start acc))
          (coerce (nreverse acc) 'simple-vector)))))

(defun %buffer-line-wrap-starts (buf line cols)
  "Return a cached simple-vector of visual-row start columns for LINE at wrap width COLS."
  (if (null cols)
      *single-row-starts*
      (let ((text (aref (buffer-lines buf) line)))
        (if (<= (length text) cols)
            *single-row-starts*
            (let ((table (%buffer-wrap-cache-table buf)))
              (when (or (null table)
                        (not (eql cols (%buffer-wrap-cache-cols buf))))
                (if table
                    (clrhash table)
                    (setf table (make-hash-table :test #'eq :size 128)
                          (%buffer-wrap-cache-table buf) table))
                (setf (%buffer-wrap-cache-cols buf) cols))
              (multiple-value-bind (cached found) (gethash text table)
                (if found
                    cached
                    (let ((starts (%compute-wrap-starts-vec text cols)))
                      (when (>= (hash-table-count table) *editor-wrap-cache-limit*)
                        (clrhash table))
                      (setf (gethash text table) starts)
                      starts))))))))

(defun %row-of-col-from-starts (len starts col)
  (declare (type fixnum len col) (type simple-vector starts))
  (let ((n (length starts)))
    (loop for r fixnum from 0 below n
          for start fixnum = (svref starts r)
          for next = (when (< (1+ r) n) (svref starts (1+ r)))
          when (or (null next) (< col (the fixnum next)))
            return (values r start (or next len)))))

(defun %row-bounds-from-starts (len starts row)
  (declare (type fixnum len row) (type simple-vector starts))
  (let* ((n (length starts))
         (r (max 0 (min (1- n) row)))
         (start (svref starts r))
         (lastp (= r (1- n)))
         (end (if lastp len (svref starts (1+ r)))))
    (values start end lastp)))

(defun buffer-line-rows (buf line cols)
  "How many display rows LINE takes: its visual rows and the extra row below it, if any."
  (+ (length (%buffer-line-wrap-starts buf line cols))
     (if (eql line (buffer-extra-row-line buf)) 1 0)))

(defun %row-of-col (line cols col)
  "Return the visual row of LINE that holds COL, and that row's start and end."
  (loop for row from 0
        for start = 0 then next
        for next = (%wrap-break line start cols)
        when (or (null next) (< col next))
          return (values row start (or next (length line)))))

(defun %row-bounds (line cols row)
  "Start and end of visual row ROW of LINE, and whether it is the last row."
  (loop for r from 0
        for start = 0 then next
        for next = (%wrap-break line start cols)
        when (or (null next) (= r row))
          return (values start (or next (length line)) (null next))))

(defun %normalize-scroll (buf cols)
  (let* ((lines (buffer-lines buf))
         (line (max 0 (min (1- (length lines)) (buffer-scroll-line buf)))))
    (setf (buffer-scroll-line buf) line
          (buffer-scroll-row buf) (max 0 (min (1- (buffer-line-rows buf line cols)) (buffer-scroll-row buf))))
    (when cols (setf (buffer-scroll-col buf) 0))))

(defun %step-rows (buf cols line row delta)
  "The display row DELTA rows from row ROW of LINE, stopping at either end of the buffer."
  (let ((last (1- (length (buffer-lines buf)))))
    (loop while (plusp delta) do
      (let ((left (- (buffer-line-rows buf line cols) row 1)))
        (cond ((<= delta left) (incf row delta) (setf delta 0))
              ((= line last) (incf row left) (setf delta 0))
              (t (decf delta (1+ left)) (incf line) (setf row 0)))))
    (loop while (minusp delta) do
      (cond ((<= (- delta) row) (incf row delta) (setf delta 0))
            ((zerop line) (setf row 0 delta 0))
            (t (incf delta (1+ row)) (decf line)
               (setf row (1- (buffer-line-rows buf line cols))))))
    (values line row)))

(defun %scroll-limit (buf rows cols)
  "The furthest scroll position: the last display row sits at the bottom of the view."
  (let ((last (1- (length (buffer-lines buf)))))
    (%step-rows buf cols last (1- (buffer-line-rows buf last cols)) (- 1 (max 1 rows)))))

(defun buffer-scroll-by (buf delta rows cols)
  "Scroll by DELTA display rows in a view ROWS high whose lines wrap at COLS
(NIL for no wrap). Returns true when the view moved."
  (%normalize-scroll buf cols)
  (let ((old-line (buffer-scroll-line buf)) (old-row (buffer-scroll-row buf)))
    (multiple-value-bind (line row) (%step-rows buf cols old-line old-row delta)
      (multiple-value-bind (max-line max-row) (%scroll-limit buf rows cols)
        (when (or (> line max-line) (and (= line max-line) (> row max-row)))
          (setf line max-line row max-row))
        ;; A view already past the limit (a short buffer) does not jump back.
        (when (and (plusp delta) (or (< line old-line) (and (= line old-line) (< row old-row))))
          (setf line old-line row old-row))
        (setf (buffer-scroll-line buf) line (buffer-scroll-row buf) row)
        (or (/= line old-line) (/= row old-row))))))

(defun buffer-cursor-row (buf cols)
  "The cursor's line, its visual row within that line and that row's first column."
  (let* ((line (buffer-cursor-line buf))
         (text (aref (buffer-lines buf) line))
         (starts (%buffer-line-wrap-starts buf line cols)))
    (multiple-value-bind (row start)
        (%row-of-col-from-starts (length text) starts (buffer-cursor-col buf))
      (values line row start))))

(defun buffer-reveal-cursor (buf rows cols &optional (hcols 72))
  "Scroll just far enough that the cursor is inside a view of ROWS display rows.
Lines wrap at COLS; with COLS NIL the view scrolls sideways within HCOLS columns."
  (%normalize-scroll buf cols)
  (let ((rows (max 1 rows)) (sl (buffer-scroll-line buf)) (sr (buffer-scroll-row buf)))
    (multiple-value-bind (cl cr) (buffer-cursor-row buf cols)
      (cond ((or (< cl sl) (and (= cl sl) (< cr sr)))
             (setf (buffer-scroll-line buf) cl (buffer-scroll-row buf) cr))
            ((or (>= (- cl sl) rows)
                 (>= (+ (- sr) cr (loop for line from sl below cl sum (buffer-line-rows buf line cols)))
                     rows))
             (multiple-value-bind (line row) (%step-rows buf cols cl cr (- 1 rows))
               (setf (buffer-scroll-line buf) line (buffer-scroll-row buf) row)))))
    (unless cols
      (let ((col (buffer-cursor-col buf)) (width (max 1 hcols)))
        (setf (buffer-scroll-col buf)
              (max 0 (- col width -1) (min col (buffer-scroll-col buf))))))
    buf))

(defun buffer-display-rows (buf rows cols)
  "The display rows of a view ROWS high, from the scroll position down. Each is
(LINE START END): columns START to END of LINE. The extra row of a line is
(LINE NIL NIL)."
  (%normalize-scroll buf cols)
  (let ((lines (buffer-lines buf))
        (scroll-line (buffer-scroll-line buf))
        (scroll-row (buffer-scroll-row buf))
        (extra-line (buffer-extra-row-line buf))
        (result nil)
        (count 0))
    (loop for line from scroll-line below (length lines)
          while (< count rows) do
            (let* ((text (aref lines line))
                   (len (length text))
                   (starts (%buffer-line-wrap-starts buf line cols))
                   (nrows (length starts))
                   (r0 (if (= line scroll-line) scroll-row 0)))
              (loop for r fixnum from r0 below nrows
                    while (< count rows) do
                      (let ((start (svref starts r))
                            (end (if (< (1+ r) nrows) (svref starts (1+ r)) len)))
                        (push (list line start end) result)
                        (incf count)))
              (when (and (eql line extra-line) (< count rows))
                (push (list line nil nil) result)
                (incf count))))
    (nreverse result)))

(defun %clamp-row-col (text start end lastp x-col insert-p)
  (declare (ignore text))
  (min (+ start (max 0 x-col))
       (if (and lastp insert-p) end (max start (1- end)))))

(defun buffer-row-position (buf display-rows index x-col cols &optional (insert-p t))
  "The buffer position under column X-COL of display row INDEX of DISPLAY-ROWS.
An index above or below those rows names the text row just outside the view,
so that a drag past the edge scrolls. Returns line and column."
  (let* ((lines (buffer-lines buf))
         (count (length display-rows))
         (outside (cond ((minusp index) -1) ((>= index count) 1) (t 0)))
         (row (cond ((null display-rows) nil)
                    ((minusp outside) (first display-rows))
                    ((plusp outside) (car (last display-rows)))
                    (t (nth index display-rows)))))
    (if (null row)
        (values (buffer-cursor-line buf) (buffer-cursor-col buf))
        (destructuring-bind (line start end) row
          (declare (ignore end))
          (let* ((text (aref lines line))
                 (len (length text))
                 (starts (%buffer-line-wrap-starts buf line cols))
                 (text-rows (length starts))
                 ;; The extra row stands for the last text row of its line.
                 (r (if start (%row-of-col-from-starts len starts start) (1- text-rows))))
            (unless (zerop outside)
              (multiple-value-setq (line r) (%step-rows buf cols line (if start r text-rows) outside))
              (setf text (aref lines line)
                    len (length text)
                    starts (%buffer-line-wrap-starts buf line cols)
                    r (min r (1- (length starts)))))
            (multiple-value-bind (s e lastp) (%row-bounds-from-starts len starts r)
              (values line (%clamp-row-col text s e lastp x-col insert-p))))))))

;;; Selections. The mark is one end and the cursor the other; the range excludes
;;; its far end, as in any GUI editor. Evil's Visual modes keep their own
;;; anchor and are turned into the same kind of range by EDITOR-SELECTION-RANGE.

(defun buffer-clear-selection (buf)
  "Remove the selection anchor without moving point."
  (when (buffer-mark buf) (setf (buffer-mark buf) nil) t))

(defun buffer-selection-bounds (buf)
  "Ordered start line, start column, end line and end column of the selection,
or NIL when nothing is selected."
  (let ((mark (buffer-mark buf)))
    (when mark
      (let* ((lines (buffer-lines buf)) (last (1- (length lines)))
             (ml (max 0 (min last (car mark))))
             (mc (max 0 (min (length (aref lines ml)) (cdr mark))))
             (cl (max 0 (min last (buffer-cursor-line buf))))
             (cc (max 0 (min (length (aref lines cl)) (buffer-cursor-col buf)))))
        (cond ((and (= ml cl) (= mc cc)) nil)
              ((or (< ml cl) (and (= ml cl) (< mc cc))) (values ml mc cl cc))
              (t (values cl cc ml mc)))))))

(defun %region-text (buf sl sc el ec)
  (let ((lines (buffer-lines buf)))
    (if (= sl el)
        (subseq (aref lines sl) sc ec)
        (with-output-to-string (out)
          (write-string (aref lines sl) out :start sc)
          (loop for line from (1+ sl) below el
                do (terpri out) (write-string (aref lines line) out))
          (terpri out)
          (write-string (aref lines el) out :end ec)))))

(defun %delete-region (buf sl sc el ec)
  "Remove the text from (SL, SC) up to but excluding (EL, EC) and leave the cursor at its start."
  (let* ((lines (buffer-lines buf))
         (pre-l (buffer-cursor-line buf))
         (pre-c (buffer-cursor-col buf))
         (merged (concatenate 'string (subseq (aref lines sl) 0 sc) (subseq (aref lines el) ec)))
         (old-count (1+ (- el sl))))
    (%begin-buffer-edit buf)
    (let ((old (%splice-lines! lines sl old-count (vector merged))))
      (setf (buffer-cursor-line buf) sl
            (buffer-cursor-col buf) sc
            (buffer-modified-p buf) t)
      (%finish-buffer-edit buf sl old 1 pre-l pre-c))
    t))

(defun buffer-selection-text (buf)
  "Return the selected text, or NIL for an empty selection."
  (multiple-value-bind (sl sc el ec) (buffer-selection-bounds buf)
    (when sl (%region-text buf sl sc el ec))))

(defun buffer-delete-selection (buf)
  "Delete the selected text as one undoable edit. Returns the deleted text, or NIL."
  (multiple-value-bind (sl sc el ec) (buffer-selection-bounds buf)
    (if sl
        (prog1 (%region-text buf sl sc el ec) (%delete-region buf sl sc el ec))
        (progn (buffer-clear-selection buf) nil))))

(defun %word-char-p (ch) (or (alphanumericp ch) (char= ch #\_) (char= ch #\-)))

(defun buffer-select-word (buf line col)
  "Select the word at LINE and COL, or the single character there. Returns its
start and end columns."
  (let* ((text (aref (buffer-lines buf) line)) (len (length text)))
    (if (zerop len)
        (progn (setf (buffer-mark buf) nil (buffer-cursor-line buf) line (buffer-cursor-col buf) 0)
               (values 0 0))
        (let* ((at (max 0 (min (1- len) col))) (start at) (end (1+ at)))
          (when (%word-char-p (char text at))
            (loop while (and (plusp start) (%word-char-p (char text (1- start)))) do (decf start))
            (loop while (and (< end len) (%word-char-p (char text end))) do (incf end)))
          (setf (buffer-mark buf) (cons line start)
                (buffer-cursor-line buf) line (buffer-cursor-col buf) end)
          (values start end)))))

(defun buffer-select-line (buf line)
  "Select all of logical line LINE."
  (setf (buffer-mark buf) (cons line 0)
        (buffer-cursor-line buf) line
        (buffer-cursor-col buf) (length (aref (buffer-lines buf) line)))
  line)

;;; Readline word motion and kills. A word is a run of letters and digits, and
;;; a motion that runs out of line goes on in the next one.

(defun %word-right-position (buf line col)
  (let* ((lines (buffer-lines buf)) (last (1- (length lines))))
    (loop
      (let* ((text (aref lines line)) (len (length text)))
        (loop while (and (< col len) (not (alphanumericp (char text col)))) do (incf col))
        (cond ((< col len)
               (loop while (and (< col len) (alphanumericp (char text col))) do (incf col))
               (return (values line col)))
              ((= line last) (return (values line len)))
              (t (incf line) (setf col 0)))))))

(defun %word-left-position (buf line col)
  (let ((lines (buffer-lines buf)))
    (loop
      (let ((text (aref lines line)))
        (setf col (min col (length text)))
        (loop while (and (plusp col) (not (alphanumericp (char text (1- col))))) do (decf col))
        (cond ((plusp col)
               (loop while (and (plusp col) (alphanumericp (char text (1- col)))) do (decf col))
               (return (values line col)))
              ((zerop line) (return (values 0 0)))
              (t (decf line) (setf col (length (aref lines line)))))))))

(defun buffer-word-right (buf)
  "Move to the end of the next word (readline forward-word)."
  (multiple-value-bind (line col) (%word-right-position buf (buffer-cursor-line buf) (buffer-cursor-col buf))
    (setf (buffer-cursor-line buf) line (buffer-cursor-col buf) col (%buffer-goal-col buf) nil)
    t))

(defun buffer-word-left (buf)
  "Move to the start of the previous word (readline backward-word)."
  (multiple-value-bind (line col) (%word-left-position buf (buffer-cursor-line buf) (buffer-cursor-col buf))
    (setf (buffer-cursor-line buf) line (buffer-cursor-col buf) col (%buffer-goal-col buf) nil)
    t))

(defun %kill-between (buf sl sc el ec)
  "Delete an ordered range and return its text, or NIL when it is empty."
  (unless (and (= sl el) (= sc ec))
    (prog1 (%region-text buf sl sc el ec) (%delete-region buf sl sc el ec))))

(defun buffer-kill-word-forward (buf)
  "Delete from the cursor to the end of the next word. Returns the text."
  (let ((line (buffer-cursor-line buf)) (col (buffer-cursor-col buf)))
    (multiple-value-bind (el ec) (%word-right-position buf line col)
      (%kill-between buf line col el ec))))

(defun buffer-kill-word-backward (buf)
  "Delete from the start of the previous word to the cursor. Returns the text."
  (let ((line (buffer-cursor-line buf)) (col (buffer-cursor-col buf)))
    (multiple-value-bind (sl sc) (%word-left-position buf line col)
      (%kill-between buf sl sc line col))))

(defun buffer-kill-word-rubout (buf)
  "Delete back to the previous white space (readline unix-word-rubout, Ctrl+W).
At the start of a line it joins the line above. Returns the text."
  (let* ((line (buffer-cursor-line buf)) (text (aref (buffer-lines buf) line))
         (col (min (buffer-cursor-col buf) (length text))) (start col))
    (cond ((and (zerop col) (plusp line))
           (%kill-between buf (1- line) (length (aref (buffer-lines buf) (1- line))) line 0))
          (t (loop while (and (plusp start) (%blank-char-p (char text (1- start)))) do (decf start))
             (loop while (and (plusp start) (not (%blank-char-p (char text (1- start))))) do (decf start))
             (%kill-between buf line start line col)))))

(defun buffer-kill-to-eol (buf)
  "Delete from the cursor to the end of the line; at the end, join the next line. Returns the text."
  (let* ((lines (buffer-lines buf)) (line (buffer-cursor-line buf))
         (len (length (aref lines line))) (col (min (buffer-cursor-col buf) len)))
    (cond ((< col len) (%kill-between buf line col line len))
          ((< line (1- (length lines))) (%kill-between buf line col (1+ line) 0)))))

(defun buffer-kill-to-bol (buf)
  "Delete from the start of the line to the cursor. Returns the text."
  (let* ((line (buffer-cursor-line buf))
         (col (min (buffer-cursor-col buf) (length (aref (buffer-lines buf) line)))))
    (%kill-between buf line 0 line col)))

;;; ---------------------------------------------------------------------------
;;; 3. Live Introspectable Evil-Mode + Emacs-Chord Prefix Keymaps
;;; ---------------------------------------------------------------------------

(defparameter *editor-ctrl-c-keymap*
  (define-keymap :editor-ctrl-c
    "Editor C-c prefix keymap (sandbox eval, promote to live, whole-buffer check)."
    (#x04 #x63 :sandbox-eval-form nil)
    (0    #x63 :sandbox-eval-form nil)
    (#x04 #x70 :promote-pending nil)
    (0    #x70 :promote-pending nil)
    (#x04 #x6B :sandbox-eval-buffer nil)
    (0    #x6B :sandbox-eval-buffer nil)
    (#x04 #x73 :toggle-sandbox-mode nil)
    (0    #x73 :toggle-sandbox-mode nil)
    (#x04 #x67 :prompt-project-grep nil)
    (0    #x67 :prompt-project-grep nil)))

(defparameter *editor-ctrl-x-keymap*
  (define-keymap :editor-ctrl-x
    "Editor C-x prefix keymap (save, open file, switch buffer)."
    (#x04 #x73 :save-buffer nil)
    (0    #x73 :save-buffer nil)
    (#x04 #x66 :prompt-open-file nil)
    (0    #x66 :prompt-open-file nil)
    (0    #x62 :next-buffer nil)
    (#x04 #x62 :next-buffer nil)))

(defparameter *editor-g-keymap*
  (define-keymap :editor-g
    "Evil Normal-mode 'g' prefix keymap (gg top, gd jump-to-definition, gj/gk by visual row)."
    (0 #x67 :goto-top nil)
    (0 #x64 :jump-to-definition nil)
    (0 #x6A :move-down nil)
    (0 #x6B :move-up nil)))

(defparameter *editor-d-keymap*
  (define-keymap :editor-d
    "Evil Normal-mode 'd' prefix keymap (dd delete line)."
    (0 #x64 :delete-line nil)))

(defparameter *editor-y-keymap*
  (define-keymap :editor-y
    "Evil Normal-mode 'y' prefix keymap (yy yank line to Wayland clipboard)."
    (0 #x79 :yank-line nil)))

(defparameter *editor-normal-keymap*
  (define-keymap :editor-normal
    "Evil Normal-mode keymap + live Emacs/SLIME chords."
    ;; Motions
    ;; j and k go by logical line; the arrows and gj/gk go by visual row.
    (0    #x68   :move-left nil)
    (0    #x6A   :line-down nil)
    (0    #x6B   :line-up nil)
    (0    #x6C   :move-right nil)
    (#x04 #xFF51 :word-left nil)
    (#x04 #xFF53 :word-right nil)
    (0    #xFF51 :move-left nil)
    (0    #xFF54 :move-down nil)
    (0    #xFF52 :move-up nil)
    (0    #xFF53 :move-right nil)
    (0    #x77   :word-forward nil)
    (0    #x62   :word-backward nil)
    (0    #x30   :line-start nil)
    (:any #x24   :line-end nil)
    (0    #xFF50 :line-start nil)
    (0    #xFF57 :line-end nil)
    (0    #xFF55 :page-up nil)
    (0    #xFF56 :page-down nil)
    (:any #x47   :goto-bottom nil)
    ;; Editing, Visual, Yank/Paste, Search & mode transitions
    (0    #x69   :enter-insert nil)
    (0    #x61   :append-insert nil)
    (0    #x6F   :open-below nil)
    (:any #x4F   :open-above nil)
    (0    #x76   :enter-visual nil)
    (:any #x56   :enter-visual-line nil)
    (0    #x70   :paste-after nil)
    (:any #x50   :paste-before nil)
    (0    #x78   :delete-char nil)
    (0    #xFFFF :delete-char nil)
    (0    #x75   :undo nil)
    (#x04 #x72   :redo nil)
    (:any #x3A   :open-ex-prompt nil)
    (:any #x2F   :open-search-prompt nil)
    (0    #x6E   :search-next nil)
    (:any #x4E   :search-prev nil)
    ;; Prefix maps & chords
    (0    #xFF0D :follow-line-ref nil)
    (#x04 #x73   :save-buffer nil)
    (0    #x67   :prefix :editor-g)
    (0    #x64   :prefix :editor-d)
    (0    #x79   :prefix :editor-y)
    (#x04 #x63   :prefix :editor-ctrl-c)
    (#x04 #x78   :prefix :editor-ctrl-x)
    (#x08 #x2E   :jump-to-definition nil)))

(defparameter *editor-insert-keymap*
  (define-keymap :editor-insert
    "Evil Insert-mode keymap + live Emacs/SLIME chords."
    (0    #xFF1B :enter-normal nil)
    (0    #xFF0D :newline-and-indent nil)
    (0    #xFF08 :backspace nil)
    (0    #xFF09 :insert-tab nil)
    (0    #xFF51 :move-left nil)
    (0    #xFF54 :move-down nil)
    (0    #xFF52 :move-up nil)
    (0    #xFF53 :move-right nil)
    (0    #xFF50 :line-start nil)
    (0    #xFF57 :line-end nil)
    (0    #xFF55 :page-up nil)
    (0    #xFF56 :page-down nil)
    (0    #xFFFF :delete-char-forward nil)
    ;; Readline: word motion and kills. Killed text goes to the yank register
    ;; (Ctrl+Y brings it back), never to the system clipboard.
    (#x04 #xFF51 :word-left nil)
    (#x04 #xFF53 :word-right nil)
    (#x08 #x62   :word-left nil)
    (#x08 #x66   :word-right nil)
    (#x04 #x77   :kill-word-rubout nil)
    (#x08 #xFF08 :kill-word-backward nil)
    (#x08 #x64   :kill-word-forward nil)
    (#x04 #x61   :line-start nil)
    (#x04 #x65   :line-end nil)
    (#x04 #x6B   :kill-to-eol nil)
    (#x04 #x75   :kill-to-bol nil)
    (#x04 #x68   :backspace nil)
    (#x04 #x64   :delete-char-forward nil)
    (#x04 #x79   :yank-kill nil)
    (#x04 #x73   :save-buffer nil)
    (#x04 #x76   :paste-insert nil)
    ;; Prefix chords active in Insert mode too!
    (#x04 #x63   :prefix :editor-ctrl-c)
    (#x04 #x78   :prefix :editor-ctrl-x)
    (#x08 #x2E   :jump-to-definition nil)))

;;; ---------------------------------------------------------------------------
;;; 4. Native Lisp Code Editor Application (LISP-EDITOR-APP)
;;; ---------------------------------------------------------------------------

;;; The editing core: Evil modes, the ex and search prompt, the yank register
;;; and mouse selection. A host mixes it in and says which buffer is current.
;;; The standalone editor below and the Workbench's Code and Notes views are
;;; both hosts, so a key or a drag means the same thing in all three.
(defgeneric editor-current-buffer (core)
  (:documentation "The buffer that CORE's keys and pointer act on."))

(defstruct paint-rows lines revision count cols first offset extra rows)

(defclass editor-core ()
  ((mode                 :initarg :mode :initform :normal :accessor editor-mode) ;; :normal | :insert | :visual | :visual-line
   (pending-prefix       :initform nil :accessor %editor-pending-prefix)
   (minibuffer-active-p  :initform nil :accessor editor-minibuffer-active-p)
   (minibuffer-prompt    :initform ":" :accessor %editor-minibuffer-prompt)
   (minibuffer-text      :initform ""  :accessor editor-minibuffer-text)
   (search-pattern       :initform ""  :accessor editor-search-pattern)
   (yank-register        :initform ""  :accessor editor-yank-register)
   (status-message       :initarg :status-message :initform "" :accessor editor-status-message)
   ;; The host records the wrap width of its last layout here: NIL for no wrap.
   (wrap-cols            :initform nil :accessor editor-wrap-cols)
   (scale-fp             :initform +canvas-scale-fp-one+ :accessor %editor-scale-fp)
   ;; Per-view font pixel size override (NIL follows :editor-font-size setting).
   (font-size            :initarg :font-size :initform nil :accessor editor-font-size)
   ;; Cached font specs so steady-state painting never conses.
   (cached-font-px       :initform 0   :accessor %editor-cached-font-px)
   (cached-font-spec     :initform nil :accessor %editor-cached-font-spec)
   (cached-gutter-spec   :initform nil :accessor %editor-cached-gutter-spec)
   (paint-rows           :initform nil :accessor %editor-paint-rows)
   ;; Where button 1 went down, while a drag may still follow.
   (drag-origin          :initform nil :accessor %editor-drag-origin)
   (click-count          :initform 0   :accessor %editor-click-count)
   (click-time           :initform 0   :accessor %editor-click-time)
   (click-line           :initform -1  :accessor %editor-click-line)
   (click-col            :initform -1  :accessor %editor-click-col)
   ;; Generic completion & hover documentation state (all NIL/0-init for CLOS reload safety).
   (completion-providers :initarg :completion-providers :initform nil :accessor editor-completion-providers)
   (completion-auto-p    :initarg :completion-auto-p    :initform t   :accessor editor-completion-auto-p)
   (completion-state     :initform nil :accessor %editor-completion-state)
   (cursor-screen-x      :initform 0   :accessor %editor-cursor-screen-x)
   (cursor-screen-y      :initform 0   :accessor %editor-cursor-screen-y)
   (cursor-screen-h      :initform 18  :accessor %editor-cursor-screen-h))
  (:documentation "Modal editing, selection and input state shared by standalone and embedded document views."))

(defun editor-paint-rows (view buf count cols)
  "Return visible (line start end gutter-label) rows, shared only by this view.
Keep BUFFER-DISPLAY-ROWS fresh for callers that own and modify their results."
  (let ((cache (%editor-paint-rows view)))
    (unless (and cache
                 (eq (paint-rows-lines cache) (buffer-lines buf))
                 (eql (paint-rows-revision cache) (buffer-revision buf))
                 (eql (paint-rows-count cache) count)
                 (eql (paint-rows-cols cache) cols)
                 (eql (paint-rows-first cache) (buffer-scroll-line buf))
                 (eql (paint-rows-offset cache) (buffer-scroll-row buf))
                 (eql (paint-rows-extra cache) (buffer-extra-row-line buf)))
      ;; BUFFER-DISPLAY-ROWS normalizes the scroll position, so capture it last.
      (let ((rows (loop for (line start end) in (buffer-display-rows buf count cols)
                        collect (list line start end (when (eql start 0) (format nil "~3D" (1+ line)))))))
        (setf cache (make-paint-rows :lines (buffer-lines buf) :revision (buffer-revision buf)
                                     :count count :cols cols :first (buffer-scroll-line buf)
                                     :offset (buffer-scroll-row buf) :extra (buffer-extra-row-line buf)
                                     :rows rows)
              (%editor-paint-rows view) cache)))
    (paint-rows-rows cache)))

(defun editor-effective-font-size (core)
  "Return CORE's active monospace pixel size (9..28)."
  (let ((explicit (and (slot-boundp core 'font-size) (editor-font-size core))))
    (if (integerp explicit)
        (%clamp-editor-font-size explicit)
        (%default-editor-font-size))))

(defun %sync-editor-font-cache (core)
  (let ((px (editor-effective-font-size core)))
    (unless (and (slot-boundp core 'cached-font-px)
                 (= px (%editor-cached-font-px core))
                 (%editor-cached-font-spec core))
      (let ((gpx (max 8 (- px 2))))
        (setf (%editor-cached-font-px core) px
              (%editor-cached-font-spec core) (if (= px 13) :mono (cons :mono px))
              (%editor-cached-gutter-spec core) (if (= gpx 11) :mono-small (cons :mono gpx)))))
    px))

(defun editor-font-spec (core)
  "Return the zero-cons font spec (:MONO or (:MONO . PX)) for CORE."
  (%sync-editor-font-cache core)
  (%editor-cached-font-spec core))

(defun editor-gutter-font-spec (core)
  "Return the zero-cons gutter font spec (:MONO-SMALL or (:MONO . PX)) for CORE."
  (%sync-editor-font-cache core)
  (%editor-cached-gutter-spec core))

(defun editor-zoom-percent (core)
  "Return CORE's zoom level as an integer percentage of the default 13px font."
  (round (* 100 (editor-effective-font-size core)) *editor-default-font-size*))

(defun editor-set-font-size (core px)
  "Set CORE's font pixel size (clamped to *EDITOR-MIN-FONT-SIZE*..*EDITOR-MAX-FONT-SIZE*)."
  (let ((clamped (%clamp-editor-font-size px)))
    (setf (editor-font-size core) clamped)
    (%sync-editor-font-cache core)
    (setf (editor-status-message core)
          (format nil "Zoom ~Dpx (~D%)" clamped (editor-zoom-percent core)))
    clamped))

(defun editor-zoom-in (core &optional (delta 1))
  "Increase CORE's font size by DELTA pixels."
  (editor-set-font-size core (+ (editor-effective-font-size core) delta)))

(defun editor-zoom-out (core &optional (delta 1))
  "Decrease CORE's font size by DELTA pixels."
  (editor-set-font-size core (- (editor-effective-font-size core) delta)))

(defun editor-zoom-reset (core)
  "Reset CORE's font size to the default (13px / 100%)."
  (setf (editor-font-size core) nil)
  (%sync-editor-font-cache core)
  (let ((px (editor-effective-font-size core)))
    (setf (editor-status-message core)
          (format nil "Zoom reset: ~Dpx (~D%)" px (editor-zoom-percent core)))
    px))

(defgeneric editor-chords-p (core)
  (:documentation "True when Ctrl+C and Ctrl+X without a selection start the SLIME-style
prefix chords. Otherwise they are always Copy and Cut.")
  (:method ((core editor-core)) nil))

(defgeneric editor-host-action (core action window engine)
  (:documentation "Perform an action that belongs to the host (saving, evaluation, buffer
switching). Return true when handled.")
  (:method ((core editor-core) action window engine)
    (declare (ignore action window engine))
    nil))

(defgeneric editor-ex-command (core command argument window engine)
  (:documentation "Run the ex command COMMAND with its ARGUMENT string or NIL. Return true when known.")
  (:method ((core editor-core) command argument window engine)
    (declare (ignore command argument window engine))
    nil))

(defun editor-minibuffer-prompt (core)
  "Return the prefix shown before the active search or ex command."
  (%editor-minibuffer-prompt core))
(defun editor-dragging-p (core)
  "Return true while a pointer selection is in progress."
  (and (%editor-drag-origin core) t))
(defun editor-mode-label (core)
  "Return the short display name for the current editing mode."
  (case (editor-mode core)
    (:insert "INSERT") (:visual "VISUAL") (:visual-line "V-LINE") (t "NORMAL")))

(defclass lisp-editor-app (editor-core)
  ((buffers              :initform nil :accessor editor-buffers)
   (current-buffer       :initform nil :accessor editor-current-buffer)
   (viewport-code-x      :initform 50  :accessor %editor-viewport-code-x)
   (viewport-code-y      :initform 62  :accessor %editor-viewport-code-y)
   (viewport-row-h       :initform 17  :accessor %editor-viewport-row-h)
   (viewport-rows        :initform 24  :accessor %editor-viewport-rows)
   (dragging             :initform nil :accessor %editor-pointer-down-p)
   (reveal-cursor-p      :initform t   :accessor %editor-reveal-cursor-p)
   (scroll-remainder-y   :initform 0.0f0 :accessor %editor-scroll-remainder-y)
   ;; Sandbox-first Layer 2 worker state
   (bare-worker          :initform nil :accessor %editor-bare-worker)
   (generix-worker       :initform nil :accessor %editor-generix-worker)
   (active-worker        :initform nil :accessor editor-sandbox-worker)
   (sandbox-state        :initform :idle :accessor %editor-sandbox-state) ;; :idle :running :ok :error :promoted
   (pending-job-id       :initform nil :accessor %editor-pending-job-id)
   (pending-form         :initform nil :accessor editor-pending-form)
   (pending-package      :initform nil :accessor %editor-pending-package)
   ;; The buffer and lines of the pending form, as (BUFFER START END).
   (pending-range        :initform nil :accessor %editor-pending-range)
   (last-eval-result     :initform nil :accessor editor-last-eval-result)
   (last-promoted-object :initform nil :accessor editor-last-promoted-object))
  (:documentation "Standalone multi-buffer editor with sandbox evaluation and live promotion.")
  (:default-initargs
   :status-message "Evil+Chords: i insert | v visual | / search | y/p clip | C-c C-c sandbox | :w save"))

(defmethod editor-chords-p ((app lisp-editor-app)) t)

(defmethod initialize-instance :after ((app lisp-editor-app) &key)
  (editor-open-scratch app))

(defmethod (setf editor-current-buffer) :after (buf (app lisp-editor-app))
  (declare (ignore buf))
  (setf (%editor-reveal-cursor-p app) t
        (%editor-scroll-remainder-y app) 0.0f0))

(defmethod app-title ((app lisp-editor-app))
  (let ((buf (editor-current-buffer app)))
    (if buf
        (format nil "Lisp Editor :: ~A~A" (buffer-name buf) (if (buffer-modified-p buf) "*" ""))
        "Lisp Editor")))

(defun editor-open-scratch (app)
  "Select the scratch buffer in APP, creating it on first use."
  (let ((existing (find "*scratch*" (editor-buffers app) :key #'buffer-name :test #'string=)))
    (if existing
        (setf (editor-current-buffer app) existing)
        (let ((buf (make-editor-buffer
                    :name "*scratch*"
                    :sandbox-mode :bare
                    :text (format nil ";; *scratch* - Evil Normal/Insert/Visual + SLIME Chords~%;; C-c C-c: sandbox eval in Layer 2 worker | C-c C-p: promote to live desktop~%~%(+ 20 22)~%"))))
          (push buf (editor-buffers app))
          (setf (editor-current-buffer app) buf)))))

(defun editor-open-file (app path &key line symbol-name)
  "Open PATH in APP (reusing existing buffer if open) and optionally jump to LINE or SYMBOL-NAME."
  (let* ((pn (pathname path))
         (tn (or (ignore-errors (truename pn)) pn))
         (existing (find tn (editor-buffers app)
                         :key (lambda (b)
                                (and (buffer-pathname b)
                                     (or (ignore-errors (truename (buffer-pathname b)))
                                         (buffer-pathname b))))
                         :test #'equal)))
    (let ((buf (or existing
                   (let* ((content (if (probe-file tn)
                                       (uiop:read-file-string tn :external-format :utf-8)
                                       ""))
                          (b (make-editor-buffer :name (file-namestring tn)
                                                 :pathname tn
                                                 :text content)))
                     (push b (editor-buffers app))
                     b))))
      (setf (editor-current-buffer app) buf
            (editor-status-message app) (format nil "Opened ~A [pkg ~A, sandbox ~S]"
                                                (buffer-name buf)
                                                (buffer-package-name buf)
                                                (buffer-sandbox-mode buf)))
      (cond
        ((and line (integerp line))
         (editor-jump-to-line app line))
        (symbol-name
         (let ((found-l (buffer-definition-line buf symbol-name)))
           (when found-l (editor-jump-to-line app found-l)))))
      buf)))

(defun buffer-definition-line (buf sym-name)
  "Return the one-based line defining SYM-NAME in BUF."
  (let* ((lines (buffer-lines buf))
         (target (string-downcase (princ-to-string sym-name)))
         (prefixes (list (format nil "(defun ~A" target)
                         (format nil "(defmethod ~A" target)
                         (format nil "(defgeneric ~A" target)
                         (format nil "(defclass ~A" target)
                         (format nil "(defstruct ~A" target)
                         (format nil "(defstruct (~A" target)
                         (format nil "(defmacro ~A" target)
                         (format nil "(define-protocol ~A" target)
                         (format nil "(define-command ~A" target)
                         (format nil "(define-application ~A" target)
                         (format nil "(define-setting :~A" target)
                         (format nil "(define-setting ~A" target)
                         (format nil "(define-keymap ~A" target)
                         (format nil "(define-keymap :~A" target))))
    (dotimes (i (length lines))
      (let ((low (string-downcase (string-trim '(#\Space #\Tab) (aref lines i)))))
        (when (some (lambda (p)
                      (and (>= (length low) (length p))
                           (string= p (subseq low 0 (length p)))))
                    prefixes)
          (return-from buffer-definition-line (1+ i)))))
    nil))

(defun editor-switch-buffer (app &optional target-name)
  "Visit the buffer named TARGET-NAME, or cycle to the next buffer."
  (let ((bufs (editor-buffers app)))
    (when bufs
      (let ((chosen (if target-name
                        (find target-name bufs :key #'buffer-name :test #'string-equal)
                        (let ((pos (or (position (editor-current-buffer app) bufs) 0)))
                          (nth (mod (1+ pos) (length bufs)) bufs)))))
        (when chosen
          (setf (editor-current-buffer app) chosen
                (editor-status-message app) (format nil "Switched to buffer ~A" (buffer-name chosen))))
        chosen))))

(defun editor-jump-to-line (app line-1based)
  "Move point to the start of a one-based line, clamped to the document."
  (let* ((buf (editor-current-buffer app))
         (idx (max 0 (min (1- (length (buffer-lines buf))) (1- line-1based)))))
    (setf (buffer-cursor-line buf) idx
          (buffer-cursor-col buf) 0
          (buffer-scroll-line buf) (max 0 (- idx 4))
          (%editor-reveal-cursor-p app) t
          (buffer-scroll-row buf) 0)
    idx))

(defparameter *editor-syntax-cache-limit* 512
  "Maximum number of per-line syntax span entries cached per buffer.")

(defun buffer-language (buf)
  "Return the normalized generix.syntax language keyword for BUF."
  (let ((syn (buffer-syntax buf)))
    (if (member syn generix.syntax:*languages* :test #'eq) syn :lisp)))

(defun buffer-syntax-engine (buf)
  "Return the cached generix.syntax engine for BUF, creating or refreshing it on language change."
  (let* ((lang (buffer-language buf))
         (eng (and (slot-boundp buf 'syntax-engine) (%buffer-syntax-engine buf))))
    (if (and eng (eq (generix.syntax:syntax-engine-language eng) lang))
        eng
        (setf (%buffer-syntax-engine buf)
              (generix.syntax:make-syntax-engine lang)))))

(defun %syntax-kind-color (kind theme)
  (case kind
    ((:keyword :directive)                   (theme-syn-def theme))
    ((:function :constant :heading :link :bold) (theme-syn-kw theme))
    ((:type :number :checkbox-open)          (theme-syn-num theme))
    ((:string :checkbox-done)                (theme-syn-str theme))
    (:comment                                (theme-syn-com theme))
    ((:operator :punctuation)                (theme-muted-fg theme))
    (otherwise                               (theme-well-fg theme))))

(defvar *rendering-editor* nil)

(defgeneric editor-decorate-spans (view buffer line theme spans)
  (:documentation "Return the syntax runs to paint for LINE in VIEW, before selection and cursor.
SPANS are cached (start end color) triples. Preserve their coverage and never mutate them.")
  (:method ((view editor-core) buffer line theme spans)
    (declare (ignore buffer line theme))
    spans))

(defun buffer-syntax-spans (buf line &optional (theme (active-theme)))
  "Return start, end and theme color triples for a zero-based buffer line.
Only the base syntax is cached by line identity. A view can add context-dependent colors."
  (let ((spans (%base-syntax-spans buf line theme)))
    (if (and *rendering-editor* (eq buf (editor-current-buffer *rendering-editor*)))
        (editor-decorate-spans *rendering-editor* buf line theme spans)
        spans)))

(defun %base-syntax-spans (buf line theme)
  (let* ((syntax (buffer-language buf))
         (tgen (theme-generation))
         (lines (buffer-lines buf))
         (text (aref lines line))
         (table (%buffer-syntax-cache-table buf)))
    (when (or (null table)
              (not (eq syntax (%buffer-syntax-cache-syntax buf)))
              (not (eq theme (%buffer-syntax-cache-theme buf)))
              (not (eql tgen (%buffer-syntax-cache-tgen buf))))
      (if table
          (clrhash table)
          (setf table (make-hash-table :test #'eq :size 128)
                (%buffer-syntax-cache-table buf) table))
      (setf (%buffer-syntax-cache-syntax buf) syntax
            (%buffer-syntax-cache-theme buf) theme
            (%buffer-syntax-cache-tgen buf) tgen))
    (multiple-value-bind (cached found) (gethash text table)
      (if found
          cached
          (let* ((eng (buffer-syntax-engine buf))
                 (raw (generix.syntax:syntax-highlight-line eng lines line :fill t))
                 (spans (loop for (start end kind) in raw
                              collect (list start end (%syntax-kind-color kind theme)))))
            (when (>= (hash-table-count table) *editor-syntax-cache-limit*)
              (clrhash table))
            (setf (gethash text table) spans)
            spans)))))

(defun buffer-matching-paren (buf)
  "Find the line and column of the delimiter matching the one at point."
  (generix.lisp-structural:find-matching-paren
   (buffer-lines buf) (buffer-cursor-line buf) (buffer-cursor-col buf)))

(defun next-form-start (source pos)
  "Skip inter-form whitespace and comments, including nested block comments."
  (let ((end (length source)))
    (loop while (< pos end) for ch = (char source pos)
          do (cond ((member ch '(#\Space #\Tab #\Newline #\Return #\Page)) (incf pos))
                   ((char= ch #\;) (setf pos (or (position #\Newline source :start pos) end)))
                   ((and (char= ch #\#) (< (1+ pos) end) (char= (char source (1+ pos)) #\|))
                    (incf pos 2)
                    (loop with depth = 1 while (and (plusp depth) (< pos end))
                          for a = (char source pos) for b = (when (< (1+ pos) end) (char source (1+ pos)))
                          do (cond ((and (char= a #\#) (eql b #\|)) (incf depth) (incf pos 2))
                                   ((and (char= a #\|) (eql b #\#)) (decf depth) (incf pos 2))
                                   (t (incf pos)))))
                   (t (return))))
    pos))

(defun %join-lines-range (lines start-line end-line)
  "Join LINES[START-LINE..END-LINE] (inclusive) with newlines."
  (declare (type fixnum start-line end-line))
  (with-output-to-string (out)
    (loop for i fixnum from start-line to end-line do
      (when (> i start-line) (write-char #\Newline out))
      (write-string (aref lines i) out))))

(defun %col0-form-opener-p (line)
  (and (plusp (length line))
       (let ((ch (char line 0)))
         (or (char= ch #\()
             (and (char= ch #\#)
                  (not (and (> (length line) 1) (char= (char line 1) #\|))))))))

(defun %scan-line-balance (line in-str block-depth paren-depth)
  "Advance Lisp lexical balance state across LINE.
Returns (VALUES IN-STR BLOCK-DEPTH PAREN-DEPTH UNDERFLOW-P)."
  (declare (type fixnum block-depth paren-depth))
  (let ((len (length line))
        (i 0)
        (underflow nil))
    (declare (type fixnum len i))
    (loop while (< i len) do
      (let ((ch (char line i)))
        (cond
          (in-str
           (cond ((char= ch #\\) (incf i 2))
                 ((char= ch #\") (setf in-str nil) (incf i))
                 (t (incf i))))
          ((plusp block-depth)
           (let ((next (when (< (1+ i) len) (char line (1+ i)))))
             (cond ((and (char= ch #\#) (eql next #\|)) (incf block-depth) (incf i 2))
                   ((and (char= ch #\|) (eql next #\#)) (decf block-depth) (incf i 2))
                   (t (incf i)))))
          ((char= ch #\;)
           (return))
          ((char= ch #\")
           (setf in-str t)
           (incf i))
          ((char= ch #\\)
           (incf i 2))
          ((and (char= ch #\#) (< (1+ i) len))
           (let ((next (char line (1+ i))))
             (cond ((char= next #\\) (incf i 3))
                   ((char= next #\|) (incf block-depth) (incf i 2))
                   (t (incf i)))))
          ((and (char= ch #\|) (< (1+ i) len) (char= (char line (1+ i)) #\#))
           (setf underflow t)
           (incf i 2))
          ((char= ch #\|)
           (incf i)
           (let ((closed nil))
             (loop while (< i len) do
               (let ((c (char line i)))
                 (cond ((char= c #\\) (incf i 2))
                       ((char= c #\|) (setf closed t) (incf i) (return))
                       (t (incf i)))))
             (unless closed (setf underflow t))))
          ((char= ch #\()
           (incf paren-depth)
           (incf i))
          ((char= ch #\))
           (decf paren-depth)
           (when (minusp paren-depth) (setf underflow t))
           (incf i))
          (t (incf i)))))
    (values in-str block-depth paren-depth underflow)))

(defun %reader-prefix-line-p (line)
  "True if LINE begins with a reader conditional or quote prefix that may attach to the next line."
  (let ((trimmed (string-trim '(#\Space #\Tab) line)))
    (and (plusp (length trimmed))
         (or (and (>= (length trimmed) 2)
                  (char= (char trimmed 0) #\#)
                  (or (char= (char trimmed 1) #\+) (char= (char trimmed 1) #\-)))
             (member (char trimmed 0) '(#\' #\` #\,))))))

(defun %local-form-window (lines cur-line)
  "Find a safe local line window (VALUES START-LINE END-LINE) around CUR-LINE,
or (VALUES NIL NIL) when a full-buffer scan should be used."
  (let* ((n (length lines))
         (max-back 512)
         (max-span 1024)
         (min-l (max 0 (- cur-line max-back)))
         (cand nil))
    (loop for l fixnum from cur-line downto min-l
          when (%col0-form-opener-p (aref lines l))
            do (setf cand l) (return))
    (unless cand
      (return-from %local-form-window (values nil nil)))
    ;; Include any immediately preceding reader-conditional / quote prefix line (e.g. #+sbcl).
    (loop while (plusp cand) do
      (let ((prev (loop for k fixnum from (1- cand) downto (max 0 (- cand 8))
                        for s = (string-trim '(#\Space #\Tab) (aref lines k))
                        unless (or (zerop (length s)) (char= (char s 0) #\;))
                          return k)))
        (if (and prev (%reader-prefix-line-p (aref lines prev)))
            (setf cand prev)
            (return))))
    (when (plusp cand)
      (let ((prev-opener nil)
            (check-min (max 0 (- cand 256))))
        (loop for l fixnum from (1- cand) downto check-min
              when (%col0-form-opener-p (aref lines l))
                do (setf prev-opener l) (return))
        (let ((verify-start (or prev-opener check-min))
              (in-str nil) (bdepth 0) (pdepth 0) (bad nil))
          (loop for l fixnum from verify-start below cand do
            (multiple-value-setq (in-str bdepth pdepth bad)
              (%scan-line-balance (aref lines l) in-str bdepth pdepth))
            (when bad (return)))
          (when (or bad in-str (not (zerop bdepth)) (not (zerop pdepth)))
            (return-from %local-form-window (values nil nil))))))
    (let ((in-str nil) (bdepth 0) (pdepth 0) (bad nil)
          (limit (min (1- n) (+ cand max-span))))
      (loop for l fixnum from cand to limit do
        (multiple-value-setq (in-str bdepth pdepth bad)
          (%scan-line-balance (aref lines l) in-str bdepth pdepth))
        (when bad
          (return-from %local-form-window (values nil nil)))
        (when (and (>= l cur-line) (not in-str) (zerop bdepth) (zerop pdepth)
                   (not (%reader-prefix-line-p (aref lines l))))
          (return-from %local-form-window (values cand l)))))
    (values nil nil)))

(defparameter *standard-readtable* (copy-readtable nil)
  "Immutable standard Common Lisp readtable used by suppressed form boundary scanning.")

(defun %read-form-in-slice (source line-offset point &key allow-eof-p)
  "Read top-level forms in SOURCE (starting at LINE-OFFSET) to find the form at POINT.
Returns (VALUES FORM START-LINE END-LINE OK-P)."
  (let ((size (length source))
        (previous nil)
        (*read-eval* nil)
        (*read-suppress* t)
        (*readtable* *standard-readtable*))
    (labels ((emit (start end)
               (values (subseq source start end)
                       (+ line-offset (count #\Newline source :end start))
                       (+ line-offset (count #\Newline source :end end))
                       t)))
      (loop for start = (next-form-start source 0) then (next-form-start source end)
            while (< start size)
            for end = (handler-case
                          (nth-value 1 (read-from-string source t nil :start start :preserve-whitespace t))
                        ;; Let the evaluator diagnose an incomplete form with its original text.
                        (reader-error ()
                          (if allow-eof-p size (return-from %read-form-in-slice (values nil nil nil nil))))
                        (end-of-file ()
                          (if allow-eof-p size (return-from %read-form-in-slice (values nil nil nil nil)))))
            when (or (<= start point (1- end))
                     (and (< point start) (not (find #\Newline source :start point :end start))))
              return (emit start end)
            when (> start point)
              return (cond
                       (previous (emit (car previous) (cdr previous)))
                       ((plusp line-offset) (values nil nil nil nil))
                       (t (values nil nil nil t)))
            do (setf previous (cons start end))
            finally (return (cond
                              (previous (emit (car previous) (cdr previous)))
                              ((plusp line-offset) (values nil nil nil nil))
                              (t (values nil nil nil t))))))))

(defun buffer-form-at-point (buf)
  "Return a top-level form's exact source and inclusive zero-based lines.
Uses a local top-level window for large buffers (falling back to a full scan on
ambiguous multi-line strings/comments or incomplete forms) and the standard
suppressed reader without constructing objects, interning symbols or executing
reader evaluation on the UI thread."
  (let* ((lines (buffer-lines buf))
         (n (length lines))
         (line (buffer-cursor-line buf))
         (col (buffer-cursor-col buf)))
    (when (> n 32)
      (multiple-value-bind (win-start win-end) (%local-form-window lines line)
        (when win-start
          (let* ((slice (%join-lines-range lines win-start win-end))
                 (point (+ (loop for i fixnum from win-start below line
                                 sum (1+ (length (aref lines i))))
                           col)))
            (multiple-value-bind (form sl el ok-p)
                (%read-form-in-slice slice win-start point
                                     :allow-eof-p (= win-end (1- n)))
              (when ok-p
                (return-from buffer-form-at-point
                  (if form (values form sl el) nil))))))))
    (let* ((source (buffer-text buf))
           (point (+ (loop for i fixnum below line sum (1+ (length (aref lines i)))) col)))
      (multiple-value-bind (form sl el ok-p)
          (%read-form-in-slice source 0 point :allow-eof-p t)
        (declare (ignore ok-p))
        (if form (values form sl el) nil)))))

(defun buffer-source-location (buf &optional (name (%symbol-name-at-point
                                                    (buffer-lines buf) (buffer-cursor-line buf)
                                                    (buffer-cursor-col buf))))
  "Return a definition pathname and symbol name suitable for BUFFER-DEFINITION-LINE."
  (when name
    (%find-symbol-source-location
     (if (symbolp name) name (%resolve-symbol-for-jump name (buffer-package-name buf))))))

(defun buffer-replace-text (buf text)
  "Replace the document as one undoable edit, retaining its identity."
  (let* ((old-lines-vec (buffer-lines buf))
         (old (%copy-lines-slice old-lines-vec 0 (length old-lines-vec)))
         (pre-l (buffer-cursor-line buf))
         (pre-c (buffer-cursor-col buf))
         (lines (%string->lines-vector text)))
    (%begin-buffer-edit buf)
    (setf (buffer-lines buf) lines
          (buffer-cursor-line buf) 0 (buffer-cursor-col buf) 0
          (buffer-scroll-line buf) 0 (buffer-scroll-col buf) 0 (buffer-scroll-row buf) 0
          (buffer-modified-p buf) t)
    (%finish-buffer-edit buf 0 old (length lines) pre-l pre-c))
  buf)

(defun editor-jump-to-symbol (app sym-or-name)
  "Find the source of SYM-OR-NAME and visit its definition in APP."
  (let* ((buf (editor-current-buffer app))
         (sym (if (symbolp sym-or-name)
                  sym-or-name
                  (%resolve-symbol-for-jump sym-or-name (buffer-package-name buf)))))
    (multiple-value-bind (path sname) (buffer-source-location buf sym)
      (if path
          (progn
            (editor-open-file app path :symbol-name sname)
            (setf (editor-status-message app)
                  (format nil "Jumped to ~S in ~A" sym (file-namestring path)))
            t)
          (progn
            (setf (editor-status-message app)
                  (format nil "No source location found for ~A" sym-or-name))
            nil)))))

;;; ---------------------------------------------------------------------------
;;; 5. Layer 2 Sandbox-First Eval & Explicit Promote to Live Desktop
;;; ---------------------------------------------------------------------------

(defun %ensure-sandbox-worker (app mode)
  (let ((wk (if (eq mode :generix) (%editor-generix-worker app) (%editor-bare-worker app))))
    (when (and wk (not (member (worker-status wk) '(:starting :ready :busy))))
      (ignore-errors (destroy-worker wk))
      (setf wk nil))
    (unless wk
      (setf wk (spawn-worker (if (eq mode :generix) "editor-sandbox-generix" "editor-sandbox-bare")
                             :mode mode :wait-p nil
                             :memory-mb (if (eq mode :generix) 256 128)))
      (if (eq mode :generix)
          (setf (%editor-generix-worker app) wk)
          (setf (%editor-bare-worker app) wk)))
    (setf (editor-sandbox-worker app) wk)
    wk))

(defun %respawn-sandbox-worker (app)
  (let* ((buf (editor-current-buffer app))
         (mode (buffer-sandbox-mode buf))
         (old (if (eq mode :generix) (%editor-generix-worker app) (%editor-bare-worker app))))
    (when old (ignore-errors (destroy-worker old)))
    (if (eq mode :generix)
        (setf (%editor-generix-worker app) nil)
        (setf (%editor-bare-worker app) nil))
    (%ensure-sandbox-worker app mode)
    (setf (%editor-sandbox-state app) :idle
          (editor-status-message app) (format nil "Respawned clean ~S Layer 2 sandbox worker" mode))))

(defun editor-toggle-sandbox-mode (app)
  "Switch the current buffer between bare SBCL and the Generix sandbox."
  (let* ((buf (editor-current-buffer app))
         (next (if (eq (buffer-sandbox-mode buf) :generix) :bare :generix)))
    (setf (buffer-sandbox-mode buf) next
          (%editor-sandbox-state app) :idle
          (editor-status-message app) (format nil "Buffer ~A sandbox mode -> ~S" (buffer-name buf) next))
    next))

(defun %apply-sandbox-result (app res)
  (when (and res (eq (%editor-sandbox-state app) :running)
             (eql (%editor-pending-job-id app) (generix.worker::worker-eval-result-job-id res))
             (equal (editor-pending-form app) (worker-eval-result-expr res)))
    (setf (editor-last-eval-result app) res)
    (if (worker-eval-result-ok-p res)
        (setf (%editor-sandbox-state app) :ok
              (editor-status-message app)
              (format nil "SANDBOX OK (~Dms) => ~A | C-c C-p to promote live"
                      (worker-eval-result-elapsed-ms res)
                      (worker-eval-result-value-str res)))
        (setf (%editor-sandbox-state app) :error
              (editor-status-message app)
              (format nil "SANDBOX ERR (~Dms): ~A"
                      (worker-eval-result-elapsed-ms res)
                      (worker-eval-result-value-str res))))
    res))

(defun %poll-sandbox-result (app)
  (let ((wk (editor-sandbox-worker app)))
    (when wk
      (let ((res (worker-poll-result wk)))
        (when res
          (%apply-sandbox-result app res))))))

(defun editor-poll-sandbox (app)
  "Non-blocking poll of APP's active Layer 2 sandbox worker. Returns the result
when one completed. Otherwise returns T while the current buffer's eval spark
wants another frame. Either way the host paints the window again."
  (or (%poll-sandbox-result app)
      (let ((buf (editor-current-buffer app)))
        (and buf (editor-spark-tick buf)))))

(defun %submit-sandbox (app source sync)
  ;; Both entry points use the ID returned by the actual submission. A busy
  ;; worker must never acquire a different source while its reply is pending.
  (let* ((buf (editor-current-buffer app))
         (mode (buffer-sandbox-mode buf))
         (pkg (%detect-buffer-package (buffer-lines buf))))
    (when (and (editor-sandbox-worker app) (eq (worker-status (editor-sandbox-worker app)) :busy))
      (setf (editor-status-message app) "Sandbox worker busy — wait or respawn.")
      (return-from %submit-sandbox nil))
    (let* ((wk (%ensure-sandbox-worker app mode))
           (id (handler-case (worker-eval-in-package-async wk source pkg)
                 (error (e)
                   (setf (%editor-sandbox-state app) :error
                         (editor-status-message app) (format nil "Sandbox submission failed: ~A" e))
                   (return-from %submit-sandbox nil)))))
      (setf (buffer-package-name buf) pkg
            (%editor-pending-job-id app) id
            (editor-pending-form app) source
            (%editor-pending-package app) pkg
            (editor-last-eval-result app) nil
            (%editor-sandbox-state app) :running
            (editor-status-message app) (format nil "Evaluating in Layer 2 (~S) sandbox..." mode))
      (if sync
          (loop with deadline = (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
                for result = (%poll-sandbox-result app)
                when result return result
                when (>= (get-internal-real-time) deadline)
                  do (kill-worker wk)
                     (setf (%editor-sandbox-state app) :error
                           (editor-status-message app) "Sandbox timed out")
                     (return nil)
                do (sleep 0.005))
          :submitted))))

(defun %submit-lines (app buf source start end sync)
  "Submit SOURCE, the lines START to END of BUF, and light those lines once the
worker has taken it."
  (let ((submitted (%submit-sandbox app source sync)))
    (when submitted
      (setf (%editor-pending-range app) (list buf start end))
      (editor-eval-feedback buf start end))
    submitted))

(defun editor-sandbox-eval-form (app &key sync)
  "Evaluate the enclosing top-level form in the buffer's Layer 2 sandbox worker first."
  (let ((buf (editor-current-buffer app)))
    (multiple-value-bind (source start end) (buffer-form-at-point buf)
      (if source (%submit-lines app buf source start end sync)
          (progn (setf (editor-status-message app) "No top-level (...) form found at cursor.") nil)))))

(defun editor-sandbox-eval-buffer (app &key sync)
  "Evaluate the entire current buffer in its Layer 2 sandbox worker first."
  (let ((buf (editor-current-buffer app)))
    (%submit-lines app buf (buffer-text buf) 0 (1- (length (buffer-lines buf))) sync)))

(defun editor-promote-pending (app)
  "Promote the last sandbox-validated form into the LIVE desktop SBCL image!"
  (unless (editor-pending-form app)
    (setf (editor-status-message app) "Nothing to promote — run C-c C-c (sandbox eval) first.")
    (return-from editor-promote-pending nil))
  (let ((result (editor-last-eval-result app)))
    (unless (and (eq (%editor-sandbox-state app) :ok) result (worker-eval-result-ok-p result)
                 (eql (%editor-pending-job-id app) (generix.worker::worker-eval-result-job-id result))
                 (equal (editor-pending-form app) (worker-eval-result-expr result)))
      (setf (editor-status-message app) "Promotion requires a successful matching sandbox result.")
      (return-from editor-promote-pending nil)))
  (let* ((code (editor-pending-form app))
         (pkg-name (or (%editor-pending-package app) "CL-USER"))
         (*package* (or (find-package (string-upcase pkg-name)) (find-package :cl-user))))
    (handler-case
        (let ((pos 0)
              (len (length code))
              (last-val nil))
          (loop
            (multiple-value-bind (form next-pos)
                (read-from-string code nil :%eof% :start pos)
              (when (eq form :%eof%) (return))
              (setf last-val (eval form)
                    pos next-pos)
              (when (>= pos len) (return))))
          (let ((entry (generix.world::definition-candidate code pkg-name last-val)))
            (when entry (generix.world::note-live-definition entry)))
          (setf (editor-last-promoted-object app) last-val
                (%editor-sandbox-state app) :promoted
                (editor-status-message app) (format nil "PROMOTED LIVE [~A] => ~S"
                                                    (package-name *package*) last-val))
          ;; The promoted lines light up again, wherever their buffer is shown.
          (destructuring-bind (&optional buf start end) (%editor-pending-range app)
            (when (and buf (member buf (editor-buffers app)))
              (editor-eval-feedback buf start end)))
          (values last-val t))
      ((or error sb-c:compiler-error) (c)
        (setf (%editor-sandbox-state app) :error
              (editor-status-message app) (format nil "PROMOTE ERR: ~A" c))
        (values nil nil)))))

;;; ---------------------------------------------------------------------------
;;; 6. Buffer Editing Primitives & Ex-Minibuffer Commands
;;; ---------------------------------------------------------------------------

(defun buffer-insert-char (buf ch)
  "Insert CH at point, advance one column and mark BUF modified."
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l))
         (old (vector s)))
    (%begin-buffer-edit buf)
    (setf (aref lines l)
          (concatenate 'string (subseq s 0 c) (string ch) (subseq s c))
          (buffer-cursor-col buf) (1+ c)
          (buffer-modified-p buf) t)
    (%finish-buffer-edit buf l old 1 l c)
    t))

(defun buffer-newline (buf)
  "Split the current line at point and indent the new line for its syntax."
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l))
         (old (vector s))
         (head (subseq s 0 c))
         (tail (string-left-trim '(#\Space #\Tab) (subseq s c))))
    (%begin-buffer-edit buf)
    (setf (aref lines l) head)
    (let* ((indent (if (eq (buffer-syntax buf) :markdown)
                       ;; Prose continues at the indentation of its own line.
                       (min c (or (position-if-not #'%blank-char-p head) (length head)))
                       (%compute-lisp-indent lines l)))
           (new-line (concatenate 'string (make-string indent :initial-element #\Space) tail)))
      (%splice-lines! lines (1+ l) 0 (vector new-line))
      (setf (buffer-cursor-line buf) (1+ l)
            (buffer-cursor-col buf) indent
            (buffer-modified-p buf) t)
      (%finish-buffer-edit buf l old 2 l c)
      t)))

(defun buffer-backspace (buf)
  "Remove the previous character, joining lines when point is at column zero."
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf)))
    (cond
      ((> c 0)
       (let* ((s (aref lines l))
              (old (vector s)))
         (%begin-buffer-edit buf)
         (setf (aref lines l) (concatenate 'string (subseq s 0 (1- c)) (subseq s c))
               (buffer-cursor-col buf) (1- c)
               (buffer-modified-p buf) t)
         (%finish-buffer-edit buf l old 1 l c)
         t))
      ((> l 0)
       (let* ((prev (aref lines (1- l)))
              (cur (aref lines l))
              (new-col (length prev)))
         (%begin-buffer-edit buf)
         (let ((old (%splice-lines! lines (1- l) 2 (vector (concatenate 'string prev cur)))))
           (setf (buffer-cursor-line buf) (1- l)
                 (buffer-cursor-col buf) new-col
                 (buffer-modified-p buf) t)
           (%finish-buffer-edit buf (1- l) old 1 l 0))
         t)))))

(defun buffer-delete-char (buf)
  "Delete the character at point if it lies within the current line."
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (s (aref lines l)))
    (when (< c (length s))
      (let ((old (vector s)))
        (%begin-buffer-edit buf)
        (setf (aref lines l) (concatenate 'string (subseq s 0 c) (subseq s (1+ c)))
              (buffer-modified-p buf) t)
        (prog1 (%clamp-cursor buf nil)
          (%finish-buffer-edit buf l old 1 l c))))))

(defun buffer-delete-line (buf)
  "Delete the current line, keeping an empty line in a single-line buffer."
  (let* ((lines (buffer-lines buf))
         (l (buffer-cursor-line buf))
         (c (buffer-cursor-col buf))
         (n (length lines)))
    (%begin-buffer-edit buf)
    (if (= n 1)
        (let ((old (vector (aref lines 0))))
          (setf (aref lines 0) ""
                (buffer-cursor-col buf) 0
                (buffer-modified-p buf) t)
          (prog1 (%clamp-cursor buf nil)
            (%finish-buffer-edit buf 0 old 1 l c)))
        (let ((old (%splice-lines! lines l 1 #())))
          (setf (buffer-modified-p buf) t)
          (prog1 (%clamp-cursor buf nil)
            (%finish-buffer-edit buf l old 0 l c))))))

;;; ---------------------------------------------------------------------------
;;; 6b. Visual Selection, Yank/Paste (Wayland Clipboard) & /Search Helpers
;;; ---------------------------------------------------------------------------

(defun %visual-bounds (buf mode)
  "Return ordered (VALUES START-LINE START-COL END-LINE END-COL) for active visual selection."
  (let* ((lines (buffer-lines buf))
         (max-l (max 0 (1- (length lines))))
         (al (max 0 (min max-l (%buffer-visual-anchor-line buf))))
         (ac (max 0 (%buffer-visual-anchor-col buf)))
         (cl (max 0 (min max-l (buffer-cursor-line buf))))
         (cc (max 0 (buffer-cursor-col buf))))
    (if (eq mode :visual-line)
        (let ((sl (min al cl))
              (el (max al cl)))
          (values sl 0 el (length (aref lines el))))
        (if (or (< al cl) (and (= al cl) (<= ac cc)))
            (values al ac cl cc)
            (values cl cc al ac)))))

(defun %extract-range-text (buf sl sc el ec linewise-p)
  (let ((lines (buffer-lines buf)))
    (with-output-to-string (out)
      (cond
        (linewise-p
         (loop for li from sl to el do
           (write-string (aref lines li) out)
           (write-char #\Newline out)))
        ((= sl el)
         (let* ((s (aref lines sl))
                (a (min sc (length s)))
                (b (min (1+ ec) (length s))))
           (when (< a b)
             (write-string (subseq s a b) out))))
        (t
         (let* ((first-s (aref lines sl))
                (last-s (aref lines el)))
           (write-string (subseq first-s (min sc (length first-s))) out)
           (write-char #\Newline out)
           (loop for li from (1+ sl) below el do
             (write-string (aref lines li) out)
             (write-char #\Newline out))
           (write-string (subseq last-s 0 (min (1+ ec) (length last-s))) out)))))))

(defun %delete-range (buf sl sc el ec linewise-p)
  (let* ((lines (buffer-lines buf))
         (n (length lines))
         (pre-l (buffer-cursor-line buf))
         (pre-c (buffer-cursor-col buf))
         (edit-start sl)
         (old nil)
         (new-count 1))
    (%begin-buffer-edit buf)
    (cond
      (linewise-p
       (let ((count (1+ (- el sl))))
         (if (>= count n)
             (setf edit-start 0
                   old (%splice-lines! lines 0 n #(""))
                   new-count 1
                   (buffer-cursor-line buf) 0
                   (buffer-cursor-col buf) 0)
             (setf edit-start sl
                   old (%splice-lines! lines sl count #())
                   new-count 0
                   (buffer-cursor-line buf) (min sl (1- (length lines)))
                   (buffer-cursor-col buf) 0))))
      ((= sl el)
       (let* ((s (aref lines sl))
              (a (min sc (length s)))
              (b (min (1+ ec) (length s))))
         (setf edit-start sl
               old (vector s)
               new-count 1
               (aref lines sl) (concatenate 'string (subseq s 0 a) (subseq s b))
               (buffer-cursor-line buf) sl
               (buffer-cursor-col buf) a)))
      (t
       (let* ((first-s (aref lines sl))
              (last-s (aref lines el))
              (head (subseq first-s 0 (min sc (length first-s))))
              (tail (subseq last-s (min (1+ ec) (length last-s))))
              (old-count (1+ (- el sl))))
         (setf edit-start sl
               old (%splice-lines! lines sl old-count (vector (concatenate 'string head tail)))
               new-count 1
               (buffer-cursor-line buf) sl
               (buffer-cursor-col buf) (length head)))))
    (setf (buffer-modified-p buf) t)
    (prog1 (%clamp-cursor buf nil)
      (%finish-buffer-edit buf edit-start old new-count pre-l pre-c))))

(defun %yank-text (app eng text &optional (label "selection"))
  (setf (editor-yank-register app) text)
  (let ((copied (copy-clipboard-text (and eng (engine-backend eng)) text)))
    (setf (editor-status-message app)
          (format nil "Yanked ~D chars (~A) ~A" (length text) label
                  (if copied "-> clipboard" "to register only — clipboard copy failed"))))
  text)

(defun %paste-text (app eng &key before-p insert-p)
  (let* ((clip (and eng (engine-backend eng)
                    (backend-clipboard-get (engine-backend eng))))
         (text (if (and clip (> (length clip) 0))
                   clip
                   (editor-yank-register app)))
         (buf (editor-current-buffer app)))
    (when (or (null text) (zerop (length text)))
      (setf (editor-status-message app) "Clipboard and yank register are empty.")
      (return-from %paste-text nil))
    (buffer-insert-text buf text :before-p before-p :insert-p insert-p)
    (setf (editor-status-message app) (format nil "Pasted ~D chars." (length text)))
    t))

(defun buffer-insert-text (buf text &key before-p (insert-p t))
  "Insert literal (possibly multiline) TEXT with one undo record. In normal
mode a trailing newline uses linewise paste semantics."
  (when (plusp (length text))
    (let* ((lines (buffer-lines buf))
           (l (buffer-cursor-line buf))
           (pre-c (buffer-cursor-col buf))
           (linewise-p (and (not insert-p)
                            (char= (char text (1- (length text))) #\Newline)))
           (edit-start l)
           (old nil)
           (new-count 1))
      (%begin-buffer-edit buf)
      (if linewise-p
          (let* ((trimmed (subseq text 0 (1- (length text))))
                 (plines (%string->lines-vector trimmed))
                 (k (length plines))
                 (ins-at (if before-p l (1+ l))))
            (setf edit-start ins-at
                  old (%splice-lines! lines ins-at 0 plines)
                  new-count k
                  (buffer-cursor-line buf) ins-at
                  (buffer-cursor-col buf) 0))
          (let* ((cur (aref lines l))
                 (col (cond
                        ((or insert-p before-p) (min pre-c (length cur)))
                        ((zerop (length cur)) 0)
                        (t (min (length cur) (1+ pre-c)))))
                 (plines (%string->lines-vector text))
                 (k (length plines)))
            (if (= k 1)
                (let ((p0 (aref plines 0)))
                  (setf edit-start l
                        old (vector cur)
                        new-count 1
                        (aref lines l)
                        (concatenate 'string (subseq cur 0 col) p0 (subseq cur col))
                        (buffer-cursor-col buf)
                        (if insert-p
                            (+ col (length p0))
                            (max 0 (+ col (length p0) -1)))))
                (let ((head (subseq cur 0 col))
                      (tail (subseq cur col))
                      (extra (1- k))
                      (ins-vec (make-array k)))
                  (setf (aref ins-vec 0) (concatenate 'string head (aref plines 0)))
                  (loop for i from 1 below (1- k) do
                    (setf (aref ins-vec i) (aref plines i)))
                  (setf (aref ins-vec extra) (concatenate 'string (aref plines (1- k)) tail)
                        edit-start l
                        old (%splice-lines! lines l 1 ins-vec)
                        new-count k
                        (buffer-cursor-line buf) (+ l extra)
                        (buffer-cursor-col buf) (length (aref plines (1- k))))))))
      (setf (buffer-modified-p buf) t)
      (%clamp-cursor buf insert-p)
      (%finish-buffer-edit buf edit-start old new-count l pre-c)
      t)))

(defun %count-search-matches (lines pattern)
  (if (or (null pattern) (zerop (length pattern)))
      0
      (let ((total 0)
            (plen (length pattern)))
        (dotimes (li (length lines))
          (let ((line (aref lines li))
                (pos 0))
            (loop for hit = (search pattern line :start2 pos :test #'char-equal)
                  while hit do
                    (incf total)
                    (setf pos (+ hit (max 1 plen))))))
        total)))

(defun %buffer-search-match-count (buf pattern)
  "Return the case-insensitive match count for PATTERN in BUF, cached by (revision, pattern)."
  (if (or (null pattern) (zerop (length pattern)))
      0
      (let ((rev (buffer-revision buf)))
        (if (and (eql rev (%buffer-search-count-rev buf))
                 (stringp (%buffer-search-count-pattern buf))
                 (string-equal pattern (%buffer-search-count-pattern buf)))
            (%buffer-search-count-value buf)
            (let ((total (%count-search-matches (buffer-lines buf) pattern)))
              (setf (%buffer-search-count-rev buf) rev
                    (%buffer-search-count-pattern buf) (copy-seq pattern)
                    (%buffer-search-count-value buf) total)
              total)))))

(defun %search-in-buffer (app pattern &key backward-p)
  (when (or (null pattern) (zerop (length pattern)))
    (setf (editor-status-message app) "No active search pattern (use /pattern).")
    (return-from %search-in-buffer nil))
  (let* ((buf (editor-current-buffer app))
         (lines (buffer-lines buf))
         (n (length lines))
         (cl (buffer-cursor-line buf))
         (cc (buffer-cursor-col buf))
         (found-l nil)
         (found-c nil))
    (if backward-p
        (block bsearch
          ;; Earlier on current line
          (let* ((cur (aref lines cl))
                 (lim (min (length cur) cc))
                 (hit (when (> lim 0)
                        (search pattern cur :end2 lim :from-end t :test #'char-equal))))
            (when hit (setf found-l cl found-c hit) (return-from bsearch)))
          ;; Previous lines up to 0, then wrap from bottom
          (loop for step from 1 to n do
            (let* ((li (mod (- cl step) n))
                   (hit (search pattern (aref lines li) :from-end t :test #'char-equal)))
              (when hit (setf found-l li found-c hit) (return-from bsearch)))))
        (block fsearch
          ;; Later on current line
          (let* ((cur (aref lines cl))
                 (st (min (length cur) (1+ cc)))
                 (hit (when (< st (length cur))
                        (search pattern cur :start2 st :test #'char-equal))))
            (when hit (setf found-l cl found-c hit) (return-from fsearch)))
          ;; Subsequent lines down to n-1, then wrap around to cl
          (loop for step from 1 to n do
            (let* ((li (mod (+ cl step) n))
                   (hit (search pattern (aref lines li) :test #'char-equal)))
              (when hit (setf found-l li found-c hit) (return-from fsearch))))))
    (if found-l
        (let ((total (%buffer-search-match-count buf pattern)))
          (setf (buffer-cursor-line buf) found-l
                (buffer-cursor-col buf) found-c
                (editor-status-message app)
                (format nil "/~A -> L~D:~D (~D matches)" pattern (1+ found-l) found-c total))
          t)
        (progn
          (setf (editor-status-message app) (format nil "Pattern not found: /~A" pattern))
          nil))))

(defun editor-project-grep (app pattern)
  "Search project source files for PATTERN (case-insensitive) and open clickable *grep* buffer."
  (let* ((pat (string-trim '(#\Space #\Tab) (or pattern "")))
         (root (ignore-errors (asdf:system-source-directory :generix)))
         (hits '()))
    (when (zerop (length pat))
      (setf (editor-status-message app) "Usage: :grep <pattern>")
      (return-from editor-project-grep nil))
    (when root
      (dolist (glob '("lisp/*.lisp" "apps/*/*.lisp" "c/*.c" "c/*.cpp" "c/*.h" "tests/*.lisp" "docs/*.md" "scripts/*"))
        (dolist (p (ignore-errors (directory (merge-pathnames glob root))))
          (unless (uiop:directory-pathname-p p)
            (let* ((full (namestring p))
                   (rstr (namestring root))
                   (rel (if (and (>= (length full) (length rstr))
                                 (string= rstr (subseq full 0 (length rstr))))
                            (subseq full (length rstr))
                            (file-namestring p))))
              (ignore-errors
                (with-open-file (in p :direction :input :external-format :utf-8)
                  (loop for line = (read-line in nil nil)
                        for lno from 1
                        while (and line (< (length hits) 120)) do
                          (when (search pat line :test #'char-equal)
                            (push (format nil "~A:~D: ~A" rel lno
                                          (string-trim '(#\Space #\Tab) line))
                                  hits))))))))))
    (setf hits (nreverse hits))
    (let* ((header (format nil ";; Project grep for ~S (~D matches) - press Return on any line to jump!"
                           pat (length hits)))
           (text (format nil "~A~%~{~A~^~%~}" header (or hits (list ";; (no matches)"))))
           (existing (find "*grep*" (editor-buffers app) :key #'buffer-name :test #'string=))
           (buf (or existing (make-editor-buffer :name "*grep*" :text text :sandbox-mode :generix))))
      (incf (buffer-revision buf))
      (setf (buffer-lines buf) (%string->lines-vector text)
            (%buffer-undo-stack buf) nil
            (%buffer-redo-stack buf) nil
            (buffer-cursor-line buf) (if hits 1 0)
            (buffer-cursor-col buf) 0
            (buffer-scroll-line buf) 0
            (buffer-scroll-col buf) 0
            (buffer-modified-p buf) nil)
      (unless existing
        (push buf (editor-buffers app)))
      (setf (editor-current-buffer app) buf
            (editor-mode app) :normal
            (editor-status-message app) (format nil "Grep ~S -> ~D matches" pat (length hits)))
      (length hits))))

(defun %follow-line-ref (app)
  "If current line starts with path:line: (e.g. inside *grep*), open that file at that line."
  (let* ((buf (editor-current-buffer app))
         (line (aref (buffer-lines buf) (buffer-cursor-line buf)))
         (c1 (position #\: line)))
    (when (and c1 (> c1 1) (< (1+ c1) (length line)))
      (let* ((path-part (subseq line 0 c1))
             (rest (subseq line (1+ c1)))
             (c2 (position #\: rest))
             (lstr (if c2 (subseq rest 0 c2) rest))
             (lno (and (> (length lstr) 0) (every #'digit-char-p lstr) (parse-integer lstr)))
             (root (ignore-errors (asdf:system-source-directory :generix)))
             (full (and lno root (probe-file (merge-pathnames path-part root)))))
        (when full
          (editor-open-file app full :line lno)
          t)))))

(defun %execute-ex-command (core win eng raw)
  (let* ((trimmed (string-trim '(#\Space #\Tab) raw))
         (sp (position #\Space trimmed))
         (cmd (if sp (subseq trimmed 0 sp) trimmed))
         (arg (when sp (string-trim '(#\Space #\Tab) (subseq trimmed (1+ sp))))))
    (handler-case
        (cond
          ((and (> (length cmd) 0) (every #'digit-char-p cmd))
           (editor-jump-to-line core (parse-integer cmd)))
          ((string= cmd "zoom")
           (cond ((or (null arg) (zerop (length arg)))
                  (setf (editor-status-message core)
                        (format nil "Zoom ~Dpx (~D%)" (editor-effective-font-size core) (editor-zoom-percent core))))
                 ((member arg '("+" "in") :test #'string-equal) (editor-zoom-in core))
                 ((member arg '("-" "out") :test #'string-equal) (editor-zoom-out core))
                 ((member arg '("0" "reset") :test #'string-equal) (editor-zoom-reset core))
                 ((every #'digit-char-p arg) (editor-set-font-size core (parse-integer arg)))
                 (t (setf (editor-status-message core) "Usage: :zoom [+|-|reset|<px>]"))))
          ((editor-ex-command core cmd arg win eng))
          (t
           (setf (editor-status-message core) (format nil "Unknown ex command: :~A" trimmed))))
      (error (c)
        (setf (editor-status-message core) (format nil "ERR: ~A" c))))))

(defmethod editor-ex-command ((app lisp-editor-app) cmd arg win eng)
  (declare (ignore eng))
  (cond
    ((or (string= cmd "w") (string= cmd "write"))
     (let* ((buf (editor-current-buffer app))
            (p (if (plusp (length arg)) (buffer-save-as buf arg) (buffer-save buf))))
       (setf (editor-status-message app) (format nil "Wrote ~A" p))))
    ((or (string= cmd "e") (string= cmd "edit"))
     (if (and arg (> (length arg) 0))
         (editor-open-file app arg)
         (setf (editor-status-message app) "Usage: :e <filepath>")))
    ((or (string= cmd "b") (string= cmd "buffer"))
     (editor-switch-buffer app (when (and arg (> (length arg) 0)) arg)))
    ((string= cmd "grep")
     (editor-project-grep app arg))
    ((string= cmd "sandbox")
     (cond
       ((and arg (string-equal arg "bare"))
        (setf (buffer-sandbox-mode (editor-current-buffer app)) :bare
              (editor-status-message app) "Sandbox mode -> :BARE"))
       ((and arg (string-equal arg "generix"))
        (setf (buffer-sandbox-mode (editor-current-buffer app)) :generix
              (editor-status-message app) "Sandbox mode -> :GENERIX"))
       (t (editor-toggle-sandbox-mode app))))
    ((or (string= cmd "q") (string= cmd "quit"))
     (invoke-command 'close-window (window-entry win)))
    (t (return-from editor-ex-command nil)))
  t)

(defun %ensure-cursor-visible (buf visible-rows &optional (visible-cols 72) wrap-cols)
  (buffer-reveal-cursor buf visible-rows wrap-cols (max 16 visible-cols)))

(defun %move-vertically (buf direction cols insert-p)
  "Move one visual row up or down, keeping the column the motion started from."
  (let* ((lines (buffer-lines buf))
         (line (buffer-cursor-line buf))
         (col (buffer-cursor-col buf))
         (text (aref lines line))
         (starts (%buffer-line-wrap-starts buf line cols))
         (kept (%buffer-goal-col buf)))
    (multiple-value-bind (row start) (%row-of-col-from-starts (length text) starts col)
      ;; The goal survives only while the cursor is where the last such motion left it.
      (let ((goal (if (and kept (= line (second kept)) (= col (third kept)))
                      (first kept)
                      (- col start)))
            (rows (length starts)))
        (cond ((and (plusp direction) (< (1+ row) rows)) (incf row))
              ((plusp direction)
               (when (< line (1- (length lines))) (incf line) (setf row 0)))
              ((plusp row) (decf row))
              ((plusp line)
               (decf line)
               (setf row (1- (length (%buffer-line-wrap-starts buf line cols))))))
        (let* ((target (aref lines line))
               (target-starts (%buffer-line-wrap-starts buf line cols)))
          (multiple-value-bind (s e lastp) (%row-bounds-from-starts (length target) target-starts row)
            (setf (buffer-cursor-line buf) line
                  (buffer-cursor-col buf) (%clamp-row-col target s e lastp goal insert-p)
                  (%buffer-goal-col buf) (list goal line (buffer-cursor-col buf)))))))))

(defun buffer-move (buf action &key insert-p cols)
  "Apply a navigation action; return true when recognized. With COLS the lines
wrap at that width and :MOVE-UP and :MOVE-DOWN go by visual row."
  (let ((lines (buffer-lines buf)))
    (case action
      (:move-left
       (setf (buffer-cursor-col buf) (max 0 (1- (buffer-cursor-col buf)))))
      (:move-right
       (incf (buffer-cursor-col buf))
       (%clamp-cursor buf insert-p))
      (:move-up (%move-vertically buf -1 cols insert-p))
      (:move-down (%move-vertically buf 1 cols insert-p))
      (:line-up (%move-vertically buf -1 nil insert-p))
      (:line-down (%move-vertically buf 1 nil insert-p))
      (:word-left (buffer-word-left buf) (%clamp-cursor buf insert-p))
      (:word-right (buffer-word-right buf) (%clamp-cursor buf insert-p))
      (:word-forward
       (let* ((s (aref lines (buffer-cursor-line buf)))
              (len (length s))
              (c (buffer-cursor-col buf)))
         (loop while (and (< c len) (%sym-char-p (char s c))) do (incf c))
         (loop while (and (< c len) (not (%sym-char-p (char s c)))) do (incf c))
         (setf (buffer-cursor-col buf) c)
         (%clamp-cursor buf insert-p)))
      (:word-backward
       (let* ((s (aref lines (buffer-cursor-line buf)))
              (c (max 0 (1- (buffer-cursor-col buf)))))
         (loop while (and (> c 0) (not (%sym-char-p (char s c)))) do (decf c))
         (loop while (and (> c 0) (%sym-char-p (char s (1- c)))) do (decf c))
         (setf (buffer-cursor-col buf) c)))
      (:line-start (setf (buffer-cursor-col buf) 0))
      (:line-end
       (let ((llen (length (aref lines (buffer-cursor-line buf)))))
         (setf (buffer-cursor-col buf) (if insert-p llen (max 0 (1- llen))))))
      (:goto-top
       (setf (buffer-cursor-line buf) 0 (buffer-cursor-col buf) 0
             (buffer-scroll-line buf) 0 (buffer-scroll-row buf) 0))
      (:goto-bottom
       (setf (buffer-cursor-line buf) (1- (length lines)) (buffer-cursor-col buf) 0))
      (:page-up
       (setf (buffer-cursor-line buf) (max 0 (- (buffer-cursor-line buf) 12)))
       (%clamp-cursor buf insert-p))
      (:page-down
       (setf (buffer-cursor-line buf) (min (1- (length lines)) (+ (buffer-cursor-line buf) 12)))
       (%clamp-cursor buf insert-p))
      (otherwise (return-from buffer-move nil)))
    t))

;;; ---------------------------------------------------------------------------
;;; 6c. The shared editing core: selection range, clipboard, actions and keys
;;; ---------------------------------------------------------------------------

(defun editor-selection-range (core)
  "What is selected in CORE's buffer: start line and column, end line and
column (excluded), and whether whole lines are selected. NIL when nothing is.
Covers a mouse or Shift selection and both Visual modes."
  (let* ((buf (editor-current-buffer core)) (mode (editor-mode core)))
    (case mode
      ((:visual :visual-line)
       (multiple-value-bind (sl sc el ec) (%visual-bounds buf mode)
         (let ((end (length (aref (buffer-lines buf) el))))
           (if (eq mode :visual-line)
               (values sl 0 el end t)
               (values sl (min sc (length (aref (buffer-lines buf) sl))) el (min (1+ ec) end) nil)))))
      (t (buffer-selection-bounds buf)))))

(defun %clipboard-text (core eng)
  "The system clipboard, or the yank register when the clipboard is empty."
  (let ((clip (and eng (engine-backend eng) (backend-clipboard-get (engine-backend eng)))))
    (if (and clip (plusp (length clip))) clip (editor-yank-register core))))

(defun %leave-visual (core line col)
  (let ((buf (editor-current-buffer core)))
    (when (member (editor-mode core) '(:visual :visual-line))
      (setf (editor-mode core) :normal
            (buffer-cursor-line buf) line
            (buffer-cursor-col buf) col)
      (%clamp-cursor buf nil))))

(defun editor-copy (core eng)
  "Copy the selection, or the current line when nothing is selected, to the
system clipboard and the yank register."
  (let ((buf (editor-current-buffer core)))
    (multiple-value-bind (sl sc el ec linewise) (editor-selection-range core)
      (cond (sl
             (%yank-text core eng
                         (if linewise
                             (%extract-range-text buf sl 0 el 0 t)
                             (%region-text buf sl sc el ec))
                         (if linewise "lines" "selection"))
             (%leave-visual core sl sc))
            (t
             (%yank-text core eng
                         (format nil "~A~%" (aref (buffer-lines buf) (buffer-cursor-line buf)))
                         "line")))
      t)))

(defun editor-cut (core eng)
  "Move the selection only after the system clipboard accepts all its text.
An explicit Cut is different from a modal delete into the local register."
  (let ((buf (editor-current-buffer core)))
    (multiple-value-bind (sl sc el ec linewise) (editor-selection-range core)
      (unless sl
        (setf (editor-status-message core) "Nothing selected to cut.")
        (return-from editor-cut nil))
      (let ((text (if linewise (%extract-range-text buf sl 0 el 0 t)
                      (%region-text buf sl sc el ec))))
        (unless (copy-clipboard-text (and eng (engine-backend eng)) text)
          (setf (editor-status-message core) "Cut canceled. Clipboard copy failed. Selection kept.")
          (return-from editor-cut nil))
        (setf (editor-yank-register core) text
              (editor-status-message core) (format nil "Cut ~D chars to clipboard." (length text)))
        (if linewise (%delete-range buf sl 0 el 0 t)
            (%delete-region buf sl sc el ec))
        (when (member (editor-mode core) '(:visual :visual-line))
          (setf (editor-mode core) :normal)
          (%clamp-cursor buf nil))
        t))))

(defun editor-paste (core eng)
  "Insert the system clipboard at the cursor, in place of the selection if there is one."
  (let ((buf (editor-current-buffer core))
        (text (%clipboard-text core eng))
        (insert-p (eq (editor-mode core) :insert)))
    (when (or (null text) (zerop (length text)))
      (setf (editor-status-message core) "Clipboard and yank register are empty.")
      (return-from editor-paste nil))
    (multiple-value-bind (sl sc el ec linewise) (editor-selection-range core)
      (cond ((null sl)
             (buffer-insert-text buf text :insert-p insert-p))
            (linewise
             (%with-single-undo (buf)
               (%delete-range buf sl 0 el 0 t)
               (buffer-insert-text buf text :before-p t :insert-p nil))
             (setf (editor-mode core) :normal))
            (t
             (%with-single-undo (buf)
               (%delete-region buf sl sc el ec)
               (buffer-insert-text buf text :insert-p t))
             (unless insert-p
               (setf (editor-mode core) :normal)
               (%clamp-cursor buf nil)))))
    (setf (editor-status-message core) (format nil "Pasted ~D chars." (length text)))
    t))

(defun %keep-kill (core text)
  "Killed text goes to the yank register, where Ctrl+Y and p find it."
  (when (and text (plusp (length text)))
    (setf (editor-yank-register core) text))
  t)

(defun %insert-char (core ch)
  "Type CH, replacing the selection if there is one."
  (let ((buf (editor-current-buffer core)))
    (multiple-value-bind (sl sc el ec) (buffer-selection-bounds buf)
      (if sl
          (%with-single-undo (buf)
            (%delete-region buf sl sc el ec)
            (buffer-insert-char buf ch))
          (buffer-insert-char buf ch)))
    t))

(defun %dispatch-editor-action (core win eng action)
  (let* ((buf (editor-current-buffer core))
         (lines (buffer-lines buf))
         (insert-p (eq (editor-mode core) :insert)))
    ;; A selection made with the mouse or Shift: deleting removes it, typing a
    ;; line break replaces it, and anything else lets go of it.
    (when (buffer-mark buf)
      (case action
        ((:backspace :delete-char-forward :delete-char)
         (buffer-delete-selection buf)
         (return-from %dispatch-editor-action t))
        ((:newline-and-indent :insert-tab)
         (multiple-value-bind (sl sc el ec) (buffer-selection-bounds buf)
           (when sl
             (%with-single-undo (buf)
               (%delete-region buf sl sc el ec)
               (%dispatch-editor-action core win eng action))
             (return-from %dispatch-editor-action t))))
        (otherwise (buffer-clear-selection buf))))
    (when (buffer-move buf action :insert-p insert-p :cols (editor-wrap-cols core))
      (return-from %dispatch-editor-action t))
    (case action
      (:enter-insert
       (setf (editor-mode core) :insert
             (editor-status-message core) "-- INSERT --"))
      (:append-insert
       (setf (editor-mode core) :insert)
       (incf (buffer-cursor-col buf))
       (%clamp-cursor buf t)
       (setf (editor-status-message core) "-- INSERT --"))
      (:open-below
       (setf (editor-mode core) :insert
             (buffer-cursor-col buf) (length (aref lines (buffer-cursor-line buf))))
       (buffer-newline buf))
      (:open-above
       (let ((l (buffer-cursor-line buf))
             (c (buffer-cursor-col buf)))
         (%begin-buffer-edit buf)
         (let ((old (%splice-lines! lines l 0 #(""))))
           (setf (buffer-cursor-col buf) 0
                 (buffer-modified-p buf) t
                 (editor-mode core) :insert)
           (%finish-buffer-edit buf l old 1 l c))))
      (:enter-normal
       (setf (editor-mode core) :normal
             (editor-status-message core) "-- NORMAL --")
       (%clamp-cursor buf nil))
      (:enter-visual
       (setf (editor-mode core) :visual
             (%buffer-visual-anchor-line buf) (buffer-cursor-line buf)
             (%buffer-visual-anchor-col buf) (buffer-cursor-col buf)
             (editor-status-message core) "-- VISUAL -- (h/j/k/l move | y yank | d delete | Esc cancel)"))
      (:enter-visual-line
       (setf (editor-mode core) :visual-line
             (%buffer-visual-anchor-line buf) (buffer-cursor-line buf)
             (%buffer-visual-anchor-col buf) 0
             (editor-status-message core) "-- VISUAL LINE -- (j/k move | y yank | d delete | Esc cancel)"))
      (:yank-line
       (let ((line-text (concatenate 'string (aref lines (buffer-cursor-line buf)) (string #\Newline))))
         (%yank-text core eng line-text "line")))
      (:yank-selection
       (let ((linewise-p (eq (editor-mode core) :visual-line)))
         (multiple-value-bind (sl sc el ec) (%visual-bounds buf (editor-mode core))
           (let ((txt (%extract-range-text buf sl sc el ec linewise-p)))
             (%yank-text core eng txt (if linewise-p "visual lines" "visual selection"))
             (setf (editor-mode core) :normal
                   (buffer-cursor-line buf) sl
                   (buffer-cursor-col buf) (if linewise-p 0 sc))
             (%clamp-cursor buf nil)))))
      (:delete-selection
       (let ((linewise-p (eq (editor-mode core) :visual-line)))
         (multiple-value-bind (sl sc el ec) (%visual-bounds buf (editor-mode core))
           (let ((txt (%extract-range-text buf sl sc el ec linewise-p)))
             (%yank-text core eng txt "deleted selection")
             (%delete-range buf sl sc el ec linewise-p)
             (setf (editor-mode core) :normal)))))
      (:paste-after (%paste-text core eng :before-p nil :insert-p nil))
      (:paste-before (%paste-text core eng :before-p t :insert-p nil))
      (:paste-insert (editor-paste core eng))
      (:open-search-prompt
       (setf (editor-minibuffer-active-p core) t
             (%editor-minibuffer-prompt core) "/"
             (editor-minibuffer-text core) ""))
      (:search-next (%search-in-buffer core (editor-search-pattern core) :backward-p nil))
      (:search-prev (%search-in-buffer core (editor-search-pattern core) :backward-p t))
      (:newline-and-indent (buffer-newline buf))
      (:backspace (buffer-backspace buf))
      (:insert-tab
       (%with-single-undo (buf)
         (buffer-insert-char buf #\Space)
         (buffer-insert-char buf #\Space)))
      (:delete-char (buffer-delete-char buf))
      (:delete-char-forward
       ;; In Insert mode Delete at the end of a line joins the next one.
       (let ((line (buffer-cursor-line buf)) (col (buffer-cursor-col buf)))
         (cond ((< col (length (aref lines line)))
                (%delete-region buf line col line (1+ col)))
               ((< line (1- (length lines)))
                (%delete-region buf line col (1+ line) 0)))))
      (:delete-line
       (let ((line-text (concatenate 'string (aref lines (buffer-cursor-line buf)) (string #\Newline))))
         (%yank-text core eng line-text "deleted line")
         (buffer-delete-line buf)))
      (:kill-to-eol (%keep-kill core (buffer-kill-to-eol buf)))
      (:kill-to-bol (%keep-kill core (buffer-kill-to-bol buf)))
      (:kill-word-rubout (%keep-kill core (buffer-kill-word-rubout buf)))
      (:kill-word-backward (%keep-kill core (buffer-kill-word-backward buf)))
      (:kill-word-forward (%keep-kill core (buffer-kill-word-forward buf)))
      (:yank-kill
       (let ((text (editor-yank-register core)))
         (when (plusp (length text)) (buffer-insert-text buf text :insert-p insert-p))))
      (:undo
       (if (buffer-undo buf)
           (setf (editor-status-message core) "Undo.")
           (setf (editor-status-message core) "Already at oldest change."))
       (%clamp-cursor buf insert-p))
      (:redo
       (if (buffer-redo buf)
           (setf (editor-status-message core) "Redo.")
           (setf (editor-status-message core) "Already at newest change."))
       (%clamp-cursor buf insert-p))
      (:open-ex-prompt
       (setf (editor-minibuffer-active-p core) t
             (%editor-minibuffer-prompt core) ":"
             (editor-minibuffer-text core) ""))
      (otherwise
       (unless (editor-host-action core action win eng)
         (setf (editor-status-message core) (format nil "~(~A~) is not available here." action)))))
    t))

(defmethod editor-host-action ((app lisp-editor-app) action win eng)
  (declare (ignore win eng))
  (let* ((buf (editor-current-buffer app)) (lines (buffer-lines buf)))
    (case action
      (:prompt-open-file
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) ":"
             (editor-minibuffer-text app) "e "))
      (:prompt-project-grep
       (setf (editor-minibuffer-active-p app) t
             (%editor-minibuffer-prompt app) ":"
             (editor-minibuffer-text app) "grep "))
      (:follow-line-ref (%follow-line-ref app))
      (:save-buffer
       (handler-case
           (let ((p (buffer-save buf)))
             (setf (editor-status-message app) (format nil "Saved ~A" p)))
         (error (c) (setf (editor-status-message app) (format nil "Save ERR: ~A" c)))))
      (:next-buffer (editor-switch-buffer app))
      (:jump-to-definition
       (let ((sym-str (%symbol-name-at-point lines (buffer-cursor-line buf) (buffer-cursor-col buf))))
         (if sym-str
             (editor-jump-to-symbol app sym-str)
             (setf (editor-status-message app) "No symbol under cursor."))))
      (:sandbox-eval-form (editor-sandbox-eval-form app))
      (:sandbox-eval-buffer (editor-sandbox-eval-buffer app))
      (:promote-pending (editor-promote-pending app))
      (:toggle-sandbox-mode (editor-toggle-sandbox-mode app))
      (otherwise (return-from editor-host-action nil)))
    t))

(defun %selecting-motion (ks clean-mods)
  "The motion that Shift with this key extends the selection by, in Insert mode."
  (when (= 1 (logand clean-mods #x09))
    (if (logtest clean-mods #x04)
        (case ks (#xFF51 :word-left) (#xFF53 :word-right))
        (case ks
          (#xFF51 :move-left) (#xFF53 :move-right) (#xFF52 :move-up) (#xFF54 :move-down)
          (#xFF50 :line-start) (#xFF57 :line-end) (#xFF55 :page-up) (#xFF56 :page-down)))))

(defun editor-handle-key (core win eng ks mods)
  "One key press for the editing core. WIN and ENG are passed on to host
actions and the clipboard; either may be NIL. Returns true when consumed."
  (let ((clean-mods (logand mods #x0D)) ;; Ctrl | Alt | Shift
        (buf (editor-current-buffer core)))
    ;; A key ends a drag, and the next press starts a new click sequence.
    (setf (%editor-drag-origin core) nil
          (%editor-click-line core) -1)
    (cond
      ;; 1) Active minibuffer prompt (: ex-command OR / search)
      ((editor-minibuffer-active-p core)
       (cond
         ((= ks #xFF1B)
          (setf (editor-minibuffer-active-p core) nil
                (editor-minibuffer-text core) ""
                (editor-status-message core) "Cancelled."))
         ((= ks #xFF0D)
          (let ((prompt (%editor-minibuffer-prompt core))
                (cmd (editor-minibuffer-text core)))
            (setf (editor-minibuffer-active-p core) nil
                  (editor-minibuffer-text core) "")
            (if (string= prompt "/")
                (progn
                  (setf (editor-search-pattern core) cmd)
                  (%search-in-buffer core cmd :backward-p nil))
                (%execute-ex-command core win eng cmd))))
         ((= ks #xFF08)
          (let ((txt (editor-minibuffer-text core)))
            (when (> (length txt) 0)
              (setf (editor-minibuffer-text core) (subseq txt 0 (1- (length txt)))))))
         ((and (zerop (logand clean-mods #x0C)) (keysym-character ks))
          (setf (editor-minibuffer-text core)
                (concatenate 'string (editor-minibuffer-text core) (string (keysym-character ks))))))
       t)

      ;; 2) Active prefix chord map (C-c, C-x, g, d, y)
      ((%editor-pending-prefix core)
       (let ((pmap (%editor-pending-prefix core)))
         (setf (%editor-pending-prefix core) nil)
         (if (= ks #xFF1B)
             (progn (setf (editor-status-message core) "Prefix cancelled.") t)
             (multiple-value-bind (cmd arg found) (lookup-key pmap clean-mods ks)
               (declare (ignore arg))
               (if found
                   (%dispatch-editor-action core win eng cmd)
                   (progn
                     (setf (editor-status-message core)
                           (format nil "Unbound key after ~S (0x~X)" pmap ks))
                     t))))))

      ;; 3) Clipboard. With a selection Ctrl+C and Ctrl+X always copy and cut.
      ;; Without one they still do, unless the host keeps them as prefix chords.
      ((and (= clean-mods #x04) (= ks #x63)
            (or (editor-selection-range core) (not (editor-chords-p core))))
       (editor-copy core eng))
      ((and (= clean-mods #x04) (= ks #x78)
            (or (editor-selection-range core) (not (editor-chords-p core))))
       (editor-cut core eng)
       t)
      ((and (= clean-mods #x04) (= ks #x76))
       (editor-paste core eng)
       t)

      ;; 3b) Font zoom shortcuts: Ctrl+= / Ctrl++ / Ctrl+- / Ctrl+0 (works in Normal, Insert, Visual)
      ((and (logbitp 2 clean-mods) (not (logbitp 3 clean-mods))
            (member ks '(#x3D #x2B #xFFAB)))
       (editor-zoom-in core)
       t)
      ((and (logbitp 2 clean-mods) (not (logbitp 3 clean-mods))
            (member ks '(#x2D #x5F #xFFAD)))
       (editor-zoom-out core)
       t)
      ((and (logbitp 2 clean-mods) (not (logbitp 3 clean-mods))
            (member ks '(#x30 #xFFB0)))
       (editor-zoom-reset core)
       t)

      ;; 4) Active Visual / Visual-Line selection mode
      ((member (editor-mode core) '(:visual :visual-line))
       (cond
         ((= ks #xFF1B) (%dispatch-editor-action core win eng :enter-normal))
         ((and (zerop clean-mods) (= ks #x79)) (%dispatch-editor-action core win eng :yank-selection))
         ((and (zerop clean-mods) (or (= ks #x64) (= ks #x78)))
          (%dispatch-editor-action core win eng :delete-selection))
         ((and (zerop clean-mods) (= ks #x76))
          (%dispatch-editor-action core win eng (if (eq (editor-mode core) :visual) :enter-normal :enter-visual)))
         ((= ks #x56)
          (%dispatch-editor-action core win eng (if (eq (editor-mode core) :visual-line) :enter-normal :enter-visual-line)))
         (t
          (multiple-value-bind (cmd arg found) (lookup-key *editor-normal-keymap* clean-mods ks)
            (cond
              ((and found (eq cmd :prefix))
               (setf (%editor-pending-prefix core) arg
                     (editor-status-message core) (format nil "Prefix ~S..." arg))
               t)
              (found
               (%dispatch-editor-action core win eng cmd))
              (t nil))))))

      ;; 5) Active mode keymap (:editor-normal or :editor-insert)
      (t
       (let* ((insert-p (eq (editor-mode core) :insert))
              (km (if insert-p *editor-insert-keymap* *editor-normal-keymap*))
              (extend (and insert-p (%selecting-motion ks clean-mods))))
         (multiple-value-bind (cmd arg found) (lookup-key km clean-mods ks)
           (cond
             (extend
              (unless (buffer-mark buf)
                (setf (buffer-mark buf) (cons (buffer-cursor-line buf) (buffer-cursor-col buf))))
              (buffer-move buf extend :insert-p t :cols (editor-wrap-cols core)))
             ((and found (eq cmd :prefix))
              (when (or (editor-chords-p core)
                        (not (member arg '(:editor-ctrl-c :editor-ctrl-x))))
                (setf (%editor-pending-prefix core) arg
                      (editor-status-message core) (format nil "Prefix ~S..." arg))
                t))
             (found
              (%dispatch-editor-action core win eng cmd))
             ((and insert-p (zerop (logand clean-mods #x0C)) (keysym-character ks))
              (%insert-char core (keysym-character ks)))
             (t nil))))))))

;;; The pointer. A host turns a pixel into a line and an insertion column and
;;; calls these. Button 1 down places the cursor and may start a drag; a second
;;; and third press in the same place select the word and the line.

(defvar *editor-multi-click-ms* 400
  "Two presses in the same place within this many milliseconds are a double click.")

(defun %clamp-position (buf line col)
  (let* ((lines (buffer-lines buf))
         (line (max 0 (min (1- (length lines)) line))))
    (values line (max 0 (min (length (aref lines line)) col)))))

(defun editor-pointer-press (core line col &key (now (get-internal-real-time)))
  "Button 1 went down over LINE and COL. Returns 1, 2 or 3: the click count."
  (let ((buf (editor-current-buffer core)))
    (multiple-value-bind (line col) (%clamp-position buf line col)
      (let* ((ms (floor (* 1000 (- now (%editor-click-time core))) internal-time-units-per-second))
             (again (and (= line (%editor-click-line core))
                         (<= (abs (- col (%editor-click-col core))) 1)
                         (<= 0 ms *editor-multi-click-ms*)))
             (count (if again (1+ (mod (%editor-click-count core) 3)) 1))
             (insert-p (eq (editor-mode core) :insert)))
        (setf (%editor-click-count core) count (%editor-click-time core) now
              (%editor-click-line core) line (%editor-click-col core) col
              (%editor-pending-prefix core) nil
              (%editor-drag-origin core) nil
              (buffer-mark buf) nil
              (%buffer-goal-col buf) nil)
        (when (member (editor-mode core) '(:visual :visual-line))
          (setf (editor-mode core) :normal))
        (ecase count
          (1 (setf (buffer-cursor-line buf) line (buffer-cursor-col buf) col
                   (%editor-drag-origin core) (cons line col))
             (%clamp-cursor buf insert-p))
          (2 (multiple-value-bind (start end) (buffer-select-word buf line col)
               ;; Outside Insert mode the same characters become a Visual selection.
               (unless insert-p
                 (setf (buffer-mark buf) nil)
                 (when (< start end)
                   (setf (editor-mode core) :visual
                         (%buffer-visual-anchor-line buf) line
                         (%buffer-visual-anchor-col buf) start
                         (buffer-cursor-col buf) (1- end))))))
          (3 (if insert-p
                 (buffer-select-line buf line)
                 (setf (editor-mode core) :visual-line
                       (%buffer-visual-anchor-line buf) line
                       (%buffer-visual-anchor-col buf) 0
                       (buffer-cursor-line buf) line
                       (buffer-cursor-col buf) 0))))
        count))))

(defun editor-pointer-drag (core line col)
  "The pointer moved to LINE and COL with button 1 held. Returns true when the selection changed."
  (let ((origin (%editor-drag-origin core)) (buf (editor-current-buffer core)))
    (when origin
      (multiple-value-bind (line col) (%clamp-position buf line col)
        (let ((old-line (buffer-cursor-line buf)) (old-col (buffer-cursor-col buf))
              (old-mode (editor-mode core)) (old-mark (buffer-mark buf)))
          (cond
            ((eq old-mode :insert)
             (setf (buffer-mark buf) (or old-mark (cons (car origin) (cdr origin)))
                   (buffer-cursor-line buf) line (buffer-cursor-col buf) col))
            ((or (eq old-mode :visual) (/= line (car origin)) (/= col (cdr origin)))
             ;; Evil: a drag outside Insert mode is a Visual selection.
             (setf (editor-mode core) :visual
                   (%buffer-visual-anchor-line buf) (car origin)
                   (%buffer-visual-anchor-col buf)
                   (max 0 (min (cdr origin) (1- (length (aref (buffer-lines buf) (car origin))))))
                   (buffer-cursor-line buf) line (buffer-cursor-col buf) col)
             (%clamp-cursor buf nil)))
          (or (/= old-line (buffer-cursor-line buf)) (/= old-col (buffer-cursor-col buf))
              (not (eq old-mode (editor-mode core))) (not (eq old-mark (buffer-mark buf)))))))))

(defun editor-pointer-release (core)
  "Button 1 came up: the drag, if any, is over and its selection stays."
  (setf (%editor-drag-origin core) nil)
  t)

;;; ---------------------------------------------------------------------------
;;; 7. APPLICATION-PROTOCOL Methods (Render, Key, Click, Scroll)
;;; ---------------------------------------------------------------------------

(defun %viewport-wrap-cols (app)
  (and (editor-line-wrap-p) (editor-wrap-cols app)))

(defmethod app-handle-scroll ((app lisp-editor-app) win eng dx dy discrete)
  (declare (ignore eng dx))
  (let ((buf (editor-current-buffer app)))
    (when buf
      (multiple-value-bind (delta next-rem)
          (if (not (zerop discrete))
              (values (* (normalize-scroll-steps dy discrete) 3) 0.0f0)
              (if (zerop dy)
                  (values 0 (%editor-scroll-remainder-y app))
                  (let* ((step-px (float (max 8 (%editor-viewport-row-h app)) 1.0f0))
                         (accum (+ (%editor-scroll-remainder-y app) (/ (float dy 1.0f0) step-px))))
                    (truncate accum))))
        (setf (%editor-scroll-remainder-y app) (float next-rem 1.0f0))
        (when (and (/= delta 0)
                   (buffer-scroll-by buf delta (%editor-viewport-rows app) (%viewport-wrap-cols app)))
          (setf (%editor-reveal-cursor-p app) nil
                (native-window-dirty-p win) t)
          t)))))

(defun %col-for-pixel-x (line code-x click-x insert-p
                         &optional (font :mono) (scale-fp +canvas-scale-fp-one+))
  "Map pixel coordinate CLICK-X relative to CODE-X onto a character column via O(log L) binary search."
  (let ((len (length line)))
    (when (or (zerop len) (<= click-x code-x))
      (return-from %col-for-pixel-x 0))
    (let ((rel (- click-x code-x))
          (lo 0)
          (hi len))
      (declare (type fixnum len lo hi))
      (loop while (< lo hi) do
        (let* ((mid-idx (ash (+ lo hi) -1))
               (w0 (measure-text-at-scale line scale-fp :font font :end mid-idx))
               (w1 (measure-text-at-scale line scale-fp :font font :end (1+ mid-idx)))
               (mid-px (truncate (+ w0 w1) 2)))
          (if (< rel mid-px)
              (setf hi mid-idx)
              (setf lo (1+ mid-idx)))))
      (if (< lo len)
          lo
          (if insert-p len (max 0 (1- len)))))))

(defun %editor-position-at-x (buf rows index cols x font scale-fp)
  "Resolve a pointer X relative to the visible text, using the painted row's scale."
  (let ((row (and (<= 0 index) (nth index rows))))
    (if (and row (second row))
        (destructuring-bind (line start end) row
          (let* ((full (aref (buffer-lines buf) line))
                 (from (if cols start (min (buffer-scroll-col buf) end)))
                 (text (if (and (zerop from) (= end (length full))) full (subseq full from end)))
                 (col (+ from (%col-for-pixel-x text 0 x t font scale-fp))))
            ;; The end of a wrapped row is the start of the next one.
            (values line (if (= end (length full)) col (min col (max from (1- end)))))))
        (buffer-row-position buf rows index
                             (+ (if cols 0 (buffer-scroll-col buf))
                                (max 0 (round x (max 1 (measure-text-at-scale "M" scale-fp :font font)))))
                             cols t))))

(defun %viewport-position (app win eng)
  "The buffer line and insertion column under the pointer in APP's code viewport."
  (let* ((buf (editor-current-buffer app))
         (entry (window-entry win))
         (lx (- (truncate (engine-pointer-x eng)) (surface-entry-x entry)))
         (ly (- (truncate (engine-pointer-y eng)) (surface-entry-y entry)))
         (font (editor-font-spec app))
         (row-h (max 1 (%editor-viewport-row-h app)))
         (cols (%viewport-wrap-cols app))
         (rows (buffer-display-rows buf (%editor-viewport-rows app) cols))
         (index (floor (- ly (%editor-viewport-code-y app)) row-h)))
    (%editor-position-at-x buf rows index cols (- lx (%editor-viewport-code-x app))
                           font (%editor-scale-fp app))))

(defmethod app-handle-click ((app lisp-editor-app) win eng box)
  (let ((obj (presentation-box-object box)))
    (cond
      ((eq obj :code-viewport)
       (let ((buf (editor-current-buffer app)))
         (multiple-value-bind (line col) (%viewport-position app win eng)
           (let ((clicks (editor-pointer-press app line col)))
             (setf (%editor-pointer-down-p app) t
                   (%editor-reveal-cursor-p app) t
                   (editor-status-message app)
                   (case clicks
                     (2 "Word selected.")
                     (3 "Line selected.")
                     (t (format nil "Cursor -> L~D:~D" (1+ (buffer-cursor-line buf))
                                (buffer-cursor-col buf))))
                   (native-window-dirty-p win) t)))
         t))
      (obj
       (invoke-command 'inspect-anything obj)))))

;;; This window has no pointer capture, so a drag is followed for as long as
;;; the pointer stays over it; the release, a key or the next press ends it.
(defmethod app-pointer-button :around ((app lisp-editor-app) win eng x y button state mods)
  (declare (ignore x y mods))
  (when (and (= button 272) (zerop state))
    (setf (%editor-pointer-down-p app) nil)
    (editor-pointer-release app))
  (call-next-method))

(defmethod app-pointer-motion :around ((app lisp-editor-app) win eng x y)
  (declare (ignore x y))
  (if (and (%editor-pointer-down-p app) (editor-dragging-p app))
      (multiple-value-bind (line col) (%viewport-position app win eng)
        (when (editor-pointer-drag app line col)
          (setf (%editor-reveal-cursor-p app) t
                (native-window-dirty-p win) t))
        t)
      (call-next-method)))

(defmethod app-handle-key ((app lisp-editor-app) win eng kc ks mods st)
  (declare (ignore kc))
  (when (= st +hal-key-pressed+)
    (setf (%editor-pointer-down-p app) nil
          (%editor-reveal-cursor-p app) t)
    (editor-handle-key app win eng ks mods)))

(defun %row-x (text start col font canvas)
  "Pixels from the start of a display row to column COL of its line."
  (let ((end (max start (min col (length text)))))
    (cond ((= start end) 0)
          ((zerop start) (measure-text-at-scale text (canvas-scale-fp canvas) :end end :font font))
          (t (canvas-measure-text canvas text :start start :end end :font font)))))

(defun %editor-columns (width font scale-fp)
  "Fit monospace cells in WIDTH without rounding each cell to a logical pixel."
  (let ((handle (scaled-font-handle font scale-fp)))
    (if handle
        (floor (canvas-scale-px width scale-fp)
               (max 1 (generix.canvas::%measure-prefix handle "M" 1)))
        (floor width (max 1 (measure-text "M" :font font))))))

(defun paint-unsaved-edge (canvas x y width &optional (height 2))
  (canvas-fill-rect canvas x y width (min height 2) #xF5B942FF))

(defmethod app-render ((app lisp-editor-app) pane)
  (let* ((c (pane-ctx-canvas pane))
         (th (active-theme))
         (cr (theme-chrome-ramp th))
         (ar (theme-active-ramp th))
         (buf (editor-current-buffer app))
         (lines (buffer-lines buf))
         (nlines (length lines))
         (mode (editor-mode app))
         (sstate (%editor-sandbox-state app))
         (smode (buffer-sandbox-mode buf)))
    ;; Unified 5px Motif window frame + titlebar
    (pane-header pane (app-title app) :badge (editor-mode-label app))

    ;; Sandbox Mode toggle + clickable buffer tabs (Motif raised bevel buttons)
    (let ((tabs (list (list (format nil "[SANDBOX:~A]" smode) buf 'presentation-object
                            (if (eq smode :generix) #xBB9AF7FF #xE0AF68FF)
                            (lambda (h e)
                              (declare (ignore h e))
                              (editor-toggle-sandbox-mode app))))))
      (dolist (b (cons buf (remove buf (editor-buffers app))))
        (let* ((active-p (eq b buf))
               (lbl (if (buffer-modified-p b)
                        (concatenate 'string (truncate-text (buffer-name b) 17) "*")
                        (truncate-text (buffer-name b) 18))))
          (push (list lbl b 'presentation-object
                      (if active-p #x7DCFFFFF #x344363FF)
                      (lambda (h e)
                        (declare (ignore h e))
                        (setf (editor-current-buffer app) b)))
                tabs)))
      (let* ((dirty (buffer-modified-p buf))
             (text (if dirty "● UNSAVED" "✓ SAVED"))
             (x (+ (pane-ctx-content-x pane) 6)) (y (pane-ctx-cursor-y pane))
             (width (+ 12 (measure-text text :font :mono-small))))
        (canvas-fill-bevel-rect c x y width 22 (theme-well-base th)
                                (bevel-ramp-hi cr) (bevel-ramp-lo cr) :sunken-p t)
        (canvas-draw-text c text (+ x 6) (+ y 4) (if dirty #xF5B942FF #x52D17AFF) :font :mono-small)
        (pane-pill-row pane (nreverse tabs) :indent (+ width 5) :font :mono)))
    (pane-divider pane)

    ;; Motif Sunken Code Well + Recessed Scrollbar
    (let* ((cx (pane-ctx-content-x pane))
           (cy-end (+ (pane-ctx-content-y pane) (pane-ctx-content-h pane)))
           (cw (pane-ctx-content-w pane))
           (well-x (+ cx 4))
           (well-y (pane-ctx-cursor-y pane))
           (footer-h 58)
           (sb-w 15)
           (well-w (max 80 (- cw sb-w 11)))
           (well-h (max 44 (- cy-end well-y footer-h 4)))
           (code-y (+ well-y 2))
           (code-h (max 36 (- well-h 4)))
           (font-px (editor-effective-font-size app))
           (font (editor-font-spec app))
           (row-h (max 13 (+ font-px 4)))
           (vis-rows (max 1 (truncate code-h row-h)))
           (scale-fp (canvas-scale-fp c))
           (advance (max 1 (canvas-measure-text c "M" :font font)))
           (gutter-w (max 34 (+ 10 (* 3 advance))))
           (code-x (+ well-x 2 gutter-w 4))
           (code-right (+ well-x well-w -3))
           (text-left (+ well-x 3 gutter-w))
           (hcols (max 1 (%editor-columns (- code-right code-x) font scale-fp)))
           ;; One column is kept free for the cursor after the last character.
           (wrap-cols (and (editor-line-wrap-p) (max 8 (1- hcols))))
           (spat (editor-search-pattern app)))
      (setf (%editor-scale-fp app) scale-fp
            (%editor-viewport-code-x app) code-x
            (%editor-viewport-code-y app) code-y
            (%editor-viewport-row-h app) row-h
            (%editor-viewport-rows app) vis-rows
            (editor-wrap-cols app) wrap-cols)
      (when (%editor-reveal-cursor-p app)
        (buffer-reveal-cursor buf vis-rows wrap-cols hcols)
        (setf (%editor-reveal-cursor-p app) nil))

      ;; Sunken Motif data well backdrop + gutter
      (canvas-fill-bevel-rect c well-x well-y well-w well-h
                              (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                              :bevel 2 :sunken-p t)
      (canvas-fill-rect c (+ well-x 2) code-y gutter-w code-h (theme-gutter-bg th))
      (canvas-fill-rect c (+ well-x 2 gutter-w) code-y 1 code-h (bevel-ramp-lo cr))

      ;; Recessed Motif scrollbar on right of code well
      (canvas-draw-scrollbar c (+ well-x well-w 3) well-y sb-w well-h
                             nlines vis-rows (buffer-scroll-line buf)
                             (bevel-ramp-base cr) (bevel-ramp-hi cr)
                             (bevel-ramp-lo cr) (bevel-ramp-sel cr)
                             (bevel-ramp-fg cr))

      ;; Register viewport hit-box for pixel-accurate click-to-position cursor
      (pane-record-box pane (+ well-x 2) code-y (- well-w 4) code-h
                       :code-viewport 'presentation-object "[CODE-VIEWPORT]")

      (multiple-value-bind (sel-sl sel-sc sel-el sel-ec sel-lines) (editor-selection-range app)
        (multiple-value-bind (match-l match-c) (buffer-matching-paren buf)
          (let ((sel-fill (bevel-ramp-base ar))
                (sel-fg (bevel-ramp-fg ar))
                (cur-l (buffer-cursor-line buf))
                (cur-c (buffer-cursor-col buf))
                (spark (editor-spark-alpha buf)))
            (loop for (li start end) in (buffer-display-rows buf vis-rows wrap-cols)
                  for ry from code-y by row-h
                  when start
                  do (let* ((full (aref lines li))
                            (full-len (length full))
                            (lastp (= end full-len))
                            ;; Without wrap a row is the whole line, scrolled sideways.
                            (from (if wrap-cols start (min full-len (buffer-scroll-col buf))))
                            (is-cur (= li cur-l))
                            (cur-here (and is-cur (<= start cur-c)
                                           (or (< cur-c end) (and lastp (= cur-c end)))))
                            (in-sel-line (and sel-sl (<= sel-sl li sel-el)))
                            (row-sel-lo (when in-sel-line
                                          (if sel-lines from (max from (if (= li sel-sl) sel-sc 0)))))
                            (row-sel-hi (when in-sel-line
                                          (if sel-lines end (min end (if (= li sel-el) sel-ec end))))))
                       ;; Active line tint
                       (when is-cur
                         (canvas-fill-rect c text-left ry (max 4 (- code-right text-left))
                                           row-h (theme-cur-line-bg th)))
                       ;; Eval spark: a fading gold tint, and a brighter mark at the gutter's edge
                       (when (and (plusp spark) (editor-spark-line-p buf li))
                         (canvas-fill-rect c text-left ry (max 4 (- code-right text-left)) row-h
                                           (editor-spark-tint (if is-cur (theme-cur-line-bg th)
                                                                  (theme-well-base th))
                                                              spark))
                         (canvas-fill-rect c (+ well-x gutter-w -1) ry 3 row-h
                                           (editor-spark-tint (theme-gutter-bg th)
                                                              (min 255 (* 2 spark)))))
                       ;; /search match highlights (drawn under the selection)
                       (when (plusp (length spat))
                         (loop with pos = from
                               for hit = (search spat full :start2 pos :end2 end :test #'char-equal)
                               while hit
                               for sx = (+ code-x (%row-x full from hit font c))
                               while (< sx (- code-right 4))
                               do (setf pos (+ hit (length spat)))
                                  (let* ((right (+ code-x (%row-x full from pos font c)))
                                         (sw (min (- code-right sx) (max 1 (- right sx)))))
                                    (canvas-fill-rect c sx ry sw row-h (theme-search-bg th))
                                    (canvas-stroke-rect c sx ry sw row-h 1 (theme-search-border th)))))
                       ;; Selection highlight (over search matches, under the text)
                       (when in-sel-line
                         (if sel-lines
                             (canvas-fill-rect c text-left ry (max 4 (- code-right text-left)) row-h sel-fill)
                             (let ((lo row-sel-lo)
                                   (hi row-sel-hi))
                               (when (or (< lo hi) (and (< li sel-el) lastp (<= lo end)))
                                 (let* ((hx1 (+ code-x (%row-x full from lo font c)))
                                        (hx2 (+ code-x (%row-x full from hi font c)
                                                ;; The line break itself is selected.
                                                (if (and (< li sel-el) lastp) advance 0)))
                                        (hw (max 2 (- hx2 hx1))))
                                   (canvas-fill-rect c hx1 ry (min hw (max 0 (- code-right hx1)))
                                                     row-h sel-fill))))))
                       ;; Gutter: the line number on a line's first row, a marker on the rest
                       (if (zerop start)
                           (canvas-draw-text c (format nil "~3D" (1+ li)) (+ well-x 4) (+ ry 1)
                                             (if is-cur (theme-syn-kw th) (theme-muted-fg th)) :font font)
                           (canvas-draw-text c *wrap-marker* (+ well-x 4 (* 2 advance)) (+ ry 1)
                                             (theme-muted-fg th) :font font))
                       ;; Matching paren highlight box
                       (when (and match-l (= li match-l) (<= from match-c) (< match-c end))
                         (let* ((left (%row-x full from match-c font c))
                                (px (+ code-x left))
                                (pw (max 1 (- (%row-x full from (1+ match-c) font c) left))))
                           (canvas-fill-rect c px ry pw row-h (theme-search-bg th))
                           (canvas-stroke-rect c px ry pw row-h 1 (theme-search-border th))))
                       ;; Anchor each segment at the caret's measured prefix. Adding
                       ;; rounded logical advances drifts at fractional cell widths.
                       (let ((limit (min end (+ from hcols))))
                         (flet ((draw-seg (sa sb fg)
                                  (when (< sa sb)
                                    (let ((x (+ code-x (%row-x full from sa font c))))
                                      (when (< x (- code-right 4))
                                        (canvas-draw-text c (subseq full sa sb) x (+ ry 1) fg :font font))))))
                           (dolist (sp (buffer-syntax-spans buf li th))
                             (destructuring-bind (a b col) sp
                               (when (>= a limit) (return))
                               (let ((va (max a from)) (vb (min b limit)))
                                 (when (< va vb)
                                   (if (and row-sel-lo (< row-sel-lo row-sel-hi)
                                            (< va row-sel-hi) (< row-sel-lo vb))
                                       (progn
                                         (draw-seg va (min vb row-sel-lo) col)
                                         (draw-seg (max va row-sel-lo) (min vb row-sel-hi) sel-fg)
                                         (draw-seg (max va row-sel-hi) vb col))
                                       (draw-seg va vb col))))))))
                       ;; Cursor indicator (block in Normal/Visual, thin bar in Insert)
                       (when (and cur-here (>= cur-c from))
                         (let* ((cx-pos (+ code-x (%row-x full from cur-c font c)))
                                (caret-in-sel (and row-sel-lo
                                                   (if sel-lines
                                                       t
                                                       (and (< row-sel-lo row-sel-hi)
                                                            (<= row-sel-lo cur-c row-sel-hi))))))
                           (if (eq mode :insert)
                               (canvas-fill-rect c cx-pos ry 2 (- row-h 1)
                                                 (if caret-in-sel sel-fg (theme-ok-fg th)))
                               (let ((cur-w (if (< cur-c full-len)
                                                (max 1 (- (+ code-x (%row-x full from (1+ cur-c) font c)) cx-pos))
                                                advance)))
                                 (canvas-stroke-rect c cx-pos ry cur-w (- row-h 1) 2
                                                     (if (member mode '(:visual :visual-line))
                                                         (bevel-ramp-hi ar)
                                                         (theme-syn-kw th))))))))))))

      (when (buffer-modified-p buf) (paint-unsaved-edge c (+ well-x 2) code-y (- well-w 4)))

      ;; Bottom Motif Etched Groove + Status & Action Bar
      (let ((fy (- cy-end footer-h)))
        (canvas-draw-groove c (+ cx 2) fy (- cw 4) :orientation :horizontal
                            :hi-rgba (bevel-ramp-hi cr) :lo-rgba (bevel-ramp-lo cr))
        ;; Status line
        (let ((stat (format nil "~A | L~D:~D | ~A"
                            (buffer-package-name buf)
                            (1+ (buffer-cursor-line buf))
                            (buffer-cursor-col buf)
                            (editor-status-message app))))
          (canvas-draw-text c (truncate-text stat (max 20 (truncate (- cw 16) 7)))
                            (+ cx 6) (+ fy 6) (bevel-ramp-fg cr) :font :mono-small))
        ;; Minibuffer sunken well OR clickable Motif sandbox/promote/result buttons!
        (setf (pane-ctx-cursor-y pane) (+ fy 26))
        (if (editor-minibuffer-active-p app)
            (progn
              (canvas-fill-bevel-rect c (+ cx 4) (+ fy 24) (- cw 8) 24
                                      (theme-well-base th) (bevel-ramp-hi cr) (bevel-ramp-lo cr)
                                      :bevel 2 :sunken-p t)
              (canvas-draw-text c (format nil "~A~A_" (%editor-minibuffer-prompt app) (editor-minibuffer-text app))
                                (+ cx 10) (+ fy 29) (theme-syn-num th) :font :mono))
            (let ((pills (list (list "[SANDBOX C-c C-c]" buf 'presentation-object #xBB9AF7FF
                                     (lambda (h e) (declare (ignore h e)) (editor-sandbox-eval-form app))))))
              (when (member sstate '(:ok :promoted))
                (push (list "[PROMOTE LIVE C-c C-p]" buf 'presentation-object #x9ECE6AFF
                            (lambda (h e) (declare (ignore h e)) (editor-promote-pending app)))
                      pills))
              (when (eq sstate :error)
                (push (list "[RESPAWN WORKER]" buf 'presentation-object #xF7768EFF
                            (lambda (h e) (declare (ignore h e)) (%respawn-sandbox-worker app)))
                      pills))
              (when (and (eq sstate :promoted) (editor-last-promoted-object app))
                (let* ((raw-obj (editor-last-promoted-object app))
                       (pobj (or (and (symbolp raw-obj) (find-command raw-obj)) raw-obj)))
                  (multiple-value-bind (pt lbl) (present-object pobj)
                    (push (list (truncate-text (or lbl (format nil "=> ~S" pobj)) 32)
                                pobj (or pt 'presentation-object) #x7DCFFFFF)
                          pills))))
              (pane-pill-row pane (nreverse pills) :font :mono-small)))))))

(define-application lisp-editor
    (:title "Lisp Editor" :default-activity :dev)
  "Evil-mode + SLIME-chord native Common Lisp editor with Layer 2 sandbox-first evaluation and live promotion."
  (make-instance 'lisp-editor-app))

;; Public readers generated by DEFCLASS or DEFSTRUCT.
(setf (documentation 'buffer-name 'function)
      "Return the display name of the document."
      (documentation 'buffer-pathname 'function)
      "Return the visited file pathname, or NIL for an anonymous buffer."
      (documentation 'buffer-lines 'function)
      "Return the adjustable vector of text lines without newline characters."
      (documentation 'buffer-cursor-line 'function)
      "Return the zero-based index of the line containing point."
      (documentation 'buffer-cursor-col 'function)
      "Return the character column of point within its logical line."
      (documentation 'buffer-scroll-line 'function)
      "Return the logical line at the top of the viewport."
      (documentation 'buffer-scroll-col 'function)
      "Return the leftmost visible column in an unwrapped view."
      (documentation 'buffer-scroll-row 'function)
      "Return the visual-row offset within the first visible logical line."
      (documentation 'buffer-extra-row-line 'function)
      "Return the line followed by an inline result, or NIL."
      (documentation 'buffer-modified-p 'function)
      "Return true when the buffer has changes awaiting a save."
      (documentation 'buffer-revision 'function)
      "Return the document revision used to detect edits and stale evaluation results."
      (documentation 'buffer-mark 'function)
      "Return the selection anchor as a (line . column) pair, or NIL."
      (documentation 'buffer-syntax 'function)
      "Return the syntax used for highlighting and indentation."
      (documentation 'buffer-package-name 'function)
      "Return the Lisp package name used to read forms from the buffer."
      (documentation 'buffer-sandbox-mode 'function)
      "Return the worker environment selected for this buffer."
      (documentation 'editor-font-size 'function)
      "Return the editor's explicit pixel size, or NIL to follow the default."
      (documentation 'editor-mode 'function)
      "Return the current Evil editing mode."
      (documentation 'editor-minibuffer-active-p 'function)
      "Return true while the editor is accepting an ex command or search."
      (documentation 'editor-minibuffer-text 'function)
      "Return the editable input after the minibuffer prompt."
      (documentation 'editor-search-pattern 'function)
      "Return the pattern used to find and highlight matches."
      (documentation 'editor-yank-register 'function)
      "Return the text most recently yanked or killed by the editor."
      (documentation 'editor-status-message 'function)
      "Return the message presented in the editor status line."
      (documentation 'editor-wrap-cols 'function)
      "Return the wrap width from the last layout, or NIL for horizontal scrolling."
      (documentation 'editor-buffers 'function)
      "Return the buffers open in this editor instance."
      (documentation 'editor-sandbox-worker 'function)
      "Return the worker handling the current sandbox evaluation, if any."
      (documentation 'editor-pending-form 'function)
      "Return the source awaiting evaluation or promotion to the live image."
      (documentation 'editor-last-eval-result 'function)
      "Return the most recent sandbox evaluation result stored by the editor."
      (documentation 'editor-last-promoted-object 'function)
      "Return the live Lisp object produced by the most recent promotion.")
