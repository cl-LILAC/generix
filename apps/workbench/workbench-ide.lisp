;;;; Bespoke Super-Workbench IDE layer (zero external CL dependencies).
;;;; Integrates:
;;;;   - generix.lisp-intel      (in-process SBCL arglists, M-./M-,, xrefs, macroexpand, System Browser, compiler diagnostics)
;;;;   - generix.lisp-structural (rainbow parens, smart CL auto-indent, Paredit structural transforms, cheatsheet HUD)
;;;;   - generix.syntax          (multi-language outline/folds/highlighting + optional libgenerix_ts.so tree-sitter shim)
;;;;   - generix.lsp             (pure-CL async stdio LSP client for clangd/rust-analyzer/pyright)
;;;;
;;;; All per-frame rendering caches key off (buffer, revision, line, col) so
;;;; steady-state idle frames allocate 0 B.

(in-package #:generix.workbench)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ide-jump-to-definition ide-jump-back ide-indent-line-or-region
            ide-structural-op ide-check-form ide-show-outline ide-show-xref
            ide-show-macroexpand ide-show-diagnostics ide-show-system-browser
            ide-toggle-cheatsheet ide-attach-lsp ide-buffer-diagnostics
            ide-arglist-text ide-poll-lsp ide-close-lsp-servers
            ide-make-lsp-completion-provider ide-install-completion-providers)))

;;; ---------------------------------------------------------------------------
;;; Per-Workbench IDE state (weak-keyed so live reload never breaks instances)
;;; ---------------------------------------------------------------------------

(defstruct (ide-state (:constructor %make-ide-state))
  (jump-stack (generix.lisp-intel:make-jump-stack))
  (diagnostics (make-hash-table :test #'eq :weakness :key))
  (lsp-clients nil)
  (lsp-opened (make-hash-table :test #'eq :weakness :key))
  ;; Cached arglist hint (recomputed only when buffer/rev/line/col changes -> 0 B idle)
  (arg-buf nil) (arg-rev -1 :type fixnum) (arg-line -1 :type fixnum) (arg-col -1 :type fixnum)
  (arg-text nil)
  ;; Cached rainbow paren spans per line (recomputed only when buffer/rev changes -> 0 B idle)
  (paren-buf nil) (paren-rev -1 :type fixnum) (paren-by-line nil)
  ;; Cached matching paren at cursor (recomputed only when buffer/rev/line/col changes -> 0 B idle)
  (match-buf nil) (match-rev -1 :type fixnum) (match-line -1 :type fixnum) (match-col -1 :type fixnum)
  (match-partner-line nil) (match-partner-col nil)
  ;; IDE drawer view state
  (subtab :outline)
  (browser-package nil)
  (macro-all-p nil)
  (cheatsheet-p nil)
  ;; Drawer widgets
  (drawer-table nil)
  (drawer-header nil)
  (drawer-lsp-btn nil))

(defvar *ide-states* (make-hash-table :test #'eq :weakness :key)
  "Weak-keyed per-Workbench IDE state table.")

(defun %ide-state (app)
  (or (gethash app *ide-states*)
      (setf (gethash app *ide-states*) (%make-ide-state))))

(defun ide-buffer-diagnostics (app buffer)
  "Return the active list of compiler or LSP diagnostic plists for BUFFER in APP."
  (let ((st (gethash app *ide-states*)))
    (when (and st buffer)
      (gethash buffer (ide-state-diagnostics st)))))

(defun %set-buffer-diagnostics (app buffer diags)
  (let ((st (%ide-state app)))
    (if diags
        (setf (gethash buffer (ide-state-diagnostics st)) diags)
        (remhash buffer (ide-state-diagnostics st)))))

;;; ---------------------------------------------------------------------------
;;; 0-B Idle Caches: Arglist Hint, Rainbow Parens, Matching Paren
;;; ---------------------------------------------------------------------------

(defun %format-arglist-hint (hint)
  (when hint
    (let* ((name (or (getf hint :name) ""))
           (arglist (getf hint :arglist))
           (arglist-str (cond
                          ((and (stringp arglist) (plusp (length arglist))) arglist)
                          ((and (consp arglist) (not (null arglist)))
                           (let ((*print-case* :downcase) (*print-circle* t)
                                 (*print-length* 12) (*print-level* 3))
                             (format nil "~{~S~^ ~}" arglist)))
                          (t nil)))
           (doc (getf hint :docstring))
           (first-doc (when (and (stringp doc) (plusp (length doc)))
                        (let ((nl (position #\Newline doc)))
                          (string-trim '(#\Space #\Tab) (if nl (subseq doc 0 nl) doc)))))
           (sig (if arglist-str
                    (format nil "(~A ~A)" name arglist-str)
                    (format nil "(~A)" name))))
      (if (and first-doc (plusp (length first-doc)))
          (format nil "~A  —  ~A" sig first-doc)
          sig))))

(defun ide-arglist-text (app view)
  "Return the cached live Common Lisp arglist/docstring hint string for VIEW, or NIL (0 B when cursor unchanged)."
  (let* ((st (%ide-state app))
         (b (and (slot-boundp view 'buffer) (code-buffer view))))
    (unless (and b (eq (ed:buffer-language b) :lisp))
      (return-from ide-arglist-text nil))
    (let ((rev (ed:buffer-revision b))
          (line (ed:buffer-cursor-line b))
          (col (ed:buffer-cursor-col b)))
      (if (and (eq b (ide-state-arg-buf st))
               (= rev (ide-state-arg-rev st))
               (= line (ide-state-arg-line st))
               (= col (ide-state-arg-col st)))
          (ide-state-arg-text st)
          (let* ((hint (ignore-errors
                         (generix.lisp-intel:arglist-hint
                          (ed:buffer-lines b) line col
                          :package-name (ed:buffer-package-name b))))
                 (text (%format-arglist-hint hint)))
            (setf (ide-state-arg-buf st) b
                  (ide-state-arg-rev st) rev
                  (ide-state-arg-line st) line
                  (ide-state-arg-col st) col
                  (ide-state-arg-text st) text)
            text)))))

(defstruct (paren-row (:constructor make-paren-row (delimiters)))
  delimiters base runs)

(defun %ide-paren-vec (app b)
  "Cache delimiters by revision. Rows acquire their color runs lazily when displayed."
  (when (eq (ed:buffer-language b) :lisp)
    (let ((st (%ide-state app))
          (rev (ed:buffer-revision b)))
      (if (and (eq b (ide-state-paren-buf st))
               (= rev (ide-state-paren-rev st)))
          (ide-state-paren-by-line st)
          (let ((vec (ignore-errors (generix.lisp-structural:scan-paren-spans (ed:buffer-lines b)))))
            (setf (ide-state-paren-buf st) b
                  (ide-state-paren-rev st) rev
                  (ide-state-paren-by-line st) vec)
            vec)))))

(defun %ide-matching-paren (app b)
  "Return (values partner-line partner-col) for cursor in Lisp buffer B (0 B when cursor unchanged)."
  (when (eq (ed:buffer-language b) :lisp)
    (let* ((st (%ide-state app))
           (rev (ed:buffer-revision b))
           (line (ed:buffer-cursor-line b))
           (col (ed:buffer-cursor-col b)))
      (if (and (eq b (ide-state-match-buf st))
               (= rev (ide-state-match-rev st))
               (= line (ide-state-match-line st))
               (= col (ide-state-match-col st)))
          (values (ide-state-match-partner-line st)
                  (ide-state-match-partner-col st))
          (multiple-value-bind (ml mc)
              (ignore-errors
                (let ((text (aref (ed:buffer-lines b) line)))
                  (when (and (< col (length text)) (find (char text col) "()"))
                    (ed:buffer-matching-paren b))))
            (setf (ide-state-match-buf st) b
                  (ide-state-match-rev st) rev
                  (ide-state-match-line st) line
                  (ide-state-match-col st) col
                  (ide-state-match-partner-line st) ml
                  (ide-state-match-partner-col st) mc)
            (values ml mc))))))

;;; ---------------------------------------------------------------------------
;;; Visual Overlays (Rainbow Parens, Diagnostics, Arglist Bar, Cheatsheet HUD)
;;; ---------------------------------------------------------------------------

(defun %rainbow-paren-color (depth matched-p theme)
  (if (not matched-p)
      (theme-err-fg theme)
      (case (mod (max 0 depth) 5)
        (0 (theme-well-fg theme))
        (1 (theme-syn-kw theme))
        (2 (theme-syn-num theme))
        (3 (theme-syn-str theme))
        (otherwise (theme-syn-def theme)))))

(defun %rainbow-runs (spans parens theme)
  "Split the ordered syntax runs at real Lisp delimiters. Each glyph is painted once."
  (let ((runs nil))
    (dolist (span spans (nreverse runs))
      (destructuring-bind (start end color) span
        (loop while parens
              for p = (first parens)
              for col = (generix.lisp-structural:paren-span-col p)
              while (< col end)
              do (when (< start col)
                   (push (list start col color) runs))
                 (push (list col (1+ col)
                             (%rainbow-paren-color
                              (generix.lisp-structural:paren-span-depth p)
                              (generix.lisp-structural:paren-span-matched-p p) theme))
                       runs)
                 (setf start (1+ col))
                 (pop parens))
        (when (< start end)
          (push (if (= start (first span)) span (list start end color)) runs))))))

(defmethod ed:editor-decorate-spans ((view ui-code-view) b line theme spans)
  ;; The structural scan depends on the entire document, whereas base runs
  ;; change identity on a theme switch. Both must still match to reuse colors.
  (let* ((rows (%ide-paren-vec (code-app view) b))
         (entry (and rows (< line (length rows)) (aref rows line))))
    (if entry
        (let ((row (if (paren-row-p entry) entry
                       (setf (aref rows line) (make-paren-row entry)))))
          (unless (eq spans (paren-row-base row))
            (setf (paren-row-runs row) (%rainbow-runs spans (paren-row-delimiters row) theme)
                  (paren-row-base row) spans))
          (paren-row-runs row))
        spans)))

(defun %diag-severity-color (severity theme)
  (case severity
    (:error (theme-err-fg theme))
    ((:warning :style-warning) (theme-warn-fg theme))
    (otherwise (theme-syn-kw theme))))

(defun ide-render-line-decorations (view c theme line text lo hi sy text-x content-x step row-h font)
  "Paint matching outlines and diagnostics at the same measured boundaries as the caret."
  (declare (ignore step))
  (let* ((app (code-app view))
         (b (code-buffer view))
         (diags (ide-buffer-diagnostics app b)))
    ;; 1. Diagnostic gutter dot + line underline
    (when diags
      (let ((worst nil))
        (dolist (d diags)
          (when (eql (getf d :line) line)
            (let ((sev (getf d :severity)))
              (when (or (null worst)
                        (eq sev :error)
                        (and (member sev '(:warning :style-warning)) (not (eq worst :error))))
                (setf worst sev)))))
        (when worst
          (let ((col (%diag-severity-color worst theme)))
            (canvas-fill-rect c (+ content-x 2) (+ sy (floor (- row-h 5) 2)) 4 4 col)
            (when (< lo hi)
              (canvas-fill-rect c text-x (+ sy row-h -2)
                                (ed::%row-x text lo hi font c) 1 col))))))
    ;; A rounded single-cell advance accumulates error on scaled canvases.
    ;; Measure both edges from the visible row origin, including after wrap.
    (multiple-value-bind (ml mc) (%ide-matching-paren app b)
      (when ml
        (flet ((outline (row col)
                 (when (and (= line row) (<= lo col) (< col hi))
                   (let ((left (ed::%row-x text lo col font c))
                         (right (ed::%row-x text lo (1+ col) font c)))
                     (canvas-stroke-rect c (+ text-x left) (+ sy 1)
                                         (max 1 (- right left)) (max 12 (- row-h 3)) 1
                                         (bevel-ramp-base (theme-active-ramp theme)))))))
          (outline (ed:buffer-cursor-line b) (ed:buffer-cursor-col b))
          (outline ml mc))))))

(defun ide-render-code-footer (view c theme x y)
  "Paint the live arglist hint bar and optional F1 structural cheatsheet strip inside ui-code-view."
  (let* ((app (code-app view))
         (st (gethash app *ide-states*))
         (w (ui-w view)) (h (ui-h view))
         (ramp (theme-chrome-ramp theme)))
    (when (and app (eq view (workbench-code app)) (not (ed:editor-minibuffer-active-p view)))
      ;; Live arglist strip on bottom-left (suppressed while completion popup shows full signature)
      (let ((arg (unless (ed:editor-completion-open-p view) (ide-arglist-text app view))))
        (when (and arg (> w 180) (> h 48))
          (let* ((max-w (max 60 (- w 120)))
                 (cw (max 1 (measure-text "M" :font :mono-small)))
                 (shown (truncate-text arg (max 12 (floor (- max-w 10) cw))))
                 (bw (min max-w (+ 10 (measure-text shown :font :mono-small)))))
            (canvas-fill-rect c (+ x 3) (- (+ y h) 19) bw 16 (theme-gutter-bg theme))
            (canvas-draw-text c shown (+ x 7) (- (+ y h) 17) (theme-syn-kw theme) :font :mono-small))))
      ;; Optional F1 discoverable IDE cheatsheet HUD strip above bottom bar
      (when (and st (ide-state-cheatsheet-p st) (> w 200) (> h 78))
        (let* ((top (- (+ y h) 42))
               (cw (max 1 (measure-text "M" :font :mono-small)))
               (text "F1 Hide · Alt+I Indent · Alt+./, Def/Back · Ctrl+Alt+←/→ Barf/Slurp · Alt+R Raise · Alt+( Wrap · Alt+S Splice · Ctrl+Shift+O/X/M/D/B IDE"))
          (canvas-fill-bevel-rect c (+ x 2) top (max 0 (- w 4)) 20 (bevel-ramp-base ramp)
                                  (bevel-ramp-hi ramp) (bevel-ramp-lo ramp) :bevel 1)
          (canvas-draw-text c (truncate-text text (max 12 (floor (max 40 (- w 12)) cw)))
                            (+ x 6) (+ top 3) (bevel-ramp-fg ramp) :font :mono-small))))))

;;; ---------------------------------------------------------------------------
;;; Jump-to-Definition (M-. / M-,)
;;; ---------------------------------------------------------------------------

(defun %jump-to-location (app pathname line &optional (col 0))
  (let ((code (workbench-code app)))
    (when pathname
      (let ((resolved (ignore-errors (truename pathname))))
        (unless resolved
          (status app (format nil "Source unavailable: ~A" pathname))
          (return-from %jump-to-location nil))
        (open-document app resolved)))
    (let* ((b (code-buffer code))
           (lines (ed:buffer-lines b))
           (target-line (max 0 (min (1- (length lines)) (or line 0))))
           (target-col (max 0 (min (length (aref lines target-line)) (or col 0)))))
      (setf (ed:buffer-cursor-line b) target-line
            (ed:buffer-cursor-col b) target-col)
      (reveal-cursor code)
      (ui-focus (ui-app-root app) code))))

(defun ide-jump-to-definition (app)
  "Jump to the definition of the symbol at point (in-process SBCL for Lisp, LSP for C/others), recording M-, history."
  (let* ((view (workbench-code app))
         (b (code-buffer view))
         (st (%ide-state app))
         (cur-path (ed:buffer-pathname b))
         (cur-line (ed:buffer-cursor-line b))
         (cur-col (ed:buffer-cursor-col b))
         (lang (ed:buffer-language b)))
    (cond
      ((eq lang :lisp)
       (multiple-value-bind (sym name)
           (generix.lisp-intel:symbol-at-point (ed:buffer-lines b) cur-line cur-col
                                               :package-name (ed:buffer-package-name b))
         (let* ((defs (when (or sym name)
                        (generix.lisp-intel:find-symbol-definitions
                         (or sym name) :package-name (ed:buffer-package-name b))))
                (hit (find-if (lambda (d) (getf d :pathname)) defs)))
           (cond
             ((and hit (not (ignore-errors (probe-file (getf hit :pathname)))))
              (status app (format nil "Source unavailable: ~A" (getf hit :pathname))) nil)
             (hit
              (generix.lisp-intel:push-jump-location
               (ide-state-jump-stack st)
               (list :pathname (or cur-path (ed:buffer-name b)) :line cur-line :col cur-col))
              (%jump-to-location app (getf hit :pathname) (or (getf hit :line) 0) (or (getf hit :col) 0))
              (status app (format nil "M-. ~A (~A:~D)"
                                  (or (getf hit :name) name)
                                  (file-namestring (getf hit :pathname))
                                  (1+ (or (getf hit :line) 0))))
              t)
             ((some (lambda (d) (getf d :source-error)) defs)
              (status app (some (lambda (d) (getf d :source-error)) defs)) nil)
             (t
              ;; Fallback to legacy buffer-source-location
              (multiple-value-bind (path fname) (ed:buffer-source-location b)
                (if path
                    (progn
                      (generix.lisp-intel:push-jump-location
                       (ide-state-jump-stack st)
                       (list :pathname (or cur-path (ed:buffer-name b)) :line cur-line :col cur-col))
                      (open-document app path)
                      (let* ((opened (code-buffer view))
                             (dline (ed:buffer-definition-line opened fname)))
                        (when dline
                          (setf (ed:buffer-cursor-line opened) (1- dline)
                                (ed:buffer-cursor-col opened) 0)))
                      (reveal-cursor view)
                      t)
                    (progn (status app (if name (format nil "No source location for ~A" name) "No symbol at cursor"))
                           nil))))))))
      (t
       (let ((client (cdr (assoc lang (ide-state-lsp-clients st)))))
         (if (and client cur-path (eq (generix.lsp:lsp-server-state client) :ready))
             (let ((uri (generix.lsp:lsp-file-uri cur-path)))
               (generix.lisp-intel:push-jump-location
                (ide-state-jump-stack st)
                (list :pathname cur-path :line cur-line :col cur-col))
               (generix.lsp:lsp-request-definition
                client uri cur-line cur-col
                :callback (lambda (locs err)
                            (cond
                              (err (status app (format nil "LSP definition error: ~A" err)))
                              ((and locs (first locs))
                               (let* ((loc (first locs))
                                      (p (generix.lsp:lsp-uri-to-pathname (getf loc :uri))))
                                 (when p
                                   (%jump-to-location app p (or (getf loc :line) 0) (or (getf loc :col) 0))
                                   (status app (format nil "LSP M-. ~A:~D" (file-namestring p) (1+ (or (getf loc :line) 0)))))))
                              (t (status app "LSP: no definition found")))))
               (status app "LSP: requesting definition...")
               t)
             (progn (status app (format nil "No definition source for ~A (click [LSP] to attach)" lang))
                    nil)))))))

(defun ide-jump-back (app)
  "Pop the M-, jump stack and return to the previous editor buffer and cursor position."
  (let* ((st (%ide-state app))
         (loc (generix.lisp-intel:pop-jump-location (ide-state-jump-stack st))))
    (if loc
        (let ((p (getf loc :pathname))
              (line (or (getf loc :line) 0))
              (col (or (getf loc :col) 0)))
          (cond
            ((and p (ignore-errors (probe-file p)))
             (%jump-to-location app p line col))
            (t
             (let ((buf (find p (documents app) :key #'ed:buffer-name :test #'equal)))
               (when buf
                 (select-buffer app buf)
                 (%jump-to-location app nil line col)))))
          (status app (format nil "M-, back (~D left)"
                              (generix.lisp-intel:jump-stack-depth (ide-state-jump-stack st))))
          t)
        (progn (status app "Jump stack empty") nil))))

;;; ---------------------------------------------------------------------------
;;; Structural Lisp Editing & Smart Auto-Indentation
;;; ---------------------------------------------------------------------------

(defun %ide-replace-buffer-lines (view new-lines new-line new-col)
  (let* ((b (code-buffer view))
         (old-lines-vec (ed:buffer-lines b))
         (old (ed::%copy-lines-slice old-lines-vec 0 (length old-lines-vec)))
         (pre-l (ed:buffer-cursor-line b))
         (pre-c (ed:buffer-cursor-col b))
         (adjustable (make-array (length new-lines)
                                 :adjustable t :fill-pointer (length new-lines)
                                 :initial-contents new-lines)))
    (ed::%begin-buffer-edit b)
    (setf (ed:buffer-lines b) adjustable
          (ed:buffer-cursor-line b) (max 0 (min (1- (length adjustable)) new-line))
          (ed:buffer-cursor-col b) (max 0 (min (length (aref adjustable (ed:buffer-cursor-line b))) new-col))
          (ed:buffer-modified-p b) t)
    (ed::%finish-buffer-edit b 0 old (length adjustable) pre-l pre-c)
    (edited view)))

(defun ide-indent-line-or-region (app)
  "Smart-indent the active Common Lisp line or selection using generix.lisp-structural."
  (let* ((view (workbench-code app))
         (b (code-buffer view)))
    (unless (eq (ed:buffer-language b) :lisp)
      (status app "Smart Lisp indent applies to Lisp buffers")
      (return-from ide-indent-line-or-region nil))
    (multiple-value-bind (sl sc el ec linewise) (ed:editor-selection-range view)
      (declare (ignore sc))
      (let* ((lines (ed:buffer-lines b))
             (start (or sl (ed:buffer-cursor-line b)))
             ;; INDENT-REGION-LINES takes an exclusive end line. A selection
             ;; ending at column zero leaves that next line untouched.
             (end (if (and el (> el start) (zerop ec) (not linewise))
                      el (1+ (or el start)))))
        (multiple-value-bind (new-lines changed-count)
            (generix.lisp-structural:indent-region-lines lines start end)
          (if (plusp changed-count)
              (let* ((cur-line (ed:buffer-cursor-line b))
                     (txt (aref new-lines cur-line))
                     (first-non-ws (or (position-if-not (lambda (ch) (member ch '(#\Space #\Tab))) txt)
                                       (length txt)))
                     (new-col (max first-non-ws (min (length txt) (ed:buffer-cursor-col b)))))
                (%ide-replace-buffer-lines view new-lines cur-line new-col)
                (status app (format nil "Indented ~D line~:P" changed-count))
                t)
              (progn (status app "Already indented") nil)))))))

(defun ide-structural-op (app op)
  "Execute structural navigation or Paredit transform OP (:slurp :barf :raise :wrap :splice :forward :backward :up :down)."
  (let* ((view (workbench-code app))
         (b (code-buffer view))
         (lines (ed:buffer-lines b))
         (line (ed:buffer-cursor-line b))
         (col (ed:buffer-cursor-col b)))
    (unless (eq (ed:buffer-language b) :lisp)
      (status app "Structural ops apply to Lisp buffers")
      (return-from ide-structural-op nil))
    (let ((fn (ecase op
                (:slurp    #'generix.lisp-structural:paredit-slurp-forward)
                (:barf     #'generix.lisp-structural:paredit-barf-forward)
                (:raise    #'generix.lisp-structural:paredit-raise-sexp)
                (:wrap     #'generix.lisp-structural:paredit-wrap-round)
                (:splice   #'generix.lisp-structural:paredit-splice-sexp)
                (:forward  #'generix.lisp-structural:forward-sexp)
                (:backward #'generix.lisp-structural:backward-sexp)
                (:up       #'generix.lisp-structural:backward-up-list)
                (:down     #'generix.lisp-structural:down-list))))
      (multiple-value-bind (new-lines new-line new-col changed-p) (funcall fn lines line col)
        (cond
          ((and changed-p (member op '(:slurp :barf :raise :wrap :splice)))
           (%ide-replace-buffer-lines view new-lines new-line new-col)
           (status app (format nil "Paredit: ~A" (string-downcase (symbol-name op))))
           t)
          (changed-p
           (setf (ed:buffer-cursor-line b) new-line
                 (ed:buffer-cursor-col b) new-col)
           (reveal-cursor view)
           t)
          (t
           (status app (format nil "~A: no change" (string-downcase (symbol-name op))))
           nil))))))

(defun ide-toggle-cheatsheet (app)
  "Toggle the discoverable F1 IDE & structural editing HUD strip inside Editor."
  (let ((st (%ide-state app)))
    (setf (ide-state-cheatsheet-p st) (not (ide-state-cheatsheet-p st)))
    (ui-invalidate (workbench-code app))
    (ide-state-cheatsheet-p st)))

;;; ---------------------------------------------------------------------------
;;; In-Process Compiler Check & Diagnostics (Ctrl+Shift+D)
;;; ---------------------------------------------------------------------------

(defun ide-check-form (app)
  "Compile and evaluate the enclosing Lisp form with structured SBCL diagnostics, highlighting issues in the gutter."
  (let* ((view (workbench-code app))
         (b (code-buffer view)))
    (unless (eq (ed:buffer-language b) :lisp)
      (ide-show-diagnostics app)
      (return-from ide-check-form (ide-buffer-diagnostics app b)))
    (let ((pkg (ed::%detect-buffer-package (ed:buffer-lines b))))
      (setf (ed:buffer-package-name b) pkg)
      (multiple-value-bind (text start end) (ed:buffer-form-at-point b)
        (unless text
          (status app "No Lisp form at cursor")
          (return-from ide-check-form nil))
        (let* ((res (generix.lisp-intel:compile-form-with-diagnostics
                     text :package-name pkg :pathname (ed:buffer-pathname b) :base-line start))
               (diags (getf res :diagnostics))
               (ok (getf res :ok-p)))
          (%set-buffer-diagnostics app b diags)
          (ed:editor-eval-feedback b start end)
          (ui-invalidate view)
          (if ok
              (multiple-value-bind (inline-text primary)
                  (generix.lisp-intel:format-inline-result (getf res :values))
                (declare (ignore primary))
                (status app (if diags
                                (format nil "~A (~D note~:P)" inline-text (length diags))
                                (format nil "Check OK ~A" inline-text))))
              (status app (format nil "Compile/Eval failed (~D diagnostic~:P)" (length diags))))
          (when diags (ide-show-diagnostics app))
          res)))))

;;; ---------------------------------------------------------------------------
;;; IDE Context Drawer (Outline / Xref / Macroexpand / Diagnostics / System Browser)
;;; ---------------------------------------------------------------------------

(defun %ide-set-drawer-rows (app title rows)
  (let ((st (%ide-state app)))
    (when (ide-state-drawer-header st)
      (setf (ui-label-text (ide-state-drawer-header st)) title))
    (when (ide-state-drawer-table st)
      (setf (ui-rows (ide-state-drawer-table st)) rows))))

(defun ide-show-outline (app)
  "Populate and open the IDE Drawer with the active buffer's live symbol outline."
  (let* ((st (%ide-state app))
         (b (code-buffer (workbench-code app)))
         (eng (ed:buffer-syntax-engine b))
         (items (ignore-errors (generix.syntax:syntax-document-outline eng (ed:buffer-lines b))))
         (rows (loop for item in items
                     for line = (or (getf item :line) 0)
                     for col = (or (getf item :col) 0)
                     for depth = (or (getf item :depth) 0)
                     for name = (or (getf item :name) "")
                     for kind = (or (getf item :kind) :symbol)
                     collect (list (list :goto nil line col)
                                   (format nil "~A~A" (make-string (* 2 (min 4 depth)) :initial-element #\Space) name)
                                   (format nil "~A :~D" (string-downcase (symbol-name kind)) (1+ line))))))
    (setf (ide-state-subtab st) :outline)
    (%ide-set-drawer-rows app
                          (format nil "Outline · ~A (~D) [~A]"
                                  (ed:buffer-name b) (length rows)
                                  (generix.syntax:syntax-engine-backend eng))
                          (or rows (list (list nil "(no outline symbols)" ""))))
    (show-drawer app :ide)
    items))

(defun ide-show-xref (app)
  "Populate and open the IDE Drawer with live callers & references for the Lisp symbol at point."
  (let* ((st (%ide-state app))
         (b (code-buffer (workbench-code app))))
    (multiple-value-bind (sym name)
        (generix.lisp-intel:symbol-at-point (ed:buffer-lines b) (ed:buffer-cursor-line b) (ed:buffer-cursor-col b)
                                            :package-name (ed:buffer-package-name b))
      (let* ((callers (when sym (ignore-errors (generix.lisp-intel:xref-callers sym))))
             (refs (when sym (ignore-errors (generix.lisp-intel:xref-references sym))))
             (all (append callers refs))
             (rows (loop for x in all
                         for p = (getf x :pathname)
                         for l = (or (getf x :line) 0)
                         for k = (or (getf x :kind) :call)
                         for c = (getf x :caller)
                         collect (list (if p (list :goto p l 0) (list :inspect c))
                                       (format nil "~A" c)
                                       (if p
                                           (format nil "~A · ~A:~D" (string-downcase (symbol-name k)) (file-namestring p) (1+ l))
                                           (or (getf x :source-error) (string-downcase (symbol-name k))))))))
        (setf (ide-state-subtab st) :xref)
        (%ide-set-drawer-rows app
                              (format nil "Xref · ~A (~D)" (or name "none") (length rows))
                              (or rows (list (list nil (if sym "No callers/references found" "Place cursor on a Lisp symbol") ""))))
        (show-drawer app :ide)
        all))))

(defun ide-show-macroexpand (app &key toggle-all)
  "Populate and open the IDE Drawer with macroexpand-1 (or macroexpand-all) of the Lisp form at point."
  (let* ((st (%ide-state app))
         (b (code-buffer (workbench-code app))))
    (when toggle-all (setf (ide-state-macro-all-p st) (not (ide-state-macro-all-p st))))
    (multiple-value-bind (text start end) (ed:buffer-form-at-point b)
      (declare (ignore start end))
      (let* ((all-p (ide-state-macro-all-p st))
             (pkg (ed::%detect-buffer-package (ed:buffer-lines b))))
        (multiple-value-bind (expanded changed-p err)
            (if text
                (generix.lisp-intel:macroexpand-form-string text :package-name pkg :all-p all-p)
                (values nil nil "No Lisp form at cursor"))
          (let* ((body (or err expanded "(empty)"))
                 (rows (loop for line in (uiop:split-string body :separator '(#\Newline))
                             for i from 1
                             collect (list nil line (format nil "~D" i)))))
            (setf (ide-state-subtab st) :macro)
            (%ide-set-drawer-rows app
                                  (format nil "~A · ~A"
                                          (if all-p "Macroexpand-All" "Macroexpand-1")
                                          (cond (err "error") (changed-p "expanded") (t "unchanged")))
                                  rows)
            (show-drawer app :ide)
            expanded))))))

(defun ide-show-diagnostics (app)
  "Populate and open the IDE Drawer with compiler and LSP diagnostics for the active buffer."
  (let* ((st (%ide-state app))
         (b (code-buffer (workbench-code app)))
         (diags (ide-buffer-diagnostics app b))
         (rows (loop for d in diags
                     for sev = (or (getf d :severity) :note)
                     for line = (or (getf d :line) 0)
                     for col = (or (getf d :col) 0)
                     for msg = (or (getf d :message) "")
                     collect (list (list :goto nil line col)
                                   (format nil "[~A] ~A" (string-upcase (symbol-name sev)) msg)
                                   (format nil ":~D" (1+ line))))))
    (setf (ide-state-subtab st) :diag)
    (%ide-set-drawer-rows app
                          (format nil "Diagnostics · ~A (~D)" (ed:buffer-name b) (length diags))
                          (or rows (list (list nil "Clean — no diagnostics (Ctrl+Shift+D checks form)" ""))))
    (show-drawer app :ide)
    diags))

(defun ide-show-system-browser (app &optional package-name)
  "Open the Smalltalk/Genera System Browser in the IDE Drawer: Packages -> Symbols -> Definitions."
  (let* ((st (%ide-state app)))
    (when package-name (setf (ide-state-browser-package st) package-name))
    (setf (ide-state-subtab st) :browser)
    (let ((pkg (ide-state-browser-package st)))
      (if (null pkg)
          (let* ((pkgs (generix.lisp-intel:list-generix-packages :prefix "GENERIX"))
                 (rows (loop for p in pkgs
                             collect (list (list :browse-pkg p) p "package"))))
            (%ide-set-drawer-rows app (format nil "System Browser · ~D Packages" (length pkgs)) rows))
          (let* ((syms (generix.lisp-intel:list-package-symbols pkg :exported-only t))
                 (rows (cons (list (list :browse-pkg nil) ".. (All GENERIX Packages)" "up")
                             (loop for entry in syms
                                   for sym = (getf entry :symbol)
                                   for name = (getf entry :name)
                                   for kind = (getf entry :kind)
                                   collect (list (list :browse-sym sym) name (string-downcase (symbol-name kind)))))))
            (%ide-set-drawer-rows app (format nil "Browser · ~A (~D exported)" pkg (length syms)) rows))))
    (show-drawer app :ide)))

(defun %ide-handle-drawer-activate (app payload)
  (when (consp payload)
    (case (first payload)
      (:goto
       (destructuring-bind (_ path line col) payload
         (declare (ignore _))
         (%jump-to-location app path line col)))
      (:inspect
       (inspect-value app (second payload)))
      (:browse-pkg
       (setf (ide-state-browser-package (%ide-state app)) (second payload))
       (ide-show-system-browser app))
      (:browse-sym
       (let* ((sym (second payload))
              (defs (generix.lisp-intel:find-symbol-definitions sym))
              (hit (find-if (lambda (d) (getf d :pathname)) defs)))
         (if hit
             (%jump-to-location app (getf hit :pathname) (or (getf hit :line) 0) (or (getf hit :col) 0))
             (inspect-value app sym)))))))

(defun refresh-ide-drawer (app)
  "Refresh the currently active sub-view of the IDE Drawer."
  (case (ide-state-subtab (%ide-state app))
    (:outline (ide-show-outline app))
    (:xref (ide-show-xref app))
    (:macro (ide-show-macroexpand app))
    (:diag (ide-show-diagnostics app))
    (:browser (ide-show-system-browser app))))

(defun ide-make-lsp-completion-provider (app)
  "Create a GENERIX.EDITOR callback completion provider backed by APP's attached async LSP servers."
  (ed:make-callback-completion-provider
   :name "lsp"
   :priority 20
   :complete-fn
   (lambda (buf line col prefix &key context callback)
     (declare (ignore context))
     (let* ((st (gethash app *ide-states*))
            (path (and st buf (ed:buffer-pathname buf)))
            (lang (and path (ed:buffer-language buf)))
            (client (and lang (cdr (assoc lang (ide-state-lsp-clients st))))))
       (when (and client callback (eq (generix.lsp:lsp-server-state client) :ready))
         (ide-sync-lsp-buffer app buf)
         (let ((uri (generix.lsp:lsp-file-uri path))
               (src (format nil "lsp:~(~A~)" lang)))
           (generix.lsp:lsp-request-completion
            client uri line col
            :callback (lambda (items err)
                        (when (and (null err) items)
                          (let ((cands (loop for item in items
                                             for c = (ed:lsp-item-to-completion-candidate
                                                      item :prefix prefix :source src)
                                             when c collect c)))
                            (when cands (funcall callback cands))))))))
       nil))
   :hover-fn
   (lambda (buf line col &key callback)
     (let* ((st (gethash app *ide-states*))
            (path (and st buf (ed:buffer-pathname buf)))
            (lang (and path (ed:buffer-language buf)))
            (client (and lang (cdr (assoc lang (ide-state-lsp-clients st))))))
       (when (and client callback (eq (generix.lsp:lsp-server-state client) :ready))
         (ide-sync-lsp-buffer app buf)
         (let ((uri (generix.lsp:lsp-file-uri path))
               (src (format nil "lsp:~(~A~)" lang)))
           (generix.lsp:lsp-request-hover
            client uri line col
            :callback (lambda (hover err)
                        (when (and (null err) hover (stringp (getf hover :text))
                                   (plusp (length (getf hover :text))))
                          (let* ((txt (getf hover :text))
                                 (nl (position #\Newline txt))
                                 (first-line (if nl (subseq txt 0 nl) txt))
                                 (rest (if nl (string-trim '(#\Newline #\Return #\Space) (subseq txt (1+ nl))) "")))
                            (funcall callback
                                     (ed:make-completion-candidate
                                      :text (or (ed::%token-at-cursor (ed:buffer-lines buf) line col) "hover")
                                      :kind :lsp
                                      :source src
                                      :signature first-line
                                      :doc (if (plusp (length rest)) rest txt)))))))))
       nil))))

(defun ide-install-completion-providers (app)
  "Install native Lisp and async LSP completion providers on APP's main code editor view."
  (let ((view (and app (workbench-code app))))
    (when view
      (setf (ed:editor-completion-providers view)
            (list (ed:make-lisp-completion-provider)
                  (ide-make-lsp-completion-provider app))))
    view))

(defun build-ide-drawer (app)
  "Build the retained IDE Context Drawer (Outline, Xref, Macroexpand, Diagnostics, System Browser, LSP)."
  (ide-install-completion-providers app)
  (let* ((st (%ide-state app))
         (hdr (control app 'ui-label :ide-header :text "IDE · Outline"))
         (lsp-btn (control app 'ui-button :ide-lsp-btn :label "LSP"
                           :hint "Attach/status of async LSP server (e.g. clangd for C files)"
                           :on-click (lambda () (ide-attach-lsp app))))
         (tbl (control app 'ui-table :ide-table :fit-viewport-p t :min-w 240
                       :headers '("Item" "Info")
                       :action (lambda (n) (%ide-handle-drawer-activate app (ui-value n))))))
    (setf (ide-state-drawer-header st) hdr
          (ide-state-drawer-table st) tbl
          (ide-state-drawer-lsp-btn st) lsp-btn)
    (column
     (strip (button "OUT" (lambda () (ide-show-outline app)) :id :ide-tab-outline :hint "Ctrl+Shift+O · Document Outline")
            (button "XREF" (lambda () (ide-show-xref app)) :id :ide-tab-xref :hint "Ctrl+Shift+X · Callers & References")
            (button "MAC" (lambda () (ide-show-macroexpand app :toggle-all (eq (ide-state-subtab st) :macro)))
                    :id :ide-tab-macro :hint "Ctrl+Shift+M · Macroexpand-1 / All")
            (button "DIAG" (lambda () (ide-check-form app)) :id :ide-tab-diag :hint "Ctrl+Shift+D · Check Form & Diagnostics")
            (button "SYS" (lambda () (ide-show-system-browser app)) :id :ide-tab-sys :hint "Ctrl+Shift+B · System Browser")
            lsp-btn)
     hdr
     tbl)))

;;; ---------------------------------------------------------------------------
;;; Pure-CL Async LSP Lifecycle (0 B Idle when inactive or quiet)
;;; ---------------------------------------------------------------------------

(defun ide-attach-lsp (app &optional language)
  "Start or reuse an async stdio LSP server (e.g. clangd) for LANGUAGE (defaults to active buffer's language)."
  (let* ((st (%ide-state app))
         (b (code-buffer (workbench-code app)))
         (lang (or language (ed:buffer-language b))))
    (when (eq lang :lisp)
      (status app "Common Lisp uses native in-process sb-introspect (no LSP needed)")
      (return-from ide-attach-lsp nil))
    (let ((existing (cdr (assoc lang (ide-state-lsp-clients st)))))
      (when (and existing (member (generix.lsp:lsp-server-state existing) '(:starting :ready)))
        (ide-sync-lsp-buffer app b :open-p t)
        (status app (format nil "LSP (~A): ~A" lang (generix.lsp:lsp-server-state existing)))
        (return-from ide-attach-lsp existing)))
    (multiple-value-bind (cmd args available-p) (generix.lsp:default-lsp-command-for-language lang)
      (unless (and cmd available-p)
        (status app (format nil "No LSP server installed for ~A (~A)" lang (or cmd "none")))
        (return-from ide-attach-lsp nil))
      (let* ((p (ed:buffer-pathname b))
             (root (when p (uiop:pathname-directory-pathname p)))
             (client (generix.lsp:start-lsp-server
                      cmd args
                      :root-uri (when root (generix.lsp:lsp-file-uri root))
                      :language-id (generix.lsp:lsp-language-id lang)
                      :on-diagnostics
                      (lambda (uri diags)
                        (let* ((path (generix.lsp:lsp-uri-to-pathname uri))
                               (target (and path (find path (documents app)
                                                       :key #'ed:buffer-pathname :test #'equal))))
                          (when target
                            (%set-buffer-diagnostics app target diags)
                            (when (eq target (code-buffer (workbench-code app)))
                              (ui-invalidate (workbench-code app)))))))))
        (setf (ide-state-lsp-clients st)
              (acons lang client (remove lang (ide-state-lsp-clients st) :key #'car)))
        (ide-install-completion-providers app)
        (ide-sync-lsp-buffer app b :open-p t)
        (status app (format nil "LSP started: ~A (~A)" cmd lang))
        client))))

(defun ide-sync-lsp-buffer (app buffer &key open-p save-p)
  "Notify an attached LSP server when BUFFER is opened, changed, or saved (no-op if no server for its language)."
  (let ((st (gethash app *ide-states*)))
    (when (and st buffer (ide-state-lsp-clients st) (ed:buffer-pathname buffer))
      (let* ((lang (ed:buffer-language buffer))
             (client (cdr (assoc lang (ide-state-lsp-clients st)))))
        (when (and client (member (generix.lsp:lsp-server-state client) '(:starting :ready)))
          (let* ((uri (generix.lsp:lsp-file-uri (ed:buffer-pathname buffer)))
                 (rev (1+ (ed:buffer-revision buffer)))
                 (opened (gethash buffer (ide-state-lsp-opened st))))
            (cond
              ((or open-p (null opened))
               (setf (gethash buffer (ide-state-lsp-opened st)) rev)
               (generix.lsp:lsp-did-open client uri (generix.lsp:lsp-language-id lang) rev (ed:buffer-text buffer)))
              (save-p
               (generix.lsp:lsp-did-save client uri (ed:buffer-text buffer)))
              ((not (eql opened rev))
               (setf (gethash buffer (ide-state-lsp-opened st)) rev)
               (generix.lsp:lsp-did-change client uri rev (ed:buffer-text buffer))))))))))

(defun ide-poll-lsp (app)
  "Non-blocking per-tick LSP poll for APP. Allocates 0 B when no LSP client is active or idle."
  (let ((st (gethash app *ide-states*)))
    (when (and st (ide-state-lsp-clients st))
      (dolist (pair (ide-state-lsp-clients st))
        (generix.lsp:lsp-poll-events (cdr pair))))))

(defun ide-close-lsp-servers (app)
  "Cleanly shut down every LSP server attached to APP so zero child processes outlive the Workbench."
  (let ((st (gethash app *ide-states*)))
    (when st
      (dolist (pair (shiftf (ide-state-lsp-clients st) nil))
        (ignore-errors (generix.lsp:stop-lsp-server (cdr pair))))
      (clrhash (ide-state-lsp-opened st))
      (remhash app *ide-states*))))

;;; ---------------------------------------------------------------------------
;;; Key Dispatch Hook for ui-code-view
;;; ---------------------------------------------------------------------------

(defun ide-handle-code-key (view ks mods)
  "Handle IDE & structural Lisp chords inside Editor. Returns T if handled, NIL to fall through."
  (let* ((app (code-app view))
         (ctrl (logbitp 2 mods))
         (alt (logbitp 3 mods))
         (shift (logbitp 0 mods)))
    (cond
      ;; Only active in the main Editor view (not Notes)
      ((not (eq view (workbench-code app))) nil)
      ;; F1: toggle discoverable IDE cheatsheet HUD
      ((and (zerop mods) (= ks #xffbe)) (ide-toggle-cheatsheet app) t)
      ;; Alt+, (M-,): pop jump stack
      ((and alt (not ctrl) (= ks #x2c)) (ide-jump-back app) t)
      ;; Alt+I: smart Common Lisp auto-indent
      ((and alt (not ctrl) (member ks '(#x69 #x49))) (ide-indent-line-or-region app) t)
      ;; Paredit transforms
      ((and ctrl alt (= ks #xff53)) (ide-structural-op app :slurp) t)    ; Ctrl+Alt+Right
      ((and ctrl alt (= ks #xff51)) (ide-structural-op app :barf) t)     ; Ctrl+Alt+Left
      ((and alt (not ctrl) (member ks '(#x72 #x52))) (ide-structural-op app :raise) t)  ; Alt+R
      ((and alt (not ctrl) (member ks '(#x28 #x39))) (ide-structural-op app :wrap) t)   ; Alt+( / Alt+9
      ((and alt (not ctrl) (member ks '(#x73 #x53))) (ide-structural-op app :splice) t) ; Alt+S
      ;; S-expression navigation
      ((and ctrl alt (member ks '(#x66 #x46))) (ide-structural-op app :forward) t)  ; Ctrl+Alt+F
      ((and ctrl alt (member ks '(#x62 #x42))) (ide-structural-op app :backward) t) ; Ctrl+Alt+B
      ((and ctrl alt (member ks '(#x75 #x55))) (ide-structural-op app :up) t)       ; Ctrl+Alt+U
      ((and ctrl alt (member ks '(#x64 #x44))) (ide-structural-op app :down) t)     ; Ctrl+Alt+D
      ;; IDE Drawer views (Ctrl+Shift+O/X/M/D/B)
      ((and ctrl shift (not alt) (member ks '(#x4f #x6f))) (ide-show-outline app) t)
      ((and ctrl shift (not alt) (member ks '(#x58 #x78))) (ide-show-xref app) t)
      ((and ctrl shift (not alt) (member ks '(#x4d #x6d)))
       (ide-show-macroexpand app :toggle-all (eq (ide-state-subtab (%ide-state app)) :macro)) t)
      ((and ctrl shift (not alt) (member ks '(#x44 #x64))) (ide-check-form app) t)
      ((and ctrl shift (not alt) (member ks '(#x42 #x62))) (ide-show-system-browser app) t)
      (t nil))))

;;; ---------------------------------------------------------------------------
;;; Register Built-In IDE Drawer & Try Optional Tree-Sitter Shim
;;; ---------------------------------------------------------------------------

(ignore-errors (generix.syntax:load-treesitter-library))

(let ((*registering-builtins* t))
  (define-workbench-drawer :ide
    :label "IDE"
    :order 60
    :description "Outline, Xref callers, Macroexpand, Diagnostics, System Browser, and LSP"
    :body-builder #'build-ide-drawer
    :on-enter #'refresh-ide-drawer))
