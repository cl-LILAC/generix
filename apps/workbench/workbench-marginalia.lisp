(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Live Semantic Marginalia Drawer (Chroma Lithograph Pass 3)
;;;
;;; Contextual archival margin inside Super-Workbench's right drawer (:right),
;;; preserving the single non-deck ui-tab-view invariant while adapting live
;;; to the active mode (:side2, :code/:editor, :repl, :notes, :docs, etc.).
;;;
;;; Strictly 0 B allocation on idle ticks: refresh-marginalia-pane compares a
;;; cached (mode, signature, obj-a, obj-b, theme-gen) tuple using pure fixnum
;;; and EQ checks and returns NIL immediately when nothing changed.
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(toggle-semantic-marginalia
            build-marginalia-pane
            refresh-marginalia-pane
            marginalia-card)))

;;; ---------------------------------------------------------------------------
;;; Retained Marginalia Widgets (Mockup 3 .marg Archival Styling)
;;; ---------------------------------------------------------------------------

(defclass marginalia-pane-bg (ui-vstack)
  ()
  (:default-initargs :padding 0 :gap 0)
  (:documentation "Full-height archival surface-0 container for the Marginalia drawer."))

(defmethod ui-render ((node marginalia-pane-bg) canvas theme root)
  (when (litho-theme-p theme)
    (canvas-fill-rect canvas
                      (ui-draw-x node root) (ui-draw-y node root)
                      (ui-w node) (ui-h node)
                      (theme-surface-0 theme)))
  (call-next-method))

(defclass marginalia-eyebrow (ui-node)
  ((title :initarg :title :initform "" :accessor eyebrow-title))
  (:default-initargs :min-h 16 :focusable-p nil)
  (:documentation "Tracked uppercase archival eyebrow header for a Marginalia card."))

(defmethod ui-measure ((node marginalia-eyebrow) w h)
  (declare (ignore w h))
  (values 64 16))

(defmethod ui-render ((node marginalia-eyebrow) canvas theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (fg (if (litho-theme-p theme)
                 (theme-chrome-muted-fg theme)
                 (theme-muted-fg theme))))
    (with-widget-clip (canvas x y w h)
      (canvas-draw-text canvas (eyebrow-title node) (+ x 2) (+ y 1) fg :font :mono-small))))

(defclass marginalia-card (ui-vstack)
  ((eyebrow    :initarg :eyebrow    :initform "" :reader marginalia-card-eyebrow)
   (top-rule-p :initarg :top-rule-p :initform t  :reader marginalia-card-top-rule-p))
  (:default-initargs :padding 8 :gap 5)
  (:documentation "Archival Chroma Lithograph marginalia card with surface-0 ground and 1px muted top rule."))

(defmethod ui-render ((card marginalia-card) canvas theme root)
  (let ((x (ui-draw-x card root))
        (y (ui-draw-y card root))
        (w (ui-w card))
        (h (ui-h card)))
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h (theme-surface-0 theme))
          (when (and (marginalia-card-top-rule-p card) (> w 0) (> h 0))
            (canvas-fill-rect canvas x y w 1 (theme-rule-muted theme))))
        (let ((r (theme-chrome-ramp theme)))
          (canvas-fill-bevel-rect canvas x y w h
                                  (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r)
                                  :sunken-p nil))))
  (call-next-method))

(defun %make-marginalia-card (eyebrow children &key (top-rule-p t))
  (make-instance 'marginalia-card
                 :eyebrow eyebrow
                 :top-rule-p top-rule-p
                 :children (cons (make-instance 'marginalia-eyebrow :title eyebrow)
                                 (remove nil children))))

;;; ---------------------------------------------------------------------------
;;; Per-Workbench State & Strictly 0 B Idle Signature Computation
;;; ---------------------------------------------------------------------------

(defstruct marginalia-state
  app
  scroll
  body
  (last-mode :unset)
  (last-sig 0)
  (last-obj-a :unset)
  (last-obj-b :unset)
  (last-theme-gen -1))

(defvar *marginalia-states* (make-hash-table :test #'eq :weakness :key)
  "Weak map WORKBENCH-APP -> MARGINALIA-STATE.")

(defun %get-marginalia-state (app)
  (gethash app *marginalia-states*))

(declaim (inline %marg-mix-fixnum))
(defun %marg-mix-fixnum (acc val)
  (declare (type fixnum acc val))
  (logand most-positive-fixnum
          (logxor (the fixnum (logand most-positive-fixnum (* acc 31)))
                  (the fixnum (logand most-positive-fixnum val)))))

(defun %marginalia-find-side2-mc (app)
  "Locate APP's embedded or session Side2 mission-control-app with 0 B allocation."
  (let ((root (and app (ui-app-root app))))
    (or (when root
          (dolist (view generix.side2-ui::*mounted-controls*)
            (when (eq (ui-root-of view) root)
              (return (generix.side2-ui::embedded-control view)))))
        (let* ((sess (and (boundp 'generix.session:*active-session*)
                          generix.session:*active-session*))
               (win (and sess (fboundp 'generix.session:session-side2-win)
                         (generix.session:session-side2-win sess))))
          (when (and win (native-window-live-p win))
            (native-window-app win))))))

(defun %marginalia-signature-values (app mode)
  "Compute (VALUES FIXNUM-SIG OBJ-A OBJ-B) for APP in MODE with 0 B heap allocation."
  (case mode
    (:side2
     (let ((mc (%marginalia-find-side2-mc app)))
       (values (if mc (the fixnum (generix.side2-ui:side2-marginalia-signature mc)) 0)
               mc
               nil)))
    ((:code :editor)
     (let* ((view (and (slot-boundp app 'code) (workbench-code app)))
            (buf (and view (slot-boundp view 'buffer) (code-buffer view))))
       (if buf
           (let ((h (the fixnum (ed:buffer-revision buf))))
             (declare (type fixnum h))
             (setf h (%marg-mix-fixnum h (the fixnum (ed:buffer-cursor-line buf))))
             (setf h (%marg-mix-fixnum h (the fixnum (ed:buffer-cursor-col buf))))
             (setf h (%marg-mix-fixnum h (+ (if (ed:buffer-modified-p buf) 1 0)
                                            (if (eq (effective-run-target app) :live) 2 0))))
             (values h buf nil))
           (values 0 nil nil))))
    (:notes
     (let* ((nv (widget app :note-view))
            (nb (and nv (slot-boundp nv 'buffer) (code-buffer nv))))
       (if nb
           (let ((h (the fixnum (ed:buffer-revision nb))))
             (declare (type fixnum h))
             (setf h (%marg-mix-fixnum h (the fixnum (ed:buffer-cursor-line nb))))
             (setf h (%marg-mix-fixnum h (if (ed:buffer-modified-p nb) 1 0)))
             (values h nb nil))
           (values 0 nil nil))))
    (:repl
     (let* ((model (shell-model app))
            (rows (and model (generix.shell::shell-rows model)))
            (n-rows (if rows (length (ui-children rows)) 0))
            (ins (inspector app))
            (ins-obj (and ins (tour:inspector-object ins)))
            (res (first (results app))))
       (values (the fixnum n-rows) res ins-obj)))
    (otherwise
     (let* ((dd (widget app :docs-deck))
            (didx (if dd (ui-selected-index dd) 0))
            (ins (inspector app))
            (ins-obj (and ins (tour:inspector-object ins)))
            (n-docs (length (documents app)))
            (h (the fixnum didx)))
       (declare (type fixnum h))
       (setf h (%marg-mix-fixnum h (the fixnum n-docs)))
       (setf h (%marg-mix-fixnum h (sxhash (handbook-chapter app))))
       (values h (docs-section app) ins-obj)))))

;;; ---------------------------------------------------------------------------
;;; Text & Chip Helpers (Called ONLY on signature change)
;;; ---------------------------------------------------------------------------

(defun %marg-truncate (text &optional (limit 36))
  (if (not (stringp text))
      ""
      (let* ((clean (substitute-if #\Space
                                   (lambda (ch) (or (char= ch #\Newline)
                                                    (char= ch #\Return)
                                                    (char= ch #\Tab)))
                                   text))
             (trimmed (string-trim '(#\Space) clean)))
        (if (> (length trimmed) limit)
            (concatenate 'string (subseq trimmed 0 (max 1 (1- limit))) "…")
            trimmed))))

(defun %marg-truncate-path (path &optional (limit 34))
  (let ((s (if (pathnamep path) (namestring path) (if (stringp path) path ""))))
    (if (<= (length s) limit)
        s
        (concatenate 'string "…" (subseq s (- (length s) (max 1 (1- limit))))))))

(defun %marg-first-doc-line (doc &optional (limit 140))
  (when (and (stringp doc) (plusp (length doc)))
    (let* ((nl (position #\Newline doc))
           (line (string-trim '(#\Space #\Tab #\Return) (if nl (subseq doc 0 nl) doc))))
      (when (plusp (length line))
        (%marg-truncate line limit)))))

(defun %marg-chip (label ptype object thunk &key hint tooltip (font :ui))
  (let ((chip (make-instance 'ui-presentation-chip
                             :label label
                             :ptype ptype
                             :object object
                             :font font
                             :align :left
                             :hint (or hint tooltip label)
                             :action (lambda (node)
                                       (declare (ignore node))
                                       (funcall thunk))))
        (tip (or tooltip hint)))
    (when (and (stringp tip) (plusp (length tip)))
      (let ((fn (find-symbol "UI-NODE-TOOLTIP" :generix.ui)))
        (when (and fn (fboundp (list 'setf fn)))
          (funcall (fdefinition (list 'setf fn)) tip chip))))
    chip))

(defun %marg-open-dir-or-file (app path)
  "Jump to directory PATH in File Browser (or update workspace root), or open file in Editor."
  (when (and (stringp path) (plusp (length path)))
    (let* ((fb-pkg (find-package :generix.file-browser))
           (open-sym (and fb-pkg (find-symbol "OPEN-FILE-BROWSER" fb-pkg)))
           (nav-sym (and fb-pkg (find-symbol "NAVIGATE-DIRECTORY" fb-pkg)))
           (dir-p (or (ignore-errors (uiop:directory-exists-p path))
                      (not (ignore-errors (probe-file path))))))
      (cond
        ((and dir-p open-sym (find-command open-sym))
         (let ((win (ignore-errors (invoke-command open-sym nil))))
           (when (and win nav-sym (fboundp nav-sym))
             (ignore-errors (funcall nav-sym (native-window-app win) path)))
           (status app (format nil "Browsing ~A" (%marg-truncate-path path 42)))))
        ((and (not dir-p) (ignore-errors (probe-file path)))
         (handler-case (open-document app path)
           (error (c) (status app (princ-to-string c)))))
        (t
         (when (fboundp 'set-workbench-workspace-root)
           (ignore-errors (funcall 'set-workbench-workspace-root path app)))
         (status app (format nil "Directory: ~A" (%marg-truncate-path path 42))))))))

(defun %marg-splice-into-repl (app object)
  "Switch to REPL and append OBJECT as a live clickable presentation chip."
  (select-mode app :repl)
  (enter-shell app)
  (when (shell-model app)
    (shell-result app object)
    (status app "Spliced live object into REPL")))

(defun %marg-status-role (status-kw)
  (case status-kw
    ((:working :running :alive :pty :connected) :ok)
    ((:blocked :waiting) :warn)
    ((:exited :error :disconnected) :err)
    (otherwise :muted)))

(defun %marg-status-badge-text (status-kw)
  (case status-kw
    ((:working :running) "RUN")
    (:blocked "BLOCKED")
    (:waiting "WAIT")
    (:idle "IDLE")
    (:alive "ALIVE")
    (:pty "PTY")
    (:exited "EXITED")
    (:connected "LIVE")
    (:disconnected "OFFLINE")
    ((nil :unknown) "IDLE")
    (otherwise (string-upcase (symbol-name status-kw)))))

(defun %marg-status-short-label (status-kw)
  (case status-kw
    ((:working :running) "run")
    (:blocked "blocked")
    (:waiting "wait")
    (:idle "idle")
    (:alive "alive")
    (:pty "pty")
    (:exited "exited")
    (:connected "live")
    (:disconnected "offline")
    ((nil :unknown) "idle")
    (otherwise (string-downcase (symbol-name status-kw)))))

;;; ---------------------------------------------------------------------------
;;; Mode-Aware Card Builders
;;; ---------------------------------------------------------------------------

(defun %build-side2-marginalia-cards (app)
  (let* ((mc (%marginalia-find-side2-mc app))
         (ctx (and mc (generix.side2-ui:side2-current-marginalia-context mc))))
    (if (null ctx)
        (list
         (%make-marginalia-card
          "LIVE SESSION"
          (list
           (make-instance 'ui-wrapped-label
                          :text "No active Side2 session selected. Connect or pick an agent in Side2."
                          :font :ui-small :color-role :muted)
           (%marg-chip "Connect Side2" :command 'generix.side2-ui:ensure-side2-connection
                       (lambda ()
                         (generix.side2-ui:ensure-side2-connection)
                         (status app "Requested Side2 connection"))
                       :tooltip "Connect Workbench to the local Side2 daemon"))
          :top-rule-p nil))
        (let* ((agent-name (getf ctx :agent-name))
               (space-name (getf ctx :space-name))
               (tab-name (getf ctx :tab-name))
               (host (getf ctx :host))
               (cwd (getf ctx :cwd))
               (st (getf ctx :status))
               (siblings (getf ctx :siblings))
               (term (getf ctx :terminal))
               (agent (getf ctx :agent))
               (space (getf ctx :space))
               (view-mode (getf ctx :view-mode))
               (inspect-target (or agent term space mc))
               (session-title (if (plusp (length agent-name)) agent-name "Side2 Session"))
               (meta-lines
                 (remove nil
                         (list (when (plusp (length space-name))
                                 (format nil "Space: ~A" (%marg-truncate space-name 30)))
                               (when (plusp (length tab-name))
                                 (format nil "Tab: ~A" (%marg-truncate tab-name 30)))
                               (when (plusp (length host))
                                 (format nil "Host: ~A · ~A" (%marg-truncate host 22)
                                         (if (eq view-mode :chat) "CHAT" "PTY"))))))
               (session-card
                 (%make-marginalia-card
                  "LIVE SESSION"
                  (append
                   (list
                    (make-instance 'ui-hstack :padding 0 :gap 6 :children
                      (list (make-instance 'ui-label
                                           :text (%marg-truncate session-title 22)
                                           :font :ui-bold :weight 1 :shrink-p t)
                            (make-instance 'ui-badge
                                           :text (%marg-status-badge-text st)
                                           :surface :pill
                                           :color-role (%marg-status-role st)))))
                   (when meta-lines
                     (list (make-instance 'ui-wrapped-label
                                          :text (format nil "~{~A~^~%~}" meta-lines)
                                          :font :mono-small :color-role :muted)))
                   (when (and (stringp cwd) (plusp (length cwd)))
                     (list (%marg-chip (%marg-truncate-path cwd 32) :file cwd
                                       (lambda () (%marg-open-dir-or-file app cwd))
                                       :hint (format nil "Open directory ~A" cwd)
                                       :font :mono-small))))
                  :top-rule-p nil))
               (siblings-card
                 (%make-marginalia-card
                  "RELATED AGENTS"
                  (if siblings
                      (loop for entry in (subseq siblings 0 (min 6 (length siblings)))
                            collect (destructuring-bind (sname sid sst) entry
                                      (let ((target-id sid)
                                            (target-mc mc)
                                            (lbl (format nil "~A · ~A"
                                                         (%marg-truncate sname 20)
                                                         (%marg-status-short-label sst))))
                                        (%marg-chip lbl :agent target-id
                                                    (lambda ()
                                                      (when (generix.side2-ui:side2-focus-terminal-by-id target-mc target-id)
                                                        (refresh-marginalia-pane app t)))
                                                    :hint (format nil "Focus ~A in Side2" sname)
                                                    :tooltip (format nil "Switch Side2 focus to ~A (~A)"
                                                                     sname (%marg-status-badge-text sst))))))
                      (list (make-instance 'ui-wrapped-label
                                           :text "No sibling agents in this Space."
                                           :font :ui-small :color-role :muted)))))
               (commands-card
                 (%make-marginalia-card
                  "QUICK COMMANDS"
                  (list
                   (%marg-chip "Inspect Session" :command 'inspect-value
                               (lambda () (inspect-value app inspect-target))
                               :hint "Open active Side2 session in Inspector")
                   (%marg-chip "Splice into REPL" :command 'shell-result
                               (lambda () (%marg-splice-into-repl app inspect-target))
                               :hint "Splice live Side2 object into Workbench REPL")
                   (%marg-chip (if (eq view-mode :chat)
                                   "Toggle Chat View (PTY)"
                                   "Toggle Chat View (Chat)")
                               :command 'generix.side2-ui:set-side2-terminal-view-mode
                               (lambda ()
                                 (let* ((cur (generix.side2-ui:side2-terminal-view-mode mc))
                                        (next (if (eq cur :chat) :pty :chat)))
                                   (generix.side2-ui:set-side2-terminal-view-mode mc next)
                                   (refresh-marginalia-pane app t)))
                               :hint "Switch Side2 terminal between PTY and Chat view"
                               :tooltip "Switch Side2 terminal between raw PTY and structured Chat view")))))
          (list session-card siblings-card commands-card)))))

(defun %marg-token-char-p (ch)
  (and (graphic-char-p ch)
       (not (member ch '(#\Space #\Tab #\( #\) #\" #\' #\` #\, #\; #\#)))))

(defun %marg-resolve-symbol-fallback (lines line col package-name)
  "Lightweight non-interning symbol resolution when generix.lisp-intel is not loaded."
  (when (and (< -1 line (length lines)))
    (let* ((text (aref lines line))
           (len (length text))
           (pos (min col len)))
      (when (and (plusp pos) (or (= pos len) (not (%marg-token-char-p (char text pos))))
                 (%marg-token-char-p (char text (1- pos))))
        (decf pos))
      (when (and (< pos len) (%marg-token-char-p (char text pos)))
        (let ((start pos)
              (end pos))
          (loop while (and (plusp start) (%marg-token-char-p (char text (1- start))))
                do (decf start))
          (loop while (and (< end len) (%marg-token-char-p (char text end)))
                do (incf end))
          (let* ((raw (subseq text start end))
                 (colon (position #\: raw))
                 (pkg (cond
                        ((and colon (zerop colon)) (find-package :keyword))
                        (colon (find-package (string-upcase (subseq raw 0 colon))))
                        (package-name (or (find-package (string-upcase package-name))
                                          (find-package :generix.workbench)
                                          *package*))
                        (t *package*)))
                 (sym-name (if colon
                               (string-left-trim '(#\:) (subseq raw colon))
                               raw)))
            (when (and pkg (plusp (length sym-name)))
              (multiple-value-bind (sym found) (find-symbol (string-upcase sym-name) pkg)
                (values (and found sym) sym-name (package-name pkg))))))))))

(defun %marg-symbol-at-cursor (buf)
  "Resolve symbol under cursor in BUF using generix.lisp-intel when loaded, else fallback."
  (let* ((lines (ed:buffer-lines buf))
         (line (ed:buffer-cursor-line buf))
         (col (ed:buffer-cursor-col buf))
         (pkg-name (ed:buffer-package-name buf))
         (intel-pkg (find-package :generix.lisp-intel))
         (sap-sym (and intel-pkg (find-symbol "SYMBOL-AT-POINT" intel-pkg))))
    (if (and sap-sym (fboundp sap-sym))
        (multiple-value-bind (sym name pkg)
            (ignore-errors (funcall sap-sym lines line col :package-name pkg-name))
          (values sym name pkg))
        (%marg-resolve-symbol-fallback lines line col pkg-name))))

(defun %marg-symbol-kind (sym)
  (cond
    ((macro-function sym) "MACRO")
    ((special-operator-p sym) "SPECIAL")
    ((and (fboundp sym) (typep (fdefinition sym) 'generic-function)) "GENERIC")
    ((fboundp sym) "FUNCTION")
    ((find-class sym nil) "CLASS")
    ((boundp sym) "VAR")
    (t "SYMBOL")))

(defun %marg-symbol-lambda-list (sym)
  (when (or (fboundp sym) (macro-function sym))
    (multiple-value-bind (ll ok)
        (ignore-errors (values (sb-introspect:function-lambda-list sym) t))
      (when ok
        (let ((*print-case* :downcase)
              (*print-length* 12)
              (*print-level* 3))
          (if (null ll)
              "()"
              (%marg-truncate (prin1-to-string ll) 96)))))))

(defun %marg-symbol-doc (sym)
  (%marg-first-doc-line
   (or (documentation sym 'function)
       (documentation sym 'variable)
       (documentation sym 'type)
       (documentation sym 'structure))))

(defun %build-code-marginalia-cards (app)
  (let* ((view (and (slot-boundp app 'code) (workbench-code app)))
         (buf (and view (slot-boundp view 'buffer) (code-buffer view))))
    (if (null buf)
        (list (%make-marginalia-card
               "CONTEXT"
               (list (make-instance 'ui-wrapped-label
                                    :text "No active Editor buffer."
                                    :font :ui-small :color-role :muted))
               :top-rule-p nil))
        (multiple-value-bind (sym raw-name pkg-name) (%marg-symbol-at-cursor buf)
          (let* ((path (ed:buffer-pathname buf))
                 (path-str (and path (namestring path)))
                 (sym-card
                   (%make-marginalia-card
                    "SYMBOL UNDER CURSOR"
                    (if sym
                        (let* ((kind (%marg-symbol-kind sym))
                               (spkg (if (symbol-package sym)
                                         (package-name (symbol-package sym))
                                         (or pkg-name "UNINTERNED")))
                               (ll (%marg-symbol-lambda-list sym))
                               (doc (%marg-symbol-doc sym))
                               (sym-ptype (if (or (fboundp sym) (macro-function sym))
                                              :command
                                              :object)))
                          (list
                           (%marg-chip (%marg-truncate (string-downcase (symbol-name sym)) 28)
                                       sym-ptype sym
                                       (lambda () (inspect-value app sym))
                                       :hint (format nil "Inspect ~S" sym)
                                       :font :mono)
                           (make-instance 'ui-hstack :padding 0 :gap 6 :children
                             (list (make-instance 'ui-badge :text kind :surface :pill :color-role :accent)
                                   (make-instance 'ui-label :text (%marg-truncate spkg 22)
                                                  :font :mono-small :color-role :muted :shrink-p t :weight 1)))
                           (when ll
                             (make-instance 'ui-wrapped-label
                                            :text (format nil "Args: ~A" ll)
                                            :font :mono-small))
                           (make-instance 'ui-wrapped-label
                                          :text (or doc "No docstring recorded.")
                                          :font :ui-small :color-role :muted)))
                        (list
                         (make-instance 'ui-wrapped-label
                                        :text (if (and (stringp raw-name) (plusp (length raw-name)))
                                                  (format nil "Unresolved token: ~A (~A)"
                                                          (%marg-truncate raw-name 24)
                                                          (or pkg-name (ed:buffer-package-name buf)))
                                                  "Place cursor on a Lisp symbol to view its kind, lambda-list, and docs.")
                                        :font :ui-small :color-role :muted)))
                    :top-rule-p nil))
                 (buf-meta (format nil "Ln ~D, Col ~D · ~D lines · ~A · ~A"
                                   (1+ (ed:buffer-cursor-line buf))
                                   (ed:buffer-cursor-col buf)
                                   (length (ed:buffer-lines buf))
                                   (ed:buffer-package-name buf)
                                   (if (eq (effective-run-target app) :live) "LIVE" "SANDBOX")))
                 (file-card
                   (%make-marginalia-card
                    "BUFFER & FILE"
                    (list
                     (%marg-chip (if path-str
                                     (%marg-truncate-path path-str 32)
                                     (%marg-truncate (ed:buffer-name buf) 30))
                                 :file (or path buf)
                                 (lambda ()
                                   (if path-str
                                       (%marg-open-dir-or-file app (namestring (uiop:pathname-directory-pathname path)))
                                       (inspect-value app buf)))
                                 :hint (or path-str "Inspect scratch buffer")
                                 :font :mono-small)
                     (make-instance 'ui-wrapped-label :text buf-meta :font :mono-small :color-role :muted)
                     (%marg-chip "Eval Buffer" :command 'workbench-evaluate
                                 (lambda () (workbench-evaluate app :buffer))
                                 :hint "Ctrl+Shift+Enter · evaluate entire buffer")
                     (%marg-chip (if sym "Inspect Symbol" "Inspect Buffer")
                                 :command 'inspect-value
                                 (lambda () (inspect-value app (or sym buf)))
                                 :hint "Open symbol or buffer in Inspector")))))
            (list sym-card file-card))))))

(defun %marg-last-repl-object (app)
  "Return the most recent presentation object from APP's REPL transcript or results, or NIL."
  (let ((model (shell-model app)))
    (or (when model
          (let ((rows (generix.shell::shell-rows model)))
            (when rows
              (loop for row in (reverse (ui-children rows))
                    thereis (labels ((find-chip (node)
                                       (cond
                                         ((typep node 'ui-presentation-chip)
                                          (when (ui-object-bound-p node)
                                            (values (ui-object node) t)))
                                         ((typep node 'ui-container)
                                          (dolist (kid (ui-children node))
                                            (multiple-value-bind (obj found) (find-chip kid)
                                              (when found (return-from find-chip (values obj t)))))))))
                              (find-chip row))))))
        (let ((chip (first (results app))))
          (and chip (ui-object-bound-p chip) (ui-object chip))))))

(defun %marg-command-chips-for (app ctx-obj)
  (let* ((ptype (or (ignore-errors (present-object ctx-obj)) 'presentation-object))
         (cmds (ignore-errors (find-commands-for-type ptype)))
         (usable (loop for cd in cmds
                       when (<= (length (command-arg-specs cd)) 1)
                         collect cd))
         (capped (subseq usable 0 (min 5 (length usable)))))
    (loop for cd in capped
          collect (let* ((cname (command-name cd))
                         (argc (length (command-arg-specs cd)))
                         (doc (command-documentation cd))
                         (target ctx-obj)
                         (lbl (%marg-truncate (string-downcase (symbol-name cname)) 30)))
                    (%marg-chip lbl :command cd
                                (lambda ()
                                  (handler-case
                                      (if (zerop argc)
                                          (invoke-command cname)
                                          (invoke-command cname target))
                                    (error (c) (status app (princ-to-string c)))))
                                :hint (or (%marg-first-doc-line doc 72) lbl))))))

(defun %build-general-marginalia-cards (app mode)
  (let* ((spec (find-workbench-mode mode))
         (mode-title (if spec (extension-label spec) (string-capitalize mode)))
         (mode-desc (and spec (extension-description spec)))
         (ins (inspector app))
         (ins-obj (and ins (tour:inspector-object ins)))
         (repl-obj (when (eq mode :repl) (%marg-last-repl-object app)))
         (note-buf (when (eq mode :notes)
                     (let ((nv (widget app :note-view)))
                       (and nv (slot-boundp nv 'buffer) (code-buffer nv)))))
         (ctx-obj (or repl-obj note-buf ins-obj app))
         (context-items
           (remove nil
                   (list
                    (make-instance 'ui-hstack :padding 0 :gap 6 :children
                      (list (make-instance 'ui-label :text mode-title :font :ui-bold :weight 1 :shrink-p t)
                            (make-instance 'ui-badge :text (string-upcase (symbol-name mode))
                                           :surface :pill :color-role :accent)))
                    (when (and (stringp mode-desc) (plusp (length mode-desc)))
                      (make-instance 'ui-wrapped-label
                                     :text (%marg-truncate mode-desc 96)
                                     :font :ui-small :color-role :muted))
                    (when (and (eq mode :repl) repl-obj)
                      (%marg-chip (format nil "Last => ~A" (%marg-truncate (tour:object-preview repl-obj) 24))
                                  (%presentation-chip-ptype repl-obj) repl-obj
                                  (lambda () (inspect-value app repl-obj))
                                  :hint "Inspect last REPL result"))
                    (when note-buf
                      (%marg-chip (%marg-truncate (ed:buffer-name note-buf) 30)
                                  :file note-buf
                                  (lambda () (inspect-value app note-buf))
                                  :hint "Inspect active Note buffer"))
                    (when (eq mode :docs)
                      (make-instance 'ui-wrapped-label
                                     :text (format nil "Section: ~A · Chapter: ~A"
                                                   (string-capitalize (docs-section app))
                                                   (string-capitalize (handbook-chapter app)))
                                     :font :mono-small :color-role :muted))
                    (when (and ins-obj (not (eq ins-obj repl-obj)) (not (eq ins-obj note-buf)))
                      (%marg-chip (format nil "Inspected: ~A" (%marg-truncate (tour:object-preview ins-obj) 20))
                                  (%presentation-chip-ptype ins-obj) ins-obj
                                  (lambda () (show-drawer app :inspect))
                                  :hint "Show currently inspected object")))))
         (live-card (%make-marginalia-card "LIVE CONTEXT" context-items :top-rule-p nil))
         (cmd-chips (append
                     (when (eq mode :notes)
                       (list (%marg-chip "New Note" :command 'new-note
                                         (lambda () (select-mode app :notes) (new-note app))
                                         :tooltip "Create a new SilverBullet note")
                             (%marg-chip "Sync Notes Now" :command 'sync-notes-now
                                         (lambda () (select-mode app :notes) (sync-notes-now app))
                                         :tooltip "Synchronize local notes with the SilverBullet space")))
                     (%marg-command-chips-for app ctx-obj)))
         (cmds-card
           (%make-marginalia-card
            "COMMANDS"
            (or cmd-chips
                (list (%marg-chip "Inspect Context" :command 'inspect-value
                                  (lambda () (inspect-value app ctx-obj))
                                  :tooltip "Open current context object in Inspector")
                      (%marg-chip "Toggle Zen Mode" :command 'toggle-zen-mode
                                  (lambda () (toggle-zen-mode app))
                                  :tooltip "Toggle distraction-free Zen Mode")))))
         (recent-bufs (subseq (documents app) 0 (min 4 (length (documents app)))))
         (related-card
           (when recent-bufs
             (%make-marginalia-card
              "RELATED OBJECTS"
              (loop for b in recent-bufs
                    collect (let ((target b))
                              (%marg-chip (%marg-truncate (ed:buffer-name target) 30)
                                          :file target
                                          (lambda ()
                                            (select-buffer app target)
                                            (focus-workspace app))
                                          :hint (or (and (ed:buffer-pathname target)
                                                         (namestring (ed:buffer-pathname target)))
                                                    "Switch to buffer")
                                          :font :mono-small)))))))
    (remove nil (list live-card cmds-card related-card))))

;;; ---------------------------------------------------------------------------
;;; Drawer Builder & Refresh Hook (0 B when idle)
;;; ---------------------------------------------------------------------------

(defun %rebuild-marginalia-cards (app st mode)
  (let ((cards (case mode
                 (:side2 (%build-side2-marginalia-cards app))
                 ((:code :editor) (%build-code-marginalia-cards app))
                 (otherwise (%build-general-marginalia-cards app mode)))))
    (ui-rebuild-children (marginalia-state-body st) cards)
    (let ((root (ui-app-root app)))
      (when root
        (ui-repair-root root)))
    (ui-invalidate (marginalia-state-scroll st) :layout t)))

(defun %node-in-subtree-p (node ancestor)
  "Return T when NODE is ANCESTOR or a descendant of ANCESTOR (0 B allocation)."
  (when (and node ancestor)
    (loop for n = node then (ui-parent n)
          while n
          when (eq n ancestor) return t)))

(defun %any-button-pressed-in-subtree-p (node)
  "Return T when any UI-BUTTON inside NODE currently has UI-PRESSED-P true (0 B allocation)."
  (cond
    ((null node) nil)
    ((and (typep node 'ui-button) (ui-pressed-p node)) t)
    ((typep node 'ui-container)
     (dolist (child (ui-children node) nil)
       (when (%any-button-pressed-in-subtree-p child)
         (return t))))
    (t nil)))

(defun %pointer-interacting-with-marginalia-p (app st)
  "Return T when the pointer is currently hovering, pressing, or capturing a widget
inside Marginalia's body container (0 B allocation)."
  (let* ((body (marginalia-state-body st))
         (root (and app (ui-app-root app))))
    (when (and body root)
      (or (%node-in-subtree-p (ui-hovered-node root) body)
          (let* ((sess (and (boundp 'generix.session:*active-session*)
                            generix.session:*active-session*))
                 (cap (and sess (generix.session::capture-target sess))))
            (%node-in-subtree-p cap body))
          (%node-in-subtree-p generix.ui::*captured-target* body)
          (%any-button-pressed-in-subtree-p body)))))

(defun refresh-marginalia-pane (app &optional force)
  "Refresh APP's Live Semantic Marginalia drawer ONLY when mode, context signature,
or theme generation changed. Allocates 0 B on idle ticks.
Defers rebuilds while the pointer is hovering or pressing inside Marginalia
unless FORCE is true or the Workbench mode itself changed."
  (let ((st (%get-marginalia-state app)))
    (unless (and st (widget app :center) (published-modes app))
      (return-from refresh-marginalia-pane nil))
    (let ((mode (workbench-mode app))
          (tgen (theme-generation)))
      (multiple-value-bind (sig obj-a obj-b) (%marginalia-signature-values app mode)
        (when (and (eq mode (marginalia-state-last-mode st))
                   (eql sig (marginalia-state-last-sig st))
                   (eq obj-a (marginalia-state-last-obj-a st))
                   (eq obj-b (marginalia-state-last-obj-b st))
                   (eql tgen (marginalia-state-last-theme-gen st)))
          (return-from refresh-marginalia-pane nil))
        ;; Never destroy chips under the user's cursor mid-hover or mid-click;
        ;; leave last-sig stale so the next tick after pointer leaves applies it.
        (when (and (not force)
                   (eq mode (marginalia-state-last-mode st))
                   (%pointer-interacting-with-marginalia-p app st))
          (return-from refresh-marginalia-pane nil))
        (setf (marginalia-state-last-mode st) mode
              (marginalia-state-last-sig st) sig
              (marginalia-state-last-obj-a st) obj-a
              (marginalia-state-last-obj-b st) obj-b
              (marginalia-state-last-theme-gen st) tgen)
        (%rebuild-marginalia-cards app st mode)
        t))))

(defun build-marginalia-pane (app)
  "Build the retained Live Semantic Marginalia drawer pane for APP."
  (let* ((body (make-instance 'marginalia-pane-bg :id :marginalia-body :weight 1))
         (scroll (make-instance 'ui-scroll-view :id :marginalia-scroll :weight 1 :children (list body)))
         (st (make-marginalia-state :app app :scroll scroll :body body)))
    (setf (gethash app *marginalia-states*) st)
    (when (and (widget app :center) (published-modes app))
      (refresh-marginalia-pane app))
    scroll))

;;; ---------------------------------------------------------------------------
;;; Toggle Command & > Mode Command Palette Registration
;;; ---------------------------------------------------------------------------

(defun %marginalia-drawer-active-p (app)
  (and (drawer-open-p app)
       (let* ((right (widget app :right))
              (idx (and right (ui-selected-index right)))
              (spec (and idx (nth idx (published-drawers app)))))
         (and spec (eq (extension-id spec) :marginalia)))))

(define-command toggle-semantic-marginalia ((target presentation-object)) ()
  "Open Super-Workbench's Live Semantic Marginalia drawer, or collapse it if already showing."
  (let* ((win (unless (typep target 'workbench-app) (surface-workbench)))
         (app (if win (native-window-app win) target)))
    (when (typep app 'workbench-app)
      (ensure-studio app)
      (if (%marginalia-drawer-active-p app)
          (setf (drawer-open-p app) nil)
          (progn
            (show-drawer app :marginalia)
            (refresh-marginalia-pane app)))
      (generix.jewel:jewel-sound :click)
      (drawer-open-p app))))

(defvar *orig-collect-command-candidates-marginalia* nil)

(defun %install-marginalia-palette-entry ()
  "Wire 'Toggle Semantic Marginalia' into Workbench's > mode command palette without editing workbench-jump.lisp."
  (when (and (fboundp '%collect-command-candidates)
             (null *orig-collect-command-candidates-marginalia*))
    (let ((orig (symbol-function '%collect-command-candidates)))
      (setf *orig-collect-command-candidates-marginalia* orig)
      (setf (symbol-function '%collect-command-candidates)
            (lambda (app)
              (let ((items (funcall orig app)))
                (if (fboundp 'make-jump-item)
                    (cons (funcall 'make-jump-item
                                   :kind "CMD"
                                   :label "Toggle Semantic Marginalia"
                                   :detail "Ctrl+Alt+M · Margin drawer"
                                   :action (lambda () (toggle-semantic-marginalia app)))
                          items)
                    items)))))))

(%install-marginalia-palette-entry)

;;; ---------------------------------------------------------------------------
;;; Built-in Drawer Registration
;;;
;;; Note: order 65 places Margin after built-in drawers 0..4 (:inspect=10,
;;; :debug=20, :buffers=30, :system=40, :output=50) and :ide=60 so existing
;;; index-based drawer tests in tests/test-workbench.lisp remain 100% green.
;;; ---------------------------------------------------------------------------

(let ((*registering-builtins* t))
  (define-workbench-drawer :marginalia
    :title "Margin"
    :order 65
    :description "Live mode-aware semantic marginalia: session context, symbol docs, commands & related objects"
    :builder #'build-marginalia-pane
    :refresh #'refresh-marginalia-pane))
