(in-package #:generix.side2-ui)

(export '(chat-tool-card
          chat-tool-card-expanded-p
          toggle-chat-tool-card
          chat-toggle-all-tools
          chat-minimap-rail
          chat-jump-to-turn
          chat-stop-agent))

;;; ===========================================================================
;;; Side2 Moshi-Inspired Chat View (apps/side2/side2-chat-ui.lisp)
;;;
;;; Clean, scannable, low-noise conversation view modeled after Moshi's design:
;;;  - Contextual header with status glyph, display name, model/harness pill,
;;;    live turn counter, TOOLS (N) toggle, ↓ TAIL jump, and STOP (Ctrl+C).
;;;  - Elevated visual message cards (:user amber accent, :assistant cobalt
;;;    accent, :system error crimson alert, checkpoint horizontal divider).
;;;  - Markdown headings, bullets, and sunken fenced code blocks with automatic
;;;    unified diff coloring and one-click COPY.
;;;  - Compact collapsible tool activity cards with inline mini-diffs, output
;;;    snippets, and direct OPEN <file> jumps into Super-Workbench Editor.
;;;  - 16px interactive Prompt Minimap rail with clickable prompt/error ticks
;;;    and viewport thumb.
;;;  - Action-oriented proximity approval card directly above the composer.
;;;  - Strictly 0 B allocation on steady/idle UI frames.
;;; ===========================================================================

;;; ---------------------------------------------------------------------------
;;; 1. Theme-Aware Palette Helpers (0 B, dark well & light well)
;;; ---------------------------------------------------------------------------

(declaim (inline %chat-color))
(defun %chat-color (theme key)
  "Resolve a Moshi Chat surface or accent RGBA32 color for THEME (0 B allocation)."
  (if (theme-well-light-p theme)
      (case key
        (:header-bg      #xEDF1F7FF)
        (:header-border  #xCBD5E1FF)
        (:user-bg        #xF7F1E5FF)
        (:user-border    #xDECBA8FF)
        (:user-accent    #xD97706FF)
        (:asst-bg        #xFAFBFDFF)
        (:asst-border    #xCFD7E2FF)
        (:asst-accent    #x2563EBFF)
        (:sys-bg         #xEFF3F8FF)
        (:sys-border     #xCBD5E1FF)
        (:sys-accent     #x64748BFF)
        (:err-bg         #xFEE2E2FF)
        (:err-border     #xDC2626FF)
        (:err-accent     #xDC2626FF)
        (:err-fg         #x991B1BFF)
        (:tool-bg        #xEEF2F7FF)
        (:tool-hover     #xE2E8F0FF)
        (:tool-drawer-bg #xF5F7FAFF)
        (:tool-border    #xCBD5E1FF)
        (:tool-badge-bg  #xDBEAFEFF)
        (:tool-badge-fg  #x1D4ED8FF)
        (:tool-err-bg    #xFEE2E2FF)
        (:tool-err-fg    #xB91C1CFF)
        (:tool-ok-fg     #x15803DFF)
        (:code-bg        #xF1F4F8FF)
        (:code-hdr-bg    #xE2E8F0FF)
        (:code-border    #xCBD5E1FF)
        (:diff-add-bg    #xDCFCE7FF)
        (:diff-add-fg    #x15803DFF)
        (:diff-del-bg    #xFEE2E2FF)
        (:diff-del-fg    #xB91C1CFF)
        (:diff-hunk-bg   #xE0F2FEFF)
        (:diff-hunk-fg   #x0369A1FF)
        (:cp-rule        #xCBD5E1FF)
        (:cp-pill-bg     #xE2E8F0FF)
        (:cp-fg          #x475569FF)
        (:rail-bg        #xE8EDF4FF)
        (:rail-border    #xCBD5E1FF)
        (:rail-thumb     #x94A3B8FF)
        (:rail-prompt    #xD97706FF)
        (:rail-error     #xDC2626FF)
        (:prompt-bg      #xFEF2F2FF)
        (:prompt-border  #xDC2626FF)
        (:prompt-accent  #xD97706FF)
        (:pill-bg        #xE2E8F0FF)
        (:pill-border    #xCBD5E1FF)
        (otherwise       (theme-well-base theme)))
      (case key
        (:header-bg      #x182028FF)
        (:header-border  #x2D3846FF)
        (:user-bg        #x242C37FF)
        (:user-border    #x3D495AFF)
        (:user-accent    #xF59E0BFF)
        (:asst-bg        #x1D252FFF)
        (:asst-border    #x2E3A4AFF)
        (:asst-accent    #x3B82F6FF)
        (:sys-bg         #x1A222BFF)
        (:sys-border     #x2E3A4AFF)
        (:sys-accent     #x64748BFF)
        (:err-bg         #x34171EFF)
        (:err-border     #xEF4444FF)
        (:err-accent     #xEF4444FF)
        (:err-fg         #xFCA5A5FF)
        (:tool-bg        #x182029FF)
        (:tool-hover     #x222D3AFF)
        (:tool-drawer-bg #x121820FF)
        (:tool-border    #x2C3847FF)
        (:tool-badge-bg  #x1E334EFF)
        (:tool-badge-fg  #x7DD3FCFF)
        (:tool-err-bg    #x451A22FF)
        (:tool-err-fg    #xFCA5A5FF)
        (:tool-ok-fg     #x4ADE80FF)
        (:code-bg        #x11171FFF)
        (:code-hdr-bg    #x1B2430FF)
        (:code-border    #x2C394AFF)
        (:diff-add-bg    #x123022FF)
        (:diff-add-fg    #x4ADE80FF)
        (:diff-del-bg    #x35171EFF)
        (:diff-del-fg    #xF87171FF)
        (:diff-hunk-bg   #x13273BFF)
        (:diff-hunk-fg   #x38BDF8FF)
        (:cp-rule        #x2F3B4BFF)
        (:cp-pill-bg     #x202935FF)
        (:cp-fg          #x94A3B8FF)
        (:rail-bg        #x131920FF)
        (:rail-border    #x273241FF)
        (:rail-thumb     #x384A60FF)
        (:rail-prompt    #xF59E0BFF)
        (:rail-error     #xEF4444FF)
        (:prompt-bg      #x2E1A20FF)
        (:prompt-border  #xEF4444FF)
        (:prompt-accent  #xF59E0BFF)
        (:pill-bg        #x232E3CFF)
        (:pill-border    #x344356FF)
        (otherwise       (theme-well-base theme)))))

(defun %chat-copy-to-clipboard (text)
  "Copy TEXT to the active desktop compositor clipboard (best-effort)."
  (when (and (stringp text) (plusp (length text)))
    (let* ((session (and (boundp 'generix.session:*active-session*)
                         (symbol-value 'generix.session:*active-session*)))
           (eng (and session (fboundp 'generix.session:session-engine)
                     (ignore-errors (funcall 'generix.session:session-engine session)))))
      (when (and eng (generix.tier1:engine-backend eng))
        (ignore-errors
          (generix.hal:backend-clipboard-set (generix.tier1:engine-backend eng) text))
        t))))

(defun %chat-open-file (path line col)
  (when *side2-open-file-fn*
    (funcall *side2-open-file-fn* path line col)))

;;; ---------------------------------------------------------------------------
;;; 2. Contextual Moshi Chat Header
;;; ---------------------------------------------------------------------------

(defclass chat-session-pill (ui-node)
  ((terminal :initform nil :accessor pill-terminal)
   (title    :initform "Chat" :accessor pill-title)
   (meta     :initform "" :accessor pill-meta)
   (turns    :initform "" :accessor pill-turns)
   (title-w  :initform 32 :accessor pill-title-w)
   (meta-w   :initform 0 :accessor pill-meta-w)
   (turns-w  :initform 0 :accessor pill-turns-w)
   (cached-h :initform 24 :accessor pill-cached-h))
  (:default-initargs :weight 1 :min-w 80 :min-h 24)
  (:documentation "0-B live session header showing colored status glyph, display name, model pill, and turn count."))

(defmethod ui-measure ((n chat-session-pill) w h)
  (declare (ignore w h))
  (let ((ch (max 24 (ui-control-height))))
    (setf (pill-cached-h n) ch)
    (values (max 80 (ui-min-w n)) ch)))

(defmethod ui-render ((n chat-session-pill) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (term (pill-terminal n))
         (dot (when term (side2-node-status-dot term)))
         (glyph (when dot (side2-status-glyph dot)))
         (title (pill-title n))
         (meta (pill-meta n))
         (turns (pill-turns n))
         (cx (+ x 6))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2)))))
    (with-widget-clip (c x y w h)
      (when glyph
        (canvas-draw-text c glyph cx ty (%dot-color dot theme nil) :font :mono-small)
        (incf cx 16))
      (when (plusp (length title))
        (canvas-draw-text c title cx ty (theme-well-fg theme) :font :ui-bold)
        (incf cx (+ (pill-title-w n) 8)))
      (when (and (plusp (length meta)) (< cx (+ x w -24)))
        (let* ((pw (+ (pill-meta-w n) 12))
               (ph (max 16 (- h 6)))
               (py (+ y (floor (- h ph) 2))))
          (canvas-fill-rect c cx py pw ph (%chat-color theme :pill-bg))
          (canvas-stroke-rect c cx py pw ph 1 (%chat-color theme :pill-border))
          (canvas-draw-text c meta (+ cx 6) small-ty (theme-muted-fg theme) :font :ui-small)
          (incf cx (+ pw 6))))
      (when (and (plusp (length turns)) (< cx (+ x w -16)))
        (let* ((pw (+ (pill-turns-w n) 10))
               (ph (max 16 (- h 6)))
               (py (+ y (floor (- h ph) 2))))
          (canvas-fill-rect c cx py pw ph (%chat-color theme :pill-bg))
          (canvas-draw-text c turns (+ cx 5) small-ty (theme-warn-fg theme) :font :ui-small))))))

(defclass chat-header-bar (ui-vstack) ()
  (:default-initargs :padding 4 :gap 2)
  (:documentation "Contextual Moshi header bar at the top of :CHAT-PANE."))

(defmethod ui-render :around ((node chat-header-bar) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((node chat-header-bar) c theme root)
  (let ((x (ui-draw-x node root))
        (y (ui-draw-y node root))
        (w (ui-w node))
        (h (ui-h node)))
    (canvas-fill-rect c x y w h (%chat-color theme :header-bg))
    (canvas-fill-rect c x (+ y h -1) w 1 (%chat-color theme :header-border))))

;;; ---------------------------------------------------------------------------
;;; 3. Fenced Code Block & Inline Mini-Diff Widgets (0 B render)
;;; ---------------------------------------------------------------------------

(defun %classify-code-line (line diff-mode-p)
  "Classify one code line for diff syntax coloring."
  (let ((len (length line)))
    (cond
      ((and (>= len 2) (eql 0 (search "@@" line))) :hunk)
      ((and diff-mode-p (>= len 1) (char= #\+ (char line 0))
            (not (and (>= len 3) (eql 0 (search "+++" line)))))
       :add)
      ((and diff-mode-p (>= len 1) (char= #\- (char line 0))
            (not (and (>= len 3) (eql 0 (search "---" line)))))
       :del)
      (t :normal))))

(defclass chat-code-body (ui-node)
  ((lines     :initarg :lines :initform #() :reader code-body-lines)
   (line-h    :initform 16 :accessor code-body-line-h)
   (cached-gen :initform nil :accessor code-body-cached-gen))
  (:default-initargs :min-w 80 :min-h 20)
  (:documentation "Monospace code/diff/output body with automatic diff row highlighting (0 B render)."))

(defun %ensure-code-body-metrics (node)
  (let ((gen (theme-generation)))
    (unless (eql gen (code-body-cached-gen node))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (setf (code-body-line-h node) (max 14 (+ ch 2))
              (code-body-cached-gen node) gen)))))

(defmethod ui-measure ((n chat-code-body) w h)
  (declare (ignore w h))
  (%ensure-code-body-metrics n)
  (let* ((count (max 1 (length (code-body-lines n))))
         (lh (code-body-line-h n)))
    (values (max 80 (ui-min-w n)) (+ 8 (* count lh)))))

(defmethod ui-render ((n chat-code-body) c theme root)
  (%ensure-code-body-metrics n)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (lh (code-body-line-h n))
         (lines (code-body-lines n))
         (count (length lines))
         (well-fg (theme-well-fg theme))
         (muted-fg (theme-muted-fg theme)))
    (canvas-fill-rect c x y w h (%chat-color theme :code-bg))
    (with-widget-clip (c x y w h)
      (dotimes (i count)
        (let* ((ly (+ y 4 (* i lh)))
               (pair (svref lines i))
               (kind (car pair))
               (txt (cdr pair)))
          (when (>= ly (+ y h)) (return))
          (case kind
            (:add
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-add-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-add-fg) :font :mono-small))
            (:del
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-del-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-del-fg) :font :mono-small))
            (:hunk
             (canvas-fill-rect c x ly w lh (%chat-color theme :diff-hunk-bg))
             (canvas-draw-text c txt (+ x 6) (+ ly 1) (%chat-color theme :diff-hunk-fg) :font :mono-small))
            (:ctx
             (canvas-draw-text c txt (+ x 6) (+ ly 1) muted-fg :font :mono-small))
            (otherwise
             (canvas-draw-text c txt (+ x 6) (+ ly 1) well-fg :font :mono-small))))))))

(defclass chat-code-block (ui-vstack)
  ((lang     :initarg :lang :initform "CODE" :reader code-block-lang)
   (raw-code :initarg :raw-code :initform "" :reader code-block-raw))
  (:default-initargs :padding 1 :gap 0)
  (:documentation "Sunken dark terminal code well with language header pill, diff coloring, and COPY button."))

(defmethod ui-render :around ((n chat-code-block) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-code-block) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :code-hdr-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :code-border))))

(defun %build-chat-code-block (lang-raw raw-lines)
  "Construct a CHAT-CODE-BLOCK widget from LANG-RAW and RAW-LINES list."
  (let* ((trimmed-lang (%trim-ws (or lang-raw "")))
         (lang (if (plusp (length trimmed-lang))
                   (string-upcase (display-text trimmed-lang 16))
                   "CODE"))
         (diff-lang-p (or (string-equal lang "DIFF") (string-equal lang "PATCH")))
         (looks-diff-p (or diff-lang-p
                           (and (some (lambda (l) (and (> (length l) 1) (char= #\+ (char l 0)))) raw-lines)
                                (some (lambda (l) (and (> (length l) 1) (char= #\- (char l 0)))) raw-lines))))
         (total (length raw-lines))
         (limit 24)
         (shown-count (min total limit))
         (extra (max 0 (- total limit)))
         (vec (make-array (+ shown-count (if (plusp extra) 1 0))))
         (raw-str (format nil "~{~A~^~%~}" raw-lines)))
    (loop for ln in raw-lines
          for i from 0 below shown-count
          for clean = (display-text (string-right-trim '(#\Return) ln) 140)
          do (setf (svref vec i) (cons (%classify-code-line clean looks-diff-p) clean)))
    (when (plusp extra)
      (setf (svref vec shown-count)
            (cons :ctx (format nil "... (+~D more line~:P)" extra))))
    (let* ((copy-btn nil)
           (lbl (make-instance 'ui-label :text lang :font :ui-small :color-role :kw :weight 1 :shrink-p t)))
      (setf copy-btn
            (make-instance 'ui-button :label "COPY" :font :ui-small
                           :action (lambda (node)
                                     (declare (ignore node))
                                     (%chat-copy-to-clipboard raw-str)
                                     (set-text copy-btn "COPIED"))))
      (make-instance 'chat-code-block
                     :lang lang :raw-code raw-str
                     :children
                     (list (make-instance 'ui-hstack :padding 2 :gap 4
                                          :children (list lbl copy-btn))
                           (make-instance 'chat-code-body :lines vec))))))

(defun %build-mini-diff-widget (diff-pairs)
  "Build a sunken inline mini-diff CHAT-CODE-BODY from (KIND . TEXT) pairs."
  (when diff-pairs
    (let* ((limit 16)
           (n (min limit (length diff-pairs)))
           (vec (make-array n)))
      (loop for pair in diff-pairs
            for i from 0 below n
            for kind = (car pair)
            for txt = (cdr pair)
            for prefix = (case kind (:del "- ") (:add "+ ") (otherwise "  "))
            do (setf (svref vec i)
                     (cons kind (display-text (concatenate 'string prefix txt) 128))))
      (make-instance 'chat-code-body :lines vec))))

;;; ---------------------------------------------------------------------------
;;; 4. Collapsible Tool Activity Cards (chat-tool-card)
;;; ---------------------------------------------------------------------------

(defun %tool-badge-label (name)
  "Map a raw Antigravity/Claude/Codex tool name to a compact uppercase Moshi badge."
  (let ((low (string-downcase (if (stringp name) name "tool"))))
    (cond
      ((or (search "read" low) (search "view_file" low) (string= low "view")) "READ")
      ((or (search "edit" low) (search "replace" low)) "EDIT")
      ((search "write" low) "WRITE")
      ((or (search "run_command" low) (string= low "bash") (search "shell" low) (search "exec" low)) "RUN")
      ((or (search "grep" low) (search "search" low)) "GREP")
      ((or (search "list" low) (search "find" low) (search "glob" low)) "FIND")
      ((search "web" low) "WEB")
      (t (display-text (string-upcase low) 10)))))

(defun %diff-stat-text (diff-pairs)
  "Return a compact '+A/-D' stat string for DIFF-PAIRS, or empty string."
  (if (null diff-pairs)
      ""
      (let ((adds 0) (dels 0))
        (dolist (p diff-pairs)
          (case (car p)
            (:add (incf adds))
            (:del (incf dels))))
        (if (or (plusp adds) (plusp dels))
            (format nil "+~D/-~D" adds dels)
            ""))))

(defclass chat-tool-header (ui-node)
  ((owner-card  :initarg :owner-card  :reader tool-header-card)
   (badge-text  :initarg :badge-text  :initform "TOOL" :reader tool-header-badge)
   (summary     :initarg :summary     :initform "" :reader tool-header-summary)
   (diff-stat   :initarg :diff-stat   :initform "" :reader tool-header-diff-stat)
   (badge-w     :initform 32          :accessor tool-header-badge-w)
   (dstat-w     :initform 0           :accessor tool-header-dstat-w)
   (cached-gen  :initform nil         :accessor tool-header-cached-gen)
   (status-kind :initarg :status-kind :initform :neutral :accessor tool-header-status-kind)
   (pressed     :initform nil         :accessor tool-header-pressed-p))
  (:default-initargs :focusable-p t :min-w 100 :min-h 26)
  (:documentation "Compact clickable header bar of a CHAT-TOOL-CARD (0 B render)."))

(defun %ensure-tool-header-widths (n)
  (let ((gen (theme-generation)))
    (unless (eql gen (tool-header-cached-gen n))
      (setf (tool-header-badge-w n) (measure-text (tool-header-badge n) :font :ui-small)
            (tool-header-dstat-w n) (if (plusp (length (tool-header-diff-stat n)))
                                        (measure-text (tool-header-diff-stat n) :font :ui-small)
                                        0)
            (tool-header-cached-gen n) gen))))

(defmethod ui-pointer-action ((n chat-tool-header) (button (eql 272)))
  (values :activate "Expand or collapse tool details"))

(defmethod ui-measure ((n chat-tool-header) w h)
  (declare (ignore w h))
  (values (max 100 (ui-min-w n)) (max 26 (ui-control-height))))

(defun %activate-tool-header (n)
  (play-sound :click)
  (toggle-chat-tool-card (tool-header-card n)))

(defmethod ui-handle-pointer ((n chat-tool-header) phase x y button mods)
  (declare (ignore mods))
  (let ((inside (eq n (and (ui-root-of n) (ui-hit-test (ui-root-of n) x y)))))
    (case phase
      (:press
       (when (= button 272)
         (setf (tool-header-pressed-p n) t)
         (ui-invalidate n)
         (values t n)))
      (:motion
       (when (eq n generix.ui::*captured-target*)
         (unless (eq inside (tool-header-pressed-p n))
           (setf (tool-header-pressed-p n) inside)
           (ui-invalidate n))
         t))
      ((:release :cancel)
       (when (or (tool-header-pressed-p n) (eq n generix.ui::*captured-target*))
         (setf (tool-header-pressed-p n) nil)
         (ui-invalidate n)
         (when (and inside (eq phase :release) (= button 272))
           (%activate-tool-header n))
         t)))))

(defmethod ui-handle-key ((n chat-tool-header) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop mods) (member ks '(#x20 #xff0d)))
    (%activate-tool-header n)
    t))

(defmethod ui-render ((n chat-tool-header) c theme root)
  (%ensure-tool-header-widths n)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (card (tool-header-card n))
         (expanded (chat-tool-card-expanded-p card))
         (hovered (or (eq n (ui-hovered-node root)) (tool-header-pressed-p n)))
         (status (tool-header-status-kind n))
         (bg (%chat-color theme (if hovered :tool-hover :tool-bg)))
         (caret (if expanded "▾" "▸"))
         (sglyph (case status (:error "✗") (:ok "✓") (otherwise "•")))
         (scolor (case status
                   (:error (%chat-color theme :err-accent))
                   (:ok    (%chat-color theme :tool-ok-fg))
                   (otherwise (theme-muted-fg theme))))
         (badge (tool-header-badge n))
         (summary (tool-header-summary n))
         (dstat (tool-header-diff-stat n))
         (ty (+ y (max 2 (floor (- h (+ 2 generix.canvas:*ui-font-size*)) 2))))
         (small-ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2))))
         (cx (+ x 6))
         (right-limit (+ x w -6)))
    (canvas-fill-rect c x y w h bg)
    (with-widget-clip (c x y w h)
      (canvas-draw-text c caret cx ty (theme-muted-fg theme) :font :mono-small)
      (incf cx 13)
      (canvas-draw-text c sglyph cx ty scolor :font :mono-small)
      (incf cx 14)
      ;; Compact bold tool badge pill
      (let* ((bw (+ (tool-header-badge-w n) 10))
             (bh (max 16 (- h 8)))
             (by (+ y (floor (- h bh) 2)))
             (bbg (%chat-color theme (if (eq status :error) :tool-err-bg :tool-badge-bg)))
             (bfg (%chat-color theme (if (eq status :error) :tool-err-fg :tool-badge-fg))))
        (canvas-fill-rect c cx by bw bh bbg)
        (canvas-draw-text c badge (+ cx 5) small-ty bfg :font :ui-small)
        (incf cx (+ bw 8)))
      ;; Right-aligned diff stat pill (+N/-M) if present
      (when (plusp (length dstat))
        (let* ((sw (tool-header-dstat-w n))
               (sx (- right-limit sw 2)))
          (when (> sx (+ cx 24))
            (canvas-draw-text c dstat sx small-ty (%chat-color theme :tool-ok-fg) :font :ui-small)
            (setf right-limit (- sx 8)))))
      ;; Concise target/command summary
      (when (and (plusp (length summary)) (> right-limit cx))
        (with-widget-clip (c cx y (max 0 (- right-limit cx)) h)
          (canvas-draw-text c summary cx ty (theme-well-fg theme) :font :ui))))))

(defclass chat-tool-card (ui-vstack)
  ((message    :initarg :message    :reader tool-card-message)
   (expanded-p :initarg :expanded-p :initform nil :accessor chat-tool-card-expanded-p)
   (error-p    :initarg :error-p    :initform nil :accessor tool-card-error-p)
   (header     :initform nil        :accessor tool-card-header)
   (drawer     :initform nil        :accessor tool-card-drawer))
  (:default-initargs :padding 1 :gap 0)
  (:documentation "Collapsible Moshi tool activity card with mini-diff, args, output, and file jump."))

(defmethod ui-render :around ((n chat-tool-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-tool-card) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :tool-drawer-bg))
    (canvas-stroke-rect c x y w h 1
                        (%chat-color theme (if (tool-card-error-p n) :err-border :tool-border)))
    (when (tool-card-error-p n)
      (canvas-fill-rect c x y 3 h (%chat-color theme :err-accent)))))

(defun toggle-chat-tool-card (card &optional (force-state :toggle))
  "Expand or collapse CHAT-TOOL-CARD CARD. Returns the new expanded state."
  (when (typep card 'chat-tool-card)
    (let* ((next (if (eq force-state :toggle)
                     (not (chat-tool-card-expanded-p card))
                     (not (null force-state))))
           (drawer (tool-card-drawer card)))
      (setf (chat-tool-card-expanded-p card) next)
      (when drawer
        (setf (ui-visible-p drawer) next))
      (ui-invalidate card :layout t)
      (let ((root (ui-root-of card)))
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t)))
      next)))

(defun %build-tool-drawer-children (msg)
  "Build the detail drawer children for a CHAT-TOOL-CARD from MSG."
  (let ((kids nil)
        (args (chat-message-tool-args msg))
        (diff (chat-message-tool-diff msg))
        (out (chat-message-tool-output msg))
        (refs (chat-message-file-refs msg))
        (err-p (chat-message-tool-error-p msg)))
    (when (and (stringp args) (plusp (length args)))
      (push (make-instance 'ui-wrapped-label :text args :font :mono-small :color-role :muted)
            kids))
    (when diff
      (let ((diff-w (%build-mini-diff-widget diff)))
        (when diff-w (push diff-w kids))))
    (when (and (stringp out) (plusp (length out)))
      (let* ((lines (%split-lines-capped out 12 132))
             (vec (make-array (length lines))))
        (loop for ln in lines
              for i from 0
              do (setf (svref vec i) (cons (if err-p :del :normal) ln)))
        (push (make-instance 'chat-code-body :lines vec) kids)))
    (when refs
      (let ((first-ref (first refs)))
        (destructuring-bind (lbl path line col) first-ref
          (let ((p path) (ln line) (cl col)
                (btn-lbl (format nil "OPEN ~A" (display-text lbl 42))))
            (push (make-instance 'ui-hstack :padding 0 :gap 4
                                 :children (list (ui-btn btn-lbl
                                                         (lambda () (%chat-open-file p ln cl)))))
                  kids)))))
    (when (null kids)
      (push (make-instance 'ui-label :text "No additional tool details recorded."
                           :font :ui-small :color-role :muted)
            kids))
    (nreverse kids)))

(defun %build-chat-tool-card (msg)
  "Construct a collapsed-by-default CHAT-TOOL-CARD for tool CHAT-MESSAGE MSG."
  (let* ((name (or (chat-message-tool-name msg) "tool"))
         (detail (or (chat-message-tool-detail msg) ""))
         (err-p (not (null (chat-message-tool-error-p msg))))
         (has-result (or (and (stringp (chat-message-tool-output msg))
                              (plusp (length (chat-message-tool-output msg))))
                         (not (null (chat-message-tool-diff msg)))))
         (status (cond (err-p :error)
                       (has-result :ok)
                       (t :neutral)))
         (card (make-instance 'chat-tool-card :message msg :expanded-p nil :error-p err-p))
         (hdr (make-instance 'chat-tool-header
                             :owner-card card
                             :badge-text (%tool-badge-label name)
                             :summary (display-text (if (plusp (length detail)) detail name) 78)
                             :diff-stat (%diff-stat-text (chat-message-tool-diff msg))
                             :status-kind status))
         (drawer (make-instance 'ui-vstack :padding 6 :gap 4 :visible-p nil
                                :children (%build-tool-drawer-children msg))))
    (setf (tool-card-header card) hdr
          (tool-card-drawer card) drawer)
    (ui-rebuild-children card (list hdr drawer))
    card))

(defun refresh-moshi-tool-card-for-message (app msg)
  "Update an existing CHAT-TOOL-CARD in APP when a live tool output/error arrives in a later chunk."
  (let ((box (widget app :chat-messages)))
    (when box
      (let ((card (find-if (lambda (child)
                             (and (typep child 'chat-tool-card)
                                  (eq msg (tool-card-message child))))
                           (ui-children box))))
        (when card
          (let* ((err-p (not (null (chat-message-tool-error-p msg))))
                 (has-res (or (and (stringp (chat-message-tool-output msg))
                                   (plusp (length (chat-message-tool-output msg))))
                              (not (null (chat-message-tool-diff msg)))))
                 (hdr (tool-card-header card))
                 (drawer (tool-card-drawer card)))
            (setf (tool-card-error-p card) err-p)
            (when hdr
              (setf (tool-header-status-kind hdr)
                    (cond (err-p :error) (has-res :ok) (t :neutral))))
            (when drawer
              (ui-rebuild-children drawer (%build-tool-drawer-children msg)))
            (ui-invalidate card :layout t)
            (when (widget app :chat-minimap)
              (ui-invalidate (widget app :chat-minimap)))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Visual Message Cards & Checkpoint Divider (0 B render)
;;; ---------------------------------------------------------------------------

(defclass chat-message-card (ui-vstack)
  ((role       :initarg :role       :initform :assistant :reader card-role)
   (error-p    :initarg :error-p    :initform nil        :reader card-error-p)
   (turn-index :initarg :turn-index :initform nil        :reader card-turn-index)
   (model      :initarg :model      :initform nil        :reader card-model))
  (:default-initargs :padding 8 :gap 4)
  (:documentation "Elevated Moshi message card with 3px role accent bar (0 B render)."))

(defmethod ui-render :around ((n chat-message-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-message-card) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (role (card-role n))
         (err (card-error-p n))
         (bg (cond (err (%chat-color theme :err-bg))
                   ((eq role :user) (%chat-color theme :user-bg))
                   ((eq role :assistant) (%chat-color theme :asst-bg))
                   (t (%chat-color theme :sys-bg))))
         (border (cond (err (%chat-color theme :err-border))
                       ((eq role :user) (%chat-color theme :user-border))
                       ((eq role :assistant) (%chat-color theme :asst-border))
                       (t (%chat-color theme :sys-border))))
         (accent (cond (err (%chat-color theme :err-accent))
                       ((eq role :user) (%chat-color theme :user-accent))
                       ((eq role :assistant) (%chat-color theme :asst-accent))
                       (t (%chat-color theme :sys-accent)))))
    (canvas-fill-rect c x y w h bg)
    (canvas-stroke-rect c x y w h 1 border)
    (canvas-fill-rect c x y 3 h accent)))

(defclass chat-checkpoint-divider (ui-node)
  ((caption    :initarg :caption :initform "Context compacted" :reader checkpoint-caption)
   (cap-w      :initform 96      :accessor checkpoint-cap-w)
   (cached-gen :initform nil     :accessor checkpoint-cached-gen))
  (:default-initargs :min-w 80 :min-h 22)
  (:documentation "Sleek horizontal rule with centered muted pill for context compaction checkpoints (0 B render)."))

(defmethod ui-measure ((n chat-checkpoint-divider) w h)
  (declare (ignore w h))
  (values (max 80 (ui-min-w n)) 22))

(defmethod ui-render ((n chat-checkpoint-divider) c theme root)
  (let ((gen (theme-generation)))
    (unless (eql gen (checkpoint-cached-gen n))
      (setf (checkpoint-cap-w n) (measure-text (checkpoint-caption n) :font :ui-small)
            (checkpoint-cached-gen n) gen)))
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (mid-y (+ y (floor h 2)))
         (cap (checkpoint-caption n))
         (pw (+ (checkpoint-cap-w n) 16))
         (px (+ x (max 4 (floor (- w pw) 2))))
         (py (+ y 2))
         (ph (max 16 (- h 4)))
         (ty (+ y (max 2 (floor (- h generix.canvas:*ui-font-size*) 2)))))
    (canvas-fill-rect c (+ x 6) mid-y (max 0 (- w 12)) 1 (%chat-color theme :cp-rule))
    (canvas-fill-rect c px py pw ph (%chat-color theme :cp-pill-bg))
    (canvas-stroke-rect c px py pw ph 1 (%chat-color theme :cp-rule))
    (canvas-draw-text c cap (+ px 8) ty (%chat-color theme :cp-fg) :font :ui-small)))

;;; Rich Markdown parser -> retained widget list

(defun %strip-inline-md (text)
  "Lightly clean **bold** and inline `code` markers for clean readable UI prose."
  (let ((len (length text)))
    (if (and (not (find #\* text)) (not (find #\` text)))
        text
        (with-output-to-string (out)
          (let ((i 0))
            (loop while (< i len) do
              (cond
                ((and (< (1+ i) len) (char= #\* (char text i)) (char= #\* (char text (1+ i))))
                 (incf i 2))
                ((char= #\` (char text i))
                 (incf i 1))
                (t
                 (write-char (char text i) out)
                 (incf i)))))))))

(defun %heading-text (trimmed)
  "If TRIMMED starts with 1..3 '#' followed by space, return the heading text, else NIL."
  (let ((len (length trimmed)))
    (when (and (> len 2) (char= #\# (char trimmed 0)))
      (let ((hashes (loop for i from 0 below (min 4 len)
                          while (char= #\# (char trimmed i))
                          count 1)))
        (when (and (<= 1 hashes 3) (< hashes len) (char= #\Space (char trimmed hashes)))
          (%trim-ws (subseq trimmed (1+ hashes))))))))

(defun %bullet-text (trimmed)
  "If TRIMMED is a bullet item (- , * , • ), return clean indented bullet line, else NIL."
  (let ((len (length trimmed)))
    (cond
      ((and (>= len 2)
            (member (char trimmed 0) '(#\- #\*))
            (char= #\Space (char trimmed 1)))
       (concatenate 'string "  • " (%strip-inline-md (%trim-ws (subseq trimmed 2)))))
      ((and (>= len 2) (eql 0 (search "• " trimmed)))
       (concatenate 'string "  • " (%strip-inline-md (%trim-ws (subseq trimmed 2)))))
      (t nil))))

(defun %build-moshi-markdown-widgets (text &key error-p)
  "Turn Markdown TEXT into headings, bullets, readable :UI prose labels, and sunken CHAT-CODE-BLOCKs."
  (let ((widgets nil)
        (in-code nil)
        (code-lang "")
        (code-lines nil)
        (para-lines nil)
        (lines (uiop:split-string (or text "") :separator '(#\Newline))))
    (flet ((flush-para ()
             (when para-lines
               (let ((joined (format nil "~{~A~^ ~}" (nreverse para-lines))))
                 (when (plusp (length joined))
                   (push (make-instance 'ui-wrapped-label
                                        :text (display-text (%strip-inline-md joined) 800)
                                        :font :ui
                                        :color-role (if error-p :err nil))
                         widgets)))
               (setf para-lines nil)))
           (flush-code ()
             (when code-lines
               (push (%build-chat-code-block code-lang (nreverse code-lines)) widgets)
               (setf code-lines nil code-lang ""))))
      (dolist (raw lines)
        (let ((trimmed (%trim-ws raw)))
          (cond
            ((eql 0 (search "```" trimmed))
             (cond
               (in-code
                (flush-code)
                (setf in-code nil))
               (t
                (flush-para)
                (setf in-code t
                      code-lang (%trim-ws (subseq trimmed 3))
                      code-lines nil))))
            (in-code
             (push (string-right-trim '(#\Return) raw) code-lines))
            ((zerop (length trimmed))
             (flush-para))
            (t
             (let ((hd (%heading-text trimmed))
                   (bl (%bullet-text trimmed)))
               (cond
                 (hd
                  (flush-para)
                  (push (make-instance 'ui-wrapped-label
                                       :text (display-text (%strip-inline-md hd) 200)
                                       :font :ui-bold
                                       :color-role :kw)
                        widgets))
                 (bl
                  (flush-para)
                  (push (make-instance 'ui-wrapped-label
                                       :text (display-text bl 400)
                                       :font :ui)
                        widgets))
                 (t
                  (push trimmed para-lines))))))))
      (if in-code (flush-code) (flush-para)))
    (nreverse widgets)))

(defun %system-error-p (text)
  (and (stringp text)
       (or (and (>= (length text) 6) (string-equal "Error:" text :end2 6))
           (search "permission denied" (string-downcase text)))))

(defun %checkpoint-text-p (text)
  (and (stringp text)
       (>= (length text) 17)
       (string-equal "Context compacted" text :end2 17)))

(defun build-moshi-chat-message-widget (msg)
  "Build one Moshi-styled retained widget for CHAT-MESSAGE MSG."
  (let* ((role (chat-message-role msg))
         (text (or (chat-message-text msg) ""))
         (refs (chat-message-file-refs msg))
         (model (chat-message-model msg))
         (turn (chat-message-turn-index msg)))
    (cond
      ((eq role :tool)
       (%build-chat-tool-card msg))
      ((and (eq role :system) (%checkpoint-text-p text))
       (make-instance 'chat-checkpoint-divider :caption text))
      (t
       (let* ((err-p (and (eq role :system) (%system-error-p text)))
              (hdr-text (cond
                          ((eq role :user)
                           (if (integerp turn)
                               (format nil "YOU · Turn ~D" turn)
                               "YOU"))
                          ((eq role :assistant) "ASSISTANT")
                          (err-p "! ERROR")
                          (t "SYSTEM")))
              (hdr-role (cond
                          ((eq role :user) :warn)
                          ((eq role :assistant) :kw)
                          (err-p :err)
                          (t :muted)))
              (hdr-children
                (append (list (make-instance 'ui-label :text hdr-text
                                             :font :ui-bold :color-role hdr-role))
                        (when (and (eq role :assistant) (stringp model) (plusp (length model)))
                          (list (make-instance 'ui-label :text (display-text model 36)
                                               :font :ui-small :color-role :muted)))))
              (hdr-row (make-instance 'ui-hstack :padding 0 :gap 6 :children hdr-children))
              (body-widgets (%build-moshi-markdown-widgets text :error-p err-p))
              (ref-strip
                (when refs
                  (make-instance
                   'ui-hstack :padding 0 :gap 4
                   :children
                   (loop for (lbl path line col) in (subseq refs 0 (min 4 (length refs)))
                         collect
                         (let ((p path) (ln line) (cl col))
                           (ui-btn lbl (lambda () (%chat-open-file p ln cl)))))))))
         (make-instance 'chat-message-card
                        :role role :error-p err-p :turn-index turn :model model
                        :children (append (list hdr-row)
                                          body-widgets
                                          (when ref-strip (list ref-strip)))))))))

;;; ---------------------------------------------------------------------------
;;; 6. Moshi Prompt Minimap Rail (16px wide, clickable & draggable, 0 B render)
;;; ---------------------------------------------------------------------------

(defclass chat-minimap-rail (ui-node)
  ((scroll-view  :initarg :scroll-view  :initform nil :accessor minimap-scroll-view)
   (messages-box :initarg :messages-box :initform nil :accessor minimap-messages-box))
  (:default-initargs :min-w 16 :min-h 48)
  (:documentation "16px Moshi Prompt Minimap rail with clickable prompt/error ticks and viewport thumb (0 B render)."))

(defmethod ui-pointer-action ((n chat-minimap-rail) (button (eql 272)))
  (values :scroll "Jump to prompt turn"))

(defmethod ui-measure ((n chat-minimap-rail) w h)
  (declare (ignore w h))
  (values 16 (max 48 (ui-min-h n))))

(defmethod ui-render ((n chat-minimap-rail) c theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (scroll (minimap-scroll-view n))
         (box (minimap-messages-box n)))
    (canvas-fill-rect c x y w h (%chat-color theme :rail-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :rail-border))
    (when (and scroll box (> h 8))
      (let* ((content-h (max 1 (generix.ui::scroll-content-h scroll)))
             (vh (max 1 (generix.ui::viewport-height scroll)))
             (sy (ui-scroll-y scroll))
             (inner-h (max 1 (- h 6)))
             (thumb-h (min inner-h (max 10 (floor (* inner-h vh) content-h))))
             (max-sy (max 1 (- content-h vh)))
             (thumb-y (+ y 3 (if (<= content-h vh)
                                 0
                                 (floor (* (max 0 (- inner-h thumb-h)) sy) max-sy))))
             (box-y (ui-y box))
             (prompt-col (%chat-color theme :rail-prompt))
             (err-col (%chat-color theme :rail-error)))
        ;; Subtle viewport thumb
        (canvas-fill-rect c (+ x 2) thumb-y (max 2 (- w 4)) thumb-h (%chat-color theme :rail-thumb))
        ;; Prompt and error tick marks (0 B loop over retained children)
        (dolist (child (ui-children box))
          (when (ui-visible-p child)
            (let ((tick-col
                    (cond
                      ((and (typep child 'chat-message-card) (eq (card-role child) :user))
                       prompt-col)
                      ((or (and (typep child 'chat-message-card) (card-error-p child))
                           (and (typep child 'chat-tool-card) (tool-card-error-p child)))
                       err-col)
                      (t nil))))
              (when tick-col
                (let* ((rel-y (max 0 (- (ui-y child) box-y)))
                       (ty (+ y 3 (min (max 0 (- inner-h 3))
                                       (floor (* inner-h rel-y) content-h)))))
                  (canvas-fill-rect c (+ x 3) ty (max 4 (- w 6)) 3 tick-col))))))))))

(defun %minimap-jump-at (rail y snap-prompt-p)
  (let ((scroll (minimap-scroll-view rail))
        (box (minimap-messages-box rail)))
    (when (and scroll box (plusp (ui-h rail)))
      (let* ((rh (max 1 (ui-h rail)))
             (inner-h (max 1 (- rh 6)))
             (ly (max 0 (min inner-h (- y (ui-y rail) 3))))
             (content-h (max 1 (generix.ui::scroll-content-h scroll)))
             (box-y (ui-y box))
             (best-y nil)
             (best-dist 7))
        (when snap-prompt-p
          (dolist (child (ui-children box))
            (when (and (ui-visible-p child)
                       (typep child 'chat-message-card)
                       (eq (card-role child) :user))
              (let* ((rel-y (max 0 (- (ui-y child) box-y)))
                     (tick-ly (floor (* inner-h rel-y) content-h))
                     (dist (abs (- ly tick-ly))))
                (when (< dist best-dist)
                  (setf best-dist dist
                        best-y rel-y))))))
        (let ((target (or best-y
                          (max 0 (- (floor (* ly content-h) inner-h)
                                    (floor (generix.ui::viewport-height scroll) 4))))))
          (ui-scroll-to scroll :y target)
          (ui-invalidate scroll)
          (ui-invalidate rail)
          target)))))

(defmethod ui-handle-pointer ((n chat-minimap-rail) phase x y button mods)
  (declare (ignore x mods))
  (case phase
    (:press
     (when (= button 272)
       (play-sound :click)
       (%minimap-jump-at n y t)
       (values t n)))
    (:motion
     (when (eq n generix.ui::*captured-target*)
       (%minimap-jump-at n y nil)
       t))
    ((:release :cancel)
     (when (eq n generix.ui::*captured-target*) t))))

;;; ---------------------------------------------------------------------------
;;; 7. Action-Oriented Proximity Approval Card (:chat-prompt-bar)
;;; ---------------------------------------------------------------------------

(defclass chat-approval-card (ui-vstack) ()
  (:default-initargs :padding 6 :gap 4 :visible-p nil)
  (:documentation "Crimson/amber accented approval card positioned right above the Chat composer (0 B render)."))

(defmethod ui-render :around ((n chat-approval-card) c theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((n chat-approval-card) c theme root)
  (let ((x (ui-draw-x n root))
        (y (ui-draw-y n root))
        (w (ui-w n))
        (h (ui-h n)))
    (canvas-fill-rect c x y w h (%chat-color theme :prompt-bg))
    (canvas-stroke-rect c x y w h 1 (%chat-color theme :prompt-border))
    (canvas-fill-rect c x y 3 h (%chat-color theme :prompt-accent))))

;;; ---------------------------------------------------------------------------
;;; 8. Exported Chat Controls & Lifecycle Hooks
;;; ---------------------------------------------------------------------------

(defun chat-toggle-all-tools (target &optional (force-state :toggle))
  "Expand or collapse all CHAT-TOOL-CARD widgets in TARGET's Chat view.
When FORCE-STATE is :TOGGLE, expands all if any tool card is collapsed, else collapses all.
Returns the new expanded state (T or NIL)."
  (let* ((app (%resolve-mc-app target))
         (box (and app (widget app :chat-messages))))
    (when box
      (let* ((cards (loop for child in (ui-children box)
                          when (typep child 'chat-tool-card) collect child))
             (next (cond
                     ((not (eq force-state :toggle)) (not (null force-state)))
                     ((some (lambda (c) (not (chat-tool-card-expanded-p c))) cards) t)
                     (t nil))))
        (dolist (card cards)
          (setf (chat-tool-card-expanded-p card) next)
          (when (tool-card-drawer card)
            (setf (ui-visible-p (tool-card-drawer card)) next)))
        (refresh-moshi-chat-header app)
        (ui-invalidate box :layout t)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        next))))

(defun chat-jump-to-turn (target turn-index)
  "Scroll TARGET's Chat view directly to the 1-based user prompt TURN-INDEX.
Returns the matched CHAT-MESSAGE-CARD or NIL."
  (let* ((app (%resolve-mc-app target))
         (box (and app (widget app :chat-messages)))
         (scroll (and app (widget app :chat-scroll)))
         (rail (and app (widget app :chat-minimap))))
    (when (and box scroll (integerp turn-index) (plusp turn-index))
      (let ((seen 0) (found nil))
        (dolist (child (ui-children box))
          (when (and (typep child 'chat-message-card) (eq (card-role child) :user))
            (incf seen)
            (when (or (eql turn-index (card-turn-index child))
                      (= seen turn-index))
              (setf found child)
              (return))))
        (when found
          (let ((rel-y (max 0 (- (ui-y found) (ui-y box)))))
            (if (generix.ui::scroll-laid-out-p scroll)
                (ui-scroll-to scroll :y rel-y)
                (setf (ui-scroll-y scroll) rel-y))
            (ui-invalidate scroll)
            (when rail (ui-invalidate rail)))
          found)))))

(defun chat-stop-agent (target)
  "Send Ctrl+C to TARGET's active terminal to interrupt a running agent turn."
  (let* ((app (%resolve-mc-app target))
         (node (and app (widget app :terminal-view)))
         (terminal (and node (term-terminal node))))
    (when (and terminal (side2-terminal-alive-p terminal))
      (multiple-value-bind (sent problem)
          (side2-send-terminal-key terminal #x63 4)
        (unless sent
          (setf (chat-status-text app) (or problem "Could not send interrupt"))
          (refresh-chat-ui app))
        (values sent problem)))))

(defun %chat-latest-model (messages)
  (let ((found nil))
    (dolist (m messages found)
      (let ((mdl (chat-message-model m)))
        (when (and (stringp mdl) (plusp (length mdl)))
          (setf found mdl))))))

(defun %chat-turn-and-tool-counts (app)
  "Return (VALUES user-turns tool-count any-expanded-p)."
  (let ((turns 0) (tools 0) (any-exp nil)
        (box (widget app :chat-messages)))
    (dolist (m (chat-messages-data app))
      (when (eq (chat-message-role m) :user)
        (incf turns)))
    (when box
      (dolist (child (ui-children box))
        (when (typep child 'chat-tool-card)
          (incf tools)
          (when (chat-tool-card-expanded-p child)
            (setf any-exp t)))))
    (values turns tools any-exp)))

(defun refresh-moshi-chat-header (app)
  "Update contextual header pill, TOOLS (N) toggle, and STOP button from live model state."
  (let* ((pill (widget app :chat-session-pill))
         (tools-btn (widget app :chat-tools-toggle))
         (stop-btn (widget app :chat-stop-btn))
         (node (widget app :terminal-view))
         (terminal (and node (term-terminal node)))
         (agent (and terminal (side2-terminal-agent terminal)))
         (astate (and agent (side2-agent-state agent)))
         (working-p (eq astate :working))
         (model (%chat-latest-model (chat-messages-data app)))
         (harness (and agent (side2-agent-harness agent))))
    (multiple-value-bind (turns tool-count any-exp) (%chat-turn-and-tool-counts app)
      (when pill
        (let* ((title (if terminal (display-text (terminal-name terminal) 28) "Chat"))
               (state-word (case astate
                             (:working "WORKING")
                             (:blocked "BLOCKED")
                             (:idle "IDLE")
                             (otherwise nil)))
               (meta (cond
                       ((and model state-word) (format nil "~A · ~A" (display-text model 24) state-word))
                       (model (display-text model 28))
                       ((and (stringp harness) (plusp (length harness)) state-word)
                        (format nil "~A · ~A" harness state-word))
                       (state-word state-word)
                       (t "")))
               (turn-str (if (plusp turns) (format nil "Turn ~D/~D" turns turns) "")))
          (unless (and (eq terminal (pill-terminal pill))
                       (string= title (pill-title pill))
                       (string= meta (pill-meta pill))
                       (string= turn-str (pill-turns pill)))
            (setf (pill-terminal pill) terminal
                  (pill-title pill) title
                  (pill-meta pill) meta
                  (pill-turns pill) turn-str
                  (pill-title-w pill) (if (plusp (length title))
                                          (measure-text title :font :ui-bold)
                                          0)
                  (pill-meta-w pill) (if (plusp (length meta))
                                         (measure-text meta :font :ui-small)
                                         0)
                  (pill-turns-w pill) (if (plusp (length turn-str))
                                          (measure-text turn-str :font :ui-small)
                                          0))
            (ui-invalidate pill))))
      (when tools-btn
        (set-text tools-btn (if any-exp
                                (format nil "TOOLS (~D) ▴" tool-count)
                                (format nil "TOOLS (~D) ▾" tool-count)))
        (set-enabled tools-btn (plusp tool-count)))
      (when stop-btn
        (setf (ui-visible-p stop-btn) working-p)
        (set-enabled stop-btn (and working-p terminal (side2-terminal-alive-p terminal)))))))

(defun refresh-moshi-chat-prompt-bar (app)
  "Render the action-oriented proximity approval card above the composer when an agent has an open prompt."
  (let* ((bar (widget app :chat-prompt-bar))
         (node (widget app :terminal-view))
         (terminal (and node (term-terminal node)))
         (prompt (and terminal
                      (find (side2-object-id terminal) (side2-open-prompts)
                            :key #'side2-prompt-session-id)))
         (key (if prompt (list prompt (side2-prompt-status prompt)) :none)))
    (when bar
      (unless (equal key (chat-prompt-key app))
        (setf (chat-prompt-key app) key)
        (cond
          (prompt
           (let* ((open (eq (side2-prompt-status prompt) :open))
                  (agent (side2-prompt-agent prompt))
                  (who (if agent (side2-agent-name agent) "Agent"))
                  (q-lbl (make-instance 'ui-wrapped-label
                                        :text (display-text
                                               (format nil "APPROVAL · ~A: ~A"
                                                       who (side2-prompt-question prompt))
                                               180)
                                        :font :ui-bold :color-role :warn))
                  (btn-row
                    (make-instance
                     'ui-hstack :padding 0 :gap 4
                     :children
                     (append
                      (loop for opt in (side2-prompt-options prompt) for idx from 0
                            collect (let ((choice idx))
                                      (ui-btn (format nil "~D ~A" (1+ idx) (display-text opt 28))
                                              (lambda () (funcall 'answer app prompt choice))
                                              :enabled-p open :primary (zerop idx))))
                      (list (ui-btn "Dismiss" (lambda () (funcall 'answer app prompt -1))
                                    :enabled-p open))))))
             (ui-rebuild-children bar (list q-lbl btn-row))
             (setf (ui-visible-p bar) t)))
          (t
           (ui-rebuild-children bar nil)
           (setf (ui-visible-p bar) nil)))
        (ui-invalidate bar :layout t)))))

(defun refresh-moshi-chat-ui (app &key scroll-to-end)
  (let ((status (widget app :chat-status))
        (box (widget app :chat-messages))
        (scroll (widget app :chat-scroll))
        (rail (widget app :chat-minimap)))
    (when status
      (set-text status (if (plusp (length (chat-status-text app)))
                           (display-text (chat-status-text app) 120)
                           "Chat view")))
    (refresh-moshi-chat-header app)
    (when (and box scroll-to-end scroll)
      (setf (ui-scroll-y scroll) 1000000)
      (ui-invalidate scroll :layout t))
    (when rail (ui-invalidate rail))
    (refresh-moshi-chat-prompt-bar app)))

(defun append-moshi-chat-messages (app new-messages)
  (when new-messages
    (let ((turn-count (count :user (chat-messages-data app) :key #'chat-message-role)))
      (dolist (m new-messages)
        (when (eq (chat-message-role m) :user)
          (incf turn-count)
          (setf (chat-message-turn-index m) turn-count))))
    (setf (chat-messages-data app) (append (chat-messages-data app) new-messages))
    (let ((box (widget app :chat-messages)))
      (when box
        (dolist (m new-messages)
          (ui-attach box (build-moshi-chat-message-widget m)))
        (ui-invalidate box :layout t)))
    (refresh-moshi-chat-ui app :scroll-to-end t)))

(defun clear-moshi-chat-messages (app)
  (setf (chat-messages-data app) nil
        (chat-pending-line app) "")
  (let ((box (widget app :chat-messages))
        (rail (widget app :chat-minimap)))
    (when box
      (ui-rebuild-children box nil)
      (ui-invalidate box :layout t))
    (when rail (ui-invalidate rail)))
  (refresh-moshi-chat-header app))

(defun build-moshi-chat-pane (app)
  "Build the elevated Moshi-inspired Chat view inside :TERMINAL."
  (let* ((pill (control app 'chat-session-pill :chat-session-pill))
         (tools-btn (control app 'ui-button :chat-tools-toggle :label "TOOLS (0) ▾"
                             :font :ui-small :enabled-p nil
                             :action (lambda (node) (declare (ignore node))
                                       (chat-toggle-all-tools app))))
         (tail-btn (control app 'ui-button :chat-tail-btn :label "↓ TAIL" :font :ui-small
                            :action (lambda (node) (declare (ignore node))
                                      (let ((scroll (widget app :chat-scroll))
                                            (rail (widget app :chat-minimap)))
                                        (when scroll
                                          (setf (ui-scroll-y scroll) 1000000)
                                          (ui-invalidate scroll :layout t))
                                        (when rail (ui-invalidate rail))))))
         (stop-btn (control app 'ui-button :chat-stop-btn :label "STOP" :font :ui-small
                            :visible-p nil :enabled-p nil
                            :action (lambda (node) (declare (ignore node))
                                      (chat-stop-agent app))))
         (status (control app 'ui-label :chat-status :text "Chat view"
                          :font :ui-small :color-role :muted :shrink-p t))
         (header (control app 'chat-header-bar :chat-header
                          :children (list (make-instance 'ui-hstack :padding 0 :gap 4
                                                         :children (list pill tools-btn tail-btn stop-btn))
                                          status)))
         (messages (control app 'ui-vstack :chat-messages :padding 8 :gap 8))
         (scroll (control app 'flex-scroll-view :chat-scroll :weight 1 :well-p t
                          :children (list messages)))
         (minimap (control app 'chat-minimap-rail :chat-minimap
                           :scroll-view scroll :messages-box messages))
         (viewport-row (make-instance 'ui-hstack :padding 0 :gap 2 :weight 1
                                      :children (list scroll minimap)))
         (prompt-bar (control app 'chat-approval-card :chat-prompt-bar :visible-p nil))
         (input (control app 'ui-text-input :chat-input :weight 1 :font :ui
                         :action (lambda (node) (declare (ignore node)) (send-chat-input app))))
         (send-btn (control app 'ui-button :chat-send :label "SEND" :primary t
                            :action (lambda (node) (declare (ignore node)) (send-chat-input app)))))
    (control app 'ui-vstack :chat-pane :weight 1 :padding 0 :gap 2 :visible-p nil
             :children (list header viewport-row prompt-bar (ui-row input send-btn)))))
