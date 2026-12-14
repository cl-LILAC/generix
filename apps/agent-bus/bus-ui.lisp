;;;; Super-Workbench `Agent Bus & Merge Master` Mode UI (distinct from Side2).
;;;;
;;;; Registers top-level Super-Workbench mode :AGENT-BUS (Ctrl+9, rail order 42)
;;;; providing:
;;;;   1. Merge Train        -- Ordered worktree merge queue with colored status
;;;;                            pills, Claim/Promote/Demote/Hold/Rebase/Merge
;;;;                            actions, File-Overlap Conflict Radar, and
;;;;                            Active Repo Worktrees list with 1-click Enqueue.
;;;;   2. Agents & Sessions  -- SIDE2-independent switchboard of /proc-detected
;;;;                            harnesses and MCP-registered agents with dark-well
;;;;                            inspector & graceful optional SIDE2 handoff.
;;;;   3. MCP Bus & Tap      -- Global Generix System MCP server control, tool
;;;;                            catalog by namespace, and live color-coded
;;;;                            Event Tap oscilloscope.
;;;;
;;;; Zero idle allocations: ui-render paints only pre-cached strings/colors and
;;;; poll-fn/badge-fn allocate 0 B on idle session steps.

(in-package #:generix.agent-bus)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(open-agent-bus
            agent-bus-select-subview
            agent-bus-refresh-ui
            agent-bus-ui-state
            agent-bus-subview)))

;;; ---------------------------------------------------------------------------
;;; 1. Pure Formatting & Safe Helpers (No Allocations Inside ui-render)
;;; ---------------------------------------------------------------------------

(defun %bus-play-sound (kind)
  (let* ((pkg (find-package :generix.sound))
         (fn (and pkg (find-symbol "PLAY-UI-SOUND" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (funcall fn kind)))))

(defun %bus-format-time (ut)
  (if (and (integerp ut) (plusp ut))
      (handler-case
          (multiple-value-bind (sec min hr) (decode-universal-time ut)
            (format nil "~2,'0D:~2,'0D:~2,'0D" hr min sec))
        (error () "--:--:--"))
      "--:--:--"))

(defun %bus-kw-label (kw &optional (fallback "UNKNOWN"))
  (if kw
      (string-upcase (substitute #\Space #\- (symbol-name kw)))
      fallback))

(defun %bus-short-path (path &optional (max-len 36))
  (let ((s (cond ((pathnamep path) (namestring path))
                 ((stringp path) path)
                 ((null path) "-")
                 (t (princ-to-string path)))))
    (if (<= (length s) max-len)
        s
        (concatenate 'string "..." (subseq s (max 0 (- (length s) (- max-len 3))))))))

(defun %bus-basename (path)
  (let* ((s (string-right-trim "/" (cond ((pathnamep path) (namestring path))
                                         ((stringp path) path)
                                         (t ""))))
         (slash (position #\/ s :from-end t)))
    (if (and slash (< (1+ slash) (length s)))
        (subseq s (1+ slash))
        (if (plusp (length s)) s "-"))))

(defun %bus-short-sha (sha)
  (if (and (stringp sha) (plusp (length sha)))
      (subseq sha 0 (min 7 (length sha)))
      "-"))

(defun %bus-status-palette (status theme)
  "Return (VALUES BG-RGBA BORDER-RGBA FG-RGBA LABEL) for merge-train status pill."
  (let ((ar (generix.theme:theme-active-ramp theme))
        (well (generix.theme:theme-well-base theme)))
    (case status
      (:active   (values (generix.theme:bevel-ramp-base ar)
                         (generix.theme:bevel-ramp-hi ar)
                         (generix.theme:bevel-ramp-fg ar)
                         "ACTIVE"))
      (:queued   (values well
                         (generix.theme:theme-syn-kw theme)
                         (generix.theme:theme-syn-kw theme)
                         "QUEUED"))
      (:rebasing (values #x352B14FF
                         (generix.theme:theme-warn-fg theme)
                         (generix.theme:theme-warn-fg theme)
                         "REBASING"))
      (:testing  (values #x352B14FF
                         (generix.theme:theme-warn-fg theme)
                         (generix.theme:theme-warn-fg theme)
                         "TESTING"))
      (:ready    (values #x163122FF
                         (generix.theme:theme-ok-fg theme)
                         (generix.theme:theme-ok-fg theme)
                         "READY"))
      (:merged   (values #x163122FF
                         (generix.theme:theme-ok-fg theme)
                         (generix.theme:theme-ok-fg theme)
                         "MERGED"))
      (:blocked  (values #x461A22FF
                         (generix.theme:theme-err-fg theme)
                         (generix.theme:theme-err-fg theme)
                         "BLOCKED"))
      (:held     (values (generix.theme:theme-gutter-bg theme)
                         (generix.theme:theme-muted-fg theme)
                         (generix.theme:theme-muted-fg theme)
                         "HELD"))
      (otherwise (values well
                         (generix.theme:theme-muted-fg theme)
                         (generix.theme:theme-well-fg theme)
                         (%bus-kw-label status "QUEUED"))))))

(defun %bus-event-kind-badge (kind theme)
  "Return (VALUES TAG-TEXT TAG-RGBA) for a bus-event kind."
  (case kind
    (:merge     (values "[MERGE]" (generix.theme:theme-warn-fg theme)))
    (:tool-call (values "[TOOL] " (generix.theme:theme-syn-kw theme)))
    (:agent     (values "[AGENT]" (generix.theme:theme-ok-fg theme)))
    (:system    (values "[SYS]  " (generix.theme:theme-syn-num theme)))
    (otherwise  (values "[BUS]  " (generix.theme:theme-well-fg theme)))))

(defun %bus-inspect-in-workbench (app obj)
  (when obj
    (let ((fn (find-symbol "INSPECT-VALUE" :generix.workbench)))
      (if (and fn (fboundp fn))
          (funcall fn app obj)
          (when generix.session:*active-session*
            (generix.protocol:invoke-command 'generix.protocol:open-inspector nil)
            (generix.protocol:invoke-command 'generix.protocol:inspect-anything obj))))))

(defun %bus-open-file-in-editor (app repo file-path)
  "Open FILE-PATH (resolved against REPO when relative) in Super-Workbench Editor."
  (let* ((raw (cond ((pathnamep file-path) file-path)
                    ((and (stringp file-path) (plusp (length file-path))
                          (char= (char file-path 0) #\/))
                     (pathname file-path))
                    ((and (stringp repo) (plusp (length repo)))
                     (merge-pathnames file-path (uiop:ensure-directory-pathname repo)))
                    (t (pathname file-path))))
         (found (or (probe-file raw)
                    (let ((asd-dir (ignore-errors (asdf:system-source-directory :generix))))
                      (and asd-dir (probe-file (merge-pathnames file-path asd-dir)))))))
    (cond
      (found
       (handler-case
           (progn
             (generix.workbench:open-file-at-line app found 1)
             (%bus-play-sound :click)
             (values t (format nil "Opened ~A in Workbench Editor" file-path)))
         (error ()
           (when generix.session:*active-session*
             (generix.protocol:invoke-command 'generix.protocol:edit-source found))
           (values t (format nil "Opened ~A" file-path)))))
      (t
       (values nil (format nil "File not on local disk: ~A" (namestring raw)))))))

(defun %bus-find-side2-agent (bus-agent)
  "Gracefully locate a matching SIDE2 agent if generix.side2 is loaded; NIL otherwise."
  (let ((pkg (find-package :generix.side2)))
    (when (and pkg bus-agent)
      (let ((find-fn (find-symbol "SIDE2-FIND-AGENT" pkg))
            (all-fn  (find-symbol "SIDE2-ALL-AGENTS" pkg))
            (id-fn   (find-symbol "SIDE2-OBJECT-ID" pkg))
            (name-fn (find-symbol "SIDE2-AGENT-NAME" pkg)))
        (or (and find-fn (fboundp find-fn) (agent-id bus-agent)
                 (ignore-errors (funcall find-fn (agent-id bus-agent))))
            (and all-fn (fboundp all-fn)
                 (loop for sa in (ignore-errors (funcall all-fn))
                       when (or (and id-fn (fboundp id-fn)
                                     (equal (agent-id bus-agent) (ignore-errors (funcall id-fn sa))))
                                (and name-fn (fboundp name-fn)
                                     (string-equal (or (agent-name bus-agent) "")
                                                   (or (ignore-errors (funcall name-fn sa)) ""))))
                         return sa)))))))

;;; ---------------------------------------------------------------------------
;;; 2. Custom Tactile Motif Widgets (Strictly 0 B Allocated in ui-render)
;;; ---------------------------------------------------------------------------

;;; 2a. Global MCP Status LED Pill (dark sunken well)
(defclass bus-status-led (generix.ui:ui-node)
  ((online-p :initarg :online-p :initform nil :accessor led-online-p)
   (alert-p  :initarg :alert-p  :initform nil :accessor led-alert-p)
   (caption  :initarg :caption  :initform "MCP: STOPPED" :accessor led-caption))
  (:default-initargs :min-w 210 :min-h 24))

(defmethod generix.ui:ui-measure ((node bus-status-led) w h)
  (declare (ignore w h))
  (values (max (generix.ui:ui-min-w node)
               (+ 28 (generix.canvas:measure-text (led-caption node) :font :mono-small)))
          24))

(defmethod generix.ui:ui-render ((node bus-status-led) canvas theme root)
  (let* ((x (generix.ui:ui-draw-x node root))
         (y (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (r (generix.theme:theme-chrome-ramp theme))
         (dot-col (cond ((led-alert-p node) (generix.theme:theme-err-fg theme))
                        ((led-online-p node) (generix.theme:theme-ok-fg theme))
                        (t (generix.theme:theme-warn-fg theme))))
         (txt-col (if (led-online-p node)
                      (generix.theme:theme-ok-fg theme)
                      (generix.theme:theme-well-fg theme))))
    (generix.canvas:canvas-fill-bevel-rect
     canvas x y w h
     (generix.theme:theme-well-base theme)
     (generix.theme:bevel-ramp-hi r)
     (generix.theme:bevel-ramp-lo r)
     :bevel 1 :sunken-p t)
    (generix.canvas:with-canvas-clip (canvas (+ x 3) (+ y 2) (max 0 (- w 6)) (max 0 (- h 4)))
      (let ((ly (+ y (floor (- h 8) 2))))
        (generix.canvas:canvas-fill-rect canvas (+ x 6) ly 8 8 #x0D1116FF)
        (generix.canvas:canvas-fill-rect canvas (+ x 7) (+ ly 1) 6 6 dot-col)
        (generix.canvas:canvas-draw-text canvas (led-caption node) (+ x 19)
                                         (+ y (max 2 (floor (- h 14) 2)))
                                         txt-col :font :mono-small)))))

;;; 2b. Tactile Motif Section Header Bar (chrome title + dark count badge)
(defclass bus-section-bar (generix.ui:ui-node)
  ((title :initarg :title :initform "" :accessor section-bar-title)
   (badge :initarg :badge :initform "" :accessor section-bar-badge)
   (badge-role :initarg :badge-role :initform :kw :accessor section-bar-badge-role))
  (:default-initargs :min-w 120 :min-h 24))

(defmethod generix.ui:ui-measure ((node bus-section-bar) w h)
  (declare (ignore h))
  (values (max (generix.ui:ui-min-w node) w) 24))

(defmethod generix.ui:ui-render ((node bus-section-bar) canvas theme root)
  (let* ((x (generix.ui:ui-draw-x node root))
         (y (generix.ui:ui-draw-y node root))
         (w (generix.ui:ui-w node))
         (h (generix.ui:ui-h node))
         (r (generix.theme:theme-chrome-ramp theme))
         (badge (section-bar-badge node)))
    (generix.canvas:canvas-fill-bevel-rect
     canvas x y w h
     (generix.theme:bevel-ramp-base r)
     (generix.theme:bevel-ramp-hi r)
     (generix.theme:bevel-ramp-lo r)
     :bevel 1)
    (generix.canvas:with-canvas-clip (canvas (+ x 4) y (max 0 (- w 8)) h)
      ;; Dark ink on raised mid-light slate chrome!
      (generix.canvas:canvas-draw-text canvas (section-bar-title node) (+ x 6) (+ y 4)
                                       (generix.theme:bevel-ramp-fg r) :font :ui-bold)
      (when (and (stringp badge) (plusp (length badge)))
        (let* ((bw (+ 12 (generix.canvas:measure-text badge :font :mono-small)))
               (bx (- (+ x w) bw 4)))
          (when (> bx (+ x 90))
            (generix.canvas:canvas-fill-bevel-rect
             canvas bx (+ y 3) bw (- h 6)
             (generix.theme:theme-well-base theme)
             (generix.theme:bevel-ramp-hi r)
             (generix.theme:bevel-ramp-lo r)
             :bevel 1 :sunken-p t)
            (generix.canvas:canvas-draw-text
             canvas badge (+ bx 6) (+ y 5)
             (generix.ui:theme-role-color theme (section-bar-badge-role node))
             :font :mono-small)))))))

;;; 2c. Ordered Merge Train Queue List with Colored Status Pills
(defclass bus-merge-queue-row (generix.ui:ui-presentation-chip)
  ((owner :initarg :owner :reader %mq-row-owner)
   (row-index :initarg :row-index :initform 0 :accessor %mq-row-index)
   (col-rank :initarg :col-rank :initform "" :accessor %mq-col-rank)
   (col-branch :initarg :col-branch :initform "" :accessor %mq-col-branch)
   (col-agent :initarg :col-agent :initform "" :accessor %mq-col-agent)
   (col-status :initarg :col-status :initform :queued :accessor %mq-col-status)
   (col-ab :initarg :col-ab :initform "" :accessor %mq-col-ab)
   (col-ab-behind-p :initarg :col-ab-behind-p :initform nil :accessor %mq-col-ab-behind-p)
   (col-overlaps :initarg :col-overlaps :initform "" :accessor %mq-col-overlaps)
   (col-overlap-count :initarg :col-overlap-count :initform 0 :accessor %mq-col-overlap-count)))

(defclass bus-merge-queue (generix.ui:ui-container)
  ((entries :initarg :entries :initform nil :accessor mq-entries)
   (value :initarg :value :initform nil :accessor generix.ui:ui-value)
   (action :initarg :action :initform nil :accessor generix.ui:ui-action)
   (on-inspect :initarg :on-inspect :initform nil :accessor mq-on-inspect))
  (:default-initargs :focusable-p t :min-w 420 :min-h 120))

(defun %mq-col-bounds (x w)
  "Compute 6 column X/W pairs for (#, Branch, Agent, Status, Ahead/Behind, Overlaps) without consing."
  (let* ((w0 34)
         (w3 86)
         (w4 82)
         (w5 94)
         (rem (max 80 (- w w0 w3 w4 w5)))
         (w1 (floor (* rem 62) 100))
         (w2 (max 40 (- rem w1)))
         (x0 x)
         (x1 (+ x0 w0))
         (x2 (+ x1 w1))
         (x3 (+ x2 w2))
         (x4 (+ x3 w3))
         (x5 (+ x4 w4)))
    (values x0 w0 x1 w1 x2 w2 x3 w3 x4 w4 x5 w5)))

(defun %mq-rebuild-rows (mq)
  (let ((nodes nil)
        (idx 0))
    (dolist (entry (mq-entries mq))
      (let* ((ov (train-entry-overlaps entry))
             (ov-n (length ov))
             (ahead (or (train-entry-ahead entry) 0))
             (behind (or (train-entry-behind entry) 0))
             (row (make-instance 'bus-merge-queue-row
                    :owner mq
                    :object entry
                    :ptype 'merge-train-entry
                    :label (or (train-entry-branch entry) (train-entry-id entry) "")
                    :row-index idx
                    :col-rank (format nil "#~D" (1+ idx))
                    :col-branch (or (train-entry-branch entry) "-")
                    :col-agent (or (train-entry-agent-id entry) "unassigned")
                    :col-status (or (train-entry-status entry) :queued)
                    :col-ab (format nil "+~D / -~D" ahead behind)
                    :col-ab-behind-p (plusp behind)
                    :col-overlaps (if (plusp ov-n)
                                      (format nil "! ~D file~:P" ov-n)
                                      "clean")
                    :col-overlap-count ov-n)))
        (incf idx)
        (push row nodes)))
    (generix.ui:ui-rebuild-children mq (nreverse nodes))))

(defmethod (setf mq-entries) :after (val (mq bus-merge-queue))
  (declare (ignore val))
  (%mq-rebuild-rows mq))

(defmethod generix.ui:ui-measure ((mq bus-merge-queue) w h)
  (declare (ignore h))
  (values (max (generix.ui:ui-min-w mq) w)
          (max 80 (+ 24 (* 26 (max 1 (length (generix.ui:ui-children mq))))))))

(defmethod generix.ui:ui-layout ((mq bus-merge-queue) x y w h)
  (declare (ignore h))
  (loop for row in (generix.ui:ui-children mq)
        for ry from (+ y 24) by 26 do
          (generix.ui:ui-layout row x ry w 26)))

(defmethod generix.ui:ui-render ((mq bus-merge-queue) canvas theme root)
  (let* ((x (generix.ui:ui-draw-x mq root))
         (y (generix.ui:ui-draw-y mq root))
         (w (generix.ui:ui-w mq))
         (h (generix.ui:ui-h mq))
         (r (generix.theme:theme-chrome-ramp theme)))
    (generix.canvas:canvas-fill-rect canvas x y w h (generix.theme:theme-well-base theme))
    ;; Column header strip (raised chrome with dark ink)
    (multiple-value-bind (x0 w0 x1 w1 x2 w2 x3 w3 x4 w4 x5 w5) (%mq-col-bounds x w)
      (flet ((hdr (hx hw lbl)
               (generix.canvas:canvas-fill-bevel-rect
                canvas hx y hw 24
                (generix.theme:bevel-ramp-base r)
                (generix.theme:bevel-ramp-hi r)
                (generix.theme:bevel-ramp-lo r) :bevel 1)
               (generix.canvas:with-canvas-clip (canvas (+ hx 3) y (max 0 (- hw 6)) 24)
                 (generix.canvas:canvas-draw-text canvas lbl (+ hx 5) (+ y 4)
                                                  (generix.theme:bevel-ramp-fg r) :font :ui-bold))))
        (hdr x0 w0 "#")
        (hdr x1 w1 "Branch")
        (hdr x2 w2 "Agent")
        (hdr x3 w3 "Status")
        (hdr x4 w4 "Ahead/Beh")
        (hdr x5 w5 "Overlaps")))
    (if (generix.ui:ui-children mq)
        (call-next-method)
        (generix.canvas:canvas-draw-text
         canvas "Merge queue is empty — select a worktree below and click [+ Enqueue Selected]"
         (+ x 10) (+ y 34) (generix.theme:theme-muted-fg theme) :font :mono-small))))

(defmethod generix.ui:ui-render ((row bus-merge-queue-row) canvas theme root)
  (let* ((mq (%mq-row-owner row))
         (x (generix.ui:ui-draw-x row root))
         (y (generix.ui:ui-draw-y row root))
         (w (generix.ui:ui-w row))
         (h (generix.ui:ui-h row))
         (sel-p (eql (generix.ui:ui-value mq) (generix.ui:ui-object row)))
         (hov-p (eq row (generix.ui:ui-hovered-node root)))
         (r (generix.theme:theme-chrome-ramp theme))
         (ar (generix.theme:theme-active-ramp theme))
         (bg (cond (sel-p (generix.theme:theme-cur-line-bg theme))
                   (hov-p (generix.theme:theme-cur-line-bg theme))
                   ((evenp (%mq-row-index row)) (generix.theme:theme-well-base theme))
                   (t (generix.theme:theme-gutter-bg theme))))
         (fg (generix.theme:theme-well-fg theme)))
    (generix.canvas:canvas-fill-rect canvas x y w h bg)
    (when sel-p
      ;; Left crimson indicator stripe + bright highlight outline (keeps dark well readable!)
      (generix.canvas:canvas-fill-rect canvas x y 4 h (generix.theme:bevel-ramp-base ar))
      (generix.canvas:canvas-stroke-rect canvas x y w h 1 (generix.theme:bevel-ramp-hi ar)))
    (generix.canvas:canvas-fill-rect canvas x (+ y h -1) w 1 (generix.theme:bevel-ramp-lo r))
    (multiple-value-bind (x0 w0 x1 w1 x2 w2 x3 w3 x4 w4 x5 w5) (%mq-col-bounds x w)
      (let ((ty (+ y (max 2 (floor (- h 14) 2)))))
        ;; # rank
        (generix.canvas:with-canvas-clip (canvas (+ x0 4) y (max 0 (- w0 6)) h)
          (generix.canvas:canvas-draw-text canvas (%mq-col-rank row) (+ x0 7) ty
                                           (generix.theme:theme-syn-num theme) :font :mono-small))
        ;; Branch
        (generix.canvas:with-canvas-clip (canvas (+ x1 4) y (max 0 (- w1 8)) h)
          (generix.canvas:canvas-draw-text canvas (%mq-col-branch row) (+ x1 6) ty
                                           fg :font (if sel-p :mono-bold :mono-small)))
        ;; Agent
        (generix.canvas:with-canvas-clip (canvas (+ x2 4) y (max 0 (- w2 8)) h)
          (generix.canvas:canvas-draw-text canvas (%mq-col-agent row) (+ x2 6) ty
                                           (generix.theme:theme-syn-kw theme) :font :mono-small))
        ;; Colored Status Pill!
        (multiple-value-bind (pbg pbd pfg plbl) (%bus-status-palette (%mq-col-status row) theme)
          (let* ((px (+ x3 5))
                 (py (+ y 4))
                 (pw (max 24 (- w3 10)))
                 (ph (max 14 (- h 8)))
                 (tw (generix.canvas:measure-text plbl :font :mono-small)))
            (generix.canvas:canvas-fill-rect canvas px py pw ph pbg)
            (generix.canvas:canvas-stroke-rect canvas px py pw ph 1 pbd)
            (generix.canvas:with-canvas-clip (canvas (+ px 2) py (max 0 (- pw 4)) ph)
              (generix.canvas:canvas-draw-text canvas plbl
                                               (+ px (max 3 (floor (- pw tw) 2)))
                                               (+ py (max 1 (floor (- ph 13) 2)))
                                               pfg :font :mono-small))))
        ;; Ahead/Behind
        (generix.canvas:with-canvas-clip (canvas (+ x4 4) y (max 0 (- w4 8)) h)
          (generix.canvas:canvas-draw-text
           canvas (%mq-col-ab row) (+ x4 6) ty
           (if (%mq-col-ab-behind-p row)
               (generix.theme:theme-warn-fg theme)
               (generix.theme:theme-ok-fg theme))
           :font :mono-small))
        ;; Overlaps
        (generix.canvas:with-canvas-clip (canvas (+ x5 4) y (max 0 (- w5 8)) h)
          (generix.canvas:canvas-draw-text
           canvas (%mq-col-overlaps row) (+ x5 6) ty
           (if (plusp (%mq-col-overlap-count row))
               (generix.theme:theme-err-fg theme)
               (generix.theme:theme-ok-fg theme))
           :font :mono-small))))))

(defmethod generix.ui:ui-pointer-action ((row bus-merge-queue-row) (button (eql 272)))
  (values :select "Select merge train entry"))

(defmethod generix.ui:ui-handle-pointer ((row bus-merge-queue-row) phase x y button mods)
  (declare (ignore x y mods))
  (cond
    ((and (eq phase :press) (= button 272))
     (let ((mq (%mq-row-owner row)))
       (setf (generix.ui:ui-value mq) (generix.ui:ui-object row))
       (%bus-play-sound :click)
       (generix.ui:ui-invalidate mq)
       (when (generix.ui:ui-action mq) (funcall (generix.ui:ui-action mq) mq))
       t))
    ((and (eq phase :press) (= button 273))
     (let ((mq (%mq-row-owner row)))
       (when (mq-on-inspect mq) (funcall (mq-on-inspect mq) (generix.ui:ui-object row)))
       t))
    (t nil)))

(defmethod generix.ui:ui-handle-key ((mq bus-merge-queue) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop (logand mods #x4c)))
    (let ((rows (generix.ui:ui-children mq)))
      (when rows
        (let* ((cur (position (generix.ui:ui-value mq) rows :key #'generix.ui:ui-object :test #'eql))
               (delta (cond ((or (= ks #xff54) (= ks #x6a)) 1)
                            ((or (= ks #xff52) (= ks #x6b)) -1)
                            (t nil))))
          (when delta
            (let* ((next (max 0 (min (1- (length rows)) (+ (or cur 0) delta))))
                   (row (nth next rows)))
              (setf (generix.ui:ui-value mq) (generix.ui:ui-object row))
              (%bus-play-sound :click)
              (generix.ui:ui-invalidate mq)
              (when (generix.ui:ui-action mq) (funcall (generix.ui:ui-action mq) mq))
              t)))))))

;;; 2d. Live Bus Event Tap Stream (clickable bus-event rows inside dark well)
(defclass bus-event-tap-row (generix.ui:ui-presentation-chip)
  ((owner :initarg :owner :reader %tap-row-owner)
   (row-index :initarg :row-index :initform 0 :accessor %tap-row-index)
   (time-str :initarg :time-str :initform "" :accessor %tap-time-str)
   (kind :initarg :kind :initform :system :accessor %tap-kind)
   (source-str :initarg :source-str :initform "" :accessor %tap-source-str)
   (summary-str :initarg :summary-str :initform "" :accessor %tap-summary-str)))

(defclass bus-event-tap (generix.ui:ui-container)
  ((events :initarg :events :initform nil :accessor tap-events)
   (value :initarg :value :initform nil :accessor generix.ui:ui-value)
   (action :initarg :action :initform nil :accessor generix.ui:ui-action))
  (:default-initargs :focusable-p t :min-w 260 :min-h 120))

(defun %tap-rebuild-rows (tap)
  (let ((nodes nil) (idx 0))
    (dolist (ev (tap-events tap))
      (push (make-instance 'bus-event-tap-row
              :owner tap
              :object ev
              :ptype 'bus-event
              :label (or (bus-event-summary ev) "")
              :row-index idx
              :time-str (%bus-format-time (bus-event-timestamp-ut ev))
              :kind (or (bus-event-kind ev) :system)
              :source-str (or (bus-event-source ev) "-")
              :summary-str (or (bus-event-summary ev) ""))
            nodes)
      (incf idx))
    (generix.ui:ui-rebuild-children tap (nreverse nodes))))

(defmethod (setf tap-events) :after (val (tap bus-event-tap))
  (declare (ignore val))
  (%tap-rebuild-rows tap))

(defmethod generix.ui:ui-measure ((tap bus-event-tap) w h)
  (declare (ignore h))
  (values (max (generix.ui:ui-min-w tap) w)
          (max 100 (* 22 (max 1 (length (generix.ui:ui-children tap)))))))

(defmethod generix.ui:ui-layout ((tap bus-event-tap) x y w h)
  (declare (ignore h))
  (loop for row in (generix.ui:ui-children tap)
        for ry from y by 22 do
          (generix.ui:ui-layout row x ry w 22)))

(defmethod generix.ui:ui-render ((tap bus-event-tap) canvas theme root)
  (let ((x (generix.ui:ui-draw-x tap root))
        (y (generix.ui:ui-draw-y tap root))
        (w (generix.ui:ui-w tap))
        (h (generix.ui:ui-h tap)))
    (generix.canvas:canvas-fill-rect canvas x y w h (generix.theme:theme-well-base theme))
    (if (generix.ui:ui-children tap)
        (call-next-method)
        (generix.canvas:canvas-draw-text
         canvas "No bus events recorded yet."
         (+ x 10) (+ y 10) (generix.theme:theme-muted-fg theme) :font :mono-small))))

(defmethod generix.ui:ui-render ((row bus-event-tap-row) canvas theme root)
  (let* ((tap (%tap-row-owner row))
         (x (generix.ui:ui-draw-x row root))
         (y (generix.ui:ui-draw-y row root))
         (w (generix.ui:ui-w row))
         (h (generix.ui:ui-h row))
         (sel-p (eql (generix.ui:ui-value tap) (generix.ui:ui-object row)))
         (hov-p (eq row (generix.ui:ui-hovered-node root)))
         (ar (generix.theme:theme-active-ramp theme))
         (bg (cond (sel-p (generix.theme:theme-cur-line-bg theme))
                   (hov-p (generix.theme:theme-cur-line-bg theme))
                   ((evenp (%tap-row-index row)) (generix.theme:theme-well-base theme))
                   (t (generix.theme:theme-gutter-bg theme))))
         (ty (+ y 4)))
    (generix.canvas:canvas-fill-rect canvas x y w h bg)
    (when sel-p
      (generix.canvas:canvas-fill-rect canvas x y 3 h (generix.theme:bevel-ramp-base ar)))
    (multiple-value-bind (tag tag-col) (%bus-event-kind-badge (%tap-kind row) theme)
      (generix.canvas:with-canvas-clip (canvas (+ x 4) y (max 0 (- w 8)) h)
        (generix.canvas:canvas-draw-text canvas (%tap-time-str row) (+ x 6) ty
                                         (generix.theme:theme-muted-fg theme) :font :mono-small)
        (generix.canvas:canvas-draw-text canvas tag (+ x 68) ty tag-col :font :mono-small)
        (generix.canvas:canvas-draw-text canvas (%tap-source-str row) (+ x 124) ty
                                         (generix.theme:theme-syn-num theme) :font :mono-small)
        (let ((sx (+ x 208)))
          (when (< sx (+ x w -10))
            (generix.canvas:canvas-draw-text canvas (%tap-summary-str row) sx ty
                                             (generix.theme:theme-well-fg theme) :font :mono-small)))))))

(defmethod generix.ui:ui-pointer-action ((row bus-event-tap-row) (button (eql 272)))
  (values :select "Select and inspect bus event"))

(defmethod generix.ui:ui-handle-pointer ((row bus-event-tap-row) phase x y button mods)
  (declare (ignore x y mods))
  (when (and (eq phase :press) (= button 272))
    (let ((tap (%tap-row-owner row)))
      (setf (generix.ui:ui-value tap) (generix.ui:ui-object row))
      (%bus-play-sound :click)
      (generix.ui:ui-invalidate tap)
      (when (generix.ui:ui-action tap) (funcall (generix.ui:ui-action tap) tap))
      t)))

;;; ---------------------------------------------------------------------------
;;; 3. Per-Workbench State & Data Binding
;;; ---------------------------------------------------------------------------

(defstruct (agent-bus-ui-state (:conc-name bus-ui-))
  app
  (subview :merge-train)          ; :merge-train | :agents | :mcp-tap
  selected-repo
  (ns-filter nil)                 ; nil | "sys" | "bus" | "merge" | "wb"
  worktrees
  overlaps
  queue
  agents
  tools
  events
  (rail-badge nil)                ; cached string or nil (0 B in badge-fn!)
  (next-poll-ticks 0 :type fixnum)
  ;; Header widgets
  tab-merge-btn
  tab-agents-btn
  tab-mcp-btn
  led-widget
  ;; Shared body controls
  confirm-banner
  feedback-label
  view-merge-train
  view-agents
  view-mcp-tap
  ;; View 1: Merge Train
  mq-section-bar
  mq-list
  mq-detail-label
  radar-section-bar
  radar-list-box
  wt-section-bar
  wt-table
  ;; View 2: Agents & Sessions
  agents-summary-label
  agents-table
  agent-ins-title
  agent-ins-meta
  agent-ins-repo
  agent-ins-branch
  agent-ins-cwd
  agent-ins-detail
  agent-side2-btn
  ;; View 3: MCP Bus & Tap
  mcp-socket-label
  mcp-toggle-btn
  ns-btn-all
  ns-btn-sys
  ns-btn-bus
  ns-btn-merge
  ns-btn-wb
  tools-section-bar
  tools-table
  tool-detail-label
  tap-section-bar
  tap-list
  tap-detail-label)

(defvar *agent-bus-states* (make-hash-table :test #'eq :weakness :key)
  "Weak map from WORKBENCH-APP -> AGENT-BUS-UI-STATE.")

(defun agent-bus-ui-state (app)
  "Return the AGENT-BUS-UI-STATE attached to Workbench APP, or NIL."
  (gethash app *agent-bus-states*))

(defun agent-bus-subview (app)
  "Return the active sub-view keyword (:MERGE-TRAIN, :AGENTS, or :MCP-TAP) in APP."
  (let ((st (agent-bus-ui-state app)))
    (and st (bus-ui-subview st))))

(defun %ensure-bus-ui-state (app)
  (or (gethash app *agent-bus-states*)
      (setf (gethash app *agent-bus-states*)
            (make-agent-bus-ui-state :app app :subview :merge-train :next-poll-ticks 0))))

(defun %bus-set-feedback (state text &optional (role :well))
  (let ((lbl (bus-ui-feedback-label state)))
    (when lbl
      (setf (generix.ui:label-color-role lbl) role
            (generix.ui:ui-label-text lbl) text))))

(defun %bus-active-repo (state)
  (or (bus-ui-selected-repo state)
      (let ((q (ignore-errors (merge-queue-list))))
        (and q (train-entry-repo (first q))))
      (first *watched-repos*)
      (let ((asd-dir (ignore-errors (asdf:system-source-directory :generix))))
        (and asd-dir (string-right-trim "/" (namestring asd-dir))))))

(defun %bus-synthesize-overlaps-from-queue (queue)
  "Fallback overlap synthesis when demo queue entries carry overlaps without on-disk worktrees."
  (let ((by-file (make-hash-table :test #'equal))
        (out nil))
    (dolist (e queue)
      (let ((br (or (train-entry-branch e) (train-entry-worktree e) (train-entry-id e))))
        (dolist (item (train-entry-overlaps e))
          (let ((f (cond ((stringp item) item)
                         ((typep item 'worktree-overlap) (overlap-file item))
                         (t (princ-to-string item)))))
            (pushnew br (gethash f by-file) :test #'string=)))))
    (maphash (lambda (file branches)
               (when (>= (length branches) 1)
                 (push (cons file (nreverse branches)) out)))
             by-file)
    (sort out #'string< :key #'car)))

(defun %bus-update-mq-detail (state)
  (let ((entry (and (bus-ui-mq-list state) (generix.ui:ui-value (bus-ui-mq-list state))))
        (lbl (bus-ui-mq-detail-label state)))
    (when lbl
      (if entry
          (setf (generix.ui:ui-label-text lbl)
                (format nil "ID: ~A  |  WT: ~A  |  Gate: ~A~@[  |  Note: ~A~]"
                        (or (train-entry-id entry) "-")
                        (%bus-short-path (train-entry-worktree entry) 36)
                        (or (train-entry-gate-command entry) "(none)")
                        (and (train-entry-note entry)
                             (plusp (length (train-entry-note entry)))
                             (train-entry-note entry))))
          (setf (generix.ui:ui-label-text lbl)
                "Select a Merge Train entry to Promote, Demote, Hold, Rebase, or Merge.")))))

(defun %bus-update-radar (state)
  (let* ((box (bus-ui-radar-list-box state))
         (bar (bus-ui-radar-section-bar state))
         (app (bus-ui-app state))
         (repo (%bus-active-repo state))
         (overlaps (bus-ui-overlaps state))
         (fallback (unless overlaps (%bus-synthesize-overlaps-from-queue (bus-ui-queue state))))
         (count (if overlaps (length overlaps) (length fallback)))
         (rows nil))
    (when bar
      (setf (section-bar-badge bar)
            (if (plusp count)
                (format nil "~D CONFLICT~:P" count)
                "CLEAR")
            (section-bar-badge-role bar) (if (plusp count) :err :ok)))
    (when box
      (cond
        (overlaps
         (dolist (ov overlaps)
           (let* ((file (overlap-file ov))
                  (wts (overlap-worktrees ov))
                  (wt-str (format nil "<-  ~{~A~^, ~}" wts))
                  (f-copy file)
                  (r-copy repo)
                  (ov-obj ov))
             (push (make-instance 'generix.ui:ui-hstack :padding 2 :gap 6
                     :children
                     (list (make-instance 'generix.ui:ui-label :text "[!]" :font :mono-small
                                          :color-role :err :min-w 28)
                           (make-instance 'generix.ui:ui-button
                             :text f-copy :object ov-obj :ptype 'worktree-overlap :min-w 140
                             :action (lambda (n)
                                       (declare (ignore n))
                                       (multiple-value-bind (ok msg)
                                           (%bus-open-file-in-editor app r-copy f-copy)
                                         (%bus-set-feedback state msg (if ok :ok :warn)))))
                           (make-instance 'generix.ui:ui-label :text wt-str :font :mono-small
                                          :color-role :warn :weight 1)))
                   rows))))
        (fallback
         (dolist (pair fallback)
           (let* ((file (car pair))
                  (wts (cdr pair))
                  (wt-str (format nil "<-  ~{~A~^, ~}" wts))
                  (f-copy file)
                  (r-copy repo))
             (push (make-instance 'generix.ui:ui-hstack :padding 2 :gap 6
                     :children
                     (list (make-instance 'generix.ui:ui-label :text "[!]" :font :mono-small
                                          :color-role :err :min-w 28)
                           (make-instance 'generix.ui:ui-button
                             :text f-copy :min-w 140
                             :action (lambda (n)
                                       (declare (ignore n))
                                       (multiple-value-bind (ok msg)
                                           (%bus-open-file-in-editor app r-copy f-copy)
                                         (%bus-set-feedback state msg (if ok :ok :warn)))))
                           (make-instance 'generix.ui:ui-label :text wt-str :font :mono-small
                                          :color-role :warn :weight 1)))
                   rows))))
        (t
         (push (make-instance 'generix.ui:ui-label
                 :text "Zero file overlaps across active worktrees -- safe to merge in order."
                 :font :mono-small :color-role :ok)
               rows)))
      (generix.ui:ui-rebuild-children box (nreverse rows)))))

(defun %bus-update-agent-inspector (state)
  (let* ((tbl (bus-ui-agents-table state))
         (ag (and tbl (generix.ui:ui-value tbl)))
         (s2-btn (bus-ui-agent-side2-btn state)))
    (if ag
        (let ((s2-match (%bus-find-side2-agent ag)))
          (setf (generix.ui:ui-label-text (bus-ui-agent-ins-title state))
                (format nil "~A  [~A · ~A]"
                        (or (agent-name ag) (agent-id ag) "Agent")
                        (%bus-kw-label (agent-harness ag) "MCP")
                        (%bus-kw-label (agent-state ag) "IDLE"))
                (generix.ui:label-color-role (bus-ui-agent-ins-title state))
                (case (agent-state ag)
                  (:working :ok)
                  ((:blocked :waiting) :err)
                  (otherwise :kw))
                (generix.ui:ui-label-text (bus-ui-agent-ins-meta state))
                (format nil "ID: ~A   |   PID: ~A   |   Source: ~A"
                        (or (agent-id ag) "-")
                        (or (agent-pid ag) "-")
                        (%bus-kw-label (agent-source ag) "MCP"))
                (generix.ui:ui-label-text (bus-ui-agent-ins-repo state))
                (format nil "Repo: ~A   |   WT: ~A"
                        (%bus-short-path (agent-repo ag) 32)
                        (%bus-basename (agent-worktree ag)))
                (generix.ui:ui-label-text (bus-ui-agent-ins-branch state))
                (format nil "Branch: ~A   |   Dirty files: ~D"
                        (or (agent-branch ag) "-")
                        (or (agent-dirty-count ag) 0))
                (generix.ui:ui-label-text (bus-ui-agent-ins-cwd state))
                (format nil "CWD: ~A" (%bus-short-path (agent-cwd ag) 54))
                (generix.ui:ui-label-text (bus-ui-agent-ins-detail state))
                (format nil "Detail: ~A" (or (agent-detail ag) "(none)")))
          (when s2-btn
            (setf (generix.ui:ui-enabled-p s2-btn) (not (null s2-match)))))
        (progn
          (setf (generix.ui:ui-label-text (bus-ui-agent-ins-title state)) "No agent selected"
                (generix.ui:label-color-role (bus-ui-agent-ins-title state)) :muted
                (generix.ui:ui-label-text (bus-ui-agent-ins-meta state)) "Select an agent on the left to inspect PID, worktree, branch, and state."
                (generix.ui:ui-label-text (bus-ui-agent-ins-repo state)) ""
                (generix.ui:ui-label-text (bus-ui-agent-ins-branch state)) ""
                (generix.ui:ui-label-text (bus-ui-agent-ins-cwd state)) ""
                (generix.ui:ui-label-text (bus-ui-agent-ins-detail state)) "")
          (when s2-btn (setf (generix.ui:ui-enabled-p s2-btn) nil))))))

(defun %bus-update-tool-detail (state)
  (let* ((tbl (bus-ui-tools-table state))
         (tool (and tbl (generix.ui:ui-value tbl)))
         (lbl (bus-ui-tool-detail-label state)))
    (when lbl
      (if tool
          (setf (generix.ui:ui-label-text lbl)
                (format nil "~A [~A] · ~D call~:P — ~A"
                        (bus-tool-name tool)
                        (or (bus-tool-namespace tool) "sys")
                        (or (bus-tool-call-count tool) 0)
                        (or (bus-tool-description tool) "")))
          (setf (generix.ui:ui-label-text lbl)
                "Click a registered MCP tool to inspect its schema and call count.")))))

(defun %bus-update-tap-detail (state)
  (let* ((tap (bus-ui-tap-list state))
         (ev (and tap (generix.ui:ui-value tap)))
         (lbl (bus-ui-tap-detail-label state)))
    (when lbl
      (if ev
          (setf (generix.ui:ui-label-text lbl)
                (format nil "#~A ~A [~A] ~A: ~A~@[ — ~A~]"
                        (or (bus-event-id ev) "-")
                        (%bus-format-time (bus-event-timestamp-ut ev))
                        (%bus-kw-label (bus-event-kind ev) "SYS")
                        (or (bus-event-source ev) "-")
                        (or (bus-event-summary ev) "")
                        (and (bus-event-detail ev)
                             (plusp (length (princ-to-string (bus-event-detail ev))))
                             (generix.canvas:truncate-text (princ-to-string (bus-event-detail ev)) 96))))
          (setf (generix.ui:ui-label-text lbl)
                "Click an event in the Bus Tap stream to inspect its full payload.")))))

(defun %bus-sync-ns-buttons (state)
  (let ((cur (bus-ui-ns-filter state)))
    (dolist (pair (list (cons nil (bus-ui-ns-btn-all state))
                        (cons "sys" (bus-ui-ns-btn-sys state))
                        (cons "bus" (bus-ui-ns-btn-bus state))
                        (cons "merge" (bus-ui-ns-btn-merge state))
                        (cons "wb" (bus-ui-ns-btn-wb state))))
      (let ((btn (cdr pair))
            (active-p (if (null (car pair))
                          (null cur)
                          (and cur (string-equal (car pair) cur)))))
        (when btn
          (setf (slot-value btn 'generix.ui::latched) active-p
                (slot-value btn 'generix.ui::primary) active-p)
          (generix.ui:ui-invalidate btn))))))

(defun %bus-sync-subview-buttons (state)
  (let ((cur (bus-ui-subview state)))
    (dolist (pair (list (cons :merge-train (bus-ui-tab-merge-btn state))
                        (cons :agents (bus-ui-tab-agents-btn state))
                        (cons :mcp-tap (bus-ui-tab-mcp-btn state))))
      (let ((btn (cdr pair))
            (active-p (eq cur (car pair))))
        (when btn
          (setf (slot-value btn 'generix.ui::latched) active-p
                (slot-value btn 'generix.ui::primary) active-p)
          (generix.ui:ui-invalidate btn))))
    (when (bus-ui-view-merge-train state)
      (setf (generix.ui:ui-visible-p (bus-ui-view-merge-train state)) (eq cur :merge-train)))
    (when (bus-ui-view-agents state)
      (setf (generix.ui:ui-visible-p (bus-ui-view-agents state)) (eq cur :agents)))
    (when (bus-ui-view-mcp-tap state)
      (setf (generix.ui:ui-visible-p (bus-ui-view-mcp-tap state)) (eq cur :mcp-tap)))))

(defun agent-bus-refresh-ui (app &key (refresh-proc-p nil) (scan-git-p nil))
  "Reload Agent Bus & Merge Master model state into APP's retained widgets."
  (let ((state (agent-bus-ui-state app)))
    (unless state (return-from agent-bus-refresh-ui nil))
    (when scan-git-p
      (setf (bus-ui-selected-repo state) nil))
    (let* ((repo (%bus-active-repo state))
           (worktrees (bus-ui-worktrees state))
           (overlaps (bus-ui-overlaps state))
           (queue nil))
      (setf (bus-ui-selected-repo state) repo)
      ;; Refresh worktrees/overlaps/queue from Merge Master
      (cond
        ((and repo (or scan-git-p (null worktrees)))
         (multiple-value-bind (wts ovs q)
             (handler-case (merge-queue-refresh-repo repo)
               (error () (values nil nil nil)))
           (let ((resolved-wts (or wts (ignore-errors (scan-repo-worktrees repo)))))
             (setf worktrees resolved-wts
                   overlaps (or ovs (and resolved-wts (ignore-errors (compute-worktree-overlaps resolved-wts))))
                   queue (or q (ignore-errors (merge-queue-list repo)) (ignore-errors (merge-queue-list)))))))
        (t
         (setf queue (or (and repo (ignore-errors (merge-queue-list repo)))
                         (ignore-errors (merge-queue-list))))
         (when worktrees
           (setf overlaps (or (ignore-errors (compute-worktree-overlaps worktrees)) overlaps)))))
      ;; Query agents, tools, events
      (let* ((agents (or (ignore-errors (bus-list-agents :refresh-proc-p refresh-proc-p)) nil))
             (all-tools (or (ignore-errors (list-bus-tools)) nil))
             (tools (if (bus-ui-ns-filter state)
                        (or (ignore-errors (list-bus-tools :namespace (bus-ui-ns-filter state))) nil)
                        all-tools))
             (events (or (ignore-errors (bus-list-events :limit 80)) nil))
             (online-p (not (null (ignore-errors (agent-bus-running-p)))))
             (blocked-n (count-if (lambda (e) (eq :blocked (train-entry-status e))) queue))
             (overlap-n (if overlaps (length overlaps) (length (%bus-synthesize-overlaps-from-queue queue)))))
        (setf (bus-ui-worktrees state) worktrees
              (bus-ui-overlaps state) overlaps
              (bus-ui-queue state) queue
              (bus-ui-agents state) agents
              (bus-ui-tools state) tools
              (bus-ui-events state) events
              ;; Pre-cached rail badge string (0 B in badge-fn!)
              (bus-ui-rail-badge state)
              (cond ((plusp blocked-n) (format nil "!~D" blocked-n))
                    ((plusp (length queue)) (format nil "~D" (length queue)))
                    (t nil)))
        ;; Update header MCP LED pill
        (let ((led (bus-ui-led-widget state)))
          (when led
            (setf (led-online-p led) online-p
                  (led-alert-p led) (plusp blocked-n)
                  (led-caption led)
                  (format nil "MCP: ~A · ~D tool~:P · ~D agent~:P"
                          (if online-p "ONLINE" "STOPPED")
                          (length all-tools)
                          (length agents)))
            (generix.ui:ui-invalidate led)))
        ;; Update View 1: Merge Train queue
        (let ((mq (bus-ui-mq-list state))
              (prev-id (let ((v (and (bus-ui-mq-list state) (generix.ui:ui-value (bus-ui-mq-list state)))))
                         (and v (train-entry-id v)))))
          (when mq
            (setf (mq-entries mq) queue)
            (setf (generix.ui:ui-value mq)
                  (or (and prev-id (find prev-id queue :key #'train-entry-id :test #'equal))
                      (first queue)))
            (generix.ui:ui-invalidate mq)))
        (when (bus-ui-mq-section-bar state)
          (setf (section-bar-badge (bus-ui-mq-section-bar state))
                (format nil "~D QUEUED~[~:; · ~D BLOCKED~]" (length queue) blocked-n blocked-n)
                (section-bar-badge-role (bus-ui-mq-section-bar state))
                (if (plusp blocked-n) :err :kw)))
        (%bus-update-mq-detail state)
        (%bus-update-radar state)
        ;; Update View 1: Active Repo Worktrees table
        (let ((wt-tbl (bus-ui-wt-table state))
              (prev-wt (let ((v (and (bus-ui-wt-table state) (generix.ui:ui-value (bus-ui-wt-table state)))))
                         (and v (wt-path v)))))
          (when wt-tbl
            (setf (generix.ui:ui-rows wt-tbl)
                  (mapcar (lambda (wt)
                            (let ((touched (wt-touched-files wt)))
                              (list wt
                                    (%bus-basename (wt-path wt))
                                    (if (wt-main-p wt)
                                        (concatenate 'string (or (wt-branch wt) "main") " [MAIN]")
                                        (or (wt-branch wt) "-"))
                                    (%bus-short-sha (wt-head-sha wt))
                                    (format nil "~D" (or (wt-dirty-count wt) 0))
                                    (if touched
                                        (generix.canvas:truncate-text (format nil "~{~A~^, ~}" touched) 46)
                                        "(clean)"))))
                          worktrees))
            (setf (generix.ui:ui-value wt-tbl)
                  (or (and prev-wt (find prev-wt worktrees :key #'wt-path :test #'equal))
                      (find-if-not #'wt-main-p worktrees)
                      (first worktrees)))))
        (when (bus-ui-wt-section-bar state)
          (setf (section-bar-badge (bus-ui-wt-section-bar state))
                (format nil "~A · ~D WT" (%bus-basename (or repo "repo")) (length worktrees))
                (section-bar-badge-role (bus-ui-wt-section-bar state)) :num))
        ;; Update View 2: Agents & Sessions
        (let ((ag-tbl (bus-ui-agents-table state))
              (prev-ag (let ((v (and (bus-ui-agents-table state) (generix.ui:ui-value (bus-ui-agents-table state)))))
                         (and v (agent-id v))))
              (working-n (count :working agents :key #'agent-state))
              (attn-n (count-if (lambda (a) (member (agent-state a) '(:blocked :waiting))) agents))
              (idle-n (count :idle agents :key #'agent-state)))
          (when (bus-ui-agents-summary-label state)
            (setf (generix.ui:ui-label-text (bus-ui-agents-summary-label state))
                  (format nil "Total: ~D   |   Working: ~D   |   Blocked/Waiting: ~D   |   Idle: ~D"
                          (length agents) working-n attn-n idle-n)))
          (when ag-tbl
            (setf (generix.ui:ui-rows ag-tbl)
                  (mapcar (lambda (a)
                            (list a
                                  (%bus-kw-label (agent-harness a) "MCP")
                                  (or (agent-name a) (agent-id a) "-")
                                  (%bus-kw-label (agent-state a) "IDLE")
                                  (or (agent-branch a) "-")
                                  (%bus-basename (agent-worktree a))
                                  (%bus-kw-label (agent-source a) "MCP")))
                          agents))
            (setf (generix.ui:ui-value ag-tbl)
                  (or (and prev-ag (find prev-ag agents :key #'agent-id :test #'equal))
                      (first agents)))))
        (%bus-update-agent-inspector state)
        ;; Update View 3: MCP Bus & Tap
        (when (bus-ui-mcp-socket-label state)
          (setf (generix.ui:ui-label-text (bus-ui-mcp-socket-label state))
                (format nil "SOCK: ~A" (or (ignore-errors (agent-bus-socket-path)) "(unset)"))))
        (when (bus-ui-mcp-toggle-btn state)
          (setf (generix.ui:ui-label-text (bus-ui-mcp-toggle-btn state))
                (if online-p "Stop MCP" "Start MCP")))
        (%bus-sync-ns-buttons state)
        (let ((t-tbl (bus-ui-tools-table state))
              (prev-tn (let ((v (and (bus-ui-tools-table state) (generix.ui:ui-value (bus-ui-tools-table state)))))
                         (and v (bus-tool-name v)))))
          (when t-tbl
            (setf (generix.ui:ui-rows t-tbl)
                  (mapcar (lambda (tool)
                            (list tool
                                  (or (bus-tool-name tool) "-")
                                  (or (bus-tool-namespace tool) "sys")
                                  (format nil "~D" (or (bus-tool-call-count tool) 0))
                                  (generix.canvas:truncate-text (or (bus-tool-description tool) "") 54)))
                          tools))
            (setf (generix.ui:ui-value t-tbl)
                  (or (and prev-tn (find prev-tn tools :key #'bus-tool-name :test #'equal))
                      (first tools)))))
        (when (bus-ui-tools-section-bar state)
          (setf (section-bar-badge (bus-ui-tools-section-bar state))
                (format nil "~D / ~D" (length tools) (length all-tools))
                (section-bar-badge-role (bus-ui-tools-section-bar state)) :kw))
        (%bus-update-tool-detail state)
        (let ((tap (bus-ui-tap-list state))
              (prev-ev (let ((v (and (bus-ui-tap-list state) (generix.ui:ui-value (bus-ui-tap-list state)))))
                         (and v (bus-event-id v)))))
          (when tap
            (setf (tap-events tap) events)
            (setf (generix.ui:ui-value tap)
                  (or (and prev-ev (find prev-ev events :key #'bus-event-id :test #'equal))
                      (first events)))
            (generix.ui:ui-invalidate tap)))
        (when (bus-ui-tap-section-bar state)
          (setf (section-bar-badge (bus-ui-tap-section-bar state))
                (format nil "~D EVENT~:P" (length events))
                (section-bar-badge-role (bus-ui-tap-section-bar state)) :num))
        (%bus-update-tap-detail state)
        ;; Rail activity LED when not currently viewing :agent-bus
        (unless (eq (generix.workbench:workbench-mode app) :agent-bus)
          (generix.workbench:set-mode-led
           app :agent-bus
           (cond ((plusp blocked-n) #xF25567FF)
                 ((plusp overlap-n) #xF5B942FF)
                 (online-p #x52D17AFF)
                 (t nil))))
        (generix.ui:ui-invalidate (generix.ui:ui-app-root app) :layout t)
        state))))

(defun agent-bus-select-subview (app subview)
  "Switch the Agent Bus mode in APP to :MERGE-TRAIN, :AGENTS, or :MCP-TAP."
  (check-type subview (member :merge-train :agents :mcp-tap))
  (let ((state (agent-bus-ui-state app)))
    (when state
      (setf (bus-ui-subview state) subview)
      (%bus-sync-subview-buttons state)
      (%bus-play-sound :click)
      (generix.ui:ui-invalidate (generix.ui:ui-app-root app) :layout t)
      subview)))

;;; ---------------------------------------------------------------------------
;;; 4. Merge Train, Agents & MCP Action Handlers
;;; ---------------------------------------------------------------------------

(defun %bus-selected-queue-entry (state)
  (and (bus-ui-mq-list state) (generix.ui:ui-value (bus-ui-mq-list state))))

(defun %bus-action-claim-next (app)
  (let* ((state (agent-bus-ui-state app))
         (repo (and state (%bus-active-repo state))))
    (when (and state repo)
      (let ((claimed (handler-case (merge-queue-claim-next repo)
                       (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
        (if claimed
            (progn
              (%bus-set-feedback state
                                 (format nil "Claimed ~A (~A) as ACTIVE on Merge Train."
                                         (train-entry-branch claimed) (train-entry-id claimed))
                                 :ok)
              (%bus-play-sound :click))
            (%bus-set-feedback state "No eligible queued entry available to claim." :warn))
        (agent-bus-refresh-ui app :scan-git-p nil)))))

(defun %bus-action-promote (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (let ((ok (handler-case (merge-queue-promote (train-entry-id entry))
                      (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
            (%bus-set-feedback state
                               (if ok
                                   (format nil "Promoted ~A up in Merge Train." (train-entry-branch entry))
                                   (format nil "~A is already at the head of the queue." (train-entry-branch entry)))
                               (if ok :ok :muted))
            (%bus-play-sound :click)
            (agent-bus-refresh-ui app :scan-git-p nil))
          (%bus-set-feedback state "Select a Merge Train entry to promote." :warn)))))

(defun %bus-action-demote (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (let ((ok (handler-case (merge-queue-demote (train-entry-id entry))
                      (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
            (%bus-set-feedback state
                               (if ok
                                   (format nil "Demoted ~A down in Merge Train." (train-entry-branch entry))
                                   (format nil "~A is already at the tail of the queue." (train-entry-branch entry)))
                               (if ok :ok :muted))
            (%bus-play-sound :click)
            (agent-bus-refresh-ui app :scan-git-p nil))
          (%bus-set-feedback state "Select a Merge Train entry to demote." :warn)))))

(defun %bus-action-toggle-hold (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (let ((updated (handler-case (merge-queue-toggle-hold (train-entry-id entry))
                           (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
            (when updated
              (%bus-set-feedback state
                                 (format nil "~A is now ~A."
                                         (train-entry-branch updated)
                                         (%bus-kw-label (train-entry-status updated)))
                                 (if (eq :held (train-entry-status updated)) :warn :ok)))
            (%bus-play-sound :click)
            (agent-bus-refresh-ui app :scan-git-p nil))
          (%bus-set-feedback state "Select a Merge Train entry to hold or resume." :warn)))))

(defun %bus-action-rebase (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (multiple-value-bind (ok msg)
              (handler-case (merge-queue-rebase-entry (train-entry-id entry))
                (error (c) (values nil (princ-to-string c))))
            (%bus-set-feedback state
                               (or msg (if ok
                                           (format nil "Rebased ~A onto main." (train-entry-branch entry))
                                           (format nil "Rebase blocked for ~A." (train-entry-branch entry))))
                               (if ok :ok :err))
            (%bus-play-sound :click)
            (agent-bus-refresh-ui app :scan-git-p nil))
          (%bus-set-feedback state "Select a Merge Train entry to rebase onto main." :warn)))))

(defun %bus-action-merge-confirm (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (let ((eid (train-entry-id entry))
                (branch (train-entry-branch entry))
                (banner (bus-ui-confirm-banner state)))
            (generix.ui:banner-open
             banner
             (format nil "Merge branch \"~A\" into main?" branch)
             :input-p nil
             :confirm-label "Merge -> main"
             :on-confirm
             (lambda (txt)
               (declare (ignore txt))
               (multiple-value-bind (ok msg)
                   (handler-case (merge-queue-merge-entry eid)
                     (error (c) (values nil (princ-to-string c))))
                 (%bus-set-feedback state
                                    (or msg (if ok
                                                (format nil "Merged ~A into main." branch)
                                                (format nil "Merge failed for ~A." branch)))
                                    (if ok :ok :err))
                 (%bus-play-sound :click)
                 (agent-bus-refresh-ui app :scan-git-p nil)))))
          (%bus-set-feedback state "Select a Merge Train entry to merge into main." :warn)))))

(defun %bus-action-remove (app)
  (let* ((state (agent-bus-ui-state app))
         (entry (and state (%bus-selected-queue-entry state))))
    (when state
      (if entry
          (let ((branch (train-entry-branch entry))
                (ok (handler-case (merge-queue-remove (train-entry-id entry))
                      (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
            (%bus-set-feedback state
                               (if ok
                                   (format nil "Removed ~A from Merge Train." branch)
                                   (format nil "Could not remove ~A." branch))
                               (if ok :warn :err))
            (%bus-play-sound :click)
            (agent-bus-refresh-ui app :scan-git-p nil))
          (%bus-set-feedback state "Select a Merge Train entry to remove." :warn)))))

(defun %bus-action-enqueue-worktree (app)
  (let* ((state (agent-bus-ui-state app))
         (wt (and state (bus-ui-wt-table state) (generix.ui:ui-value (bus-ui-wt-table state)))))
    (when state
      (cond
        ((null wt)
         (%bus-set-feedback state "Select an active worktree first to enqueue." :warn))
        ((wt-main-p wt)
         (%bus-set-feedback state "Cannot enqueue the primary main checkout." :warn))
        (t
         (let ((entry (handler-case
                          (merge-queue-enqueue (or (wt-repo wt) (%bus-active-repo state))
                                               (wt-path wt)
                                               (wt-branch wt))
                        (error (c) (%bus-set-feedback state (princ-to-string c) :err) nil))))
           (when entry
             (%bus-set-feedback state
                                (format nil "Enqueued ~A onto Merge Train (~A)."
                                        (wt-branch wt) (train-entry-id entry))
                                :ok)
             (%bus-play-sound :click)
             (agent-bus-refresh-ui app :scan-git-p nil))))))))

(defun %bus-action-toggle-mcp (app)
  (let ((state (agent-bus-ui-state app)))
    (when state
      (handler-case
          (if (agent-bus-running-p)
              (progn
                (stop-agent-bus-server)
                (%bus-set-feedback state "Stopped Global Generix MCP Switchboard." :warn))
              (progn
                (start-agent-bus-server)
                (%bus-set-feedback state
                                   (format nil "Listening on ~A" (agent-bus-socket-path))
                                   :ok)))
        (error (c) (%bus-set-feedback state (princ-to-string c) :err)))
      (%bus-play-sound :click)
      (agent-bus-refresh-ui app :scan-git-p nil))))

(defun %bus-action-set-ns (app ns)
  (let ((state (agent-bus-ui-state app)))
    (when state
      (setf (bus-ui-ns-filter state) ns)
      (%bus-play-sound :click)
      (agent-bus-refresh-ui app :scan-git-p nil))))

(defun %bus-action-jump-agent-to-train (app)
  (let* ((state (agent-bus-ui-state app))
         (ag (and state (bus-ui-agents-table state) (generix.ui:ui-value (bus-ui-agents-table state)))))
    (when state
      (agent-bus-select-subview app :merge-train)
      (when (and ag (bus-ui-mq-list state))
        (let ((hit (find-if (lambda (e)
                              (or (and (agent-id ag) (equal (agent-id ag) (train-entry-agent-id e)))
                                  (and (agent-branch ag) (equal (agent-branch ag) (train-entry-branch e)))))
                            (bus-ui-queue state))))
          (when hit
            (setf (generix.ui:ui-value (bus-ui-mq-list state)) hit)
            (%bus-update-mq-detail state)
            (generix.ui:ui-invalidate (bus-ui-mq-list state))
            (%bus-set-feedback state
                               (format nil "Focused Merge Train entry for ~A (~A)."
                                       (or (agent-name ag) (agent-id ag)) (train-entry-branch hit))
                               :kw)))))))

;;; ---------------------------------------------------------------------------
;;; 5. Super-Workbench Mode Builders, Polling (0 B Idle) & Registration
;;; ---------------------------------------------------------------------------

(defun %bus-btn (id label fn &key primary (enabled-p t))
  (make-instance 'generix.ui:ui-button
    :id id :text label :primary primary :enabled-p enabled-p
    :action (lambda (n) (declare (ignore n)) (funcall fn))))

(defun %bus-scroller (child &key (weight 1) (min-h 90))
  (make-instance 'generix.ui:ui-scroll-view :weight weight :min-h min-h :children (list child)))

(defun build-agent-bus-header (app)
  (let* ((state (%ensure-bus-ui-state app))
         (b-merge  (%bus-btn :bus-tab-merge  "Merge Train"       (lambda () (agent-bus-select-subview app :merge-train))))
         (b-agents (%bus-btn :bus-tab-agents "Agents & Sessions" (lambda () (agent-bus-select-subview app :agents))))
         (b-mcp    (%bus-btn :bus-tab-mcp    "MCP Bus & Tap"     (lambda () (agent-bus-select-subview app :mcp-tap))))
         (led      (make-instance 'bus-status-led :id :bus-mcp-led :caption "MCP: STOPPED"))
         (b-ref    (%bus-btn :bus-refresh    "Refresh"
                             (lambda ()
                               (%bus-play-sound :click)
                               (agent-bus-refresh-ui app :refresh-proc-p t :scan-git-p t)
                               (%bus-set-feedback state "Refreshed worktrees, agents, tools, and events." :ok)))))
    (setf (bus-ui-tab-merge-btn state) b-merge
          (bus-ui-tab-agents-btn state) b-agents
          (bus-ui-tab-mcp-btn state) b-mcp
          (bus-ui-led-widget state) led)
    (%bus-sync-subview-buttons state)
    (make-instance 'generix.ui:ui-hstack :padding 0 :gap 4
      :children (list b-merge b-agents b-mcp led b-ref))))

(defun %build-merge-train-view (app state)
  (let* ((mq-bar (make-instance 'bus-section-bar :id :bus-mq-bar
                   :title "ORDERED MERGE TRAIN" :badge "0 QUEUED" :badge-role :kw))
         (mq-list (make-instance 'bus-merge-queue :id :bus-merge-queue
                    :action (lambda (n) (declare (ignore n)) (%bus-update-mq-detail state))
                    :on-inspect (lambda (obj) (%bus-inspect-in-workbench app obj))))
         (mq-detail (make-instance 'generix.ui:ui-label :id :bus-mq-detail
                      :font :mono-small :color-role :well :text "" :weight 1))
         (mq-toolbar (make-instance 'generix.ui:ui-hstack :raised-p t :gap 4 :padding 4
                       :children
                       (list (%bus-btn :bus-btn-claim   "Claim Next"    (lambda () (%bus-action-claim-next app)) :primary t)
                             (%bus-btn :bus-btn-promote "Promote ^"     (lambda () (%bus-action-promote app)))
                             (%bus-btn :bus-btn-demote  "Demote v"      (lambda () (%bus-action-demote app)))
                             (%bus-btn :bus-btn-hold    "Hold / Resume" (lambda () (%bus-action-toggle-hold app)))
                             (%bus-btn :bus-btn-rebase  "Rebase main"   (lambda () (%bus-action-rebase app)))
                             (%bus-btn :bus-btn-merge   "Merge -> main" (lambda () (%bus-action-merge-confirm app)))
                             (%bus-btn :bus-btn-remove  "Remove"        (lambda () (%bus-action-remove app))))))
         (top-pane (make-instance 'generix.ui:ui-vstack :gap 4 :padding 2 :min-h 170
                     :children
                     (list mq-bar
                           mq-toolbar
                           (%bus-scroller mq-list :weight 1 :min-h 100)
                           (make-instance 'generix.ui:ui-hstack :well-p t :padding 4 :gap 4
                             :children (list mq-detail)))))
         ;; Bottom-left: File-Overlap Conflict Radar (dark sunken well)
         (radar-bar (make-instance 'bus-section-bar :id :bus-radar-bar
                      :title "FILE-OVERLAP CONFLICT RADAR" :badge "CLEAR" :badge-role :ok))
         (radar-box (make-instance 'generix.ui:ui-vstack :id :bus-radar-box :well-p t :gap 4 :padding 6))
         (radar-pane (make-instance 'generix.ui:ui-vstack :gap 4 :padding 2 :min-w 260
                       :children (list radar-bar (%bus-scroller radar-box :weight 1 :min-h 110))))
         ;; Bottom-right: Active Repo Worktrees + 1-click Enqueue
         (wt-bar (make-instance 'bus-section-bar :id :bus-wt-bar
                   :title "ACTIVE REPO WORKTREES" :badge "0 WT" :badge-role :num))
         (wt-tbl (make-instance 'generix.ui:ui-table :id :bus-worktrees-table
                   :headers '("Worktree" "Branch" "SHA" "Dirty" "Touched")
                   :column-weights '(3 3 2 1 4)))
         (wt-toolbar (make-instance 'generix.ui:ui-hstack :raised-p t :gap 4 :padding 4
                       :children
                       (list (%bus-btn :bus-btn-enqueue "+ Enqueue Selected"
                                       (lambda () (%bus-action-enqueue-worktree app)) :primary t)
                             (%bus-btn :bus-btn-inspect-wt "Inspect Worktree"
                                       (lambda () (%bus-inspect-in-workbench app (generix.ui:ui-value wt-tbl)))))))
         (wt-pane (make-instance 'generix.ui:ui-vstack :gap 4 :padding 2 :min-w 300
                    :children (list wt-bar wt-toolbar (%bus-scroller wt-tbl :weight 1 :min-h 110))))
         (bottom-split (make-instance 'generix.ui:ui-split-pane :orientation :horizontal
                         :sash-position 440 :min-h 150
                         :children (list radar-pane wt-pane)))
         (main-split (make-instance 'generix.ui:ui-split-pane :orientation :vertical
                       :sash-position 270 :weight 1
                       :children (list top-pane bottom-split))))
    (setf (bus-ui-mq-section-bar state) mq-bar
          (bus-ui-mq-list state) mq-list
          (bus-ui-mq-detail-label state) mq-detail
          (bus-ui-radar-section-bar state) radar-bar
          (bus-ui-radar-list-box state) radar-box
          (bus-ui-wt-section-bar state) wt-bar
          (bus-ui-wt-table state) wt-tbl)
    (make-instance 'generix.ui:ui-vstack :id :bus-view-merge-train :padding 0 :gap 4 :weight 1
      :children (list main-split))))

(defun %build-agents-view (app state)
  (let* ((sum-lbl (make-instance 'generix.ui:ui-label :id :bus-agents-summary
                    :font :mono-small :color-role :kw :text "Total: 0" :weight 1))
         (top-bar (make-instance 'generix.ui:ui-hstack :raised-p t :gap 6 :padding 4
                    :children
                    (list (make-instance 'generix.ui:ui-hstack :well-p t :padding 3 :weight 1
                            :children (list sum-lbl))
                          (%bus-btn :bus-btn-scan-proc "Scan /proc Harnesses"
                                    (lambda ()
                                      (%bus-play-sound :click)
                                      (agent-bus-refresh-ui app :refresh-proc-p t :scan-git-p nil)
                                      (%bus-set-feedback state "Scanned local /proc agent harnesses." :ok))))))
         (ag-tbl (make-instance 'generix.ui:ui-table :id :bus-agents-table
                   :headers '("Harness" "Name / ID" "State" "Branch" "Worktree" "Source")
                   :column-weights '(2 3 2 3 2 1)
                   :action (lambda (n) (declare (ignore n)) (%bus-update-agent-inspector state))))
         (ins-title  (make-instance 'generix.ui:ui-label :font :ui-bold :color-role :kw :text ""))
         (ins-meta   (make-instance 'generix.ui:ui-label :font :mono-small :color-role :well :text ""))
         (ins-repo   (make-instance 'generix.ui:ui-label :font :mono-small :color-role :num :text ""))
         (ins-branch (make-instance 'generix.ui:ui-label :font :mono-small :color-role :ok :text ""))
         (ins-cwd    (make-instance 'generix.ui:ui-label :font :mono-small :color-role :muted :text ""))
         (ins-detail (make-instance 'generix.ui:ui-label :font :mono-small :color-role :well :text ""))
         (s2-btn (%bus-btn :bus-btn-focus-side2 "Focus in SIDE2"
                           (lambda ()
                             (let ((cmd (generix.protocol:find-command 'generix.protocol:open-side2-mission-control)))
                               (when cmd (generix.protocol:invoke-command 'generix.protocol:open-side2-mission-control nil))))
                           :enabled-p nil))
         (ins-actions (make-instance 'generix.ui:ui-hstack :raised-p t :gap 4 :padding 4
                        :children
                        (list (%bus-btn :bus-btn-inspect-agent "Inspect Object"
                                        (lambda ()
                                          (let ((ag (generix.ui:ui-value ag-tbl)))
                                            (when ag (%bus-inspect-in-workbench app ag))))
                                        :primary t)
                              (%bus-btn :bus-btn-jump-train "Jump to Merge Train"
                                        (lambda () (%bus-action-jump-agent-to-train app)))
                              s2-btn)))
         (ins-pane (make-instance 'generix.ui:ui-vstack :gap 6 :padding 2 :min-w 280
                     :children
                     (list (make-instance 'bus-section-bar :title "AGENT INSPECTOR" :badge "LIVE" :badge-role :ok)
                           (make-instance 'generix.ui:ui-vstack :well-p t :gap 4 :padding 8 :weight 1
                             :children (list ins-title ins-meta ins-repo ins-branch ins-cwd ins-detail))
                           ins-actions)))
         (split (make-instance 'generix.ui:ui-split-pane :orientation :horizontal
                  :sash-position 560 :weight 1
                  :children (list (%bus-scroller ag-tbl :weight 1) ins-pane))))
    (setf (bus-ui-agents-summary-label state) sum-lbl
          (bus-ui-agents-table state) ag-tbl
          (bus-ui-agent-ins-title state) ins-title
          (bus-ui-agent-ins-meta state) ins-meta
          (bus-ui-agent-ins-repo state) ins-repo
          (bus-ui-agent-ins-branch state) ins-branch
          (bus-ui-agent-ins-cwd state) ins-cwd
          (bus-ui-agent-ins-detail state) ins-detail
          (bus-ui-agent-side2-btn state) s2-btn)
    (make-instance 'generix.ui:ui-vstack :id :bus-view-agents :padding 0 :gap 4 :weight 1 :visible-p nil
      :children (list top-bar split))))

(defun %build-mcp-tap-view (app state)
  (let* ((sock-lbl (make-instance 'generix.ui:ui-label :id :bus-mcp-socket
                     :font :mono-small :color-role :kw :text "SOCK: -" :weight 1))
         (toggle-btn (%bus-btn :bus-btn-mcp-toggle "Start MCP"
                               (lambda () (%bus-action-toggle-mcp app)) :primary t))
         (ns-all   (%bus-btn :bus-ns-all   "All"   (lambda () (%bus-action-set-ns app nil))))
         (ns-sys   (%bus-btn :bus-ns-sys   "sys"   (lambda () (%bus-action-set-ns app "sys"))))
         (ns-bus   (%bus-btn :bus-ns-bus   "bus"   (lambda () (%bus-action-set-ns app "bus"))))
         (ns-merge (%bus-btn :bus-ns-merge "merge" (lambda () (%bus-action-set-ns app "merge"))))
         (ns-wb    (%bus-btn :bus-ns-wb    "wb"    (lambda () (%bus-action-set-ns app "wb"))))
         (top-bar (make-instance 'generix.ui:ui-hstack :raised-p t :gap 6 :padding 4
                    :children
                    (list toggle-btn
                          (make-instance 'generix.ui:ui-hstack :well-p t :padding 3 :weight 1
                            :children (list sock-lbl))
                          (make-instance 'generix.ui:ui-label :text "NS:" :font :ui-bold)
                          ns-all ns-sys ns-bus ns-merge ns-wb)))
         ;; Left: Registered MCP Tools Table
         (tools-bar (make-instance 'bus-section-bar :id :bus-tools-bar
                      :title "REGISTERED MCP TOOLS" :badge "0 / 0" :badge-role :kw))
         (tools-tbl (make-instance 'generix.ui:ui-table :id :bus-tools-table
                      :headers '("Tool" "NS" "Calls" "Description")
                      :column-weights '(3 1 1 5)
                      :action (lambda (n) (declare (ignore n)) (%bus-update-tool-detail state))))
         (tool-det (make-instance 'generix.ui:ui-label :id :bus-tool-detail
                     :font :mono-small :color-role :well :text "" :weight 1))
         (tools-pane (make-instance 'generix.ui:ui-vstack :gap 4 :padding 2 :min-w 300
                       :children
                       (list tools-bar
                             (%bus-scroller tools-tbl :weight 1)
                             (make-instance 'generix.ui:ui-hstack :well-p t :padding 4
                               :children (list tool-det)))))
         ;; Right: Live Bus Event Tap Oscilloscope
         (tap-bar (make-instance 'bus-section-bar :id :bus-tap-bar
                    :title "LIVE BUS EVENT TAP" :badge "0 EVENTS" :badge-role :num))
         (tap-list (make-instance 'bus-event-tap :id :bus-event-tap
                     :action (lambda (n)
                               (declare (ignore n))
                               (%bus-update-tap-detail state))))
         (tap-det (make-instance 'generix.ui:ui-label :id :bus-tap-detail
                    :font :mono-small :color-role :well :text "" :weight 1))
         (tap-toolbar (make-instance 'generix.ui:ui-hstack :raised-p t :gap 4 :padding 4
                        :children
                        (list (%bus-btn :bus-btn-clear-tap "Clear Tap"
                                        (lambda ()
                                          (ignore-errors (bus-clear-events))
                                          (%bus-play-sound :click)
                                          (agent-bus-refresh-ui app :scan-git-p nil)
                                          (%bus-set-feedback state "Cleared Bus Event Tap." :muted)))
                              (%bus-btn :bus-btn-inspect-event "Inspect Event"
                                        (lambda ()
                                          (let ((ev (generix.ui:ui-value tap-list)))
                                            (when ev (%bus-inspect-in-workbench app ev)))))
                              (%bus-btn :bus-btn-inspect-tool "Inspect Tool"
                                        (lambda ()
                                          (let ((tool (generix.ui:ui-value tools-tbl)))
                                            (when tool (%bus-inspect-in-workbench app tool))))))))
         (tap-pane (make-instance 'generix.ui:ui-vstack :gap 4 :padding 2 :min-w 300
                     :children
                     (list tap-bar
                           tap-toolbar
                           (%bus-scroller tap-list :weight 1)
                           (make-instance 'generix.ui:ui-hstack :well-p t :padding 4
                             :children (list tap-det)))))
         (split (make-instance 'generix.ui:ui-split-pane :orientation :horizontal
                  :sash-position 500 :weight 1
                  :children (list tools-pane tap-pane))))
    (setf (bus-ui-mcp-socket-label state) sock-lbl
          (bus-ui-mcp-toggle-btn state) toggle-btn
          (bus-ui-ns-btn-all state) ns-all
          (bus-ui-ns-btn-sys state) ns-sys
          (bus-ui-ns-btn-bus state) ns-bus
          (bus-ui-ns-btn-merge state) ns-merge
          (bus-ui-ns-btn-wb state) ns-wb
          (bus-ui-tools-section-bar state) tools-bar
          (bus-ui-tools-table state) tools-tbl
          (bus-ui-tool-detail-label state) tool-det
          (bus-ui-tap-section-bar state) tap-bar
          (bus-ui-tap-list state) tap-list
          (bus-ui-tap-detail-label state) tap-det)
    (make-instance 'generix.ui:ui-vstack :id :bus-view-mcp-tap :padding 0 :gap 4 :weight 1 :visible-p nil
      :children (list top-bar split))))

(defun build-agent-bus-body (app)
  (let* ((state (%ensure-bus-ui-state app))
         (confirm (make-instance 'generix.ui:ui-confirm-banner :id :bus-confirm-banner))
         (fb-lbl  (make-instance 'generix.ui:ui-label :id :bus-feedback
                    :font :mono-small :color-role :well
                    :text "Agent Bus & Merge Master ready. Select a worktree or queue entry." :weight 1))
         (v-merge  (%build-merge-train-view app state))
         (v-agents (%build-agents-view app state))
         (v-mcp    (%build-mcp-tap-view app state)))
    (setf (bus-ui-confirm-banner state) confirm
          (bus-ui-feedback-label state) fb-lbl
          (bus-ui-view-merge-train state) v-merge
          (bus-ui-view-agents state) v-agents
          (bus-ui-view-mcp-tap state) v-mcp)
    (%bus-sync-subview-buttons state)
    (make-instance 'generix.ui:ui-vstack :id :bus-mode-root :padding 2 :gap 4 :weight 1
      :children (list confirm
                      v-merge
                      v-agents
                      v-mcp
                      (make-instance 'generix.ui:ui-hstack :well-p t :padding 4 :gap 4
                        :children (list fb-lbl))))))

(defun enter-agent-bus-mode (app)
  (let ((state (%ensure-bus-ui-state app)))
    (setf (bus-ui-next-poll-ticks state)
          (+ (get-internal-real-time) (* 2 internal-time-units-per-second)))
    (agent-bus-refresh-ui app
                          :refresh-proc-p (not (null generix.settings:*auto-save-config-p*))
                          :scan-git-p (null (bus-ui-worktrees state)))))

(defun agent-bus-rail-badge (app)
  "Return cached rail badge string or NIL with strictly 0 B allocation."
  (let ((state (gethash app *agent-bus-states*)))
    (and state (bus-ui-rail-badge state))))

(defun poll-agent-bus-mode (app)
  "Throttled interactive poller for :AGENT-BUS mode.
Allocates strictly 0 B in headless tests and on non-tick frames."
  (when generix.settings:*auto-save-config-p*
    (let ((state (gethash app *agent-bus-states*)))
      (when state
        (let ((now (get-internal-real-time))
              (due (bus-ui-next-poll-ticks state)))
          (when (>= now due)
            (setf (bus-ui-next-poll-ticks state)
                  (+ now (* 2 internal-time-units-per-second)))
            (agent-bus-refresh-ui app :refresh-proc-p nil :scan-git-p nil))))))
  nil)

(generix.protocol:define-command open-agent-bus ((target generix.protocol:presentation-object)) ()
  "Open the Agent Bus & Merge Master mode in Super-Workbench."
  (generix.workbench::open-mode target :agent-bus))

(generix.workbench:define-workbench-mode :agent-bus
  :label "Agent Bus"
  :order 42
  :key-chord "Ctrl+9"
  :icon :fleet
  :badge-fn #'agent-bus-rail-badge
  :description "Ctrl+9 · Global MCP Switchboard, Agents & Merge Master Worktree Train"
  :header-builder #'build-agent-bus-header
  :body-builder   #'build-agent-bus-body
  :on-enter       #'enter-agent-bus-mode
  :poll-fn        #'poll-agent-bus-mode)
