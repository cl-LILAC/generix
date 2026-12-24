(in-package #:generix.side2-ui)

(export 'open-side2-mission-control :generix.side2)
(export '(make-side2-workbench-view side2-workbench-badge side2-workbench-poll
          side2-terminal-focused-p set-side2-terminal-focus toggle-side2-terminal-focus
          *side2-terminal-font-size*
          side2-terminal-font-size set-side2-terminal-font-size zoom-side2-terminal
          side2-compact-chrome-p set-side2-compact-chrome toggle-side2-compact-chrome
          side2-active-view set-side2-active-view
          side2-scope-target set-side2-scope-target clear-side2-scope
          side2-nav-open-p set-side2-nav-open toggle-side2-nav
          *side2-open-file-fn* side2-terminal-path-at-cell
          side2-terminal-view-mode set-side2-terminal-view-mode
          side2-prompt-sheet-visible-p side2-hide-prompt-sheet
          side2-show-prompt-sheet side2-toggle-prompt-sheet
          side2-add-shell-in-active-tab side2-next-shell-in-tab side2-prev-shell-in-tab
          parse-transcript-jsonl
          chat-message chat-message-role chat-message-text
          chat-message-tool-name chat-message-tool-detail chat-message-file-refs
          chat-message-model chat-message-tool-args chat-message-tool-output
          chat-message-tool-diff chat-message-tool-error-p chat-message-turn-index
          chat-message-images))

(defvar *badge-generation* -1)
(defvar *workbench-badge* "OFF")

(defun side2-workbench-badge ()
  "Return the cached rail label. Only a model change requires a new summary."
  (let ((generation (side2-model-generation)))
    (unless (= generation *badge-generation*)
      (multiple-value-bind (blocked working idle prompts link) (side2-agent-summary)
        (declare (ignore idle))
        (let ((asking (count-if #'side2-agent-question-pending-p (side2-all-agents))))
          (setf *workbench-badge* (cond ((plusp blocked) (format nil "~D BLK" blocked))
                                        ((plusp prompts) (format nil "~D ASK" prompts))
                                        ((plusp asking) (format nil "~D ASK" asking))
                                        ((plusp working) (format nil "~D RUN" working))
                                        ((eq link :connected) "ON")
                                        (t "OFF"))
                *badge-generation* generation)))))
  *workbench-badge*)

;;; Side2 Mission Control: a retained generix.ui view of the side2d object
;;; model, plus the desktop toasts for agents that need the user.
;;;
;;; Everything here runs on the compositor thread. MISSION-CONTROL-SYNC is
;;; called every step and compares one generation counter; the widget tree is
;;; only touched when the model actually changed.
;;;
;;; The Reviewer tab shows one side2d buffer with an agent's proposed hunks in
;;; place. A hunk to a Lisp file can be compiled in a sandbox worker before it
;;; is accepted, and a verified hunk to Generix's own source can be accepted
;;; and loaded into the running image in one step.
;;;
;;; The Terminal tab shows one side2d terminal live. It attaches as an observer,
;;; so the terminal keeps the size side2's own windows gave it unless the user
;;; presses CLAIM SIZE.
;;;
;;; The Hosts bar lists the local side2d and the remote ones side by side, each
;;; with a status light, and adds, reconnects and disconnects remote hosts. The
;;; SYNC ACTIVITIES checkbox in the toolbar pairs side2 Spaces with Activities. The
;;; buttons below the tree edit the workspace of the side2d: they add and close
;;; spaces, tabs and flat shells inside a tab, and switch between shells. The tree
;;; always shows Daemon -> Space -> Tab -> Shell(s) with no split-pane rows.

(defvar *side2-auto-connect* t
  "When true, opening Mission Control with no endpoint configured connects to
the default side2d socket.")

(defun ensure-side2-connection ()
  (when (and *side2-auto-connect* (null (side2-endpoints)))
    (side2-connect))
  (when (and *side2-auto-connect* (generix.side2::side2-hosts-persistence-active-p))
    (ignore-errors (side2-load-saved-hosts)))
  (side2-endpoints))

;;; ---------------------------------------------------------------------------
;;; Attention toasts
;;; ---------------------------------------------------------------------------

(defvar *attention-queue* nil "Model events awaiting SIDE2-FLUSH-ATTENTION, newest first.")

(defun note-side2-event (kind object)
  "Hook for GENERIX.SIDE2: remember events that may deserve a toast."
  (when (member kind '(:agent-blocked :agent-question :agent-finished :prompt-opened :link))
    (pushnew (cons kind object) *attention-queue* :test #'equal)))
(setf *side2-event-hook* 'note-side2-event)

(defun open-mission-control ()
  (ignore-errors (invoke-command 'open-side2-mission-control nil)))

(defun side2-flush-attention ()
  "Turn the events of one poll into toasts. An agent that blocks because it
opened a prompt gets the prompt toast only."
  (when (fboundp 'side2-update-agent-unread-state)
    (funcall 'side2-update-agent-unread-state))
  (let ((events (nreverse (shiftf *attention-queue* nil))))
    (dolist (event events)
      (destructuring-bind (kind . object) event
        (ecase kind
          (:prompt-opened
           (when (side2-prompt-open-p object)
             (let ((agent (side2-prompt-agent object)))
               (push-notification
                :app-name "side2"
                :summary (display-text (format nil "~A asks"
                                               (if agent (side2-agent-name agent) "An agent"))
                                       40)
                :body (display-text (side2-prompt-question object) 90)
                :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))
          (:agent-blocked
           (when (fboundp 'side2-notify-agent-blocked)
             (funcall 'side2-notify-agent-blocked object)))
          (:agent-question
           (when (fboundp 'side2-notify-agent-question)
             (funcall 'side2-notify-agent-question object)))
          (:agent-finished
           (when (fboundp 'side2-notify-agent-finished)
             (funcall 'side2-notify-agent-finished object)))
          (:link
           (when (eq (endpoint-state object) :version-mismatch)
             (push-notification
              :app-name "side2"
              :summary "side2d protocol mismatch"
              :body (display-text (endpoint-message object) 110)
              :urgency :critical :timeout-ms 12000 :action-fn #'open-mission-control))))))
    (and events t)))

;;; ---------------------------------------------------------------------------
;;; Widgets
;;; ---------------------------------------------------------------------------

(defclass mission-control-app (ui-window-app)
  ((widgets :initform (make-hash-table) :reader widgets)
   (generation :initform -1 :accessor seen-generation)
   (prompt :initform nil :accessor selected-prompt)
   (prompt-target :initform nil :accessor prompt-target)
   (prompt-hidden-prompt :initform nil :accessor prompt-hidden-prompt)
   (prompt-hidden-epoch :initform -1 :accessor prompt-hidden-epoch)
   (prompt-hidden-blocked-p :initform nil :accessor prompt-hidden-blocked-p)
   (prompt-force-in-focus-p :initform nil :accessor prompt-force-in-focus-p)
   (prompt-prev-focus :initform nil :accessor prompt-prev-focus)
   (prompt-last-identity :initform nil :accessor prompt-last-identity)
   (prompt-draft :initform nil :accessor prompt-draft)
   (card-key :initform :unset :accessor card-key)
   (chips :initform (make-hash-table) :reader chip-table)
   (auto-expanded :initform (make-hash-table) :reader auto-expanded)
   (note :initform "" :accessor note)
   (on-close :initform nil :accessor on-close)
   ;; Reviewer
   (last-tab :initform -1 :accessor last-tab)
   (review-buffer :initform nil :accessor review-buffer)
   (review-hunk :initform nil :accessor review-hunk)
   (review-key :initform nil :accessor review-key)
   (review-target :initform nil :accessor review-target)
   (review-note :initform "" :accessor review-note)
   (revealed :initform nil :accessor revealed)
   (watched :initform nil :accessor watched-buffers)
   (checks :initform (make-hash-table :test #'eq) :reader checks)
   (last-check :initform nil :accessor last-check)
   (evaluators :initform nil :accessor evaluators)
   (job :initform nil :accessor active-job)
   (job-kind :initform nil :accessor job-kind)
   (job-check :initform nil :accessor job-check)
   (job-state :initform :running :accessor job-state)
   (job-generation :initform 0 :accessor job-generation)
   (closed :initform nil :accessor closed-p)
   ;; Terminal
   (observed-terminal :initform nil :accessor observed-terminal)
   (term-choice :initform nil :accessor term-choice)
   ;; Retain the choice separately while the hub rebuilds the peer's list.
   ;; It is never a target for input, resize, subscriptions or prompt replies.
   (reconnect-choice :initform nil :accessor reconnect-choice)
   (term-note :initform "" :accessor term-note)
   (term-claim :initform nil :accessor term-claim)
   (term-claim-restore :initform nil :accessor term-claim-restore)
   (term-pending-size :initform nil :accessor term-pending-size)
   (term-claimed-size :initform nil :accessor term-claimed-size)
   (term-switch-until :initform nil :accessor term-switch-until)
   (term-focused-p :initform nil :accessor term-focused-p)
   (auto-claim-p :initarg :auto-claim-p :initform nil :accessor auto-claim-p)
   ;; Chrome tightening & Master-Detail navigation
   (compact-chrome-p :initarg :compact-chrome-p :initform nil :accessor compact-chrome-p)
   (layout-bar-open-p :initform nil :accessor layout-bar-open-p)
   (active-view :initform :agents :accessor active-view)
   (view-menu-open-p :initform nil :accessor view-menu-open-p)
   (scope-target :initform nil :accessor scope-target)
   (nav-open-p :initform t :accessor nav-open-p)
   (hosts-drawer-open-p :initform nil :accessor hosts-drawer-open-p)
   ;; Terminal Chat mode
   (term-view-mode :initform :pty :accessor term-view-mode)
   (chat-watch-daemon :initform nil :accessor chat-watch-daemon)
   (chat-watch-terminal :initform nil :accessor chat-watch-terminal)
   (chat-watch-path :initform nil :accessor chat-watch-path)
   (chat-watch-offset :initform 0 :accessor chat-watch-offset)
   (chat-watch-token :initform 0 :accessor chat-watch-token)
   (chat-pending-line :initform "" :accessor chat-pending-line)
   (chat-messages-data :initform nil :accessor chat-messages-data)
   (chat-stream-index :initform nil :accessor chat-stream-index)
   (chat-status-text :initform "" :accessor chat-status-text)
   (chat-prompt-key :initform :unset :accessor chat-prompt-key)
   ;; The engine of the last render, for uploads made between renders.
   (render-engine :initform nil :accessor render-engine)
   ;; Hosts bar and layout buttons
   (host :initform nil :accessor selected-host)
   (host-note :initform "" :accessor host-note)
   (host-chips :initform (make-hash-table :test #'eq) :reader host-chip-table)
   (layout-target :initform nil :accessor layout-target)
   (layout-note :initform "" :accessor layout-note)
   (sync-shown :initform nil :accessor sync-shown)
   ;; Scoped detached window state (see side2-detach.lisp)
   (detach-scope :initarg :detach-scope :initform nil :accessor detach-scope)
   (sidebar-only-p :initarg :sidebar-only-p :initform nil :accessor sidebar-only-p)
   (detach-menu-open-p :initform nil :accessor detach-menu-open-p)
   (detached-window :initform nil :accessor detached-window)
   (owner-window :initform nil :accessor owner-window)
   (last-window-focused-p :initform nil :accessor last-window-focused-p)
   (cached-window-title :initform nil :accessor cached-window-title)
   (cached-detach-banner :initform nil :accessor cached-detach-banner)
   ;; Tree sort/filter & cached age badge state (see side2-cleanup.lisp)
   (tree-sort-mode :initform :default :accessor tree-sort-mode)
   (tree-filter-mode :initform :all :accessor tree-filter-mode)
   (tree-search-query :initform "" :accessor tree-search-query)
   (age-badge-minute-bucket :initform -1 :accessor age-badge-minute-bucket)
   (tree-rows-cache-key :initform nil :accessor tree-rows-cache-key)
   (tree-rows-cache :initform nil :accessor tree-rows-cache)
   ;; Floating in-view Activity/Thinking overlay state (see side2-activity.lisp)
   (activity-overlay-open-p :initform nil :accessor activity-overlay-open-p)
   (activity-overlay-scope :initform :turn :accessor activity-overlay-scope)
   (activity-overlay-prev-focus :initform nil :accessor activity-overlay-prev-focus)
   (activity-overlay-signature :initform :unset :accessor activity-overlay-signature)
   (activity-overlay-widgets :initform (make-hash-table :test #'eq) :reader activity-overlay-widgets)
   (activity-overlay-terminal :initform nil :accessor activity-overlay-terminal)
   (activity-overlay-auto-expanded :initform nil :accessor activity-overlay-auto-expanded))
  (:default-initargs :title "Side2 Mission Control"))

(defun widget (app id) (gethash id (widgets app)))
(defun control (app type id &rest args)
  (setf (gethash id (widgets app)) (apply #'make-instance type :id id args)))

(defclass side2-chrome-bar (ui-hstack)
  ((rule-role :initarg :rule-role :initform :muted :reader chrome-bar-rule-role))
  (:default-initargs :gap 3 :padding 3)
  (:documentation "Horizontal chrome strip painting a crisp 1px ink rule in Chroma Lithograph themes."))

(defmethod ui-render ((node side2-chrome-bar) canvas theme root)
  (when (litho-theme-p theme)
    (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
           (w (ui-w node)) (h (ui-h node))
           (primary (eq (chrome-bar-rule-role node) :hairline)))
      (canvas-fill-rect canvas x y w h
                        (if primary (theme-chrome-base theme) (theme-surface-0 theme)))
      (when (> h 1)
        (canvas-fill-rect canvas x (+ y h -1) w 1
                          (if primary (theme-hairline theme) (theme-rule-muted theme))))))
  (call-next-method))

(defclass side2-chrome-vbar (ui-vstack)
  ((rule-role :initarg :rule-role :initform :muted :reader chrome-bar-rule-role))
  (:documentation "Vertical chrome strip painting a crisp 1px bottom ink rule in Chroma Lithograph themes."))

(defmethod ui-render ((node side2-chrome-vbar) canvas theme root)
  (when (litho-theme-p theme)
    (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
           (w (ui-w node)) (h (ui-h node))
           (primary (eq (chrome-bar-rule-role node) :hairline)))
      (canvas-fill-rect canvas x y w h
                        (if primary (theme-chrome-base theme) (theme-surface-0 theme)))
      (when (> h 1)
        (canvas-fill-rect canvas x (+ y h -1) w 1
                          (if primary (theme-hairline theme) (theme-rule-muted theme))))))
  (call-next-method))

(defclass side2-nav-tree (ui-tree)
  ((owner-app :initarg :owner-app :initform nil :accessor tree-owner-app)
   (spinner-visible :initform nil :accessor tree-spinner-visible-p)
   (spinner-tick :initform -1 :type fixnum :accessor tree-spinner-tick))
  (:documentation "Side2 navigation tree with crisp colored status dots."))

(defmethod ui-handle-key ((node side2-nav-tree) kc ks mods state)
  (if (and (= state 1) (= ks #x2f) (zerop (logand mods #x4c))
           (tree-owner-app node) (fboundp 'open-side2-tree-search))
      (progn (funcall 'open-side2-tree-search (tree-owner-app node)) t)
      (call-next-method)))

(defmethod ui-render :after ((node side2-nav-tree) canvas theme root)
  (when (and (litho-theme-p theme) (table-headers node))
    (let* ((parent (ui-parent node))
           (scroll-p (typep parent 'ui-scroll-view))
           (x (if scroll-p
                  (max (ui-draw-x node root) (ui-draw-x parent root))
                  (ui-draw-x node root)))
           (y (if scroll-p
                  (max (ui-draw-y node root) (ui-draw-y parent root))
                  (ui-draw-y node root)))
           (w (if scroll-p
                  (min (ui-w node) (max 0 (- (ui-w parent) 8)))
                  (ui-w node)))
           (hh (if (fboundp 'side2-tree-row-height)
                   (funcall 'side2-tree-row-height)
                   (ui-control-height)))
           (title (first (table-headers node))))
      (when (and (plusp w) (plusp hh))
        (canvas-fill-rect canvas x y w hh (theme-surface-0 theme))
        (when (> hh 1)
          (canvas-fill-rect canvas x (+ y hh -1) w 1 (theme-rule-muted theme)))
        (when title
          (with-widget-clip (canvas (+ x 4) y (max 0 (- w 8)) hh)
            (canvas-draw-text canvas (if (stringp title) title (princ-to-string title))
                              (+ x 6) (+ y (max 1 (floor (- hh (+ 2 generix.canvas:*ui-font-size*)) 2)))
                              (theme-chrome-muted-fg theme) :font :ui)))))))

(defclass chat-code-label (ui-wrapped-label) ()
  (:default-initargs :font :mono-small :color-role :well)
  (:documentation "Sunken-well monospace wrapped code block used in Side2 Chat mode."))

(defmethod ui-render :before ((node chat-code-label) canvas theme root)
  (let ((x (ui-draw-x node root)) (y (ui-draw-y node root))
        (w (ui-w node)) (h (ui-h node)))
    (canvas-fill-rect canvas x y w h (theme-well-base theme))
    (when (and (litho-theme-p theme) (> w 2) (> h 2))
      (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme)))))

;;; A split that can focus solely on its :first or :second child without
;;; reparenting widgets or losing its user-dragged sash position.
;;; When REOPEN-STRIP-P is true alongside :SECOND, keeps an 8px clickable edge
;;; strip on the left so a collapsed navigation sidebar can be popped back open.
(defclass flex-scroll-view (ui-scroll-view) ()
  (:default-initargs :shrink-p t :min-w 80 :min-h 48)
  (:documentation "Scroll view that reports only its minimum size during measurement so
siblings placed after it in a UI-VSTACK are never starved when content grows tall."))

(defclass collapsible-split (ui-split-pane)
  ((only-child :initform nil :accessor split-only-child)
   (only-cache :initform nil :accessor split-only-cache)
   (reopen-strip-p :initform nil :accessor split-reopen-strip-p)
   (on-reopen :initarg :on-reopen :initform nil :accessor split-on-reopen)))

(defun %split-focused-child (node)
  (case (split-only-child node)
    (:first  (first (ui-children node)))
    (:second (second (ui-children node)))
    (otherwise nil)))

(defmethod ui-active-children ((node collapsible-split))
  (let ((only (%split-focused-child node)))
    (if only
        (let ((cached (split-only-cache node)))
          (unless (and (consp cached) (eq (car cached) only) (null (cdr cached)))
            (setf (split-only-cache node) (list only)))
          (split-only-cache node))
        (call-next-method))))

(defmethod ui-measure ((node collapsible-split) w h)
  (let ((only (%split-focused-child node)))
    (if only
        (multiple-value-bind (cw ch) (ui-measure only w h)
          (values (+ cw (if (and (eq (split-only-child node) :second)
                                 (split-reopen-strip-p node))
                            8 0))
                  ch))
        (call-next-method))))

(defmethod ui-layout ((node collapsible-split) x y w h)
  (let ((only (%split-focused-child node)))
    (if only
        (if (and (eq (split-only-child node) :second)
                 (split-reopen-strip-p node)
                 (> w 16))
            (ui-layout only (+ x 8) y (- w 8) h)
            (ui-layout only x y w h))
        (call-next-method))))

(defmethod ui-render ((node collapsible-split) canvas theme root)
  (let ((only (%split-focused-child node))
        (litho (litho-theme-p theme)))
    (if only
        (progn
          (when (and (eq (split-only-child node) :second)
                     (split-reopen-strip-p node)
                     (> (ui-w node) 8))
            (let ((x (ui-draw-x node root))
                  (y (ui-draw-y node root))
                  (h (ui-h node)))
              (if litho
                  (progn
                    (canvas-fill-rect canvas x y 8 h (theme-surface-0 theme))
                    (canvas-fill-rect canvas (+ x 7) y 1 h (theme-hairline theme))
                    (when (> h 28)
                      (let ((gy (+ y (floor (- h 20) 2))))
                        (canvas-fill-rect canvas (+ x 3) gy 1 20 (theme-rule-muted theme)))))
                  (let ((r (theme-chrome-ramp theme)))
                    (paint-bevel canvas x y 8 h
                                 (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))))))
          (when (ui-visible-p only) (ui-render only canvas theme root)))
        (if litho
            (progn
              (dolist (child (ui-active-children node))
                (when (ui-visible-p child) (ui-render child canvas theme root)))
              (multiple-value-bind (pos size horiz) (generix.ui::split-geometry node)
                (when (plusp size)
                  (let* ((sx (+ (ui-draw-x node root) (if horiz pos 0)))
                         (sy (+ (ui-draw-y node root) (if horiz 0 pos)))
                         (sw (if horiz size (ui-w node)))
                         (sh (if horiz (ui-h node) size)))
                    (canvas-fill-rect canvas sx sy sw sh (theme-surface-0 theme))
                    (if horiz
                        (let ((mid (+ sx (floor size 2))))
                          (canvas-fill-rect canvas mid sy 1 sh (theme-hairline theme))
                          (when (> sh 28)
                            (canvas-fill-rect canvas (max sx (1- mid)) (+ sy (floor (- sh 20) 2))
                                              3 20 (theme-rule-muted theme))))
                        (let ((mid (+ sy (floor size 2))))
                          (canvas-fill-rect canvas sx mid sw 1 (theme-hairline theme))
                          (when (> sw 28)
                            (canvas-fill-rect canvas (+ sx (floor (- sw 20) 2)) (max sy (1- mid))
                                              20 3 (theme-rule-muted theme)))))))))
            (call-next-method)))))

(defmethod ui-handle-pointer ((node collapsible-split) phase x y button mods)
  (if (split-only-child node)
      (when (and (eq phase :press) (= button 272)
                 (eq (split-only-child node) :second)
                 (split-reopen-strip-p node)
                 (<= 0 (- x (ui-x node)) 8)
                 (split-on-reopen node))
        (funcall (split-on-reopen node))
        t)
      (call-next-method)))

;;; Content-sized bottom docked sheet split for Side2 prompts.
;;; Collapses to 0 px with no dead sash strip when hidden/empty, and sizes
;;; automatically to its measured content height (clamped to MAX-PERCENT of
;;; available height) when active.
(defclass side2-prompt-dock-split (collapsible-split)
  ((max-percent :initarg :max-percent :initform 42 :accessor prompt-dock-max-percent)
   (min-sheet-h :initarg :min-sheet-h :initform 60 :accessor prompt-dock-min-height)
   (user-height :initform nil :accessor prompt-dock-user-height))
  (:default-initargs :orientation :vertical
                     :collapse-side :second
                     :hide-sash-when-collapsed-p t
                     :focusable-p nil)
  (:documentation "Vertical split docking the Side2 prompt sheet to the bottom at content-sized height and 0 px when collapsed."))

(defmethod ui-measure ((node side2-prompt-dock-split) w h)
  (if (and (null (split-only-child node)) (split-collapsed-p node))
      (let ((first-child (first (ui-children node))))
        (if first-child (ui-measure first-child w h) (values 0 0)))
      (call-next-method)))

(defmethod ui-layout :before ((node side2-prompt-dock-split) x y w h)
  (declare (ignore x y))
  (when (and (null (split-only-child node))
             (not (split-collapsed-p node))
             (plusp h))
    (let* ((sash (min 8 h))
           (space (max 0 (- h sash)))
           (second-child (second (ui-children node)))
           (content (if (typep second-child 'ui-scroll-view)
                        (first (ui-children second-child))
                        second-child))
           (gutter (if (litho-theme-p (active-theme)) 8 14))
           (inner-w (max 64 (- w gutter)))
           (measured-h (if content
                           (nth-value 1 (ui-measure content inner-w space))
                           (prompt-dock-min-height node)))
           (min-h (min (prompt-dock-min-height node) (max 40 (floor space 2))))
           (top-min (min 72 (floor space 2)))
           (max-cap (max min-h (- space top-min)))
           (pct-cap (max min-h (floor (* space (prompt-dock-max-percent node)) 100)))
           (auto-max (min max-cap pct-cap))
           (user-h (prompt-dock-user-height node))
           (sheet-h (if user-h
                        (min max-cap (max min-h user-h))
                        (min auto-max (max min-h (+ measured-h 4))))))
      (setf (slot-value node 'generix.ui::position) (max 0 (- space sheet-h))))))

(defmethod (setf ui-sash-position) :after (value (node side2-prompt-dock-split))
  (when (and (eq generix.ui::*captured-target* node)
             (integerp value)
             (plusp (ui-h node)))
    (let* ((sash (min 8 (ui-h node)))
           (space (max 0 (- (ui-h node) sash))))
      (setf (prompt-dock-user-height node) (max 48 (- space value))))))

(defun %side2-wrap-lines (text max-w font)
  "Wrap TEXT to fit within MAX-W logical pixels using FONT, breaking long
unspaced tokens at character boundaries so arbitrary-length text never clips."
  (let ((limit (max 32 max-w))
        (len (length text)))
    (if (zerop len)
        '("")
        (loop with start = 0
              while (< start len)
              for nl = (position #\Newline text :start start)
              for para-end = (or nl len)
              append
              (if (= start para-end)
                  (list "")
                  (loop with pos = start
                        while (< pos para-end)
                        for cut =
                          (loop with last-space = nil
                                for space = (position #\Space text :start pos :end para-end)
                                  then (position #\Space text :start (1+ space) :end para-end)
                                for seg-end = (or space para-end)
                                when (> (measure-text (subseq text pos seg-end) :font font) limit)
                                  return
                                  (if last-space
                                      last-space
                                      (let ((lo (1+ pos)) (hi seg-end))
                                        (loop while (< lo hi)
                                              for mid = (ceiling (+ lo hi) 2)
                                              do (if (<= (measure-text (subseq text pos mid) :font font) limit)
                                                     (setf lo mid)
                                                     (setf hi (1- mid))))
                                        (max (1+ pos) lo)))
                                unless space return para-end
                                do (setf last-space space))
                        collect (subseq text pos cut)
                        do (setf pos (if (and (< cut para-end) (char= (char text cut) #\Space))
                                         (1+ cut)
                                         cut))))
              do (setf start (if nl (1+ para-end) len))))))

(defclass side2-prompt-choice-button (ui-button)
  ((choice-index :initarg :choice-index :initform 0 :reader prompt-choice-index)
   (description :initarg :description :initform "" :accessor prompt-choice-description)
   (recommended-p :initarg :recommended-p :initform nil :accessor prompt-choice-recommended-p)
   (multi-select-p :initarg :multi-select-p :initform nil :accessor prompt-choice-multi-select-p)
   (selected-p :initarg :selected-p :initform nil :accessor prompt-choice-selected-p)
   (badge-text :initform "1" :accessor prompt-choice-badge-text)
   (cached-width :initform -1 :accessor prompt-choice-cached-width)
   (cached-text :initform nil :accessor prompt-choice-cached-text)
   (cached-desc :initform nil :accessor prompt-choice-cached-desc)
   (cached-font :initform nil :accessor prompt-choice-cached-font)
   (cached-rec :initform :unset :accessor prompt-choice-cached-rec)
   (cached-multi :initform :unset :accessor prompt-choice-cached-multi)
   (cached-gen :initform nil :accessor prompt-choice-cached-gen)
   (cached-label-font :initform :ui :accessor prompt-choice-cached-label-font)
   (cached-lines :initform nil :accessor prompt-choice-cached-lines)
   (cached-desc-lines :initform nil :accessor prompt-choice-cached-desc-lines)
   (cached-line-h :initform 18 :accessor prompt-choice-cached-line-h)
   (cached-desc-line-h :initform 15 :accessor prompt-choice-cached-desc-line-h)
   (cached-badge-w :initform 24 :accessor prompt-choice-cached-badge-w)
   (cached-badge-text-w :initform 8 :accessor prompt-choice-cached-badge-text-w)
   (cached-check-w :initform 0 :accessor prompt-choice-cached-check-w)
   (cached-check-glyph-w :initform 10 :accessor prompt-choice-cached-check-glyph-w)
   (cached-rec-text :initform nil :accessor prompt-choice-cached-rec-text)
   (cached-rec-w :initform 0 :accessor prompt-choice-cached-rec-w)
   (cached-rec-text-w :initform 0 :accessor prompt-choice-cached-rec-text-w))
  (:default-initargs :min-w 80)
  (:documentation "Clickable wrapped multi-line choice row with keycap badge, optional checkbox, description, recommended tag, and 0 B steady-state render."))

(defmethod initialize-instance :after ((node side2-prompt-choice-button) &key)
  (setf (prompt-choice-badge-text node) (format nil "~D" (1+ (prompt-choice-index node)))))

(defmethod (setf prompt-choice-selected-p) :after (value (node side2-prompt-choice-button))
  (declare (ignore value))
  (ui-invalidate node))

(defmethod ui-handle-key ((node side2-prompt-choice-button) kc ks mods state)
  (declare (ignore kc))
  (when (and (= state 1) (zerop mods))
    (cond
      ;; Space always activates/toggles the focused choice row.
      ((= ks #x20)
       (generix.ui::activate node)
       t)
      ;; Enter activates a single-select choice, or bubbles up to submit in multi-select mode.
      ((member ks '(#xff0d #xff8d))
       (unless (prompt-choice-multi-select-p node)
         (generix.ui::activate node)
         t)))))

(defun %ensure-prompt-choice-layout (node width)
  (let* ((text (ui-label-text node))
         (desc (or (prompt-choice-description node) ""))
         (font (ui-button-font node))
         (rec (and (prompt-choice-recommended-p node) t))
         (multi (and (prompt-choice-multi-select-p node) t))
         (gen (theme-generation))
         (w (max 80 width)))
    (unless (and (= w (prompt-choice-cached-width node))
                 (eq text (prompt-choice-cached-text node))
                 (eq desc (prompt-choice-cached-desc node))
                 (equal font (prompt-choice-cached-font node))
                 (eq rec (prompt-choice-cached-rec node))
                 (eq multi (prompt-choice-cached-multi node))
                 (eql gen (prompt-choice-cached-gen node)))
      (let* ((has-desc (plusp (length desc)))
             (label-font (if has-desc :ui-bold font))
             (badge-tw (measure-text (prompt-choice-badge-text node) :font :ui-bold))
             (bw (max 24 (+ 10 badge-tw)))
             (check-w (if multi 18 0))
             (check-gw (if multi (measure-text "✓" :font :ui-bold) 0))
             (rec-text (when rec (if (>= w 340) "Recommended" "REC")))
             (rec-tw (if rec-text (measure-text rec-text :font :ui-small) 0))
             (rec-w (if rec-text (+ rec-tw 12) 0))
             (left-gutter (+ 8 (if multi (+ check-w 6) 0) bw 8))
             (text-w (max 40 (- w left-gutter 8 (if (plusp rec-w) (+ rec-w 8) 0))))
             (desc-w (max 40 (- w left-gutter 8))))
        (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font label-font)
          (declare (ignore _cw _asc))
          (multiple-value-bind (_dcw dch _dasc) (generix.canvas:font-metrics :font :ui-small)
            (declare (ignore _dcw _dasc))
            (setf (prompt-choice-cached-width node) w
                  (prompt-choice-cached-text node) text
                  (prompt-choice-cached-desc node) desc
                  (prompt-choice-cached-font node) font
                  (prompt-choice-cached-rec node) rec
                  (prompt-choice-cached-multi node) multi
                  (prompt-choice-cached-gen node) gen
                  (prompt-choice-cached-label-font node) label-font
                  (prompt-choice-cached-line-h node) (max 15 (+ ch 3))
                  (prompt-choice-cached-desc-line-h node) (max 13 (+ dch 2))
                  (prompt-choice-cached-badge-w node) bw
                  (prompt-choice-cached-badge-text-w node) badge-tw
                  (prompt-choice-cached-check-w node) check-w
                  (prompt-choice-cached-check-glyph-w node) check-gw
                  (prompt-choice-cached-rec-text node) rec-text
                  (prompt-choice-cached-rec-w node) rec-w
                  (prompt-choice-cached-rec-text-w node) rec-tw
                  (prompt-choice-cached-lines node) (%side2-wrap-lines text text-w label-font)
                  (prompt-choice-cached-desc-lines node)
                  (when has-desc (%side2-wrap-lines desc desc-w :ui-small)))))))
    (prompt-choice-cached-lines node)))

(defmethod ui-measure ((node side2-prompt-choice-button) w h)
  (declare (ignore h))
  (let* ((avail (if (plusp w) w 360))
         (lines (%ensure-prompt-choice-layout node avail))
         (desc-lines (prompt-choice-cached-desc-lines node))
         (lh (prompt-choice-cached-line-h node))
         (dlh (prompt-choice-cached-desc-line-h node))
         (label-h (* lh (max 1 (length lines))))
         (desc-h (if desc-lines (+ 2 (* dlh (length desc-lines))) 0)))
    (values (max 80 (ui-min-w node))
            (max (ui-control-height) (+ 10 label-h desc-h)))))

(defmethod ui-render ((node side2-prompt-choice-button) canvas theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (lines (%ensure-prompt-choice-layout node w))
         (desc-lines (prompt-choice-cached-desc-lines node))
         (lh (prompt-choice-cached-line-h node))
         (dlh (prompt-choice-cached-desc-line-h node))
         (bw (prompt-choice-cached-badge-w node))
         (badge-tw (prompt-choice-cached-badge-text-w node))
         (check-w (prompt-choice-cached-check-w node))
         (rec-text (prompt-choice-cached-rec-text node))
         (rec-w (prompt-choice-cached-rec-w node))
         (rec-tw (prompt-choice-cached-rec-text-w node))
         (label-font (prompt-choice-cached-label-font node))
         (enabled (ui-enabled-p node))
         (primary (ui-button-primary-p node))
         (selected (and (prompt-choice-selected-p node) t))
         (multi (and (prompt-choice-multi-select-p node) t))
         (pressed (ui-pressed-p node))
         (hovered (and enabled (eq node (ui-hovered-node root))))
         (focused (and enabled (eq node (ui-focused-node root))))
         (active (or hovered focused pressed))
         (highlight (or selected active))
         (bh (min (max 18 (- h 8)) (max 18 lh)))
         (cx (+ x 8))
         (bx (if multi (+ cx check-w 6) cx))
         (by (+ y 5))
         (tx (+ bx bw 8))
         (rec-x (if rec-text (- (+ x w -8) rec-w) (+ x w -6)))
         (label-clip-w (max 0 (- (if rec-text (- rec-x 6) (+ x w -6)) tx)))
         (desc-clip-w (max 0 (- (+ x w -6) tx)))
         (desc-y (+ y 5 (* lh (max 1 (length lines))) 2)))
    (if (litho-theme-p theme)
        (let* ((bg (cond (highlight (theme-surface-2 theme))
                         (primary (theme-surface-0 theme))
                         (t (theme-well-base theme))))
               (border (cond ((or selected focused hovered) (theme-signal-accent theme))
                             (primary (theme-hairline theme))
                             (t (theme-rule-muted theme))))
               (badge-bg (if (and enabled (or selected primary active))
                             (theme-signal-accent theme)
                             (theme-surface-0 theme)))
               (badge-fg (if (and enabled (or selected primary active))
                             (auto-contrast-fg badge-bg)
                             (theme-semantic-fg theme (if enabled :fg :muted) :surface :chrome)))
               (text-fg (theme-semantic-fg theme (if enabled :fg :muted) :surface :well))
               (desc-fg (theme-semantic-fg theme :muted :surface :well)))
          (canvas-fill-rect canvas x y w h bg)
          (canvas-stroke-rect canvas x y w h 1 border)
          (when (and enabled (or selected primary active) (> h 2))
            (canvas-fill-rect canvas (+ x 1) (+ y 1) 3 (- h 2) (theme-signal-accent theme)))
          (when multi
            (let* ((cbox (min 16 (max 12 (- bh 2))))
                   (cy (+ by (floor (- bh cbox) 2)))
                   (cbg (if (and enabled selected) (theme-signal-accent theme) (theme-well-base theme))))
              (canvas-fill-rect canvas cx cy cbox cbox cbg)
              (canvas-stroke-rect canvas cx cy cbox cbox 1
                                  (if (and enabled selected)
                                      (theme-signal-accent theme)
                                      (theme-hairline theme)))
              (when selected
                (with-widget-clip (canvas cx cy cbox cbox)
                  (canvas-draw-text canvas "✓"
                                    (+ cx (max 1 (floor (- cbox (prompt-choice-cached-check-glyph-w node)) 2)))
                                    (+ cy (max 0 (floor (- cbox (+ 2 generix.canvas:*ui-font-size*)) 2)))
                                    (auto-contrast-fg cbg) :font :ui-bold)))))
          (canvas-fill-rect canvas bx by bw bh badge-bg)
          (unless (and enabled (or selected primary active))
            (canvas-stroke-rect canvas bx by bw bh 1 (theme-hairline theme)))
          (let ((label (prompt-choice-badge-text node)))
            (with-widget-clip (canvas bx by bw bh)
              (canvas-draw-text canvas label
                                (+ bx (max 2 (floor (- bw badge-tw) 2)))
                                (+ by (max 1 (floor (- bh (+ 2 generix.canvas:*ui-font-size*)) 2)))
                                badge-fg :font :ui-bold)))
          (with-widget-clip (canvas tx (+ y 3) label-clip-w (max 0 (- h 6)))
            (loop for line in lines
                  for ly from (+ y 5) by lh
                  while (< ly (+ y h -3))
                  do (canvas-draw-text canvas line tx ly text-fg :font label-font)))
          (when desc-lines
            (with-widget-clip (canvas tx desc-y desc-clip-w (max 0 (- (+ y h -3) desc-y)))
              (loop for dline in desc-lines
                    for dy from desc-y by dlh
                    while (< dy (+ y h -3))
                    do (canvas-draw-text canvas dline tx dy desc-fg :font :ui-small))))
          (when rec-text
            (let* ((rh (max 16 (min bh 20)))
                   (ry (+ by (floor (- bh rh) 2)))
                   (rbg (theme-ok-bg theme))
                   (rfg (theme-semantic-fg theme :ok :surface :well)))
              (canvas-fill-rect canvas rec-x ry rec-w rh rbg)
              (canvas-stroke-rect canvas rec-x ry rec-w rh 1 rfg)
              (with-widget-clip (canvas rec-x ry rec-w rh)
                (canvas-draw-text canvas rec-text
                                  (+ rec-x (max 3 (floor (- rec-w rec-tw) 2)))
                                  (+ ry (max 1 (floor (- rh generix.canvas:*ui-font-size*) 2)))
                                  rfg :font :ui-small)))))
        (let* ((ramp (if (or selected active) (theme-active-ramp theme) (theme-chrome-ramp theme)))
               (badge-ramp (if (and enabled (or selected primary active))
                               (theme-active-ramp theme)
                               (theme-chrome-ramp theme)))
               (text-fg (if enabled (bevel-ramp-fg ramp) (theme-chrome-muted-fg theme)))
               (desc-fg (theme-chrome-muted-fg theme)))
          (paint-bevel canvas x y w h
                       (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                       :sunken-p (or pressed selected))
          (when (and enabled (or selected primary focused) (> h 4))
            (canvas-fill-rect canvas (+ x 2) (+ y 2) 3 (- h 4) (theme-signal-accent theme)))
          (when multi
            (let* ((cbox (min 16 (max 12 (- bh 2))))
                   (cy (+ by (floor (- bh cbox) 2)))
                   (cbg (if (and enabled selected) (theme-signal-accent theme) (theme-well-base theme))))
              (paint-bevel canvas cx cy cbox cbox
                           cbg (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                           :bevel 1 :sunken-p (not selected))
              (when selected
                (with-widget-clip (canvas cx cy cbox cbox)
                  (canvas-draw-text canvas "✓"
                                    (+ cx (max 1 (floor (- cbox (prompt-choice-cached-check-glyph-w node)) 2)))
                                    (+ cy (max 0 (floor (- cbox (+ 2 generix.canvas:*ui-font-size*)) 2)))
                                    (auto-contrast-fg cbg) :font :ui-bold)))))
          (paint-bevel canvas bx by bw bh
                       (bevel-ramp-base badge-ramp) (bevel-ramp-hi badge-ramp) (bevel-ramp-lo badge-ramp)
                       :bevel 1 :sunken-p nil)
          (let ((label (prompt-choice-badge-text node)))
            (with-widget-clip (canvas bx by bw bh)
              (canvas-draw-text canvas label
                                (+ bx (max 2 (floor (- bw badge-tw) 2)))
                                (+ by (max 1 (floor (- bh (+ 2 generix.canvas:*ui-font-size*)) 2)))
                                (bevel-ramp-fg badge-ramp) :font :ui-bold)))
          (with-widget-clip (canvas tx (+ y 3) label-clip-w (max 0 (- h 6)))
            (loop for line in lines
                  for ly from (+ y 5) by lh
                  while (< ly (+ y h -3))
                  do (canvas-draw-text canvas line tx ly text-fg :font label-font)))
          (when desc-lines
            (with-widget-clip (canvas tx desc-y desc-clip-w (max 0 (- (+ y h -3) desc-y)))
              (loop for dline in desc-lines
                    for dy from desc-y by dlh
                    while (< dy (+ y h -3))
                    do (canvas-draw-text canvas dline tx dy desc-fg :font :ui-small))))
          (when rec-text
            (let* ((rh (max 16 (min bh 20)))
                   (ry (+ by (floor (- bh rh) 2)))
                   (rbg (theme-ok-bg theme))
                   (rfg (theme-semantic-fg theme :ok :surface :well)))
              (canvas-fill-rect canvas rec-x ry rec-w rh rbg)
              (canvas-stroke-rect canvas rec-x ry rec-w rh 1 rfg)
              (with-widget-clip (canvas rec-x ry rec-w rh)
                (canvas-draw-text canvas rec-text
                                  (+ rec-x (max 3 (floor (- rec-w rec-tw) 2)))
                                  (+ ry (max 1 (floor (- rh generix.canvas:*ui-font-size*) 2)))
                                  rfg :font :ui-small))))))))

(defstruct (side2-prompt-draft (:conc-name prompt-draft-))
  (prompt nil)
  (prompt-id 0 :type integer)
  (prompt-epoch 0 :type integer)
  (active-step 0 :type fixnum)
  (steps #() :type simple-vector))

(defclass side2-prompt-sheet (ui-vstack)
  ((owner-app :initarg :owner-app :initform nil :accessor prompt-sheet-owner))
  (:default-initargs :padding 8 :gap 6 :focusable-p t)
  (:documentation "Bottom docked prompt sheet container handling Esc minimize, 1-9 quick-pick/toggle, j/k/Up/Down navigation, o custom-focus, Tab/[/] batch stepping, and Enter submit."))

(defmethod ui-render :around ((node side2-prompt-sheet) canvas theme root)
  (let ((*ui-well-context-p* t))
    (call-next-method)))

(defmethod ui-render :before ((node side2-prompt-sheet) canvas theme root)
  (let ((x (ui-draw-x node root))
        (y (ui-draw-y node root))
        (w (ui-w node))
        (h (ui-h node)))
    (when (and (plusp w) (plusp h))
      (if (litho-theme-p theme)
          (progn
            (canvas-fill-rect canvas x y w h (theme-well-base theme))
            (canvas-fill-rect canvas x y w (min 2 h) (theme-signal-accent theme))
            (when (and (> w 1) (> h 2))
              (canvas-stroke-rect canvas x y w h 1 (theme-hairline theme))))
          (let ((r (theme-chrome-ramp theme)))
            (paint-bevel canvas x y w h
                         (theme-well-base theme) (bevel-ramp-hi r) (bevel-ramp-lo r)
                         :bevel 1 :sunken-p t)
            (canvas-fill-rect canvas x y w (min 2 h) (theme-signal-accent theme)))))))

(defun %prompt-sheet-focusables (sheet)
  (let ((acc nil))
    (labels ((visit (n)
               (when (and (ui-visible-p n) (ui-enabled-p n))
                 (when (and (not (eq n sheet)) (ui-focusable-p n))
                   (push n acc))
                 (when (typep n 'ui-container)
                   (mapc #'visit (ui-active-children n))))))
      (visit sheet))
    (nreverse acc)))

(defun %prompt-sheet-choice-buttons (sheet)
  (remove-if-not (lambda (n) (typep n 'side2-prompt-choice-button))
                 (%prompt-sheet-focusables sheet)))

(defmethod ui-handle-key ((node side2-prompt-sheet) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let* ((app (prompt-sheet-owner node))
           (root (ui-root-of node))
           (focused (and root (ui-focused-node root)))
           (in-text-p (typep focused 'ui-text-input))
           (prompt (and app (current-prompt app)))
           (open (and prompt (eq (side2-prompt-status prompt) :open)))
           (questions (when prompt (side2-prompt-effective-questions prompt)))
           (q-count (length questions))
           (batched-p (> q-count 1)))
      (cond
        ;; Esc minimizes locally without cancelling the agent's MCP prompt.
        ((and (= ks #xff1b) (zerop (logand mods #x4c)) app)
         (hide-prompt-sheet app)
         t)
        ;; Tab / Shift+Tab step between questions when batched (works even from custom input).
        ((and open batched-p (member ks '(#xff09 #xfe20)) (zerop (logand mods #x4c)))
         (let* ((draft (ensure-prompt-draft app prompt))
                (step (if draft (prompt-draft-active-step draft) 0))
                (back-p (or (= ks #xfe20) (logbitp 0 mods)))
                (next (mod (+ step (if back-p -1 1)) q-count)))
           (prompt-set-step app prompt next)
           t))
        ;; Guard: printable keyboard shortcuts NEVER fire while typing in a text input.
        (in-text-p nil)
        ;; 1-9 quick-pick / multi-select toggle.
        ((and open (<= #x31 ks #x39) (zerop (logand mods #x4d)))
         (let* ((draft (ensure-prompt-draft app prompt))
                (step (if draft (prompt-draft-active-step draft) 0))
                (active-q (nth step questions))
                (idx (- ks #x31)))
           (when (and active-q (< idx (length (cl-side2:prompt-question-options active-q))))
             (prompt-activate-choice app prompt idx)
             t)))
        ;; j / k and Up / Down move focus between choice rows (never trapping into text input).
        ((and (member ks '(#xff52 #xff54 #x6a #x6b)) (zerop (logand mods #x4d)))
         (let* ((choices (%prompt-sheet-choice-buttons node))
                (items (if choices choices (%prompt-sheet-focusables node)))
                (count (length items))
                (prev-p (member ks '(#xff52 #x6b))))
           (when (and root (plusp count))
             (let* ((pos (position focused items :test #'eq))
                    (next-idx (cond
                                ((null pos) (if prev-p (1- count) 0))
                                (prev-p (mod (1- pos) count))
                                (t (mod (1+ pos) count)))))
               (ui-focus root (nth next-idx items))
               t))))
        ;; 'o' focuses the multiline "Other..." custom reply input when present.
        ((and open (= ks #x6f) (zerop (logand mods #x4d)))
         (let ((custom (ui-find-node node :prompt-custom-input)))
           (when (and root custom (ui-visible-p custom) (ui-enabled-p custom))
             (ui-focus root custom)
             t)))
        ;; '[' / ']' step between batch questions when batched.
        ((and open batched-p (member ks '(#x5b #x5d)) (zerop (logand mods #x4c)))
         (let* ((draft (ensure-prompt-draft app prompt))
                (step (if draft (prompt-draft-active-step draft) 0))
                (next (mod (+ step (if (= ks #x5b) -1 1)) q-count)))
           (prompt-set-step app prompt next)
           t))
        ;; Enter submits (when ready) or advances to next unanswered batch step.
        ((and open (member ks '(#xff0d #xff8d)) (zerop (logand mods #x49)))
         (let ((draft (ensure-prompt-draft app prompt)))
           (when draft
             (cond
               (batched-p
                (cond
                  ((%prompt-all-answered-p draft)
                   (prompt-submit-draft app prompt)
                   t)
                  ((%prompt-step-answered-p draft (prompt-draft-active-step draft))
                   (let ((next (%prompt-next-unanswered-step draft (prompt-draft-active-step draft))))
                     (when next (prompt-set-step app prompt next)))
                   t)))
               ((%prompt-step-answered-p draft 0)
                (prompt-submit-draft app prompt)
                t)))))))))

(define-setting :side2-sidebar-width (integer 0 640) 0
  "Preferred SIDE2 sidebar width in logical pixels. Zero follows the window at 30%.")

(defclass side2-nav-split (collapsible-split)
  ((drag-start :initform nil :accessor nav-drag-start))
  (:default-initargs :focusable-p nil)
  (:documentation "The horizontal navigation split. Only a completed drag changes the preference."))

(defun bounded-nav-width (width requested)
  ;; Leave room for the detail view. In a very narrow window share the
  ;; available space instead of making either pane or the sash unreachable.
  (let* ((space (max 0 (- width 8)))
         (limit (min 640 (max (floor space 2) (- space 320)))))
    (min limit (max 180 requested))))

(defmethod ui-layout :before ((node side2-nav-split) x y w h)
  (declare (ignore x y h))
  (let ((preferred (setting-value :side2-sidebar-width)))
    ;; As in Workbench's drawer-split, placement during layout must not
    ;; invalidate the same layout again through the public setter.
    (setf (slot-value node 'position)
          (bounded-nav-width w (cond ((nav-drag-start node) (ui-sash-position node))
                                     ((plusp preferred) preferred)
                                     (t (round (* 3 (- w 8)) 10)))))))

(defmethod (setf ui-sash-position) :around (value (node side2-nav-split))
  ;; The toolkit handles capture and preserves the grab offset. Avoid a
  ;; layout on every motion past a bound or in the same logical pixel.
  (let ((next (bounded-nav-width (ui-w node) value)))
    (unless (eql next (ui-sash-position node))
      (call-next-method next node))
    next))

(defmethod ui-pointer-action ((node side2-nav-split) (button (eql 272)))
  (if (split-only-child node)
      (when (split-reopen-strip-p node) (values :open "Show sidebar"))
      (values :drag "Drag to resize sidebar")))

(defun nav-cursor (shape)
  (declare (special generix.session:*active-session*))
  (when (and (boundp 'generix.session:*active-session*) generix.session:*active-session*
             (fboundp 'generix.session::%set-cursor-shape-cached))
    (funcall 'generix.session::%set-cursor-shape-cached generix.session:*active-session* shape)))

(defmethod ui-handle-pointer ((node side2-nav-split) phase x y button mods)
  (cond
    ((and (nav-drag-start node) (member phase '(:cancel :release)))
     (let ((start (shiftf (nav-drag-start node) nil)))
       (cond ((eq phase :cancel)
              (setf (ui-sash-position node) start)
              (nav-cursor generix.hal:+hal-cursor-default+))
             ((/= start (ui-sash-position node))
              (setf (setting-value :side2-sidebar-width) (ui-sash-position node)))))
     (ui-invalidate node)
     t)
    ((split-only-child node) (call-next-method))
    ((eq phase :press)
     (multiple-value-bind (handled capture) (call-next-method)
       (when capture
         (setf (nav-drag-start node) (ui-sash-position node))
         (nav-cursor generix.hal:+hal-cursor-resize+)
         (ui-invalidate node))
       (values handled capture)))
    (t
     (when (eq phase :motion) (nav-cursor generix.hal:+hal-cursor-resize+))
     (call-next-method))))

(defmethod ui-render :after ((node side2-nav-split) canvas theme root)
  (when (and (not (split-only-child node))
             (or (nav-drag-start node) (eq node (ui-hovered-node root))))
    (let* ((dragging (nav-drag-start node))
           (stroke (if dragging 4 2))
           (center (+ (ui-draw-x node root) (ui-sash-position node) 4)))
      (canvas-fill-rect canvas (- center (floor stroke 2)) (ui-draw-y node root) stroke (ui-h node)
                        (if dragging (theme-signal-accent theme) (theme-chrome-accent-fg theme))))))

;;; A tab view whose 24px tab strip can hide while Terminal Focus mode is active.
(defclass focusable-tab-view (ui-tab-view)
  ((hide-strip-p :initform nil :accessor tab-strip-hidden-p)))

(defmethod ui-measure ((node focusable-tab-view) w h)
  (if (tab-strip-hidden-p node)
      (let ((child (first (ui-active-children node))))
        (if child (ui-measure child w h) (values 0 0)))
      (call-next-method)))

(defmethod ui-layout ((node focusable-tab-view) x y w h)
  (if (tab-strip-hidden-p node)
      (dolist (child (ui-active-children node)) (ui-layout child x y w h))
      (call-next-method)))

(defmethod ui-render ((node focusable-tab-view) canvas theme root)
  (if (tab-strip-hidden-p node)
      (dolist (child (ui-active-children node))
        (when (ui-visible-p child) (ui-render child canvas theme root)))
      (call-next-method)))

(defmethod ui-handle-pointer ((node focusable-tab-view) phase x y button mods)
  (if (tab-strip-hidden-p node) nil (call-next-method)))

(defun set-text (node text)
  (unless (string= text (ui-label-text node)) (setf (ui-label-text node) text)))
(defun set-rows (table rows)
  (unless (equal rows (ui-rows table)) (setf (ui-rows table) rows)))

;;; ---------------------------------------------------------------------------
;;; Model -> rows
;;; ---------------------------------------------------------------------------

(defun link-text (endpoint)
  (let ((daemon (endpoint-daemon endpoint)))
    (ecase (endpoint-state endpoint)
      (:connected (format nil "CONNECTED rev ~D~:[ (syncing)~;~]"
                          (if daemon (side2-daemon-version daemon) 0)
                          (endpoint-synced-p endpoint)))
      (:connecting "CONNECTING")
      (:disconnected "OFFLINE, reconnecting")
      (:version-mismatch "PROTOCOL MISMATCH")
      (:unavailable "UNAVAILABLE")
      (:closed "CLOSED"))))

(defun %pane-display-label (pane)
  (let* ((term (side2-pane-terminal pane))
         (custom (and term (fboundp 'side2-terminal-custom-name)
                      (funcall 'side2-terminal-custom-name term)))
         (agent (and term (side2-terminal-agent term))))
    (if custom
        (if agent
            (format nil "~A  ~A" custom (agent-state-label (side2-session-display-state agent)))
            custom)
        (side2-pane-label pane))))

(defun %compact-pane-label (pane)
  (let* ((term (side2-pane-terminal pane))
         (custom (and term (fboundp 'side2-terminal-custom-name)
                      (funcall 'side2-terminal-custom-name term)))
         (agent (and term (side2-terminal-agent term))))
    (if agent
        (format nil "~A  ~A"
                (or custom (side2-agent-name agent))
                (case (side2-session-display-state agent)
                  (:working "RUN")
                  (:blocked "BLK")
                  (:idle "IDLE")
                  (:exited "EXIT")
                  (otherwise "")))
        (or custom (side2-pane-label pane)))))

(defun %question-label (object label)
  "Keep the activity glyph and mark questions even in a collapsed branch."
  (labels ((asking (node)
             (typecase node
               (side2-daemon (and (side2-daemon-live-p node)
                                   (some #'side2-agent-question-pending-p (side2-daemon-agents node))))
               (side2-space (some #'asking (side2-space-tabs node)))
               (side2-tab (some #'asking (side2-tab-panes node)))
               (side2-pane (let* ((term (side2-pane-terminal node))
                                  (agent (and term (side2-terminal-agent term))))
                             (and agent (side2-agent-question-pending-p agent)))))))
    (if (asking object) (concatenate 'string "? " label) label)))

(defun layout-rows (tab &optional compact-p)
  "TAB's flat shell list as tree rows (Host -> Space -> Tab -> Shell(s), never split rows)."
  (loop for pane in (side2-tab-panes tab)
        collect (list pane
                      (%question-label pane
                                       (if compact-p
                                           (display-text (%compact-pane-label pane) 42)
                                           (%pane-display-label pane))))))

(defun tree-rows (&optional compact-p ignored-show-splits-p detach-scope)
  (declare (ignore ignored-show-splits-p))
  (when (and detach-scope (fboundp 'scoped-tree-rows))
    (return-from tree-rows (funcall 'scoped-tree-rows detach-scope compact-p)))
  (let ((seen-daemons nil))
    (append
     (when (fboundp 'side2-unread-tree-rows) (funcall 'side2-unread-tree-rows))
     (loop for endpoint in (side2-endpoints)
           for daemon = (endpoint-daemon endpoint)
           unless (and daemon (member daemon seen-daemons :test #'eq))
             collect
             (let ((text (if compact-p
                             (multiple-value-bind (word _led) (host-state endpoint)
                               (declare (ignore _led))
                               (display-text (format nil "~A  ~A" (endpoint-label endpoint) word) 48))
                             (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 60))))
               (if daemon
                   (progn
                     (push daemon seen-daemons)
                     (list* daemon (%question-label daemon text)
                            (loop for space in (side2-daemon-spaces daemon)
                                  collect
                                  (list* space
                                         (%question-label
                                          space
                                          (display-text
                                           (format nil (if compact-p "~A~:[~;  ★~]" "~A~:[~;  (active)~]")
                                                   (side2-space-name space)
                                                   (= (side2-object-id space)
                                                      (side2-daemon-active-space-id daemon)))
                                           48))
                                         (loop for tab in (side2-space-tabs space)
                                               collect
                                               (list* tab
                                                      (%question-label
                                                       tab (display-text
                                                            (format nil "~A~:[~;  [pinned]~]"
                                                                    (side2-tab-title tab) (side2-tab-pinned-p tab))
                                                            48))
                                                      (layout-rows tab compact-p)))))))
                   (list endpoint text)))))))

;;; Scope helpers: filter main-pane views by the Space, Tab, or Daemon picked on the left.

(defun tab-terminals (tab)
  (remove nil (mapcar #'side2-pane-terminal (side2-tab-panes tab))))

(defun space-terminals (space)
  (loop for tab in (side2-space-tabs space) append (tab-terminals tab)))

(defun tab-buffers (tab)
  (remove nil (mapcar #'side2-pane-buffer (side2-tab-panes tab))))

(defun space-buffers (space)
  (loop for tab in (side2-space-tabs space) append (tab-buffers tab)))

(defun scope-daemon (scope)
  (typecase scope
    (side2-daemon scope)
    (side2-endpoint (endpoint-daemon scope))
    (side2-object (side2-object-daemon scope))
    (t nil)))

(defun object-in-scope-p (scope object)
  "True when OBJECT belongs to SCOPE (NIL = all, daemon, endpoint, space, or tab)."
  (cond ((null scope) t)
        ((null object) nil)
        ((typep scope '(or side2-daemon side2-endpoint))
         (let ((d (scope-daemon scope)))
           (and d (typep object 'side2-object) (eq d (side2-object-daemon object)))))
        ((typep scope 'side2-space)
         (typecase object
           (side2-terminal (and (member object (space-terminals scope) :test #'eq) t))
           (side2-agent (let ((term (side2-agent-terminal object)))
                          (and term (member term (space-terminals scope) :test #'eq) t)))
           (side2-buffer (let ((bufs (space-buffers scope)))
                           (if bufs
                               (and (member object bufs :test #'eq) t)
                               (eq (side2-object-daemon object) (side2-object-daemon scope)))))
           (side2-prompt (let ((agent (side2-prompt-agent object)))
                           (if agent
                               (object-in-scope-p scope agent)
                               (eq (side2-object-daemon object) (side2-object-daemon scope)))))
           (t (eq (side2-object-daemon object) (side2-object-daemon scope)))))
        ((eq scope :detach-unavailable) nil)
        ((typep scope 'side2-terminal)
         (typecase object
           (side2-terminal (eq object scope))
           (side2-agent (eq (side2-agent-terminal object) scope))
           (side2-prompt (let ((agent (side2-prompt-agent object)))
                           (and agent (eq (side2-agent-terminal agent) scope))))
           (side2-pane (eq (side2-pane-terminal object) scope))
           (t nil)))
        ((typep scope 'side2-agent)
         (let ((term (side2-agent-terminal scope)))
           (if term (object-in-scope-p term object) (eq object scope))))
        ((typep scope 'side2-tab)
         (typecase object
           (side2-terminal (and (member object (tab-terminals scope) :test #'eq) t))
           (side2-agent (let ((term (side2-agent-terminal object)))
                          (and term (member term (tab-terminals scope) :test #'eq) t)))
           (side2-buffer (let ((bufs (tab-buffers scope)))
                           (if bufs
                               (and (member object bufs :test #'eq) t)
                               (eq (side2-object-daemon object) (side2-object-daemon scope)))))
           (side2-prompt (let ((agent (side2-prompt-agent object)))
                           (if agent
                               (object-in-scope-p scope agent)
                               (eq (side2-object-daemon object) (side2-object-daemon scope)))))
           (t (eq (side2-object-daemon object) (side2-object-daemon scope)))))
        (t t)))

(defun scope-display-label (scope)
  (typecase scope
    (null "Scope: All")
    (side2-space (format nil "Space: ~A" (display-text (side2-space-name scope) 22)))
    (side2-tab (format nil "Tab: ~A" (display-text (side2-tab-title scope) 22)))
    (side2-daemon (let ((ep (side2-daemon-endpoint scope)))
                    (format nil "Host: ~A" (display-text (if ep (endpoint-label ep) "daemon") 22))))
    (side2-endpoint (format nil "Host: ~A" (display-text (endpoint-label scope) 22)))
    (t "Scope: All")))

(defun effective-scope (app)
  "Active scope object in compact Master-Detail or detached mode, or NIL when unfiltered or stale."
  (when (and (detach-scope app) (fboundp 'detach-effective-scope))
    (return-from effective-scope (funcall 'detach-effective-scope app)))
  (when (compact-chrome-p app)
    (let ((scope (scope-target app)))
      (when (typecase scope
              (null nil)
              (side2-endpoint (member scope (side2-endpoints)))
              (side2-daemon (member (side2-daemon-endpoint scope) (side2-endpoints)))
              (side2-object (and (side2-object-current-p scope)
                                 (member (side2-daemon-endpoint (side2-object-daemon scope))
                                         (side2-endpoints)))))
        scope))))

(defun agent-rank (agent)
  (or (position (side2-session-display-state agent) '(:blocked :working :idle :exited :unknown)) 5))

(defun host-suffix (daemon)
  "With several daemons on screen, which one a row belongs to; else nothing."
  (let ((endpoint (side2-daemon-endpoint daemon)))
    (if (and endpoint (rest (side2-daemons)))
        (format nil "  @~A" (display-text (endpoint-name endpoint) 16))
        "")))

(defun agent-rows (&optional scope)
  (loop for agent in (stable-sort (side2-all-agents) #'< :key #'agent-rank)
        when (object-in-scope-p scope agent)
          collect (let* ((term (side2-agent-terminal agent))
                         (custom (and term (fboundp 'side2-terminal-custom-name)
                                      (funcall 'side2-terminal-custom-name term)))
                         (base (if custom
                                   (format nil "~A (~A)" custom (side2-agent-name agent))
                                   (side2-agent-name agent))))
                    (list agent (concatenate 'string base (host-suffix (side2-object-daemon agent)))
                          (agent-state-label (side2-session-display-state agent))
                          (display-text (side2-agent-detail agent) 44)))))

(defun terminal-rows (&optional scope)
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for terminal in (side2-daemon-terminals daemon)
                       when (object-in-scope-p scope terminal)
                         collect
                         (let ((custom (and (fboundp 'side2-terminal-custom-name)
                                            (funcall 'side2-terminal-custom-name terminal))))
                           (list terminal
                                 (if custom
                                     (format nil "~A~A" custom (host-suffix daemon))
                                     (format nil "terminal #~D~A" (side2-object-id terminal)
                                             (host-suffix daemon)))
                                 (format nil "~Dx~D" (side2-terminal-cols terminal)
                                         (side2-terminal-rows terminal))
                                 (format nil "~:[exited ~D~;alive~*~]~:[~; attention~]~:[~; question~]~:[~; unread~]"
                                         (side2-terminal-alive-p terminal)
                                         (side2-terminal-exit-status terminal)
                                         (side2-terminal-attention-p terminal)
                                         (let ((agent (side2-terminal-agent terminal)))
                                           (and agent (side2-agent-question-pending-p agent)))
                                         (side2-terminal-done-unread-p terminal)))))))

(defun buffer-rows (&optional scope)
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon)
          append (loop for buffer in (side2-daemon-buffers daemon)
                       when (object-in-scope-p scope buffer)
                         collect
                         (list buffer
                               (display-text (file-namestring (side2-buffer-path buffer)) 36)
                               (format nil "rev ~D" (side2-buffer-revision buffer))
                               (if (side2-buffer-dirty-p buffer) "modified" "clean")))))

(defun open-session-prompt (object)
  (side2-session-prompt object))

(defun prompt-agent-label (prompt)
  "Keep approval ownership visible even when another peer connects after render."
  (let* ((agent (side2-prompt-agent prompt))
         (name (if agent (side2-agent-name agent) "Agent"))
         (endpoint (side2-daemon-endpoint (side2-object-daemon prompt))))
    (if endpoint
        (format nil "~A  @~A" (display-text name 24) (display-text (endpoint-name endpoint) 16))
        name)))

(defun prompt-rows (&optional scope)
  (loop for prompt in (side2-open-prompts)
        when (object-in-scope-p scope prompt)
          collect (list prompt (format nil "prompt #~D" (side2-object-id prompt))
                        (prompt-agent-label prompt)
                        (display-text (side2-prompt-question prompt) 44))))

;;; ---------------------------------------------------------------------------
;;; Reviewer: sandbox checks
;;; ---------------------------------------------------------------------------

(defparameter *tab-titles* '("Agents" "Status" "Prompts" "Reviewer" "Terminal"))
(defparameter *reviewer-tab* 3)

(defclass sandbox-check ()
  ((hunk :initarg :hunk :reader check-hunk)
   ;; :generix when the file belongs to the running Generix, else :bare.
   (mode :initarg :mode :reader check-mode)
   ;; What was verified: the buffer revision, the hunk's range at that
   ;; revision, the patched text and the characters the hunk put in it.
   (revision :initarg :revision :reader check-revision)
   (start :initarg :start :reader check-start)
   (end :initarg :end :reader check-end)
   (patched :initarg :patched :reader check-patched)
   (mark :initarg :mark :reader check-mark)
   ;; :running, :pass, :fail or :unverified.
   (state :initform :running :accessor check-state)
   (summary :initform "The sandbox is compiling the patched file" :accessor check-summary)
   (details :initform nil :accessor check-details)
   ;; NIL, :accepting, :running, :done, :failed or :skipped.
   (reload :initform nil :accessor check-reload)
   (reload-note :initform "" :accessor check-reload-note))
  (:documentation "One TEST IN SANDBOX run of one hunk, and what came of it."))

(define-presentation-type sandbox-check (presentation-object)
  "The result of compiling a proposed hunk in a sandbox worker.")

(defun check-label (check)
  (if (null check)
      "--"
      (case (check-reload check)
        (:accepting "ACCEPTING") (:running "RELOADING") (:done "RELOADED")
        (:failed "RELOAD FAILED") (:skipped "NOT RELOADED")
        (t (ecase (check-state check)
             (:running "RUNNING") (:pass "PASS") (:fail "FAIL") (:unverified "UNVERIFIED"))))))

(defmethod present-object ((object sandbox-check))
  (values 'sandbox-check
          (format nil "#<SANDBOX ~A  ~A>" (check-label object)
                  (display-text (if (check-reload object)
                                    (check-reload-note object)
                                    (check-summary object))
                                64))))

(defmethod inspect-object ((object sandbox-check) pane)
  (flet ((line (control &rest args)
           (pane-text-line pane (display-text (apply #'format nil control args) 160)
                           :font :mono-small)))
    (pane-text-line pane (format nil "SANDBOX CHECK  ~A" (check-label object)) :font :ui-bold)
    (line "HUNK:     ~A" (side2-hunk-name (check-hunk object)))
    (line "SANDBOX:  ~:[a bare Lisp, holding only this file~;a second Generix image~]"
          (eq (check-mode object) :generix))
    (line "VERIFIED: buffer revision ~D, ~D characters" (check-revision object)
          (length (check-patched object)))
    (line "RESULT:   ~A" (check-summary object))
    (dolist (detail (check-details object)) (line "  ~A" detail))
    (when (check-reload object) (line "RELOAD:   ~A" (check-reload-note object)))
    (pane-divider pane)
    (multiple-value-bind (ptype label) (present-object (check-hunk object))
      (pane-pill pane label (check-hunk object) ptype))))

(defun check-current-p (check)
  "True while CHECK still describes its hunk: same buffer text, same range."
  (let* ((hunk (check-hunk check)) (buffer (side2-hunk-buffer hunk)))
    (and (side2-hunk-open-p hunk)
         (= (check-revision check) (side2-buffer-revision buffer))
         (= (check-start check) (side2-hunk-start hunk))
         (= (check-end check) (side2-hunk-end hunk)))))

(defun current-check (app hunk)
  (let ((check (and hunk (gethash hunk (checks app)))))
    (and check (check-current-p check) check)))

(defun shown-check (app hunk)
  "The check to show beside HUNK: its own while current, else the last one
whose accept and reload is under way or just finished."
  (or (current-check app hunk)
      (let ((last (last-check app))) (and last (check-reload last) last))))

(defun lisp-source-p (path)
  (let ((dot (position #\. path :from-end t)))
    (and dot (member (subseq path (1+ dot)) '("lisp" "lsp" "cl" "asd") :test #'string-equal) t)))

(defun generix-relative-path (path)
  "PATH relative to the Generix tree it lies in, when the running Generix has
that file too; else NIL. Looks at the file system, so call it for a user action."
  (ignore-errors
   (let ((root (asdf:system-source-directory :generix)))
     (loop with end = (length path)
           repeat 12
           for slash = (position #\/ path :end end :from-end t)
           while slash
           do (when (probe-file (uiop:parse-native-namestring
                                 (concatenate 'string (subseq path 0 (1+ slash)) "generix.asd")))
                (let ((relative (subseq path (1+ slash))))
                  (return (and root
                               (probe-file (merge-pathnames
                                            (uiop:parse-native-namestring relative) root))
                               relative))))
              (setf end slash)))))

;;; The verifier runs in the worker, which may be a bare Lisp with nothing of
;;; Generix in it, so it is plain Common Lisp. It reads the patched file form
;;; by form and compiles and loads each, as LOAD would, collecting what the
;;; compiler says. Only the worker's image changes.
(defparameter *verifier*
  '((let ((forms 0) (problems nil) (notes nil) (line 1) (verdict "PASS") (summary nil))
      (labels ((say (condition)
                 (let ((text (substitute #\Space #\Newline (princ-to-string condition))))
                   (subseq text 0 (min 300 (length text)))))
               (undefined-p (text) (eql 0 (search "undefined " text)))
               (hear (condition)
                 (let* ((text (say condition)) (placed (format nil "line ~D: ~A" line text)))
                   (cond ((typep condition 'sb-kernel:redefinition-warning))
                         ((undefined-p text)
                          ;; A bare sandbox holds one file of a larger system.
                          (if strict
                              (pushnew text problems :test #'string=)
                              (pushnew text notes :test #'string=)))
                         ;; A call with the wrong number of arguments is only
                         ;; a style warning to the compiler. It fails when run.
                         ((or (not (typep condition 'style-warning))
                              (search " is called with " text))
                          (pushnew placed problems :test #'string=))
                         (t (pushnew placed notes :test #'string=))))
                 (muffle-warning condition)))
        (handler-case
            (handler-bind ((warning #'hear))
              (with-compilation-unit (:override t)
                (let ((*package* (find-package "COMMON-LISP-USER"))
                      (*readtable* (copy-readtable nil))
                      (*read-eval* t)
                      (end (list nil)))
                  (with-input-from-string (in text)
                    (loop
                      ;; Count lines to the form itself, past its comments.
                      (loop while (eql #\; (peek-char t in nil nil))
                            do (read-line in nil nil))
                      (setf line (1+ (count #\Newline text :end (file-position in))))
                      (let ((form (read in nil end)))
                        (when (eq form end) (return))
                        (incf forms)
                        (eval form)))))))
          (end-of-file ()
            (setf verdict "FAIL"
                  summary (format nil "line ~D: the form that starts here is never closed" line)))
          (error (condition)
            (setf verdict (if (and (not strict) (typep condition 'package-error)) "SKIP" "FAIL")
                  summary (format nil "line ~D: ~A" line (say condition)))))
        (setf problems (reverse problems) notes (reverse notes))
        (when (and (string= verdict "PASS") problems)
          (setf verdict "FAIL" summary (pop problems)))
        (format nil "~A~%~A~{~%~A~}"
                verdict
                (cond ((string= verdict "PASS")
                       (format nil "~D form~:P compiled and loaded~[~;, 1 note~:;, ~:*~D notes~]"
                               forms (length notes)))
                      ((string= verdict "SKIP")
                       (format nil "this file needs a package the bare sandbox lacks (~A)" summary))
                      (t summary))
                (let ((rest (append problems notes)))
                  (subseq rest 0 (min 8 (length rest)))))))))

(defun verification-program (text mode)
  "Source of the job that verifies TEXT in a sandbox worker of MODE."
  (with-standard-io-syntax
    ;; Printed from this package, the verifier's own symbols carry no package
    ;; prefix and the worker reads them into its CL-USER.
    (let ((*package* (find-package '#:generix.side2-ui)) (*print-readably* nil))
      (prin1-to-string `(let ((text ,text) (strict ,(eq mode :generix))) ,@*verifier*)))))

(defun parse-verdict (value)
  "Values: the verdict, its one-line summary and detail lines, from the printed
string a verifier job returned."
  (let ((text (and (stringp value) (plusp (length value)) (char= #\" (char value 0))
                   (ignore-errors
                    (with-standard-io-syntax
                      (let ((*read-eval* nil)) (read-from-string value)))))))
    (if (not (stringp text))
        (values :fail "The sandbox returned no verdict" nil)
        (let ((lines (uiop:split-string text :separator '(#\Newline))))
          (values (cond ((string= (first lines) "PASS") :pass)
                        ((string= (first lines) "SKIP") :unverified)
                        (t :fail))
                  (or (second lines) "")
                  (cddr lines))))))

(defun skip-blank (text start end)
  "First position at or after START that is neither white space nor a ; comment."
  (loop while (< start end)
        do (let ((ch (char text start)))
             (cond ((member ch '(#\Space #\Tab #\Newline #\Return #\Page)) (incf start))
                   ((char= ch #\;) (setf start (or (position #\Newline text :start start :end end) end)))
                   (t (return)))))
  start)

(defun in-package-name (text start end)
  "The package named by the IN-PACKAGE form in TEXT[START, END), or NIL."
  (let ((at (skip-blank text start end)) (prefix "(in-package"))
    (when (and (<= (+ at (length prefix)) end)
               (string-equal prefix text :start2 at :end2 (+ at (length prefix))))
      (ignore-errors
       (let ((form (with-standard-io-syntax
                     (let ((*read-eval* nil) (*package* (find-package :keyword)))
                       (read-from-string text t nil :start at :end end)))))
         (and (consp form) (typep (second form) '(or symbol string))
              (string (second form))))))))

(defun toplevel-forms (text)
  "The toplevel forms of TEXT as (start end package): character bounds, START
being where the previous form ended, and the package the form is read in. NIL
when TEXT does not read."
  (let ((spans nil) (package "COMMON-LISP-USER") (position 0) (end (list nil)))
    (handler-case
        (with-input-from-string (in text)
          (let ((*read-suppress* t) (*readtable* (copy-readtable nil)))
            (loop
              (when (eq end (read in nil end)) (return))
              (let ((stop (file-position in)))
                (push (list position stop package) spans)
                (setf package (or (in-package-name text position stop) package)
                      position stop)))))
      (error () (return-from toplevel-forms nil)))
    (nreverse spans)))

(defun reload-source (text from to)
  "Source that re-evaluates the toplevel forms of TEXT that hold the characters
[FROM, TO), each in its own package. Second value: how many forms."
  (let ((chosen (loop for (start end package) in (toplevel-forms text)
                      when (and (< start (max to (1+ from))) (> end from))
                        collect (list start end package))))
    (values (and chosen
                 (with-output-to-string (out)
                   (loop for (start end package) in chosen
                         do (format out "(in-package ~S)~%~A~%" package (subseq text start end)))))
            (length chosen))))

(defun evaluator-for (app mode)
  (or (getf (evaluators app) mode)
      (setf (getf (evaluators app) mode)
            (generix.workbench-eval:make-evaluator :sandbox-mode mode))))

(defun review-say (app control &rest args)
  (setf (review-note app) (display-text (apply #'format nil control args) 200)))

(defun start-job (app kind check job)
  (setf (active-job app) job (job-kind app) kind (job-check app) check
        (job-state app) :running (job-generation app) 0))

(defun start-sandbox-check (app hunk)
  "Compile HUNK's buffer, with the hunk applied in memory, in a sandbox worker.
Returns at once; MISSION-CONTROL-SYNC collects the verdict."
  (let ((buffer (side2-hunk-buffer hunk)))
    (multiple-value-bind (patched from to) (side2-hunk-patched-string hunk)
      (cond ((active-job app) (review-say app "A sandbox job is already running"))
            ((not (side2-hunk-open-p hunk)) (review-say app "That hunk is no longer pending"))
            ((null patched) (review-say app "The buffer text is not loaded yet"))
            ((> (length patched) 500000)
             (review-say app "This file is too large for the sandbox worker"))
            (t
             (let* ((mode (if (generix-relative-path (side2-buffer-path buffer)) :generix :bare))
                    (check (make-instance 'sandbox-check
                                          :hunk hunk :mode mode :patched patched
                                          :mark (cons from to)
                                          :revision (side2-buffer-revision buffer)
                                          :start (side2-hunk-start hunk)
                                          :end (side2-hunk-end hunk))))
               (handler-case
                   (progn
                     (start-job app :check check
                                (generix.workbench-eval:submit-evaluation
                                 (evaluator-for app mode) (verification-program patched mode)
                                 :target :sandbox :package "COMMON-LISP-USER"
                                 :timeout (if (eq mode :generix) 180 60)))
                     (setf (gethash hunk (checks app)) check (last-check app) check)
                     (review-say app "Testing ~A in a ~:[bare~;Generix~] sandbox"
                                 (side2-hunk-name hunk) (eq mode :generix)))
                 (error (c) (review-say app "The sandbox did not start: ~A" c))))))))
  (refresh app))

(defun finish-job (app state value)
  (let ((check (job-check app)) (kind (job-kind app)))
    (setf (active-job app) nil (job-kind app) nil (job-check app) nil)
    (ecase kind
      (:check
       ;; Every check gets a fresh worker: what one patch defined must not
       ;; vouch for the next, and no child process is kept while idle.
       (ignore-errors
        (generix.workbench-eval:reset-sandbox (evaluator-for app (check-mode check))))
       (multiple-value-bind (verdict summary details)
           (case state
             (:ok (parse-verdict value))
             (:timed-out (values :fail "The sandbox did not finish in time" nil))
             ((:failed :err)
              (values :fail (display-text (or value "The sandbox failed") 300) nil))
             (t (values :unverified
                        (format nil "The check was interrupted (~(~A~)); run it again" state)
                        nil)))
         (setf (check-state check) verdict (check-summary check) summary
               (check-details check) details)
         (review-say app "Sandbox ~A for ~A: ~A" (check-label check)
                     (side2-hunk-name (check-hunk check)) summary)))
      (:reload
       (cond ((eq state :ok)
              (setf (check-reload check) :done)
              (review-say app "~A" (check-reload-note check)))
             (t
              (setf (check-reload check) :failed
                    (check-reload-note check)
                    (format nil "accepted in side2d, but loading it here failed: ~A"
                            (display-text (or value state) 200)))
              (review-say app "~A: ~A" (side2-hunk-name (check-hunk check))
                          (check-reload-note check))))))
    (refresh app)))

(defun poll-job (app)
  "Collect a finished sandbox or reload job. True when something changed."
  (let ((job (active-job app)))
    (when (generix.workbench-eval:job-changed-p job (job-state app) (job-generation app))
      (let* ((model (generix.workbench-eval:job-snapshot job)) (state (getf model :state)))
        (setf (job-state app) state (job-generation app) (getf model :generation))
        (case state
          (:running nil)
          (:stopped
           ;; An error reached the evaluator's debugger. Nobody will answer
           ;; it here: record it and unwind the job.
           (let ((message (getf (getf model :stop) :message)))
             (generix.workbench-eval:cancel-job job)
             (finish-job app :failed message)
             t))
          (t (finish-job app state (getf model :value)) t))))))

(defun accepted-for-reload (app check source count event)
  "The reply to an ACCEPT & RELOAD accept: load the changed forms if side2d's
buffer now holds exactly the text the sandbox verified."
  (let* ((hunk (check-hunk check)) (buffer (side2-hunk-buffer hunk)))
    (cond ((closed-p app))
          ((not (eq (getf event :kind) :ack))
           (setf (check-reload check) :failed
                 (check-reload-note check)
                 (format nil "side2d did not accept the hunk: ~A"
                         (or (getf event :message) "no answer"))))
          ((not (equal (side2-buffer-string buffer) (check-patched check)))
           (setf (check-reload check) :skipped
                 (check-reload-note check)
                 "accepted in side2d; the buffer is not the text that was verified, so nothing was loaded here"))
          ((active-job app)
           (setf (check-reload check) :skipped
                 (check-reload-note check)
                 "accepted in side2d; another sandbox job was running, so nothing was loaded here"))
          (t
           (handler-case
               (progn
                 (start-job app :reload check
                            (generix.workbench-eval:submit-evaluation
                             (evaluator-for app :bare) source
                             :target :live :package "COMMON-LISP-USER" :timeout 60))
                 (setf (check-reload check) :running
                       (check-reload-note check)
                       (format nil "accepted in side2d and ~D form~:P loaded into the running Generix"
                               count)))
             (error (c)
               (setf (check-reload check) :failed
                     (check-reload-note check)
                     (format nil "accepted in side2d, but the reload did not start: ~A" c))))))
    (unless (closed-p app)
      (review-say app "~A: ~A" (side2-hunk-name hunk) (check-reload-note check))
      (refresh app))))

(defun accept-and-reload (app hunk)
  "Accept a sandbox-verified hunk to Generix's own source, then evaluate the
toplevel forms it changed in the running image. Nothing is written to disk:
side2d's buffer is left modified, as with any accepted hunk."
  (let ((check (current-check app hunk)))
    (cond ((active-job app) (review-say app "A sandbox job is already running"))
          ((not (and check (eq (check-state check) :pass)))
           (review-say app "Run TEST IN SANDBOX on this hunk first"))
          ((not (eq (check-mode check) :generix))
           (review-say app "Only files of the running Generix can be reloaded here"))
          (t
           (multiple-value-bind (source count)
               (reload-source (check-patched check) (car (check-mark check))
                              (cdr (check-mark check)))
             (if (null source)
                 (review-say app "No toplevel form holds this hunk; accept it without a reload")
                 (multiple-value-bind (sent problem)
                     (side2-resolve-hunk
                      hunk t (lambda (event) (accepted-for-reload app check source count event)))
                   (cond (sent
                          (setf (check-reload check) :accepting
                                (check-reload-note check) "waiting for side2d to apply the hunk"
                                (last-check app) check)
                          (review-say app "Accepting ~A" (side2-hunk-name hunk)))
                         (t (review-say app "~A" problem)))))))))
  (refresh app))

;;; ---------------------------------------------------------------------------
;;; Reviewer: the buffer view
;;; ---------------------------------------------------------------------------

(defparameter *review-row-height* 20)
(defparameter *review-gutter* 68)

(defun display-columns (text)
  "TEXT as it is drawn: tabs run to the next multiple of 8 and control
characters show as ?. Second value: a vector from character index to display
column, or NIL when they are the same."
  (flet ((plain-p (ch) (let ((code (char-code ch))) (or (<= 32 code 126) (>= code 160)))))
    (if (every #'plain-p text)
        (values text nil)
        (let ((out (make-string-output-stream)) (columns (make-array (1+ (length text))))
              (column 0))
          (loop for ch across text for i from 0
                do (setf (svref columns i) column)
                   (cond ((char= ch #\Tab)
                          (let ((width (- 8 (mod column 8))))
                            (dotimes (k width) (write-char #\Space out))
                            (incf column width)))
                         (t (write-char (if (plain-p ch) ch #\?) out) (incf column))))
          (setf (svref columns (length text)) column)
          (values (get-output-stream-string out) columns)))))

(defun display-column (columns index)
  (if columns (svref columns (max 0 (min index (1- (length columns))))) index))

;;; One drawn row: a line of the buffer (:context), a line a hunk removes
;;; (:old) or a line it adds (:new). LINE is the 0-based buffer line, or NIL
;;; for an added line. FROM and TO bound the characters the hunk touches.
(defstruct (vrow (:type vector) (:constructor make-vrow (kind number line text from to hunk)))
  kind number line text from to hunk paint)

(defun review-rows (buffer proposal)
  "Rows for BUFFER's text with PROPOSAL's hunks in place: the lines a hunk
replaces, then the lines it puts there."
  (let* ((count (side2-buffer-line-count buffer))
         (previews (sort (loop for hunk in (and proposal (side2-proposal-hunks proposal))
                               for preview = (side2-hunk-preview hunk)
                               when preview collect (cons hunk preview))
                         #'< :key (lambda (entry) (getf (cdr entry) :first-line))))
         (rows (make-array (+ count 16) :adjustable t :fill-pointer 0))
         (line 0) (shift 0))
    (flet ((context (upto)
             (loop while (< line upto)
                   do (vector-push-extend (make-vrow :context (1+ line) line nil 0 0 nil) rows)
                      (incf line))))
      (loop for (hunk . preview) in previews
            do (let ((first (getf preview :first-line))
                     (old (getf preview :old)) (new (getf preview :new)))
                 ;; A hunk that overlaps the one before it is listed, not drawn.
                 (when (>= first line)
                   (context (min first count))
                   (loop for (text from to) in old for i from 0
                         do (vector-push-extend
                             (make-vrow :old (+ first i 1) (+ first i) text from to hunk) rows))
                   (loop for (text from to) in new for i from 0
                         do (vector-push-extend
                             (make-vrow :new (+ first i 1 shift) nil text from to hunk) rows))
                   (setf line (+ first (length old)))
                   (incf shift (- (length new) (length old))))))
      (context count))
    rows))

(defclass review-view (ui-node)
  ((buffer :initform nil :accessor view-buffer)
   (rows :initform #() :accessor view-rows)
   (hunk :initform nil :accessor view-hunk)
   (message :initform "" :accessor view-message)
   (max-columns :initform 0 :accessor view-max-columns)
   (line-spans :initform nil :accessor view-line-spans)
   (on-select :initarg :on-select :initform nil :reader view-on-select))
  (:documentation "A read-only view of one side2d buffer with a proposal's hunks in place."))

(defclass review-scroll (ui-scroll-view) ()
  (:documentation "A scroll view that takes the room it is given instead of asking for its content's."))
(defmethod ui-measure ((node review-scroll) width height) (values 42 42))

(defun mono-advance () (max 1 (measure-text "M" :font :mono)))

(defun set-review-model (view buffer proposal hunk message)
  (let ((ready (and buffer (eq (side2-buffer-text-state buffer) :ready))))
    (setf (view-buffer view) buffer
          (view-hunk view) hunk
          (view-message view) message
          (view-line-spans view) nil
          (view-rows view) (if ready (review-rows buffer proposal) #())
          (view-max-columns view)
          (if ready
              (max (loop with octets = (side2-buffer-octets buffer) with best = 0 with run = 0
                         for byte across octets
                         do (cond ((= byte 10) (setf best (max best run) run 0))
                                  ((= byte 9) (incf run 8))
                                  ((/= #x80 (logand #xC0 byte)) (incf run)))
                         finally (return (max best run)))
                   (loop for row across (view-rows view)
                         maximize (length (or (vrow-text row) ""))))
              0))
    (ui-invalidate view :layout t)))

(defmethod ui-measure ((view review-view) width height)
  (let ((buffer (view-buffer view)))
    (values (+ *review-gutter* 24 (* (view-max-columns view) (mono-advance))
               (if (and buffer (or (side2-buffer-diagnostics buffer)
                                   (side2-buffer-annotations buffer)))
                   420 0))
            (+ 6 (* *review-row-height* (max 1 (length (view-rows view))))))))

(defun line-spans (view)
  "Highlight spans of the view's buffer by line: a vector of (start end kind)
lists. Built once per model, when the first row asks."
  (or (view-line-spans view)
      (setf (view-line-spans view)
            (let* ((buffer (view-buffer view)) (spans (side2-buffer-highlights buffer))
                   (lines (make-array (1+ (side2-buffer-line-count buffer))
                                      :initial-element nil)))
              (when spans
                (loop for i from 0 below (length spans) by 3
                      do (let ((start (svref spans i)) (end (svref spans (1+ i))))
                           (when (< start end)
                             (loop for line from (side2-buffer-byte-line buffer start)
                                     to (side2-buffer-byte-line buffer (1- end))
                                   do (push (list start end (svref spans (+ 2 i)))
                                            (svref lines line)))))))
              lines))))

(defun row-notes (buffer line)
  "Diagnostics and annotations on 0-based LINE: (object kind text from to) each.
FROM and TO are 0-based character columns to underline, or NIL."
  (let ((number (1+ line)))
    (append
     (loop for diagnostic in (side2-buffer-diagnostics buffer)
           when (<= (side2-diagnostic-line diagnostic) number
                    (max (side2-diagnostic-line diagnostic) (side2-diagnostic-end-line diagnostic)))
             collect (list diagnostic
                           (case (side2-diagnostic-severity diagnostic)
                             (1 :error) (2 :warning) (t :info))
                           (and (= number (side2-diagnostic-line diagnostic))
                                (side2-diagnostic-message diagnostic))
                           (if (= number (side2-diagnostic-line diagnostic))
                               (max 0 (1- (side2-diagnostic-column diagnostic)))
                               0)
                           (and (= number (side2-diagnostic-end-line diagnostic))
                                (max 0 (1- (side2-diagnostic-end-column diagnostic))))))
     (loop for annotation in (side2-buffer-annotations buffer)
           when (= number (side2-annotation-line annotation))
             collect (list annotation :note (side2-annotation-text annotation) nil nil)))))

(defun row-paint (view row)
  "What drawing ROW needs, worked out the first time it is on screen: a plist of
:RUNS (x string kind), :MARK (x1 . x2), :UNDERLINES (x1 x2 kind), :NOTES
(kind . text), :MARKER and :WIDTH. X positions are pixels from the text origin,
measured with the font so wide and fallback glyphs stay aligned."
  (or (vrow-paint row)
      (setf (vrow-paint row)
            (let* ((buffer (view-buffer view)) (line (vrow-line row))
                   (text (or (vrow-text row) (side2-buffer-line-string buffer line))))
              (multiple-value-bind (shown columns) (display-columns text)
                (flet ((x-of (index)
                         (measure-text (subseq shown 0 (min (length shown)
                                                            (display-column columns index)))
                                       :font :mono)))
                  (let* ((length (length text))
                         (octets (side2-buffer-octets buffer))
                         (spans
                           (when (and line (< line (length (line-spans view))))
                             (multiple-value-bind (start end) (side2-buffer-line-bounds buffer line)
                               (sort (loop for (from to kind) in (svref (line-spans view) line)
                                           collect (list (utf8-char-count octets start (max start from))
                                                         (utf8-char-count octets start (min end to))
                                                         kind))
                                     #'< :key #'first))))
                         (runs nil) (at 0))
                    (flet ((run (from to kind)
                             (when (< from to)
                               (push (list (x-of from)
                                           (subseq shown (display-column columns from)
                                                   (display-column columns to))
                                           kind)
                                     runs))))
                      (loop for (from to kind) in spans
                            do (let ((from (max from at)) (to (min to length)))
                                 (when (< from to)
                                   (run at from nil)
                                   (run from to kind)
                                   (setf at to))))
                      (run at length nil))
                    (let ((notes (and line (row-notes buffer line))))
                      (list :runs (nreverse runs)
                            :mark (and (< (vrow-from row) (vrow-to row))
                                       (cons (x-of (vrow-from row)) (x-of (vrow-to row))))
                            :underlines
                            (loop for (nil kind nil from to) in notes
                                  when from
                                    collect (let* ((from (min from length))
                                                   (to (max (min (or to length) length)
                                                            (min length (1+ from)))))
                                              (list (x-of from) (max (+ 6 (x-of from)) (x-of to)) kind)))
                            :notes (loop for (nil kind message) in notes
                                         when message collect (cons kind (display-text message 90)))
                            :marker (loop for kind in '(:error :warning :info :note)
                                          when (find kind notes :key #'second) return kind)
                            :width (x-of length))))))))))

(defun row-object (view row)
  "What a click on ROW presents: its hunk, a note on its line, or the buffer."
  (or (vrow-hunk row)
      (and (vrow-line row) (first (first (row-notes (view-buffer view) (vrow-line row)))))
      (view-buffer view)))

(defun note-rgba (theme kind)
  (ecase kind
    (:error (theme-err-fg theme)) (:warning (theme-warn-fg theme))
    (:info (theme-muted-fg theme)) (:note (theme-syn-kw theme))))

(defun syntax-rgba (theme kind)
  (case kind
    ((:keyword :property) (theme-syn-kw theme))
    ((:type :function) (theme-syn-def theme))
    (:string (theme-syn-str theme))
    (:comment (theme-syn-com theme))
    ((:number :constant) (theme-syn-num theme))
    (t (theme-well-fg theme))))

(defmethod ui-render ((view review-view) canvas theme root)
  (let* ((scroll (ui-parent view)) (scrolled (typep scroll 'ui-scroll-view))
         (x (ui-draw-x view root)) (y (ui-draw-y view root))
         (top (if scrolled (ui-scroll-y scroll) 0))
         (left (if scrolled (ui-scroll-x scroll) 0))
         (visible-w (if scrolled (max 0 (- (ui-w scroll) 14)) (ui-w view)))
         (visible-h (if scrolled (max 0 (- (ui-h scroll) 14)) (ui-h view)))
         (row-h *review-row-height*) (gutter *review-gutter*)
         (rows (view-rows view))
         (first (max 0 (floor top row-h)))
         (last (min (length rows) (1+ (ceiling (+ top visible-h) row-h))))
         ;; The gutter stays at the left edge of what is visible.
         (gx (+ x left)) (tx (+ x gutter 6))
         (well (theme-well-base theme)) (fg (theme-well-fg theme))
         (old-bg (mix-rgba well (theme-err-fg theme) 0.20))
         (new-bg (mix-rgba well (theme-ok-fg theme) 0.18))
         (old-mark (mix-rgba well (theme-err-fg theme) 0.46))
         (new-mark (mix-rgba well (theme-ok-fg theme) 0.42)))
    (canvas-fill-rect canvas gx (+ y top) visible-w visible-h well)
    (when (zerop (length rows))
      (canvas-draw-text canvas (view-message view) (+ gx 12) (+ y top 12)
                        (theme-muted-fg theme) :font :ui))
    (with-canvas-clip (canvas (+ gx gutter) (+ y top) (max 0 (- visible-w gutter)) visible-h)
      (loop for index from first below last
            for row = (aref rows index)
            for ry = (+ y 3 (* index row-h))
            do (let ((paint (row-paint view row)) (kind (vrow-kind row)))
                 (unless (eq kind :context)
                   (canvas-fill-rect canvas (+ gx gutter) ry visible-w row-h
                                     (if (eq kind :old) old-bg new-bg))
                   (let ((mark (getf paint :mark)))
                     (when mark
                       (canvas-fill-rect canvas (+ tx (car mark)) (+ ry 1)
                                         (- (cdr mark) (car mark)) (- row-h 2)
                                         (if (eq kind :old) old-mark new-mark)))))
                 (loop for (rx text span) in (getf paint :runs)
                       do (canvas-draw-text canvas text (+ tx rx) (+ ry 2)
                                            (if span (syntax-rgba theme span) fg) :font :mono))
                 (loop for (from to note) in (getf paint :underlines)
                       do (canvas-fill-rect canvas (+ tx from) (+ ry row-h -3) (- to from) 2
                                            (note-rgba theme note)))
                 (loop with nx = (+ tx (getf paint :width) 24)
                       for (note . text) in (getf paint :notes)
                       do (let ((label (format nil "~(~A~): ~A" note text)))
                            (canvas-draw-text canvas label nx (+ ry 3) (note-rgba theme note)
                                              :font :ui-small)
                            (incf nx (+ 18 (measure-text label :font :ui-small))))))))
    (canvas-fill-rect canvas gx (+ y top) gutter visible-h (theme-gutter-bg theme))
    (loop for index from first below last
          for row = (aref rows index)
          for ry = (+ y 3 (* index row-h))
          do (let ((kind (vrow-kind row)) (marker (getf (row-paint view row) :marker)))
               (canvas-draw-text canvas (format nil "~4D" (vrow-number row)) (+ gx 4) (+ ry 3)
                                 (theme-muted-fg theme) :font :mono-small)
               (unless (eq kind :context)
                 (canvas-draw-text canvas (if (eq kind :old) "-" "+") (+ gx 42) (+ ry 2)
                                   (if (eq kind :old) (theme-err-fg theme) (theme-ok-fg theme))
                                   :font :mono))
               (when marker
                 (canvas-fill-rect canvas (+ gx 54) (+ ry 6) 7 7 (note-rgba theme marker)))
               (when (and (vrow-hunk row) (eq (vrow-hunk row) (view-hunk view)))
                 (canvas-fill-rect canvas (+ gx gutter -3) ry 3 row-h
                                   (bevel-ramp-base (theme-active-ramp theme))))))))

(defmethod ui-handle-pointer ((view review-view) phase x y button mods)
  (when (member phase '(:press :motion))
    (let* ((rows (view-rows view))
           (index (floor (- y (ui-y view) 3) *review-row-height*))
           (row (and (< -1 index (length rows)) (aref rows index))))
      ;; Inspect, hover mouse-doc, and splice act on what is under the pointer.
      (setf (ui-object view) (or (and row (row-object view row)) (view-buffer view) view))
      (when (and (eq phase :press) row (= button 272) (vrow-hunk row) (view-on-select view))
        (funcall (view-on-select view) (vrow-hunk row))
        t))))

(defmethod ui-pointer-action ((view review-view) (button (eql 272)))
  (values :select "Select hunk"))

;;; ---------------------------------------------------------------------------
;;; Reviewer: the tab
;;; ---------------------------------------------------------------------------

(defun reviewer-shown-p (app)
  (and (not (sidebar-only-p app))
       (eql *reviewer-tab* (ui-selected-index (widget app :tabs)))))

(defun review-buffers ()
  (loop for daemon in (side2-daemons)
        when (side2-daemon-live-p daemon) append (copy-list (side2-daemon-buffers daemon))))

(defun choose-review-buffer (app)
  "The buffer under review: the user's choice while side2d still has it, else
the first buffer with something to review."
  (let ((buffer (review-buffer app)))
    (if (and buffer
             (member (side2-object-daemon buffer) (side2-daemons))
             (member buffer (side2-daemon-buffers (side2-object-daemon buffer))))
        buffer
        (setf (review-hunk app) nil
              (review-buffer app) (find-if #'side2-buffer-hunks (review-buffers))))))

(defun choose-review-hunk (app buffer)
  (let ((hunks (and buffer (side2-buffer-hunks buffer))))
    (if (member (review-hunk app) hunks)
        (review-hunk app)
        (setf (review-hunk app) (first hunks)))))

(defvar *buffer-readers* (make-hash-table))
(defvar *terminal-readers* (make-hash-table))

(defun release-reader (object readers release)
  (when (and object (zerop (decf (gethash object readers 1))))
    (remhash object readers)
    (funcall release object)))

(defun sync-review-watch (app buffer)
  "Follow BUFFER's text only while the Reviewer is the tab on screen."
  (let ((wanted (and (reviewer-shown-p app) (not (closed-p app)) buffer)))
    (dolist (old (watched-buffers app))
      (unless (eq old wanted) (release-reader old *buffer-readers* #'side2-unwatch-buffer)))
    (when (and wanted (not (member wanted (watched-buffers app))))
      (incf (gethash wanted *buffer-readers* 0)))
    (setf (watched-buffers app) (and wanted (list wanted)))
    (when (and wanted (not (side2-buffer-watched-p wanted)))
      (side2-watch-buffer wanted))))

(defun review-agents ()
  "Live harnesses on all connected hosts, busiest first."
  (stable-sort
   (loop for agent in (side2-all-agents)
         for terminal = (side2-agent-terminal agent)
         when (and terminal (side2-terminal-alive-p terminal)
                   (plusp (length (side2-agent-harness agent)))
                   (not (eq (side2-agent-state agent) :exited)))
           collect agent)
   #'< :key #'agent-rank))

(defun choose-review-target (app)
  "Validate the explicit TO choice again at send time. Never substitute a peer."
  (let ((agent (review-target app)))
    (when (typep agent 'side2-agent)
      (if (member agent (review-agents))
          agent
          (progn (setf (review-target app) :unavailable) nil)))))

(defun review-recipient-label (agent)
  "Include daemon identity even for endpoints with the same short display name."
  (let* ((daemon (side2-object-daemon agent))
         (endpoint (side2-daemon-endpoint daemon)))
    (format nil "@~A  ~A  [~D]" (display-text (endpoint-name endpoint) 16)
            (side2-agent-name agent) (side2-daemon-id daemon))))

(defun hunk-lines-text (hunk)
  (let ((preview (side2-hunk-preview hunk)))
    (if (null preview)
        "--"
        (let ((first (1+ (getf preview :first-line))) (old (length (getf preview :old))))
          (cond ((zerop old) (format nil "+~D" first))
                ((= old 1) (format nil "~D" first))
                (t (format nil "~D-~D" first (+ first old -1))))))))

;;; The selectors are narrow, so each row is one cell with what matters most
;;; first; the right end may be clipped.
(defun review-buffer-rows (&optional scope)
  (loop for buffer in (review-buffers)
        when (object-in-scope-p scope buffer)
          collect (list buffer
                        (format nil "~A~:[~; *~]~[~:;   ~:*~D hunk~:P~]"
                                (display-text (side2-buffer-label buffer) 24)
                                (side2-buffer-dirty-p buffer)
                                (length (side2-buffer-hunks buffer))))))

(defun review-hunk-rows (app buffer)
  (loop for hunk in (and buffer (side2-buffer-hunks buffer))
        for check = (current-check app hunk)
        collect (list hunk
                      (format nil "~A~@[  ~A~]  ~A" (hunk-lines-text hunk)
                              (cond ((not (side2-hunk-open-p hunk))
                                     (string-upcase (side2-hunk-status hunk)))
                                    (check (check-label check)))
                              (side2-hunk-name hunk)))))

(defun review-note-rows (buffer)
  (when buffer
    (append
     (loop for diagnostic in (side2-buffer-diagnostics buffer)
           collect (list diagnostic
                         (format nil "~D:~D  ~A  ~A" (side2-diagnostic-line diagnostic)
                                 (side2-diagnostic-column diagnostic)
                                 (side2-diagnostic-severity-label diagnostic)
                                 (display-text (side2-diagnostic-message diagnostic) 60))))
     (loop for annotation in (side2-buffer-annotations buffer)
           collect (list annotation
                         (format nil "~D  note  ~A" (side2-annotation-line annotation)
                                 (display-text (side2-annotation-text annotation) 60)))))))

(defun review-message (buffer)
  (cond ((not (side2-reviewer-available-p))
         "Buffer review needs a local side2d with desktop WebSocket support.")
        ((null buffer) "No buffer has pending hunks. Pick a buffer to read it.")
        (t (case (side2-buffer-text-state buffer)
             (:loading "Reading the buffer from side2d...")
             (:too-large "This buffer is too large to review here.")
             (:missing "side2d has closed this buffer.")
             (t "Reading the buffer from side2d...")))))

(defun reveal-row (app test)
  "Scroll the buffer view so the first row satisfying TEST is near the top."
  (let* ((view (widget app :review-view))
         (index (position-if test (view-rows view))))
    (when index
      (setf (ui-scroll-y (widget app :review-scroll))
            (max 0 (- (* index *review-row-height*) (* 5 *review-row-height*)))))
    index))

(defun reveal-review-object (app object)
  (typecase object
    (side2-hunk (reveal-row app (lambda (row) (eq object (vrow-hunk row)))))
    (side2-diagnostic
     (reveal-row app (lambda (row) (eql (vrow-line row) (1- (side2-diagnostic-line object))))))
    (side2-annotation
     (reveal-row app (lambda (row) (eql (vrow-line row) (1- (side2-annotation-line object))))))))

(defun select-review-buffer (app buffer)
  (unless (eq buffer (review-buffer app))
    (setf (review-buffer app) buffer (review-hunk app) nil (revealed app) nil
          (review-note app) "")
    (setf (ui-scroll-y (widget app :review-scroll)) 0))
  (refresh app))

(defun select-review-hunk (app hunk reveal)
  (setf (review-hunk app) hunk)
  (when reveal (setf (revealed app) nil))
  (refresh app))

(defun set-enabled (node value)
  (unless (eq (and value t) (and (ui-enabled-p node) t))
    (setf (ui-enabled-p node) (and value t))))

(defun review-chips (app objects)
  (let ((strip (widget app :review-chips)))
    (unless (equal objects (mapcar #'ui-object (ui-children strip)))
      (ui-rebuild-children
       strip (loop for object in objects
                   collect (make-instance 'ui-presentation-chip :object object
                                                                :ptype (present-object object)))))
    (ui-invalidate strip :layout t)))

(defun prune-stale-checks (app)
  "Remove entries from (CHECKS APP) whose hunks have disappeared, preserving any active check."
  (let ((tbl (checks app)))
    (when (plusp (hash-table-count tbl))
      (let ((active-check (job-check app))
            (stale nil))
        (maphash (lambda (hunk check)
                   (when (and (not (eq check active-check))
                              (not (side2-hunk-open-p hunk)))
                     (push hunk stale)))
                 tbl)
        (dolist (h stale) (remhash h tbl))))))

(defun refresh-reviewer (app)
  (prune-stale-checks app)
  (let* ((buffer (choose-review-buffer app))
         (hunk (choose-review-hunk app buffer))
         (proposal (and hunk (side2-hunk-proposal hunk)))
         (check (shown-check app hunk))
         (current (current-check app hunk))
         (target (choose-review-target app))
         (idle (null (active-job app)))
         (open (and hunk (side2-hunk-open-p hunk)
                    (side2-daemon-live-p (side2-object-daemon hunk)))))
    (sync-review-watch app buffer)
    ;; Keep docked prompt sheet collapse state strictly synchronized with scoped prompt content.
    (sync-prompt-sheet-visibility app)
    (set-rows (widget app :review-buffers) (review-buffer-rows (effective-scope app)))
    (set-rows (widget app :review-hunks) (review-hunk-rows app buffer))
    (set-rows (widget app :review-notes) (review-note-rows buffer))
    (dolist (entry (list (cons :review-buffers buffer) (cons :review-hunks hunk)))
      (unless (eq (cdr entry) (ui-value (widget app (car entry))))
        (setf (ui-value (widget app (car entry))) (cdr entry))
        (ui-invalidate (widget app (car entry)))))
    (let ((key (list buffer (and buffer (side2-buffer-stamp buffer)) proposal hunk
                     (review-message buffer))))
      (unless (equal key (review-key app))
        (setf (review-key app) key)
        (set-review-model (widget app :review-view) buffer proposal hunk (review-message buffer))))
    (when (and hunk (not (eq hunk (revealed app)))
               (reveal-review-object app hunk))
      (setf (revealed app) hunk))
    ;; The verdict comes first: a narrow window clips the strip from the right.
    (review-chips app (remove nil (list check hunk buffer)))
    (set-enabled (widget app :accept-hunk) open)
    (set-enabled (widget app :reject-hunk) open)
    (set-enabled (widget app :test-hunk)
                 (and open idle (lisp-source-p (side2-buffer-path buffer))
                      (eq (side2-buffer-text-state buffer) :ready)))
    (set-enabled (widget app :accept-reload)
                 (and open idle current (eq (check-state current) :pass)
                      (eq (check-mode current) :generix)))
    (set-enabled (widget app :send-hunk) (and hunk target t))
    (set-text (widget app :send-target)
              (cond (target (format nil "TO: ~A" (review-recipient-label target)))
                    ((eq :unavailable (review-target app)) "TO: unavailable — choose again")
                    (t "TO: choose agent")))
    (set-text (widget app :review-status)
              (cond ((plusp (length (review-note app))) (review-note app))
                    ((null buffer) "Nothing is waiting for review.")
                    ((null hunk)
                     (display-text (format nil "~A has no pending hunks." (side2-buffer-label buffer))
                                   120))
                    ((lisp-source-p (side2-buffer-path buffer))
                     "TEST IN SANDBOX compiles the patched file in a worker before you accept.")
                    (t "Accepting edits side2d's buffer. It does not save the file.")))))

(defun hunk-message (app hunk comment)
  "The note SEND TO AGENT pastes: where the hunk is, what it changes, what the
reviewer wrote, and the sandbox verdict if there is a current one."
  (let* ((buffer (side2-hunk-buffer hunk)) (preview (side2-hunk-preview hunk))
         (check (current-check app hunk))
         (text
           (with-output-to-string (out)
             (format out "Review of your proposed change to ~A (~A)~%"
                     (side2-buffer-path buffer) (side2-hunk-name hunk))
             (when (plusp (length comment)) (format out "Reviewer: ~A~%" comment))
             (when preview
               (format out "At line ~D:~%" (1+ (getf preview :first-line)))
               (loop for (line) in (getf preview :old) repeat 40 do (format out "- ~A~%" line))
               (loop for (line) in (getf preview :new) repeat 40 do (format out "+ ~A~%" line)))
             (when (and check (not (eq (check-state check) :running)))
               (format out "Sandbox check: ~A. ~A~%" (check-label check) (check-summary check))
               (loop for detail in (check-details check) repeat 6
                     do (format out "  ~A~%" detail))))))
    (subseq text 0 (min 8000 (length text)))))

(defun review-act (app action)
  "Run one action-bar button on the selected hunk."
  (let ((hunk (review-hunk app)))
    (cond
      ((null hunk) (review-say app "Select a hunk first"))
      (t
       (ecase action
         ((:accept :reject)
          (multiple-value-bind (sent problem)
              (invoke-command (if (eq action :accept) 'accept-hunk 'reject-hunk) hunk)
            (review-say app "~A" (if sent
                                     (format nil "~:[Rejecting~;Accepting~] ~A"
                                             (eq action :accept) (side2-hunk-name hunk))
                                     (or problem "side2d did not take the request")))))
         (:test (return-from review-act (start-sandbox-check app hunk)))
         (:reload (return-from review-act (accept-and-reload app hunk)))
         (:send
          (let ((agent (choose-review-target app)) (input (widget app :review-comment)))
            (if (null agent)
                (review-say app "Choose a live recipient with TO")
                (multiple-value-bind (sent problem)
                    (invoke-command 'send-to-side2-agent agent
                                    (hunk-message app hunk (ui-value input)))
                  ;; Queue acceptance cannot confirm delivery. Keep the draft.
                  (cond (sent
                         (review-say app "Queued for ~A. Check input before Enter."
                                     (review-recipient-label agent)))
                        (t (review-say app "~A" (or problem "side2d did not take the request")))))))))))
    (refresh app)))

(defun cycle-review-target (app)
  (let* ((agents (review-agents))
         (next (second (member (review-target app) agents))))
    (setf (review-target app) (or next (first agents)))
    (review-say app (if agents "" "No live agent available"))
    (refresh app)))

(defun build-reviewer (app)
  "The Reviewer tab: selectors on the left, the buffer and its actions on the right."
  (flet ((action (id text key)
           (control app 'ui-button id :label text
                    :action (lambda (node) (declare (ignore node)) (review-act app key)))))
    (let* ((buffers (control app 'ui-table :review-buffers
                             :headers '("Buffer")
                             :action (lambda (n) (select-review-buffer app (ui-value n)))))
           (hunks (control app 'ui-table :review-hunks :headers '("Pending hunk")
                           :action (lambda (n) (select-review-hunk app (ui-value n) t))))
           (notes (control app 'ui-table :review-notes :headers '("Diagnostics and notes")
                           :action (lambda (n) (reveal-review-object app (ui-value n)))))
           (view (control app 'review-view :review-view
                          :on-select (lambda (hunk) (select-review-hunk app hunk nil))))
           (scroll (control app 'review-scroll :review-scroll :weight 1 :children (list view))))
      (control
       app 'ui-split-pane :reviewer :ratio 3/10
       :children
       (list (make-instance 'ui-scroll-view :min-w 80 :children (list (ui-col buffers hunks notes)))
             (ui-col (control app 'ui-hstack :review-chips)
                     scroll
                     (ui-row (action :accept-hunk "ACCEPT HUNK" :accept)
                             (action :reject-hunk "REJECT HUNK" :reject)
                             (action :test-hunk "TEST IN SANDBOX" :test)
                             (action :accept-reload "ACCEPT & RELOAD" :reload))
                     (control app 'ui-button :send-target :label "TO: choose agent"
                              :hint "Cycle live agents across hosts. The bracketed number identifies the daemon."
                              :action (lambda (node) (declare (ignore node))
                                        (cycle-review-target app)))
                     (ui-row (control app 'ui-text-input :review-comment :weight 1)
                             (action :send-hunk "SEND TO AGENT" :send))
                     (control app 'ui-badge :review-status)))))))

(defun ensure-reviewer (app)
  "Give a Mission Control built before the Reviewer existed its fourth tab."
  (unless (widget app :reviewer)
    (let ((tabs (widget app :tabs)))
      (setf (review-key app) nil (revealed app) nil)
      (ui-attach tabs (build-reviewer app))
      (setf (slot-value tabs 'generix.ui::titles) (copy-list *tab-titles*)))))

(defun close-reviewer (app)
  (setf (closed-p app) t)
  (when (active-job app)
    (ignore-errors (generix.workbench-eval:cancel-job (active-job app)))
    (setf (active-job app) nil))
  (loop for (nil evaluator) on (evaluators app) by #'cddr
        do (ignore-errors (generix.workbench-eval:close-evaluator evaluator)))
  (setf (evaluators app) nil)
  (dolist (buffer (shiftf (watched-buffers app) nil))
    (release-reader buffer *buffer-readers* #'side2-unwatch-buffer)))

;;; ---------------------------------------------------------------------------
;;; Terminal: the grid widget
;;; ---------------------------------------------------------------------------
;;;
;;; The grid adapter keeps an attached terminal's cells off the Lisp heap and paints
;;; them itself. UI-RENDER has it paint the whole grid under the canvas clip.
;;; Between renders TERMINAL-PAINT-DIRTY has it paint only the rows a frame
;;; changed, straight into the window's canvas, and uploads just that
;;; rectangle. Neither allocates per frame.

(defparameter *terminal-tab* 4)

(defconstant +term-view-bytes+ 160 "sizeof (gx_term_view) in c/side2_term_painter.hpp.")
(defconstant +term-inset+ 2 "Pixels kept clear around the grid for the focus ring.")

(sb-alien:define-alien-routine ("generix_font_metrics" %font-metrics) sb-alien:void
  (font sb-sys:system-area-pointer)
  (cell-w sb-alien:int :out) (cell-h sb-alien:int :out) (ascender sb-alien:int :out))

;;; The sixteen ANSI colours as #xRRGGBB, derived from THEME-ANSI-PALETTE.
(defun %ansi-rgb24-palette (theme)
  "Convert THEME's 16-color RGBA ANSI palette to 24-bit #xRRGGBB values for the terminal painter."
  (let* ((src (theme-ansi-palette theme))
         (dst (make-array 16)))
    (dotimes (i 16 dst)
      (setf (svref dst i) (ash (svref src i) -8)))))

(defparameter *terminal-ansi-dark*
  (%ansi-rgb24-palette (or (find-if-not #'theme-well-light-p (list-themes))
                           (make-instance 'motif-theme :well-base #x181E24FF))))
(defparameter *terminal-ansi-light*
  (%ansi-rgb24-palette (or (find-if #'theme-well-light-p (list-themes))
                           (make-instance 'motif-theme :well-base #xF4F0E6FF))))

;;; Indices into a terminal view's KEY: what its view was laid out for. A
;;; change in any of them makes the next paint a full render.
(defconstant +tk-cols+ 0)
(defconstant +tk-rows+ 1)
(defconstant +tk-state+ 2)
(defconstant +tk-x+ 3)
(defconstant +tk-y+ 4)
(defconstant +tk-w+ 5)
(defconstant +tk-h+ 6)
(defconstant +tk-canvas-w+ 7)
(defconstant +tk-canvas-h+ 8)
(defconstant +tk-cell-w+ 9)
(defconstant +tk-cell-h+ 10)
(defconstant +tk-grid-x+ 11)
(defconstant +tk-grid-y+ 12)
(defconstant +tk-top+ 13)
;; What the header last showed.
(defconstant +tk-offset+ 14)
(defconstant +tk-total+ 15)
(defconstant +tk-shown-state+ 16)
(defconstant +tk-shown-cols+ 17)
(defconstant +tk-shown-rows+ 18)
(defconstant +tk-size+ 19)

(defvar *next-terminal-view-id* 0
  "Monotonic per-widget view identifier for independent per-view terminal damage tracking.")

(defclass ui-side2-terminal (ui-node)
  ((terminal :initform nil :accessor term-terminal)
   (view-id :initform (incf *next-terminal-view-id*) :reader term-view-id)
   ;; Foreign: a gx_term_view, then the four int32 of the painted rectangle.
   (view :initform nil :accessor term-view)
   (canvas :initform nil :accessor term-canvas)
   ;; Reusable offscreen BGRA canvas when parent window renders via GPU-UI.
   (gpu-canvas :initform nil :accessor term-gpu-canvas)
   ;; One pointer into the canvas per grid row, so an upload allocates nothing.
   (row-saps :initform #() :accessor term-row-saps)
   (key :initform (make-array +tk-size+ :element-type 'fixnum :initial-element -1)
        :reader term-key)
   (serial :initform -1 :accessor term-serial)
   (layouts :initform 0 :accessor term-layouts)
   (seen-layouts :initform -1 :accessor term-seen-layouts)
   (wheel :initform 0 :accessor term-wheel)
   (full-paints :initform 0 :accessor term-full-paints)
   (direct-paints :initform 0 :accessor term-direct-paints)
   (direct-rows :initform 0 :accessor term-direct-rows)
   ;; x, y, width and height of the last direct upload.
   (last-rect :initform (make-array 4 :element-type 'fixnum :initial-element 0)
              :reader term-last-rect)
   ;; True once this widget consumed the input event being dispatched.
   (took-input :initform nil :accessor term-took-input)
   ;; Cell selection for mouse drag / double-click / Ctrl+Shift+C copy.
   (sel-active :initform nil :accessor term-sel-active)
   (sel-dragging :initform nil :accessor term-sel-dragging)
   (sel-r0 :initform 0 :accessor term-sel-r0)
   (sel-c0 :initform 0 :accessor term-sel-c0)
   (sel-r1 :initform 0 :accessor term-sel-r1)
   (sel-c1 :initform 0 :accessor term-sel-c1)
   (last-click-ms :initform 0 :accessor term-last-click-ms)
   (last-click-r :initform -1 :accessor term-last-click-r)
   (last-click-c :initform -1 :accessor term-last-click-c)
   (click-streak :initform 0 :accessor term-click-streak)
   (on-input :initarg :on-input :initform nil :accessor term-on-input)
   (on-focus-toggle :initarg :on-focus-toggle :initform nil :accessor term-on-focus-toggle)
   (on-zoom :initarg :on-zoom :initform nil :accessor term-on-zoom)
   (owner-app :initarg :owner-app :initform nil :accessor term-owner-app))
  (:default-initargs :focusable-p t :weight 1 :min-w 80 :min-h 40)
  (:documentation "The screen of one attached side2 terminal. Keys typed while
it has the focus go to the terminal; drag/2x/3x-click selects cells for
Ctrl+Shift+C copy, Ctrl+Shift+V/Shift+Insert/middle-click pastes, the wheel and
Shift+PageUp/PageDown move through scrollback, and typing returns to the live tail."))

(defmethod (setf term-terminal) :before (value (node ui-side2-terminal))
  (unless (eq value (term-terminal node))
    (when (term-terminal node)
      (side2-release-terminal-view (term-terminal node) (term-view-id node)))
    (setf (term-sel-active node) nil
          (term-sel-dragging node) nil
          (term-click-streak node) 0)))

(defmethod ui-measure ((node ui-side2-terminal) width height) (values 160 80))
(defun note-terminal-layout (node)
  (setf (term-layouts node) (logand (1+ (term-layouts node)) most-positive-fixnum)))

(defmethod ui-layout :after ((node ui-side2-terminal) x y w h)
  (note-terminal-layout node))

(defun terminal-view-sap (node)
  (or (term-view node)
      (setf (term-view node)
            (sb-alien:alien-sap
             (sb-alien:make-alien (sb-alien:unsigned 8) (+ +term-view-bytes+ 16))))))

(defun release-terminal-view (node)
  (when (term-terminal node)
    (side2-release-terminal-view (term-terminal node) (term-view-id node)))
  (let ((sap (shiftf (term-view node) nil)))
    (when sap (sb-alien:free-alien (sb-alien:sap-alien sap (* (sb-alien:unsigned 8))))))
  (let ((gc (shiftf (term-gpu-canvas node) nil)))
    (when gc (ignore-errors (destroy-rgba-canvas gc))))
  (setf (term-canvas node) nil (term-row-saps node) #())
  (fill (term-key node) -1))

(defvar *side2-terminal-font-size* :auto
  "Side2 terminal font size: :AUTO (13px/11px auto-fit) or an integer pixel size 9..28.")

(defun side2-terminal-font-size ()
  "Current Side2 terminal font size (:AUTO or an integer pixel size 9..28)."
  *side2-terminal-font-size*)

(defvar *terminal-face-cache* nil
  "Shared by all terminal views. Rebuild on zoom or a live font reload.")

(defun terminal-fonts ()
  "Return the largest-first grid faces. Each lists regular and bold handles,
cell width, height, ascent and the native glyph drawing function."
  (let ((size *side2-terminal-font-size*)
        (regular generix.canvas::*font-regular*))
    (unless (and (eql size (first *terminal-face-cache*))
                 (eq regular (second *terminal-face-cache*)))
      (let ((draw (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped")))
        (flet ((face (font bold)
                 (when (and draw font)
                   (multiple-value-bind (_ cw ch ascent) (%font-metrics font)
                     (declare (ignore _))
                     (list font bold (max 1 cw) (max 1 ch) ascent draw)))))
          (let ((faces
                  (if (integerp size)
                      (let ((px (max 9 (min 28 size))))
                        (list (or (face (mono-font-handle px) (mono-font-handle px :bold-p t))
                                  (list nil nil (max 5 (round (* px 6) 10))
                                        (max 10 (round (* px 12) 10)) (max 8 (round (* px 9) 10))))))
                      (remove nil (list (face regular generix.canvas::*font-mono-bold*)
                                        (face generix.canvas::*font-mono-small* nil))))))
            (setf *terminal-face-cache* (list size regular faces))))))
    (third *terminal-face-cache*)))

(defun visible-rect (node root)
  "NODE's rectangle clipped by every ancestor, in canvas pixels."
  (let ((left (ui-x node)) (top (ui-y node))
        (right (+ (ui-x node) (ui-w node))) (bottom (+ (ui-y node) (ui-h node))))
    (loop for parent = (ui-parent node) then (ui-parent parent) while parent
          do (setf left (max left (ui-x parent)) top (max top (ui-y parent))
                   right (min right (+ (ui-x parent) (ui-w parent)))
                   bottom (min bottom (+ (ui-y parent) (ui-h parent)))))
    (let ((ox (if root (- (ui-draw-x node root) (ui-x node)) 0))
          (oy (if root (- (ui-draw-y node root) (ui-y node)) 0)))
      (values (+ left ox) (+ top oy) (+ right ox) (+ bottom oy)))))

(defun terminal-viewport (node root canvas)
  "Return inset logical edges and usable physical pixels. A damage clip covers
only the current repaint and must never affect a terminal's size claim."
  (multiple-value-bind (left top right bottom) (visible-rect node root)
    (let* ((sfp (if canvas (canvas-scale-fp canvas) +canvas-scale-fp-one+))
           (x0 (max 0 (+ left +term-inset+)))
           (y0 (max 0 (+ top +term-inset+)))
           (x1 (- right +term-inset+))
           (y1 (- bottom +term-inset+)))
      (when canvas
        (setf x1 (min x1 (canvas-width canvas))
              y1 (min y1 (canvas-height canvas))))
      ;; The native painter rounds each edge and each cell separately.
      (values x0 y0 x1 y1 (- (canvas-scale-px x1 sfp) (canvas-scale-px x0 sfp))
                          (- (canvas-scale-px y1 sfp) (canvas-scale-px y0 sfp)) sfp))))

(defun terminal-grid-size (node)
  "Columns, rows and cell size NODE has room for in its largest face."
  (let* ((root (ui-root-of node))
         (win (and root (generix.ui::root-window root)))
         (canvas (if win (native-window-canvas win) (term-canvas node))))
    (multiple-value-bind (x0 y0 x1 y1 width height sfp) (terminal-viewport node root canvas)
      (declare (ignore x0 y0 x1 y1))
      (let* ((face (first (terminal-fonts)))
             (cw (canvas-scale-px (or (third face) 8) sfp))
             (ch (canvas-scale-px (or (fourth face) 16) sfp))
             (cols (min 512 (floor width cw)))
             (rows (min 512 (floor height ch))))
        ;; Skip temporarily hidden or collapsed panes, including mid-split.
        (when (and (>= cols 2) (plusp rows))
          (values cols (min rows (floor 32768 cols)) cw ch))))))

(defun lay-out-terminal (node canvas theme root)
  "Describe NODE's place in CANVAS to the painter. Returns true when the
terminal has a grid to paint."
  (multiple-value-bind (cols rows state) (side2-terminal-geometry (term-terminal node))
    (multiple-value-bind (x0 y0 x1 y1 width height sfp) (terminal-viewport node root canvas)
      (let* ((sap (terminal-view-sap node)) (key (term-key node))
             (fonts (terminal-fonts))
             ;; The largest face that shows the whole grid, else the smallest.
             (face (or (loop for f in fonts
                             when (and (<= (* cols (canvas-scale-px (third f) sfp)) width)
                                       (<= (* rows (canvas-scale-px (fourth f) sfp)) height))
                               return f)
                       (car (last fonts))
                       '(nil nil 8 16 12)))
             (cell-w (third face)) (cell-h (fourth face))
             ;; A grid taller than the view keeps its last rows, where the prompt is.
             (grid-h (* rows (canvas-scale-px cell-h sfp)))
             (grid-y (if (> grid-h height)
                         (floor (* (- (canvas-scale-px y1 sfp) grid-h) +canvas-scale-fp-one+) sfp)
                         y0))
             (ansi (theme-ansi-palette theme))
             (fields (list x0 grid-y x0 y0 x1 y1 x0 y0 x1 y1 cell-w cell-h (fifth face)))
             (layout (list cols rows state (ui-draw-x node root) (ui-draw-y node root)
                           (ui-w node) (ui-h node) (canvas-width canvas) (canvas-height canvas)
                           cell-w cell-h x0 grid-y y0)))
        (declare (dynamic-extent fields layout))
        (flet ((address (font) (if font (sb-sys:sap-int font) 0)))
          (setf (sb-sys:sap-ref-64 sap 0) (address (first face))
                (sb-sys:sap-ref-64 sap 8) (address (second face))
                (sb-sys:sap-ref-64 sap 16) (or (sixth face) 0)))
        (loop for value in fields
              for offset from 24 by 4
              do (setf (sb-sys:signed-sap-ref-32 sap offset) value))
        (setf (sb-sys:sap-ref-32 sap 80) (ash (theme-well-fg theme) -8)
              (sb-sys:sap-ref-32 sap 84) (ash (theme-well-base theme) -8)
              (sb-sys:sap-ref-32 sap 88) (ash (theme-well-fg theme) -8))
        (dotimes (i 16)
          (setf (sb-sys:sap-ref-32 sap (+ 92 (* 4 i))) (ash (svref ansi i) -8)))
        (unless (and (eq canvas (term-canvas node))
                     (loop for value in layout for i from 0 always (= value (aref key i))))
          ;; A new canvas can change display scale with no logical resize.
          ;; Schedule a size check in TERMINAL-STEP, never an RPC in paint.
          (unless (eq canvas (term-canvas node)) (note-terminal-layout node))
          (loop for value in layout for i from 0 do (setf (aref key i) value))
          (setf (term-canvas node) canvas
                (term-row-saps node)
                (let* ((saps (make-array rows)) (stride (canvas-stride canvas))
                       (sfp (canvas-scale-fp canvas))
                       (px (canvas-scale-px x0 sfp))
                       (last-y (max 0 (1- (canvas-height canvas)))))
                  (dotimes (row rows saps)
                    (let ((y (min last-y (max y0 (+ grid-y (* row cell-h))))))
                      (setf (svref saps row)
                            (sb-sys:sap+ (canvas-sap canvas)
                                         (+ (* (canvas-scale-px y sfp) stride) (* 4 px)))))))))
        (and (plusp cols) (plusp rows) (< x0 x1) (< y0 y1))))))

(defun terminal-message (terminal)
  (cond ((null terminal) "No side2 terminal to show.")
        ((not (side2-terminal-attached-p terminal)) "Not attached.")
        (t (multiple-value-bind (cols rows state) (side2-terminal-geometry terminal)
             (declare (ignore cols rows))
             (if (= state 3)
                 (display-text (format nil "side2d refused the attach: ~A"
                                       (side2-terminal-error terminal))
                               100)
                 (format nil "Attaching to terminal #~D as an observer ..."
                         (side2-object-id terminal)))))))

(defun %side2-term-normalize-selection (node)
  (let ((r0 (term-sel-r0 node)) (c0 (term-sel-c0 node))
        (r1 (term-sel-r1 node)) (c1 (term-sel-c1 node)))
    (if (or (< r0 r1) (and (= r0 r1) (<= c0 c1)))
        (values r0 c0 r1 c1)
        (values r1 c1 r0 c0))))

(defun %side2-term-clear-selection (node)
  (when (or (term-sel-active node) (term-sel-dragging node))
    (setf (term-sel-active node) nil
          (term-sel-dragging node) nil)
    (ui-invalidate node)))

(defun %side2-physical-grid (key sfp)
  "Match %CL-PAINT-TERMINAL: round the origin and each cell extent separately."
  (values (canvas-scale-px (aref key +tk-grid-x+) sfp)
          (canvas-scale-px (aref key +tk-grid-y+) sfp)
          (canvas-scale-px (aref key +tk-cell-w+) sfp)
          (canvas-scale-px (aref key +tk-cell-h+) sfp)))

(defun %side2-term-point->cell (node x y &key (clamp t))
  "Map content-local logical pixels to the painted viewport row and column.
The grid already maps viewport rows into scrollback for both paint and copy."
  (let* ((key (term-key node))
         (cols (aref key +tk-cols+))
         (rows (aref key +tk-rows+))
         (canvas (term-canvas node)))
    (when (and canvas (plusp cols) (plusp rows))
      ;; The cached draw position includes the root origin, but not the
      ;; grid inset or the upward shift when only the last rows fit.
      (let* ((sfp (canvas-scale-fp canvas))
             (px (canvas-scale-px (+ (aref key +tk-x+) (- x (ui-x node))) sfp))
             (py (canvas-scale-px (+ (aref key +tk-y+) (- y (ui-y node))) sfp)))
        (multiple-value-bind (gx gy cw ch) (%side2-physical-grid key sfp)
          (let ((row (floor (- py gy) ch)) (col (floor (- px gx) cw)))
            (cond (clamp (values (max 0 (min (1- rows) row)) (max 0 (min (1- cols) col))))
                  ((and (< -1 row rows) (< -1 col cols)) (values row col)))))))))

(defun %side2-word-char-p (ch)
  (and ch (or (alphanumericp ch) (find ch "_-./:~+"))))

(defun side2-terminal-extract-text (terminal r0 c0 r1 c1)
  "Extract UTF-8 text from cell range [R0,C0]..[R1,C1] inclusive via SIDE2-TERMINAL-CELL."
  (when (and terminal (side2-terminal-attached-p terminal))
    (multiple-value-bind (cols rows) (side2-terminal-geometry terminal)
      (when (and (plusp cols) (plusp rows))
        (multiple-value-bind (sr sc er ec)
            (if (or (< r0 r1) (and (= r0 r1) (<= c0 c1)))
                (values r0 c0 r1 c1)
                (values r1 c1 r0 c0))
          (setf sr (max 0 (min (1- rows) sr))
                er (max 0 (min (1- rows) er))
                sc (max 0 (min (1- cols) sc))
                ec (max 0 (min (1- cols) ec)))
          (with-output-to-string (out)
            (loop for r from sr to er
                  for start-c = (if (= r sr) sc 0)
                  for end-c = (if (= r er) ec (1- cols))
                  do (let ((line (make-string (max 0 (1+ (- end-c start-c))) :initial-element #\Space)))
                       (loop for c from start-c to end-c
                             for i from 0
                             for cp = (side2-terminal-cell terminal r c)
                             when (and (integerp cp) (>= cp 32))
                               do (let ((ch (ignore-errors (code-char cp))))
                                    (when ch (setf (char line i) ch))))
                       (write-string (string-right-trim '(#\Space) line) out)
                       (when (< r er) (write-char #\Newline out))))))))))

(defun %side2-resolve-engine (&optional engine)
  (or engine
      generix.ui::*input-engine*
      (let ((s (and (boundp 'generix.session:*active-session*)
                    (symbol-value 'generix.session:*active-session*))))
        (and s (fboundp 'generix.session:session-engine)
             (funcall 'generix.session:session-engine s)))))

(defun %side2-copy-text (text &optional engine)
  (let ((eng (%side2-resolve-engine engine)))
    (copy-text-or-notify (and eng (generix.tier1:engine-backend eng)) text "SIDE2")))

(defun side2-terminal-copy-selection (node &optional engine)
  "Return the active selection only if the clipboard accepted it."
  (let ((terminal (term-terminal node)))
    (%side2-copy-text
     (when (and terminal (term-sel-active node))
       (multiple-value-bind (sr sc er ec) (%side2-term-normalize-selection node)
         (side2-terminal-extract-text terminal sr sc er ec)))
     engine)))

(defun side2-terminal-paste-clipboard (node &optional engine)
  "Paste Wayland clipboard text into NODE's attached terminal."
  (let ((terminal (term-terminal node)))
    (when (and terminal (side2-terminal-attached-p terminal))
      (let* ((eng (%side2-resolve-engine engine))
             (text (and eng (generix.tier1:engine-backend eng)
                        (generix.hal:backend-clipboard-get (generix.tier1:engine-backend eng)))))
        (side2-scroll-terminal terminal :tail)
        (%side2-term-clear-selection node)
        (when (and (stringp text) (plusp (length text)))
          (multiple-value-bind (sent problem) (side2-paste-to-terminal terminal text)
            (unless sent
              (multiple-value-setq (sent problem) (side2-send-terminal-text terminal text)))
            (when (and (term-on-input node) (or sent problem))
              (funcall (term-on-input node) sent problem))
            sent))))))

(defun side2-terminal-screen-text (terminal)
  "Extract the full visible screen text of attached TERMINAL, trimming trailing blank lines."
  (when (and terminal (side2-terminal-attached-p terminal))
    (multiple-value-bind (cols rows) (side2-terminal-geometry terminal)
      (declare (ignore cols))
      (when (plusp rows)
        (let ((lines (loop for r from 0 below rows
                           collect (or (side2-terminal-row-text terminal r) ""))))
          ;; Drop trailing blank lines so Copy Mode lands right on the last live output.
          (loop while (and lines (zerop (length (car (last lines)))))
                do (setf lines (butlast lines)))
          (with-output-to-string (out)
            (loop for (line . more) on lines
                  do (write-string line out)
                     (when more (write-char #\Newline out)))))))))

(defun side2-terminal-copy-screen (node &optional engine)
  "Copy NODE's full visible terminal text straight to the Wayland clipboard."
  (%side2-copy-text (side2-terminal-screen-text (term-terminal node)) engine))

(defun default-side2-copy-mode (terminal text)
  "Open TEXT from TERMINAL in a read-only Super-Workbench Editor buffer for Vim/Evil copy."
  (let* ((session (and (boundp 'generix.session:*active-session*)
                       (symbol-value 'generix.session:*active-session*)))
         (wb-win (and session (fboundp 'generix.session:session-workbench-win)
                      (ignore-errors (funcall 'generix.session:session-workbench-win session))))
         (wb-app (and wb-win (native-window-live-p wb-win) (native-window-app wb-win)))
         (wb-pkg (find-package "GENERIX.WORKBENCH"))
         (sel-buf (and wb-pkg (find-symbol "SELECT-BUFFER" wb-pkg)))
         (sel-mode (and wb-pkg (find-symbol "SELECT-MODE" wb-pkg)))
         (name (format nil "*side2-copy: ~A*"
                       (or (and (fboundp 'terminal-name) (funcall 'terminal-name terminal))
                           (format nil "#~D" (side2-object-id terminal))))))
    (cond
      ((and wb-app sel-buf (fboundp sel-buf) sel-mode (fboundp sel-mode))
       (let* ((buf (generix.editor:make-editor-buffer :name name :text (or text "") :syntax :plain))
              (nlines (length (generix.editor:buffer-lines buf))))
         (when (plusp nlines)
           (setf (generix.editor:buffer-cursor-line buf) (1- nlines)
                 (generix.editor:buffer-cursor-col buf) 0))
         (funcall sel-buf wb-app buf)
         (funcall sel-mode wb-app :code)
         buf))
      (t
       ;; Fallback when Workbench is not open: copy the full screen directly to clipboard.
       (%side2-copy-text text)))))

(defvar *side2-copy-mode-fn* 'default-side2-copy-mode
  "Function of (TERMINAL TEXT) invoked by Ctrl+Shift+E Copy Mode on UI-SIDE2-TERMINAL.")

(defun side2-terminal-open-copy-mode (node)
  "Snapshot NODE's terminal text into Copy Mode (Super-Workbench Editor by default)."
  (let ((terminal (term-terminal node)))
    (when (and terminal (side2-terminal-attached-p terminal) *side2-copy-mode-fn*)
      (let ((text (or (side2-terminal-screen-text terminal) "")))
        (%side2-term-clear-selection node)
        (funcall *side2-copy-mode-fn* terminal text)))))

(defun %side2-blend-selection-rect-phys (canvas px0 py0 pw ph rgba)
  "Alpha-blend selection tint RGBA (38% opacity) over physical CANVAS pixels [PX0,PY0,PW,PH]."
  (declare (type fixnum px0 py0 pw ph)
           (type (unsigned-byte 32) rgba))
  (when (and (plusp pw) (plusp ph))
    (let* ((sfp (generix.canvas:canvas-scale-fp canvas))
           (hi-p (> sfp generix.canvas:+canvas-scale-fp-one+))
           (phys-w (generix.canvas:canvas-pixel-width canvas))
           (phys-h (generix.canvas:canvas-pixel-height canvas))
           (sap (canvas-sap canvas))
           (sr (ldb (byte 8 24) rgba))
           (sg (ldb (byte 8 16) rgba))
           (sb (ldb (byte 8 8) rgba)))
      (multiple-value-bind (cl ct cr cb)
          (if hi-p
              (generix.canvas::%physical-clip-bounds canvas)
              (generix.canvas::%clip-bounds canvas))
        (let* ((x0 (max 0 cl px0))
               (y0 (max 0 ct py0))
               (x1 (min phys-w cr (+ px0 pw)))
               (y1 (min phys-h cb (+ py0 ph))))
          (when (and (< x0 x1) (< y0 y1))
            (let ((dl (generix.canvas::%canvas-gpu-dl canvas)))
              (when (and dl generix.canvas::*gpu-ui-fill-rect-hook*)
                (funcall (the function generix.canvas::*gpu-ui-fill-rect-hook*)
                         dl x0 y0 x1 y1 (logior (logand rgba #xFFFFFF00) #x62))
                (return-from %side2-blend-selection-rect-phys nil)))
            (loop for py fixnum from y0 below y1
                  for row-off fixnum = (* py phys-w 4)
                  do (loop for px fixnum from x0 below x1
                           for off fixnum = (+ row-off (* px 4))
                           for dst of-type (unsigned-byte 32) = (sb-sys:sap-ref-32 sap off)
                           for db = (ldb (byte 8 0) dst)
                           for dg = (ldb (byte 8 8) dst)
                           for dr = (ldb (byte 8 16) dst)
                           for nb = (ash (+ (* db 158) (* sb 98)) -8)
                           for ng = (ash (+ (* dg 158) (* sg 98)) -8)
                           for nr = (ash (+ (* dr 158) (* sr 98)) -8)
                           do (setf (sb-sys:sap-ref-32 sap off)
                                    (logior #xFF000000 (ash nr 16) (ash ng 8) nb))))))))))

(defun %side2-paint-selection (node canvas theme)
  (let* ((key (term-key node))
         (cols (aref key +tk-cols+))
         (rows (aref key +tk-rows+))
         (sap (term-view node))
         (x0 (sb-sys:signed-sap-ref-32 sap 32))
         (y0 (sb-sys:signed-sap-ref-32 sap 36))
         (x1 (sb-sys:signed-sap-ref-32 sap 40))
         (y1 (sb-sys:signed-sap-ref-32 sap 44))
         (tint (bevel-ramp-base (theme-active-ramp theme))))
    (multiple-value-bind (gx gy cw ch) (%side2-physical-grid key (canvas-scale-fp canvas))
      (multiple-value-bind (sr sc er ec) (%side2-term-normalize-selection node)
        ;; Use the same inset viewport as the native painter, including partially
        ;; visible first and last cells of a clipped grid.
        (with-widget-clip (canvas x0 y0 (- x1 x0) (- y1 y0))
          (loop for r from sr to (min er (1- rows))
                for start-c = (if (= r sr) sc 0)
                for end-c = (if (= r er) (min ec (1- cols)) (1- cols))
                when (<= start-c end-c)
                  do (%side2-blend-selection-rect-phys
                      canvas (+ gx (* start-c cw)) (+ gy (* r ch))
                      (* (1+ (- end-c start-c)) cw) ch tint)))))))

(defmethod ui-render ((node ui-side2-terminal) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node)) (terminal (term-terminal node))
         (ground (theme-well-base theme)))
    (if (and terminal (side2-terminal-attached-p terminal)
             (lay-out-terminal node canvas theme root))
        (let ((sap (term-view node)))
          ;; The painter fills everything inside the inset; this is the ring.
          (canvas-fill-rect canvas x y w +term-inset+ ground)
          (canvas-fill-rect canvas x (- (+ y h) +term-inset+) w +term-inset+ ground)
          (canvas-fill-rect canvas x y +term-inset+ h ground)
          (canvas-fill-rect canvas (- (+ x w) +term-inset+) y +term-inset+ h ground)
          (multiple-value-bind (left top right bottom) (generix.canvas::%clip-bounds canvas)
            (setf (sb-sys:signed-sap-ref-32 sap 48) left
                  (sb-sys:signed-sap-ref-32 sap 52) top
                  (sb-sys:signed-sap-ref-32 sap 56) right
                  (sb-sys:signed-sap-ref-32 sap 60) bottom))
          (setf (sb-sys:sap-ref-32 sap 76)
                (if (and (eq node (ui-focused-node root)) generix.ui::*window-focused-p*) 1 0))
          (if (generix.canvas::%canvas-gpu-dl canvas)
              ;; GPU-UI path: paint terminal into a tight offscreen BGRA canvas and blit via GPU textured quad.
              (let* ((vx0 (sb-sys:signed-sap-ref-32 sap 32))
                     (vy0 (sb-sys:signed-sap-ref-32 sap 36))
                     (vx1 (sb-sys:signed-sap-ref-32 sap 40))
                     (vy1 (sb-sys:signed-sap-ref-32 sap 44))
                     (tw (max 1 (- vx1 vx0)))
                     (th (max 1 (- vy1 vy0)))
                     (sfp (canvas-scale-fp canvas))
                     (off (term-gpu-canvas node)))
                (when (or (null off)
                          (/= (canvas-width off) tw)
                          (/= (canvas-height off) th)
                          (/= (canvas-scale-fp off) sfp))
                  (when off (ignore-errors (destroy-rgba-canvas off)))
                  (setf off (make-rgba-canvas tw th :scale-fp sfp)
                        (term-gpu-canvas node) off))
                (let ((gx (sb-sys:signed-sap-ref-32 sap 24))
                      (gy (sb-sys:signed-sap-ref-32 sap 28)))
                  (setf (sb-sys:signed-sap-ref-32 sap 24) (- gx vx0)
                        (sb-sys:signed-sap-ref-32 sap 28) (- gy vy0)
                        (sb-sys:signed-sap-ref-32 sap 32) 0
                        (sb-sys:signed-sap-ref-32 sap 36) 0
                        (sb-sys:signed-sap-ref-32 sap 40) tw
                        (sb-sys:signed-sap-ref-32 sap 44) th
                        (sb-sys:signed-sap-ref-32 sap 48) 0
                        (sb-sys:signed-sap-ref-32 sap 52) 0
                        (sb-sys:signed-sap-ref-32 sap 56) tw
                        (sb-sys:signed-sap-ref-32 sap 60) th)
                  (unwind-protect
                       (side2-paint-terminal terminal (sb-sys:sap-int (canvas-sap off))
                                             tw th (sb-sys:sap-int sap) t
                                             (+ (sb-sys:sap-int sap) +term-view-bytes+)
                                             (term-view-id node))
                    (setf (sb-sys:signed-sap-ref-32 sap 24) gx
                          (sb-sys:signed-sap-ref-32 sap 28) gy
                          (sb-sys:signed-sap-ref-32 sap 32) vx0
                          (sb-sys:signed-sap-ref-32 sap 36) vy0
                          (sb-sys:signed-sap-ref-32 sap 40) vx1
                          (sb-sys:signed-sap-ref-32 sap 44) vy1)))
                (canvas-blit-bgra-canvas canvas off vx0 vy0 tw th))
              (side2-paint-terminal terminal (sb-sys:sap-int (canvas-sap canvas))
                                    (canvas-width canvas) (canvas-height canvas)
                                    (sb-sys:sap-int sap) t (+ (sb-sys:sap-int sap) +term-view-bytes+)
                                    (term-view-id node)))
          (when (term-sel-active node)
            (%side2-paint-selection node canvas theme))
          ;; Between renders the damage is the whole grid area.
          (dotimes (i 4)
            (setf (sb-sys:signed-sap-ref-32 sap (+ 48 (* 4 i)))
                  (sb-sys:signed-sap-ref-32 sap (+ 32 (* 4 i)))))
          (incf (term-full-paints node)))
        (progn
          (fill (term-key node) -1 :end +tk-offset+)
          (canvas-fill-rect canvas x y w h ground)
          (canvas-draw-text canvas (terminal-message terminal) (+ x 10) (+ y 10)
                            (theme-muted-fg theme) :font :mono-small)))))

(defun terminal-layout-current-p (node root canvas cols rows state)
  "Can we use the grid placement recorded by the last paint?"
  (let ((key (term-key node)))
    (and canvas (eq canvas (term-canvas node))
         (= cols (aref key +tk-cols+)) (= rows (aref key +tk-rows+))
         (= state (aref key +tk-state+))
         (= (ui-draw-x node root) (aref key +tk-x+))
         (= (ui-draw-y node root) (aref key +tk-y+))
         (= (ui-w node) (aref key +tk-w+)) (= (ui-h node) (aref key +tk-h+))
         (= (canvas-width canvas) (aref key +tk-canvas-w+))
         (= (canvas-height canvas) (aref key +tk-canvas-h+)))))

(defun invalidate-embedded-terminal (node root terminal cols rows state)
  "Let the host composite changed rows with its own clips and overlays.
The grid serial is process-wide, so this particular view may be clean."
  (let* ((win (and root (generix.ui::root-window root)))
         (canvas (and win (native-window-canvas win))))
    (unless (and (not (term-sel-active node))
                 (terminal-layout-current-p node root canvas cols rows state))
      (return-from invalidate-embedded-terminal (ui-invalidate node)))
    (multiple-value-bind (first end) (side2-terminal-dirty-rows terminal (term-view-id node))
      (cond ((null first) (ui-invalidate node))
            ((< first end)
             ;; The painter rounds the grid origin and cell height separately
             ;; in physical pixels. Round damage outwards on the way back.
             (let* ((key (term-key node))
                    (scale (canvas-scale-fp canvas))
                    (y (aref key +tk-y+))
                    (origin (canvas-scale-px (aref key +tk-grid-y+) scale))
                    (height (canvas-scale-px (aref key +tk-cell-h+) scale)))
               (ui-invalidate node
                              :top (- (floor (* (+ origin (* first height)) +canvas-scale-fp-one+) scale) y)
                              :bottom (- (ceiling (* (+ origin (* end height)) +canvas-scale-fp-one+) scale) y))))))))

(defun terminal-paint-dirty (app node terminal cols rows state)
  "Paint the rows of TERMINAL that changed since they were last painted into
the window's canvas and upload only their rectangle. A grid whose place or
shape changed since its last render is left to a full render instead. The
steady path allocates nothing."
  ;; Painting ahead of a pending partial repaint is safe: that repaint renders
  ;; the same cells again inside its own rectangle.
  (let* ((root (ui-app-root app)) (win (generix.ui::root-window root))
         (engine (render-engine app)) (key (term-key node))
         (canvas (and win (native-window-canvas win))))
    (cond ((or (null win) (null engine) (null canvas)) nil)
          ;; GPU-UI windows render via display-list flush rather than raw-SAP upload.
          ((generix.canvas::%canvas-gpu-dl canvas) (ui-invalidate node))
          ;; A render of the whole window is due: it paints every row.
          ((and (native-window-dirty-p win) (null (generix.windows::window-damage win))) nil)
          ((or (term-sel-active node)
               (and (fboundp 'side2-activity-overlay-open-p)
                    (funcall 'side2-activity-overlay-open-p app))
               (not (terminal-layout-current-p node root canvas cols rows state)))
           (ui-invalidate node))
          (t
           (let* ((sap (term-view node)) (address (sb-sys:sap-int sap))
                  (painted (side2-paint-terminal
                            terminal (sb-sys:sap-int (canvas-sap canvas))
                            (canvas-width canvas) (canvas-height canvas)
                            address nil (+ address +term-view-bytes+)
                            (term-view-id node))))
             (when (plusp painted)
               (let* ((x (sb-sys:signed-sap-ref-32 sap 160)) (y (sb-sys:signed-sap-ref-32 sap 164))
                      (w (sb-sys:signed-sap-ref-32 sap 168)) (h (sb-sys:signed-sap-ref-32 sap 172))
                      (cell-h (aref key +tk-cell-h+)) (grid-y (aref key +tk-grid-y+))
                      (row (floor (- y grid-y) cell-h)) (saps (term-row-saps node))
                      ;; Damage comes back in logical pixels. The texture and
                      ;; backing store both use physical coordinates.
                      (stride (canvas-stride canvas))
                      (sfp (canvas-scale-fp canvas))
                      (px (canvas-scale-px x sfp)) (py (canvas-scale-px y sfp))
                      (texture (generix.tier1:surface-entry-texture-id (window-entry win)))
                      (rect (term-last-rect node)))
                 (when (and (plusp w) (plusp h))
                   (generix.hal:backend-upload-texture
                    (generix.tier1:engine-backend engine) texture px py
                    (- (canvas-scale-px (+ x w) sfp) px)
                    (- (canvas-scale-px (+ y h) sfp) py)
                    (if (and (= x (aref key +tk-grid-x+)) (< -1 row (length saps))
                             (= y (max (aref key +tk-top+) (+ grid-y (* row cell-h)))))
                        (svref saps row)
                        (sb-sys:sap+ (canvas-sap canvas) (+ (* py stride) (* 4 px))))
                    stride)
                   (generix.tier1:engine-mark-dirty engine)
                   (setf (aref rect 0) x (aref rect 1) y (aref rect 2) w (aref rect 3) h)
                   (incf (term-direct-paints node))
                   (incf (term-direct-rows node) painted)))))))))

(defmethod ui-repeatable-key-p ((node ui-side2-terminal) ks mods)
  (not (or (logbitp 6 mods) (<= #xffe1 ks #xffee))))

(defun default-side2-open-file (path &optional line col)
  "Surface Workbench and visit PATH at the optional 1-based LINE and COL."
  (let ((file (sb-ext:parse-native-namestring path)))
    ;; The editor reads the full file as text. Only sample on activation,
    ;; so recognizing paths in a transcript never reads their contents.
    (unless (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat file)))
      (error "Not a regular file: ~A" path))
    (with-open-file (in file :element-type '(unsigned-byte 8))
      (let ((sample (make-array 4096 :element-type '(unsigned-byte 8))))
        (when (find 0 sample :end (read-sequence sample in))
          (error "Cannot edit a binary file: ~A" path))))
    (let ((win (invoke-command 'open-workbench nil)))
      (when (native-window-live-p win)
        (generix.workbench:open-file-at-line (native-window-app win) file line col)))))

(defun default-side2-open-url (url)
  "Use the optional Nyxt bridge for web links. Nyxt accepts local HTML on its command line."
  (declare (special generix.session:*active-session*))
  (let* ((pkg (find-package :generix.nyxt-bridge))
         (open (and pkg (find-symbol "NYXT-OPEN-URL" pkg))))
    (or (and open (fboundp open) (not (uiop:string-prefix-p "file://" url))
             (funcall open url))
        (let* ((nyxt (find-executable-in-path "nyxt"))
               (backend (and generix.session:*active-session*
                             (generix.session:session-backend generix.session:*active-session*))))
          (unless nyxt (error "Nyxt is unavailable. Check the browser bridge or PATH."))
          (sb-ext:run-program
           "/usr/bin/env"
           (generix.palette:build-desktop-env-args
            (and backend (generix.hal:backend-display-name backend))
            (and backend (generix.hal:backend-xwayland-display backend))
            (list nyxt url))
           :wait nil :input nil :output nil :error nil)))))

(defvar *side2-open-url-fn* 'default-side2-open-url
  "Function of a validated HTTP(S) or local HTML file URL.")

(defvar *side2-open-file-fn* 'default-side2-open-file
  "Function of (PATH &optional LINE COL) for local editor links in Side2 Terminal and Chat.")

(defun %link-control-p (ch)
  (or (< (char-code ch) 32) (= (char-code ch) 127)))

(defun %web-url (text)
  (let ((prefix (cond ((and (> (length text) 8) (string-equal "https://" text :end2 8)) "https://")
                      ((and (> (length text) 7) (string-equal "http://" text :end2 7)) "http://"))))
    (when (and prefix (<= (length text) 4096)
               (not (find (char text (length prefix)) "/?#"))
               (not (find #\Space text)) (not (some #'%link-control-p text)))
      (if (uiop:string-prefix-p prefix text) text
          (concatenate 'string prefix (subseq text (length prefix)))))))

(defun %percent-decode-uri (str)
  "Decode percent-escaped UTF-8 octets, preserving literal plus signs."
  (if (not (find #\% str))
      str
      (let* ((bytes (sb-ext:string-to-octets str :external-format :utf-8))
             (end (length bytes))
             (out 0))
        (loop for i from 0 below end
              for hi = (and (= 37 (aref bytes i)) (< (+ i 2) end)
                            (digit-char-p (code-char (aref bytes (1+ i))) 16))
              for lo = (and hi (digit-char-p (code-char (aref bytes (+ i 2))) 16))
              do (setf (aref bytes out) (if lo (+ (* hi 16) lo) (aref bytes i)))
                 (when lo (incf i 2))
                 (incf out))
        (or (ignore-errors (sb-ext:octets-to-string bytes :end out :external-format :utf-8)) str))))

(defun %html-file-url (path suffix)
  ;; SIDE2 also runs in generix/base without the optional LSP URI library.
  (with-output-to-string (out)
    (write-string "file://" out)
    (loop for octet across (sb-ext:string-to-octets path :external-format :utf-8)
          for ch = (code-char octet)
          do (if (and (< octet 128) (or (alphanumericp ch) (find ch "/-._~")))
                 (write-char ch out)
                 (format out "%~2,'0X" octet)))
    (when suffix (write-string suffix out))))

(defun %html-path-p (path)
  (member (pathname-type (sb-ext:parse-native-namestring path)) '("html" "htm") :test #'string-equal))

(defvar *chat-source-daemon* nil
  "Daemon owning links and images in the transcript being projected or displayed.")

(defstruct (markdown-origin (:constructor %make-markdown-origin (host directory)))
  host directory)

(defun %markdown-origin (daemon directory)
  ;; NIL means local. An unconfigured remote must stay remote even if a file
  ;; with the same name happens to exist on the desktop.
  (let ((endpoint (and daemon (side2-daemon-endpoint daemon))))
    (typecase endpoint
      (side2-fleet-endpoint (%make-markdown-origin (endpoint-fleet-ssh endpoint) directory))
      (side2-forwarded-endpoint (%make-markdown-origin (endpoint-ssh-host endpoint) directory)))))

(defun %markdown-path-p (path)
  (let ((dot (position #\. path :from-end t)))
    (and dot (or (string-equal path ".md" :start1 dot)
                 (string-equal path ".markdown" :start1 dot)))))

(defun %open-side2-target (target &optional line col suffix origin)
  "Dispatch a resolved link from a terminal cell, transcript span or file button."
  (when target
    (handler-case
        (cond (origin (%open-remote-markdown origin target line col))
              ((%web-url target)
               (and *side2-open-url-fn* (funcall *side2-open-url-fn* target)))
              ((%html-path-p target)
               (and *side2-open-url-fn*
                    (funcall *side2-open-url-fn* (%html-file-url target suffix))))
              (*side2-open-file-fn* (funcall *side2-open-file-fn* target line col)))
      (error (e)
        (push-notification :app-name "SIDE2" :summary "Could not open link"
                           :body (princ-to-string e))
        nil))))

(defun %existing-file-path (candidate)
  (ignore-errors
    (let ((found (probe-file (sb-ext:parse-native-namestring candidate))))
      (when (and found (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat found))))
        (sb-ext:native-namestring found)))))

(defun %resolve-local-file (path base-dir)
  (when (and (plusp (length path)) (not (some #'%link-control-p path)))
    (cond ((char= #\/ (char path 0)) (%existing-file-path path))
          ((uiop:string-prefix-p "~/" path)
           (%existing-file-path (concatenate 'string (namestring (user-homedir-pathname)) (subseq path 2))))
          (t
           (loop for dir in (list base-dir (uiop:getcwd) (asdf:system-source-directory :generix))
                 thereis (and dir (plusp (length (namestring dir)))
                              (%existing-file-path
                               (concatenate 'string (string-right-trim "/" (namestring dir)) "/" path))))))))

(defun %path-number (text start end)
  (when (and (< start end) (<= (- end start) 10)
             (loop for i from start below end always (digit-char-p (char text i))))
    (parse-integer text :start start :end end)))

(defun parse-file-line-token (token &optional base-dir origin)
  "Return a file, optional line and column, HTML suffix and remote Markdown origin."
  (let* ((end (or (position-if (lambda (ch) (find ch "?#")) token) (length token)))
         (suffix (when (< end (length token)) (subseq token end)))
         (file-uri (and (>= end 7) (string-equal token "file://" :end1 7)))
         (start (cond ((not file-uri) 0)
                      ((and (> end 7) (char= #\/ (char token 7))) 7)
                      ((and (> end 16) (string-equal token "localhost/" :start1 7 :end1 17)) 16))))
    (when (and start (< start end) (not (some #'%link-control-p token)))
      (let* ((decoded (%percent-decode-uri (subseq token start end)))
             (colon (position #\: decoded :from-end t))
             (last-number (and colon (%path-number decoded (1+ colon) (length decoded))))
             (prev (and last-number (position #\: decoded :end colon :from-end t)))
             (line (and prev (%path-number decoded (1+ prev) colon)))
             (path (if last-number (subseq decoded 0 (if line prev colon)) decoded))
             (anchor (when (and suffix (> (length suffix) 2) (string-equal "#L" suffix :end2 2))
                       (%path-number suffix 2 (or (position-if-not #'digit-char-p suffix :start 2)
                                                  (length suffix))))))
        ;; A colon before the first slash would be an unsupported URI scheme.
        (unless (or (position #\: path :end (position #\/ path))
                    (some #'%link-control-p path))
          (let* ((remote (and origin (%markdown-path-p path) origin))
                 (found (if remote path (%resolve-local-file path base-dir))))
            (when found
              (values found (or anchor line last-number) (when line last-number)
                      (and suffix (not remote) (%html-path-p found) suffix) remote))))))))

(defun %resolve-side2-link (token base-dir &optional origin)
  (or (%web-url token) (parse-file-line-token token base-dir origin)))

(defun %side2-path-token-char-p (ch)
  (or (alphanumericp ch) (find ch "/._-~:+%#?=&@!$;,")))

(defun %link-token-end (text start &key markdown)
  "Keep balanced parentheses in destinations such as wiki URLs."
  (loop with depth = 0
        for i from start below (length text)
        for ch = (char text i)
        do (cond ((char= ch #\() (incf depth))
                 ((char= ch #\)) (if (zerop depth) (return i) (decf depth)))
                 ((and (not markdown) (not (%side2-path-token-char-p ch))) (return i)))
        finally (return (unless markdown (length text)))))

(defun %link-candidate-p (text start end)
  (or (position #\. text :start start :end end)
      (position #\/ text :start start :end end)
      (loop for name in '("Makefile" "Dockerfile" "README" "LICENSE")
            thereis (string-equal name text :start2 start :end2 end))))

(defun %strip-md-link-target (raw-target)
  "Normalize a Markdown destination, including image links. Unwrap <...> or strip trailing \"title\" / 'title'."
  (let ((tstr (string-trim '(#\Space #\Tab #\Return #\Newline) raw-target)))
    (cond
      ((and (>= (length tstr) 2) (char= #\< (char tstr 0)))
       (let ((gt (position #\> tstr :start 1)))
         (if gt (string-trim '(#\Space #\Tab) (subseq tstr 1 gt)) tstr)))
      (t
       (let ((sp (position #\Space tstr)))
         (if (and sp (< (1+ sp) (length tstr))
                  (member (char tstr (1+ sp)) '(#\" #\')))
             (subseq tstr 0 sp)
             tstr))))))

(defun %literal-link (text start)
  "Return the end and destination of a displayed Markdown link or inline code path."
  (case (char text start)
    (#\[
     (let* ((rb (position-if (lambda (ch) (or (char= ch #\Newline) (find ch "[]")))
                             text :start (1+ start)))
            (lp (and rb (char= #\] (char text rb)) (1+ rb)))
            (rp (and lp (< lp (length text)) (char= #\( (char text lp))
                     (%link-token-end text (1+ lp) :markdown t))))
       (when (and rp (not (position #\Newline text :start start :end rp)))
         (values (1+ rp) (%strip-md-link-target (subseq text (1+ lp) rp))))))
    (#\`
     (let ((end (position #\` text :start (1+ start))))
       (when (and end (not (position #\Newline text :start start :end end))
                  (%link-candidate-p text (1+ start) end))
         (values (1+ end) (subseq text (1+ start) end)))))))

(defun %map-side2-links (fn text base-dir &key at origin markup)
  "Visit recognized tokens, optionally only the token containing terminal column AT."
  (flet ((candidate (ch)
           (or (%side2-path-token-char-p ch) (and markup (find ch "[`"))))
         (visit (start end token)
           (multiple-value-bind (target line col suffix source)
               (%resolve-side2-link token base-dir origin)
             (when target (funcall fn start end target line col suffix source)))))
    (loop with next = 0
          for start = (position-if #'candidate text :start next)
          while (and start (or (null at) (<= start at)))
          do (multiple-value-bind (stop literal) (when markup (%literal-link text start))
               (cond (stop
                      (setf next stop)
                      (when (or (null at) (< at stop))
                        (visit start stop literal)))
                     ((%side2-path-token-char-p (char text start))
                      (let* ((stop (%link-token-end text start))
                             (end (1+ (or (position-if-not (lambda (ch) (find ch ".,;:!?")) text
                                                           :start start :end stop :from-end t)
                                          (1- start)))))
                        (setf next stop)
                        (when (and (< start end) (or (null at) (< at end))
                                   (%link-candidate-p text start end))
                          (visit start end (subseq text start end)))))
                     (t (setf next (1+ start))))))))

(defun %terminal-base-dir (terminal)
  (let ((pane (and terminal (side2-terminal-pane terminal))))
    (when pane
      (cond ((plusp (length (side2-pane-cwd pane))) (side2-pane-cwd pane))
            ((and (side2-pane-tab pane) (side2-tab-space (side2-pane-tab pane)))
             (side2-space-cwd (side2-tab-space (side2-pane-tab pane))))))))

(defun side2-terminal-path-at-cell (terminal row col &optional fallback-dir)
  "Read characters along ROW of attached TERMINAL via SIDE2-TERMINAL-CELL and
extract a web URL or file under COL. Returns NIL or (VALUES target line col
suffix origin). A non-NIL origin identifies remote Markdown, never a local path."
  (when (and terminal (side2-terminal-attached-p terminal))
    (multiple-value-bind (cols rows) (side2-terminal-geometry terminal)
      (when (and (< -1 row rows) (< -1 col cols))
        (let ((line (make-string cols :initial-element #\Space))
              (dir (or fallback-dir (%terminal-base-dir terminal))))
          (dotimes (c cols)
            (let ((cp (side2-terminal-cell terminal row c)))
              (when (and (integerp cp) (>= cp 32))
                (let ((ch (ignore-errors (code-char cp))))
                  (when ch (setf (char line c) ch))))))
          (%map-side2-links
           (lambda (start end target ln column suffix origin)
             (declare (ignore start end))
             (return-from side2-terminal-path-at-cell (values target ln column suffix origin)))
           line dir :at col :markup t :origin (%markdown-origin (side2-object-daemon terminal) dir)))))))

(defmethod ui-handle-key ((node ui-side2-terminal) kc ks mods state)
  (when (= state 1)
    ;; Ctrl+Shift+F toggles Terminal Focus mode even if the terminal disconnected.
    (when (and (= (logand mods #x0d) 5) (member ks '(#x46 #x66)) (term-on-focus-toggle node))
      (funcall (term-on-focus-toggle node))
      (return-from ui-handle-key t))
    ;; Ctrl+Shift+Q toggles/shows the docked prompt sheet from anywhere (including PTY).
    (when (and (= (logand mods #x4d) 5) (member ks '(#x51 #x71)) (fboundp '%app-for-ui-node))
      (let ((owner (funcall '%app-for-ui-node node)))
        (when owner
          (toggle-prompt-sheet owner)
          (return-from ui-handle-key t))))
    ;; Ctrl+Shift+A toggles the floating Activity/Thinking overlay (never forwarded to PTY).
    (when (and (= (logand mods #x4d) 5) (member ks '(#x41 #x61))
               (fboundp 'side2-handle-activity-shortcut))
      (when (funcall 'side2-handle-activity-shortcut node)
        (return-from ui-handle-key t)))
    ;; Ctrl+K toggles the Side2 thread fuzzy finder (never forwarded to side2d).
    (when (and (= (logand mods #x4d) 4) (member ks '(#x6b #x4b))
               (fboundp 'side2-handle-finder-shortcut))
      (when (funcall 'side2-handle-finder-shortcut node)
        (return-from ui-handle-key t)))
    ;; Dialog, quick-rename, and flat shell shortcuts (never forwarded to side2d PTY):
    ;; F2 (Quick-Rename viewed shell), Ctrl+N (Create), Ctrl+Shift+M (Manage modal),
    ;; Ctrl+Shift+D (Delete), Ctrl+Shift+T (Add shell), Ctrl+Shift+[ / ] (Prev/Next shell).
    (let ((clean-mods (logand mods #x4d)))
      (when (and (or (and (zerop clean-mods) (= ks #xffbf))
                     (and (= clean-mods 4) (member ks '(#x4e #x6e)))
                     (and (= clean-mods 5) (member ks '(#x4d #x6d #x44 #x64 #x74 #x54 #x5b #x7b #x5d #x7d))))
                 (fboundp 'side2-handle-dialog-shortcut))
        (let ((owner (or (term-owner-app node)
                         (and (fboundp '%app-for-ui-node) (funcall '%app-for-ui-node node)))))
          (when (and owner (funcall 'side2-handle-dialog-shortcut owner ks mods state))
            (return-from ui-handle-key t)))))
    ;; Ctrl+= / Ctrl++ / Ctrl+- / Ctrl+0 zoom the terminal font (before forwarding to side2d).
    (let ((clean (logand mods #x4d)))
      (when (and (logbitp 2 clean) (not (logbitp 3 clean)) (not (logbitp 6 clean)))
        (cond ((member ks '(#x3d #x2b #xffab))
               (if (term-on-zoom node) (funcall (term-on-zoom node) 1) (funcall 'zoom-side2-terminal 1))
               (return-from ui-handle-key t))
              ((member ks '(#x2d #x5f #xffad))
               (if (term-on-zoom node) (funcall (term-on-zoom node) -1) (funcall 'zoom-side2-terminal -1))
               (return-from ui-handle-key t))
              ((member ks '(#x30 #xffb0))
               (if (term-on-zoom node) (funcall (term-on-zoom node) :auto) (funcall 'zoom-side2-terminal :auto))
               (return-from ui-handle-key t)))))
    (let ((terminal (term-terminal node)))
      (when (and terminal (side2-terminal-attached-p terminal))
        (cond ((logbitp 6 mods) nil)        ; Super chords belong to the desktop
              ((<= #xffe1 ks #xffee) nil)   ; a modifier on its own
              ((and (= (logand mods #x0d) 1) (member ks '(#xff55 #xff56)))
               (%side2-term-clear-selection node)
               (side2-scroll-terminal terminal :pages (if (= ks #xff55) 1 -1))
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+E opens Copy Mode (terminal snapshot in Super-Workbench Editor).
              ((and (= (logand mods #x0d) 5) (member ks '(#x45 #x65)))
               (side2-terminal-open-copy-mode node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+Y copies the full visible terminal screen to clipboard.
              ((and (= (logand mods #x0d) 5) (member ks '(#x59 #x79)))
               (side2-terminal-copy-screen node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+C and Ctrl+Insert copy the active selection (never send SIGINT).
              ((or (and (= (logand mods #x0d) 5) (member ks '(#x43 #x63)))
                   (and (= (logand mods #x0d) 4) (= ks #xff63)))
               (side2-terminal-copy-selection node)
               (setf (term-took-input node) t))
              ;; Ctrl+Shift+V and Shift+Insert paste the clipboard.
              ((or (and (= (logand mods #x0d) 5) (member ks '(#x56 #x76)))
                   (and (= (logand mods #x0d) 1) (= ks #xff63)))
               (side2-terminal-paste-clipboard node)
               (setf (term-took-input node) t))
              (t
               ;; Typing is always about the prompt: clear selection and return to the live tail.
               (%side2-term-clear-selection node)
               (side2-scroll-terminal terminal :tail)
               (multiple-value-bind (sent problem) (side2-send-terminal-key terminal ks mods)
                 (when (and (term-on-input node) (or sent problem))
                   (funcall (term-on-input node) sent problem)))
               (setf (term-took-input node) t)))))))

(defmethod ui-handle-scroll ((node ui-side2-terminal) dx dy discrete)
  (let ((terminal (term-terminal node)))
    (when (and terminal (side2-terminal-attached-p terminal) (not (zerop dy)))
      (%side2-term-clear-selection node)
      (let ((lines (if (zerop discrete)
                       (multiple-value-bind (whole rest)
                           (truncate (+ dy (term-wheel node))
                                     (max 1 (aref (term-key node) +tk-cell-h+)))
                         (setf (term-wheel node) rest)
                         whole)
                       (* 3 (normalize-scroll-steps dy discrete)))))
        ;; Wheel down moves toward the tail.
        (unless (zerop lines) (side2-scroll-terminal terminal :lines (- lines))))
      (setf (term-took-input node) t))))

(defmethod ui-pointer-action ((node ui-side2-terminal) (button (eql 272)))
  (declare (ignore node))
  (values :focus "Click link to open · Drag to select · Ctrl+Shift+E Copy Mode · Ctrl+Shift+C/V Copy/Paste"))

(defmethod ui-pointer-action ((node ui-side2-terminal) (button (eql 274)))
  (declare (ignore node))
  (values :paste "Paste clipboard"))

(defmethod ui-pointer-action ((node ui-side2-terminal) (button (eql 273)))
  (if (term-sel-active node)
      (values :copy "Copy selection")
      (values :paste "Paste clipboard")))

(defmethod ui-handle-pointer ((node ui-side2-terminal) phase x y button mods)
  ;; The toolkit has already given a left press the keyboard focus.
  (let ((terminal (term-terminal node)))
    (case phase
      (:press
       (cond
         ;; Middle-click pastes clipboard text straight into the terminal.
         ((= button 274)
          (when (and terminal (side2-terminal-attached-p terminal))
            (side2-terminal-paste-clipboard node)
            (setf (term-took-input node) t))
          t)
         ;; Plain right-click (without Super): copies active selection, else pastes clipboard.
         ((and (= button 273) (not (logbitp 6 mods)))
          (when (and terminal (side2-terminal-attached-p terminal))
            (if (term-sel-active node)
                (when (side2-terminal-copy-selection node)
                  (%side2-term-clear-selection node))
                (side2-terminal-paste-clipboard node))
            (setf (term-took-input node) t))
          t)
         ((= button 272)
          (when (and terminal (side2-terminal-attached-p terminal))
            (multiple-value-bind (row col) (%side2-term-point->cell node x y :clamp nil)
              (when row
                ;; Keep the immediate Ctrl+click shortcut. Plain clicks are
                ;; disambiguated from selection drags on release.
                (when (logbitp 2 mods)
                  (multiple-value-bind (target line column suffix origin)
                      (side2-terminal-path-at-cell terminal row col)
                    (when target
                      (%open-side2-target target line column suffix origin)
                      (return-from ui-handle-pointer t))))
                (let* ((now (truncate (* 1000 (get-internal-real-time))
                                      internal-time-units-per-second))
                       (same-p (and (= row (term-last-click-r node))
                                    (= col (term-last-click-c node))
                                    (< (- now (term-last-click-ms node)) 400)))
                       (streak (if same-p (1+ (mod (term-click-streak node) 3)) 1))
                       (cols (aref (term-key node) +tk-cols+)))
                  (setf (term-last-click-ms node) now
                        (term-last-click-r node) row
                        (term-last-click-c node) col
                        (term-click-streak node) streak)
                  (cond
                    ((= streak 3)
                     ;; Triple-click selects the entire row.
                     (setf (term-sel-dragging node) nil
                           (term-sel-active node) t
                           (term-sel-r0 node) row (term-sel-c0 node) 0
                           (term-sel-r1 node) row (term-sel-c1 node) (max 0 (1- cols)))
                     (ui-invalidate node)
                     (return-from ui-handle-pointer t))
                    ((= streak 2)
                     ;; Double-click selects the word under the cursor.
                     (let ((c0 col) (c1 col))
                       (flet ((cell-word-p (c)
                                (let ((cp (side2-terminal-cell terminal row c)))
                                  (and (integerp cp) (>= cp 32)
                                       (%side2-word-char-p (ignore-errors (code-char cp)))))))
                         (when (cell-word-p col)
                           (loop while (and (> c0 0) (cell-word-p (1- c0))) do (decf c0))
                           (loop while (and (< (1+ c1) cols) (cell-word-p (1+ c1))) do (incf c1))))
                       (setf (term-sel-dragging node) nil
                             (term-sel-active node) t
                             (term-sel-r0 node) row (term-sel-c0 node) c0
                             (term-sel-r1 node) row (term-sel-c1 node) c1))
                     (ui-invalidate node)
                     (return-from ui-handle-pointer t))
                    (t
                     (setf (term-sel-dragging node) t
                           (term-sel-active node) nil
                           (term-sel-r0 node) row (term-sel-c0 node) col
                           (term-sel-r1 node) row (term-sel-c1 node) col)
                     (ui-invalidate node)
                     (return-from ui-handle-pointer (values t node))))))))
          t)))
      (:motion
       (when (and (eq node generix.ui::*captured-target*) (term-sel-dragging node))
         (multiple-value-bind (row col) (%side2-term-point->cell node x y)
           (when row
             (setf (term-sel-r1 node) row
                   (term-sel-c1 node) col
                   (term-sel-active node) (or (/= row (term-sel-r0 node))
                                              (/= col (term-sel-c0 node))))
             (ui-invalidate node)))
         t))
      ((:release :cancel)
       (when (term-sel-dragging node)
         (setf (term-sel-dragging node) nil)
         (when (and (eq phase :release) (= button 272) (zerop (logand mods #x4d))
                    (not (term-sel-active node)) terminal)
           (multiple-value-bind (row col) (%side2-term-point->cell node x y :clamp nil)
             (when (and (eql row (term-sel-r0 node)) (eql col (term-sel-c0 node)))
               (multiple-value-call #'%open-side2-target
                 (side2-terminal-path-at-cell terminal row col)))))
         t)))))

;;; ---------------------------------------------------------------------------
;;; Terminal: the tab
;;; ---------------------------------------------------------------------------

(defun terminal-shown-p (app)
  (and (not (sidebar-only-p app))
       (eql *terminal-tab* (ui-selected-index (widget app :tabs)))))

(defun all-terminals ()
  (loop for daemon in (side2-daemons) append (side2-daemon-terminals daemon)))

(defun reconnect-terminal (app previous terminals)
  "Rebind a surviving agent only after a verified match on its own endpoint.
Return a second true value while explicit selection or fresh metadata is needed."
  (let* ((old (side2-object-daemon previous))
         (ep (side2-daemon-endpoint old))
         (agent (side2-terminal-agent previous)))
    (when (and ep (not (side2-daemon-live-p old)) (member ep (side2-endpoints))
               agent (plusp (length (side2-agent-harness agent)))
               (plusp (length (side2-agent-external-session-id agent))))
      (let* ((daemon (endpoint-daemon ep))
             (candidate (and daemon (side2-daemon-live-p daemon)
                             (side2-find-terminal daemon (side2-object-id previous))))
             (current (and candidate (member candidate terminals)
                           (side2-terminal-alive-p candidate)
                           (side2-terminal-agent candidate))))
        (unless (and current
                     (equal (side2-agent-harness agent) (side2-agent-harness current))
                     (equal (side2-agent-external-session-id agent)
                            (side2-agent-external-session-id current)))
          (return-from reconnect-terminal (values nil t)))
        ;; Keep the new daemon's own prompt objects, subscriptions and grid.
        (flet ((retarget (object)
                 (cond ((eq object previous) candidate)
                       ((eq object agent) current)
                       ((and (typep object 'side2-pane)
                             (eq (side2-pane-terminal object) previous))
                        (or (side2-terminal-pane candidate) candidate))
                       (t object))))
          (setf (prompt-target app) (retarget (prompt-target app))
                (layout-target app) (retarget (layout-target app))))
        candidate))))

(defun choose-terminal (app)
  "Prefer a user pick, then a verified reconnect, then the first live terminal."
  (let* ((terminals (if (and (detach-scope app) (fboundp 'scoped-terminals))
                        (funcall 'scoped-terminals (detach-scope app))
                        (all-terminals)))
         (previous (or (term-choice app) (reconnect-choice app)))
         (selected (and previous (side2-daemon-live-p (side2-object-daemon previous))
                        (find previous terminals))))
    (setf (reconnect-choice app) nil)
    (when (and previous (not selected))
      (multiple-value-bind (fresh wait) (reconnect-terminal app previous terminals)
        (when wait
          (setf (reconnect-choice app) previous (term-choice app) nil)
          (return-from choose-terminal nil))
        (setf selected fresh)))
    (setf (term-choice app)
          (or selected (find-if #'side2-terminal-alive-p terminals) (first terminals)))))

(defun terminal-name (terminal)
  (or (and (fboundp 'side2-terminal-custom-name)
           (funcall 'side2-terminal-custom-name terminal))
      (let ((agent (side2-terminal-agent terminal)))
        (if agent
            (side2-agent-name agent)
            (format nil "terminal #~D" (side2-object-id terminal))))))

(defun terminal-status-text (app terminal)
  (cond ((null terminal) "No terminal")
        ((plusp (length (term-note app))) (display-text (term-note app) 80))
        ((not (side2-terminal-attached-p terminal)) "not attached")
        (t (multiple-value-bind (cols rows state offset total) (side2-terminal-geometry terminal)
             (case state
               (1 "attaching ...")
               (3 "unavailable")
               (t (let ((prompts (if (term-focused-p app) (length (side2-open-prompts)) 0)))
                    (format nil "~Dx~D ~:[observer~;claimed~]   ~:[~D of ~D line~:P back~;~
                               live tail~2*~]~:[~;   link lost~]~:[~;   [~D prompt~:P waiting]~]"
                            cols rows (and (eq terminal (term-claim app)) (term-claimed-size app))
                            (zerop offset) offset total (= state 4)
                            (plusp prompts) prompts))))))))

(defun set-toggle (node value)
  (unless (eq (and value t) (and (ui-value node) t))
    (setf (ui-value node) (and value t))
    (ui-invalidate node)))

(defun refresh-terminal-status (app)
  "Bring the header's size, scrollback and toggle indicators up to date."
  (let* ((node (widget app :terminal-view)) (terminal (term-terminal node)) (key (term-key node)))
    (multiple-value-bind (cols rows state offset total)
        (if (and terminal (side2-terminal-attached-p terminal))
            (side2-terminal-geometry terminal)
            (values 0 0 0 0 0))
      (setf (aref key +tk-shown-cols+) cols (aref key +tk-shown-rows+) rows
            (aref key +tk-shown-state+) state (aref key +tk-offset+) offset
            (aref key +tk-total+) total)
      (set-text (widget app :term-status) (terminal-status-text app terminal))
      (set-toggle (widget app :claim-size) (and terminal (eq terminal (term-claim app))))
      (set-toggle (widget app :follow-tail) (and (plusp state) (zerop offset)))
      (when (widget app :term-focus)
        (set-toggle (widget app :term-focus) (term-focused-p app)))
      (set-enabled (widget app :claim-size)
                   (and terminal (= state 2) (side2-terminal-alive-p terminal)))
      (set-enabled (widget app :follow-tail) (plusp state))
      (when (and (eq (term-view-mode app) :chat) (fboundp 'refresh-moshi-chat-header))
        (funcall 'refresh-moshi-chat-header app)))))

(defun release-terminal-claim (app)
  "Give a claimed terminal back the size it had, unless another live viewer still claims it."
  (let ((terminal (shiftf (term-claim app) nil)) (size (shiftf (term-claim-restore app) nil)))
    (setf (term-claimed-size app) nil (term-pending-size app) nil)
    (when (and terminal size (side2-terminal-attached-p terminal)
               (not (and (fboundp '%other-app-claiming-terminal-p)
                         (funcall '%other-app-claiming-terminal-p app terminal))))
      (side2-claim-terminal-size terminal (car size) (cdr size)))))

(defun claim-terminal-size (app)
  "Resize the shown terminal to fill the view. Returns true when a request went out.
When multiple live views display the same terminal, only the focused window claims PTY size."
  (let* ((node (widget app :terminal-view)) (terminal (term-terminal node)))
    (when (and terminal (plusp (ui-w node)))
      (when (and (fboundp 'side2-app-may-claim-terminal-p)
                 (not (funcall 'side2-app-may-claim-terminal-p app terminal)))
        (return-from claim-terminal-size nil))
      (multiple-value-bind (cols rows cell-w cell-h) (terminal-grid-size node)
        (unless cols (return-from claim-terminal-size nil))
        (multiple-value-bind (now-cols now-rows) (side2-terminal-geometry terminal)
          ;; The character count may stay fixed across display scales while
          ;; the PTY's pixel dimensions change.
          (let ((size (list cols rows cell-w cell-h)))
            (unless (equal size (or (term-pending-size app) (term-claimed-size app)))
              (flet ((confirmed (reply)
                       (when (eq size (term-pending-size app))
                         (setf (term-pending-size app) nil)
                         (if (eq (getf reply :kind) :ack)
                             (setf (term-claimed-size app) size)
                             (setf (term-claimed-size app) nil (term-claim app) nil
                                   (term-claim-restore app) nil
                                   (term-note app) (or (getf reply :message) "Size claim refused")))
                         (refresh-terminal-status app))))
                (multiple-value-bind (sent problem)
                    (side2-claim-terminal-size terminal cols rows :cell-width cell-w :cell-height cell-h
                                               :continuation #'confirmed)
                  (setf (term-note app) (or problem ""))
                  (when sent
                    (unless (eq terminal (term-claim app))
                      (setf (term-claim app) terminal
                            (term-claim-restore app) (cons now-cols now-rows)))
                    (setf (term-pending-size app) size)
                    (when (fboundp '%demote-other-terminal-claims)
                      (funcall '%demote-other-terminal-claims app terminal)))
                  sent)))))))))

(defun focus-terminal (app)
  "Header controls act on the terminal: typing goes on where it was."
  (let* ((node (widget app :terminal-view)) (root (ui-root-of node)))
    (when root (ui-focus root node))))

(defun toggle-terminal-claim (app on)
  (setf (term-note app) "")
  (if on
      (progn
        (setf (auto-claim-p app) t)
        (claim-terminal-size app))
      (progn
        (setf (auto-claim-p app) nil)
        (release-terminal-claim app)))
  (refresh-terminal-status app)
  (focus-terminal app))

(defun release-observed-terminal (app)
  (release-reader (shiftf (observed-terminal app) nil) *terminal-readers* #'side2-detach-terminal))

(defvar *mounted-controls* nil)

(defun %resolve-mc-app (target)
  (typecase target
    (mission-control-app target)
    (t (when (and target (fboundp 'embedded-control)
                  (ignore-errors (typep target 'workbench-mission-control)))
         (embedded-control target)))))

(defun %live-mission-control-apps ()
  (let ((apps nil))
    (dolist (view *mounted-controls*)
      (let ((app (embedded-control view)))
        (when (and (typep app 'mission-control-app) (not (closed-p app)))
          (pushnew app apps :test #'eq))))
    (let ((session (and (boundp 'generix.session:*active-session*)
                        (symbol-value 'generix.session:*active-session*))))
      (when session
        (let* ((win (and (fboundp 'generix.session:session-side2-win)
                         (ignore-errors (funcall 'generix.session:session-side2-win session))))
               (app (and win (native-window-live-p win) (native-window-app win))))
          (when (and (typep app 'mission-control-app) (not (closed-p app)))
            (pushnew app apps :test #'eq)))
        (when (fboundp 'generix.session:session-side2-detached-windows)
          (dolist (dwin (ignore-errors (funcall 'generix.session:session-side2-detached-windows session)))
            (let ((app (and dwin (native-window-live-p dwin) (native-window-app dwin))))
              (when (and (typep app 'mission-control-app) (not (closed-p app)))
                (pushnew app apps :test #'eq)))))))
    apps))

(defun %zoom-reset-label ()
  (if (integerp *side2-terminal-font-size*)
      (format nil "~Dpx" *side2-terminal-font-size*)
      "AUTO"))

(defun %apply-terminal-font-size (app)
  (when app
    (let ((node (widget app :terminal-view))
          (reset-btn (widget app :term-zoom-reset)))
      (when reset-btn
        (set-text reset-btn (%zoom-reset-label)))
      (when node
        (fill (term-key node) -1 :end +tk-offset+)
        (ui-invalidate node)
        (let ((terminal (term-terminal node)))
          (when (and terminal (eq terminal (term-claim app)))
            (claim-terminal-size app)
            (refresh-terminal-status app)))))))

(defun set-side2-terminal-font-size (size &optional target)
  "Set the Side2 terminal font size to :AUTO or an integer pixel size 9..28.
Re-renders and, when CLAIM SIZE is active, re-claims the terminal grid size."
  (let ((normalized (cond ((or (null size) (eq size :auto)) :auto)
                          ((numberp size) (max 9 (min 28 (round size))))
                          (t :auto))))
    (setf *side2-terminal-font-size* normalized)
    (let ((explicit (and target (%resolve-mc-app target))))
      (if explicit
          (%apply-terminal-font-size explicit)
          (dolist (app (%live-mission-control-apps))
            (%apply-terminal-font-size app))))
    normalized))

(defun zoom-side2-terminal (delta &optional target)
  "Adjust Side2 terminal font size by DELTA pixels, or reset to :AUTO when DELTA
is :AUTO or NIL. When currently :AUTO, starts from 13px."
  (if (or (null delta) (eq delta :auto))
      (set-side2-terminal-font-size :auto target)
      (let ((base (if (integerp *side2-terminal-font-size*) *side2-terminal-font-size* 13)))
        (set-side2-terminal-font-size (+ base delta) target))))

;;; ---------------------------------------------------------------------------
;;; Terminal: Chat mode (TranscriptFind / TranscriptWatch / TranscriptUpdate)
;;; ---------------------------------------------------------------------------

(defstruct (chat-message (:conc-name chat-message-))
  (role :assistant)
  (text "")
  (tool-name nil)
  (tool-detail nil)
  (file-refs nil)
  (model nil)
  (tool-args nil)
  (tool-output nil)
  (tool-diff nil)
  (tool-error-p nil)
  (turn-index nil)
  (images nil)
  (uid nil)
  (rev 0)
  (status nil))

(defun extract-file-refs (text &optional base-dir)
  "Return unique (LABEL TARGET LINE COL [HTML-SUFFIX [ORIGIN]]) references in display order."
  (when (and (stringp text) (plusp (length text)))
    (let ((refs nil) (seen nil))
      (%map-side2-links
       (lambda (start end target line col suffix origin)
         (let ((key (list* target line col (cond (origin (list nil origin))
                                                  (suffix (list suffix))))))
           (unless (member key seen :test #'equal)
             (push key seen)
             (push (cons (display-text (subseq text start end) 48) key) refs))))
       text base-dir :markup t :origin (%markdown-origin *chat-source-daemon* base-dir))
      (nreverse refs))))

(defun %reference-button (ref &optional (label (first ref)))
  (ui-btn label (lambda () (apply #'%open-side2-target (rest ref)))))

(defun %tool-input-detail (input)
  (cond ((hash-table-p input)
         (or (generix.json:json-field input "file_path")
             (generix.json:json-field input "path")
             (generix.json:json-field input "command")
             (generix.json:json-field input "pattern")
             (generix.json:json-field input "query")
             ""))
        ((stringp input) input)
        (t "")))

(defun %parse-content-messages (role content base-dir)
  "Turn a Claude/Codex message CONTENT (string or block vector) into CHAT-MESSAGE structs."
  (let ((messages nil))
    (cond
      ((stringp content)
       (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) content)))
         (when (plusp (length trimmed))
           (push (make-chat-message :role role :text trimmed
                                    :file-refs (extract-file-refs trimmed base-dir))
                 messages))))
      ((vectorp content)
       (let ((text-buf (make-string-output-stream))
             (has-text nil))
         (flet ((flush-text ()
                  (when has-text
                    (let ((txt (string-trim '(#\Space #\Tab #\Newline #\Return)
                                            (get-output-stream-string text-buf))))
                      (when (plusp (length txt))
                        (push (make-chat-message :role role :text txt
                                                 :file-refs (extract-file-refs txt base-dir))
                              messages)))
                    (setf text-buf (make-string-output-stream) has-text nil))))
           (loop for block across content
                 when (hash-table-p block) do
                   (let ((btype (generix.json:json-field block "type")))
                     (cond
                       ((equal btype "tool_use")
                        (flush-text)
                        (let* ((name (or (generix.json:json-field block "name") "tool"))
                               (detail (display-text (%tool-input-detail
                                                      (generix.json:json-field block "input"))
                                                     80))
                               (refs (extract-file-refs detail base-dir)))
                          (push (make-chat-message :role :tool :text ""
                                                   :tool-name name :tool-detail detail
                                                   :file-refs refs)
                                messages)))
                       ((equal btype "tool_result")
                        nil)
                       (t
                        (let ((txt (or (generix.json:json-field block "text")
                                       (generix.json:json-field block "output_text"))))
                          (when (and (stringp txt) (plusp (length txt)))
                            (when has-text (terpri text-buf))
                            (write-string txt text-buf)
                            (setf has-text t)))))))
           (flush-text)))))
    (nreverse messages)))

(defun %role-keyword (role-str)
  (cond ((string-equal role-str "user") :user)
        ((string-equal role-str "assistant") :assistant)
        ((string-equal role-str "tool") :tool)
        ((string-equal role-str "system") :system)
        (t :assistant)))

(defun %parse-jsonl-entry (obj base-dir)
  "Convert one parsed JSON object from an Antigravity/Claude/Codex/generic transcript into 0+ CHAT-MESSAGEs."
  (when (hash-table-p obj)
    (when (fboundp '%parse-agy-jsonl-entry)
      (multiple-value-bind (agy-msgs handled-p) (funcall '%parse-agy-jsonl-entry obj base-dir)
        (when handled-p
          (return-from %parse-jsonl-entry agy-msgs))))
    (let ((type (generix.json:json-field obj "type"))
          (msg (generix.json:json-field obj "message"))
          (payload (generix.json:json-field obj "payload"))
          (role (generix.json:json-field obj "role")))
      (cond
        ;; Claude Code: {"type":"user"|"assistant","message":{"role":...,"content":...}}
        ((and (member type '("user" "assistant") :test #'equal) (hash-table-p msg))
         (let ((mrole (%role-keyword (or (generix.json:json-field msg "role") type))))
           (%parse-content-messages mrole (generix.json:json-field msg "content") base-dir)))
        ;; Claude Code summary / system
        ((and (equal type "summary") (stringp (generix.json:json-field obj "summary")))
         (let ((txt (generix.json:json-field obj "summary")))
           (list (make-chat-message :role :system :text txt
                                    :file-refs (extract-file-refs txt base-dir)))))
        ;; Codex: {"type":"event_msg","payload":{"type":"user_message"|"agent_message","message":"..."}}
        ((and (equal type "event_msg") (hash-table-p payload))
         (let ((ptype (generix.json:json-field payload "type"))
               (text (or (generix.json:json-field payload "message")
                         (generix.json:json-field payload "text"))))
           (when (and (stringp text) (plusp (length text)))
             (cond ((equal ptype "user_message")
                    (list (make-chat-message :role :user :text text
                                             :file-refs (extract-file-refs text base-dir))))
                   ((equal ptype "agent_message")
                    (list (make-chat-message :role :assistant :text text
                                             :file-refs (extract-file-refs text base-dir))))))))
        ;; Codex: {"type":"response_item","payload":{...}}
        ((and (equal type "response_item") (hash-table-p payload))
         (let ((ptype (generix.json:json-field payload "type")))
           (cond ((equal ptype "message")
                  (let ((mrole (%role-keyword (or (generix.json:json-field payload "role") "assistant"))))
                    (%parse-content-messages mrole (generix.json:json-field payload "content") base-dir)))
                 ((equal ptype "function_call")
                  (let* ((name (or (generix.json:json-field payload "name") "call"))
                         (args (display-text (or (generix.json:json-field payload "arguments") "") 80)))
                    (list (make-chat-message :role :tool :tool-name name :tool-detail args
                                             :file-refs (extract-file-refs args base-dir))))))))
        ;; Generic tool entry: {"type":"tool","name":...,"detail":...}
        ((equal type "tool")
         (let* ((name (or (generix.json:json-field obj "name") "tool"))
                (detail (display-text (or (generix.json:json-field obj "detail")
                                          (%tool-input-detail (generix.json:json-field obj "input")))
                                      80)))
           (list (make-chat-message :role :tool :tool-name name :tool-detail detail
                                    :file-refs (extract-file-refs detail base-dir)))))
        ;; Generic: {"role":"user"|"assistant"|"system","content":...|"text":...}
        ((stringp role)
         (let ((content (or (generix.json:json-field obj "content")
                            (generix.json:json-field obj "text"))))
           (%parse-content-messages (%role-keyword role) content base-dir)))
        ;; Generic system with content/text
        ((equal type "system")
         (let ((txt (or (generix.json:json-field obj "content")
                        (generix.json:json-field obj "text"))))
           (when (and (stringp txt) (plusp (length txt)))
             (list (make-chat-message :role :system :text txt
                                      :file-refs (extract-file-refs txt base-dir))))))))))

(defvar *chat-pairing-app* nil
  "Bound during INGEST-CHAT-TRANSCRIPT-CHUNK so live tool results can pair with prior tool cards.")

(defun parse-transcript-jsonl (text &optional base-dir)
  "Parse newline-delimited JSONL transcript TEXT (Claude Code, Codex, or generic
format) into a list of CHAT-MESSAGE structs. Malformed or partial lines are skipped."
  (when (fboundp '%parse-transcript-jsonl-ext)
    (return-from parse-transcript-jsonl (funcall '%parse-transcript-jsonl-ext text base-dir)))
  (when (and (stringp text) (plusp (length text)))
    (let ((messages nil))
      (dolist (raw (uiop:split-string text :separator '(#\Newline)))
        (let ((line (string-trim '(#\Space #\Tab #\Return) raw)))
          (when (and (plusp (length line)) (char= #\{ (char line 0)))
            (let ((parsed (ignore-errors (generix.json:parse-json line))))
              (when parsed
                (dolist (m (%parse-jsonl-entry parsed base-dir))
                  (push m messages)))))))
      (nreverse messages))))

(defun %build-chat-text-widgets (text)
  "Split TEXT into prose UI-WRAPPED-LABELs and fenced code CHAT-CODE-LABELs."
  (let ((widgets nil) (in-code nil) (lines (uiop:split-string text :separator '(#\Newline))))
    (dolist (raw lines)
      (let ((trimmed (string-trim '(#\Space #\Tab #\Return) raw)))
        (cond
          ((eql 0 (search "```" trimmed))
           (setf in-code (not in-code)))
          (in-code
           (push (make-instance 'chat-code-label :text (display-text raw 160)) widgets))
          ((plusp (length trimmed))
           (push (make-instance 'ui-wrapped-label :text (display-text raw 400)) widgets)))))
    (nreverse widgets)))

(defun build-chat-message-widget (msg)
  "Build one retained widget representing CHAT-MESSAGE MSG."
  (when (fboundp 'build-moshi-chat-message-widget)
    (return-from build-chat-message-widget (funcall 'build-moshi-chat-message-widget msg)))
  (let ((role (chat-message-role msg))
        (refs (chat-message-file-refs msg)))
    (if (eq role :tool)
        (let* ((name (or (chat-message-tool-name msg) "Tool"))
               (detail (or (chat-message-tool-detail msg) ""))
               (caption (display-text (if (plusp (length detail))
                                          (format nil "[Tool: ~A ~A]" name detail)
                                          (format nil "[Tool: ~A]" name))
                                      88))
               (first-ref (first refs)))
          (if first-ref
              (%reference-button first-ref caption)
              (make-instance 'ui-badge :text caption)))
        (let* ((header (ecase role
                         (:user "YOU")
                         (:assistant "ASSISTANT")
                         (:system "SYSTEM")
                         (:thinking "THINKING")
                         (:tool "TOOL")))
               (body-widgets (%build-chat-text-widgets (chat-message-text msg)))
               (ref-strip
                 (when refs
                   (apply #'ui-row (mapcar #'%reference-button refs)))))
          (make-instance 'ui-vstack :padding 2
                         :children (append (list (make-instance 'ui-badge :text header))
                                           body-widgets
                                           (when ref-strip (list ref-strip))))))))

(defun focus-chat-input (app)
  (let* ((input (widget app :chat-input))
         (root (and input (ui-root-of input))))
    (when root (ui-focus root input))))

(defun chat-current-prompt (app)
  (let ((node (widget app :terminal-view)))
    (open-session-prompt (and node (term-terminal node)))))

(defun refresh-chat-prompt-bar (app)
  "Keep the legacy inline chat prompt bar hidden; the unified bottom docked prompt sheet renders prompts for both PTY and Chat."
  (when (fboundp 'refresh-moshi-chat-prompt-bar)
    (return-from refresh-chat-prompt-bar (funcall 'refresh-moshi-chat-prompt-bar app)))
  (let ((bar (widget app :chat-prompt-bar)))
    (when bar
      (unless (eq (chat-prompt-key app) :unified)
        (setf (chat-prompt-key app) :unified)
        (when (ui-children bar)
          (ui-rebuild-children bar nil))
        (when (ui-visible-p bar)
          (setf (ui-visible-p bar) nil)
          (ui-invalidate bar :layout t))))))

(defun refresh-chat-ui (app &key scroll-to-end)
  (when (fboundp 'refresh-moshi-chat-ui)
    (return-from refresh-chat-ui (funcall 'refresh-moshi-chat-ui app :scroll-to-end scroll-to-end)))
  (let ((status (widget app :chat-status))
        (box (widget app :chat-messages))
        (scroll (widget app :chat-scroll)))
    (when status
      (set-text status (if (plusp (length (chat-status-text app)))
                           (display-text (chat-status-text app) 120)
                           "Chat view")))
    (when (and box scroll-to-end scroll)
      (setf (ui-scroll-y scroll) 1000000)
      (ui-invalidate scroll :layout t))
    (refresh-chat-prompt-bar app)))

(defun append-chat-messages (app new-messages)
  (when (fboundp 'append-moshi-chat-messages)
    (return-from append-chat-messages (funcall 'append-moshi-chat-messages app new-messages)))
  (when new-messages
    (setf (chat-messages-data app) (append (chat-messages-data app) new-messages))
    (let ((box (widget app :chat-messages)))
      (when box
        (dolist (m new-messages)
          (ui-attach box (build-chat-message-widget m)))
        (ui-invalidate box :layout t)))
    (refresh-chat-ui app :scroll-to-end t)))

(defun clear-chat-messages (app)
  (when (fboundp 'clear-moshi-chat-messages)
    (return-from clear-chat-messages (funcall 'clear-moshi-chat-messages app)))
  (setf (chat-messages-data app) nil
        (chat-pending-line app) "")
  (let ((box (widget app :chat-messages)))
    (when box
      (ui-rebuild-children box nil)
      (ui-invalidate box :layout t))))

(defun ingest-chat-transcript-chunk (app event &key drop-first-line (allow-truncate t))
  (let* ((prev-offset (chat-watch-offset app))
         (data (or (getf event :data) ""))
         (next-offset (getf event :next-offset))
         (file-size (getf event :file-size))
         (truncated (getf event :truncated))
         (terminal (chat-watch-terminal app))
         (base-dir (%terminal-base-dir terminal)))
    (when (and truncated
               (or allow-truncate
                   (and (integerp file-size) (< file-size prev-offset))
                   (and (integerp next-offset) (< next-offset prev-offset))))
      (clear-chat-messages app))
    (when (integerp next-offset)
      (setf (chat-watch-offset app) next-offset))
    (when (and drop-first-line (plusp (length data)))
      (let ((first-nl (position #\Newline data)))
        (setf data (if first-nl (subseq data (1+ first-nl)) ""))))
    (when (plusp (length data))
      (let* ((combined (concatenate 'string (chat-pending-line app) data))
             (last-nl (position #\Newline combined :from-end t)))
        (if last-nl
            (let ((complete (subseq combined 0 (1+ last-nl)))
                  (tail (subseq combined (1+ last-nl))))
              (setf (chat-pending-line app) tail)
              (let ((*chat-pairing-app* app)
                    (*chat-source-daemon* (chat-watch-daemon app)))
                (append-chat-messages app (parse-transcript-jsonl complete base-dir))))
            (setf (chat-pending-line app) combined))))))

(defun on-chat-transcript-update (app endpoint event)
  (when (and (not (closed-p app))
             (eq (term-view-mode app) :chat)
             (chat-watch-daemon app)
             (eq endpoint (side2-daemon-endpoint (chat-watch-daemon app)))
             (stringp (chat-watch-path app))
             (equal (getf event :path) (chat-watch-path app)))
    (ingest-chat-transcript-chunk app event)))

(defun chat-stop-watch (app)
  "Release the active transcript subscription."
  (incf (chat-watch-token app))
  (side2-unregister-transcript-stream-listener app)
  (let ((term (shiftf (chat-watch-terminal app) nil)))
    (setf (chat-watch-daemon app) nil (chat-watch-path app) nil
          (chat-watch-offset app) 0 (chat-pending-line app) "")
    (when term (side2-transcript-unsubscribe term))))

(defun nanocoder-terminal-p (terminal)
  "True for a Nanocoder terminal. Workbench uses the PTY for its interactive controls."
  (let* ((agent (and terminal (side2-terminal-agent terminal)))
         (pane (and terminal (not agent) (side2-terminal-pane terminal))))
    (string-equal "nanocoder" (cond (agent (side2-agent-harness agent))
                                   (pane (side2-pane-harness pane))
                                   (t "")))))

(defun sync-chat-watch (app)
  "Subscribe to the current terminal while the chat view is visible."
  (%sync-chat-watch-ext app))

(defun send-chat-input (app)
  "Send the Chat composer input to the active terminal via paste + Return."
  (let* ((input (widget app :chat-input))
         (text (and input (string-trim '(#\Space #\Tab #\Newline #\Return) (ui-value input))))
         (node (widget app :terminal-view))
         (terminal (and node (term-terminal node))))
    (when (and input (plusp (length text)) terminal (not (nanocoder-terminal-p terminal)))
      (multiple-value-bind (sent problem) (side2-paste-to-terminal terminal text)
        (cond
          (sent
           (side2-send-terminal-key terminal #xff0d 0)
           (setf (ui-value input) "")
           (ui-invalidate input))
          (t
           (setf (chat-status-text app) (or problem "Could not send message"))
           (refresh-chat-ui app))))
      (focus-chat-input app))))

(defun build-chat-pane (app)
  "The retained Chat view toggled beside :TERMINAL-VIEW inside :TERMINAL."
  (when (fboundp 'build-moshi-chat-pane)
    (return-from build-chat-pane (funcall 'build-moshi-chat-pane app)))
  (let* ((status (control app 'ui-badge :chat-status :text "Chat view"))
         (messages (control app 'ui-vstack :chat-messages :padding 4))
         (scroll (control app 'flex-scroll-view :chat-scroll :weight 1 :children (list messages)))
         (prompt-bar (control app 'ui-hstack :chat-prompt-bar :visible-p nil :padding 2))
         (input (control app 'ui-text-input :chat-input :weight 1
                         :action (lambda (node) (declare (ignore node)) (send-chat-input app))))
         (send-btn (control app 'ui-button :chat-send :label "SEND"
                            :action (lambda (node) (declare (ignore node)) (send-chat-input app)))))
    (control app 'ui-vstack :chat-pane :weight 1 :padding 0 :visible-p nil
             :children (list status scroll prompt-bar (ui-row input send-btn)))))

(defun side2-terminal-view-mode (target)
  "Current view mode of TARGET's Terminal tab: :PTY or :CHAT."
  (let ((app (%resolve-mc-app target)))
    (if app (term-view-mode app) :pty)))

(defun set-side2-terminal-view-mode (target mode)
  "Select :PTY or :CHAT. Nanocoder stays in :PTY here. SIDE2 Remote can show saved turns."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((term-view (widget app :terminal-view))
             (normalized (if (and (eq mode :chat)
                                  (not (nanocoder-terminal-p (and term-view (term-terminal term-view)))))
                             :chat :pty))
             (chat-pane (widget app :chat-pane))
             (toggle (widget app :term-chat-toggle)))
        (setf (term-view-mode app) normalized)
        (when (or (terminal-shown-p app) (member (active-view app) '(:terminal :chat)))
          (setf (active-view app) (if (eq normalized :chat) :chat :terminal)))
        (when toggle (set-toggle toggle (eq normalized :chat)))
        (when term-view (setf (ui-visible-p term-view) (eq normalized :pty)))
        (when chat-pane (setf (ui-visible-p chat-pane) (eq normalized :chat)))
        (sync-chat-watch app)
        (refresh-view-selector app)
        (refresh-card app)
        (let* ((body (widget app :body))
               (root (or (and body (ui-root-of body)) (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        (when (terminal-shown-p app)
          (if (eq normalized :chat)
              (focus-chat-input app)
              (focus-terminal app)))
        normalized))))

(defun terminal-switch-budget-ms (app terminal)
  ;; Compact chrome gives the PTY more rows. In a large local workspace
  ;; its resized frame often just misses the normal 12 ms deadline.
  (if (and (compact-chrome-p app) (auto-claim-p app)
           (let* ((daemon (side2-object-daemon terminal))
                  (ep (and daemon (side2-daemon-endpoint daemon))))
             (and (side2-cl-endpoint-p ep)
                  (not (typep ep '(or side2-fleet-endpoint side2-forwarded-endpoint))))))
      16 12))

(defun terminal-switch-pending-p (app now)
  "Coalesce the attaching and pre-resize frames, never past the original deadline."
  (let* ((until (term-switch-until app))
         (terminal (observed-terminal app)))
    (or (and until (< now until) terminal (side2-terminal-attached-p terminal)
             (terminal-shown-p app) (eq (term-view-mode app) :pty)
             (zerop (length (term-note app)))
             (multiple-value-bind (cols rows state) (side2-terminal-geometry terminal)
               (case state
                 (1 t)
                 (2 (let ((size (term-claimed-size app)))
                      (or (term-pending-size app)
                          (and size (or (/= cols (first size)) (/= rows (second size))))))))))
        (setf (term-switch-until app) nil))))

(defun show-terminal (app terminal)
  "Make TERMINAL the one the view shows. The one it showed is detached, and
gets back any size claimed for it."
  (let* ((node (widget app :terminal-view)) (old (term-terminal node)))
    (unless (eq old terminal)
      ;; Leave an already painted Workbench intact while the new subscription
      ;; starts. Input, socket polling and every other window continue normally.
      (setf (term-switch-until app)
            (and old terminal (= 2 (aref (term-key node) +tk-state+))
                 (eq (term-view-mode app) :pty) (terminal-shown-p app)
                 (let ((root (ui-root-of node)))
                   (and root (not (eq root (ui-app-root app)))))
                 (+ (cl-side2:monotonic-ms) (terminal-switch-budget-ms app terminal))))
      (when (fboundp 'cancel-rename-terminal)
        (funcall 'cancel-rename-terminal app :focus nil))
      (when old
        (chat-stop-watch app)
        (when (eq old (term-claim app)) (release-terminal-claim app))
        (release-observed-terminal app))
      (setf (term-terminal node) terminal (term-note app) "" (term-wheel node) 0)
      (fill (term-key node) -1)
      (ui-invalidate node)
      (when (widget app :card)
        (refresh-card app)))
    (when (and terminal (terminal-shown-p app) (fboundp 'side2-mark-terminal-viewed))
      (when (funcall 'side2-mark-terminal-viewed terminal)
        (if (fboundp 'side2-refresh-tree-rows)
            (funcall 'side2-refresh-tree-rows app)
            (when (widget app :tree) (ui-invalidate (widget app :tree))))))))

(defun refresh-terminal (app)
  (let* ((node (widget app :terminal-view)) (terminal (choose-terminal app))
         (shown (terminal-shown-p app))
         (attach-p (and shown terminal (not (side2-terminal-attached-p terminal))))
         (terminals (if (and (detach-scope app) (fboundp 'scoped-terminals))
                        (funcall 'scoped-terminals (detach-scope app))
                        (all-terminals))))
    ;; Subscriptions are per session. Start the new observer before the
    ;; daemon has to resize the old PTY back and detach its last reader.
    (multiple-value-bind (attached problem) (when attach-p (side2-attach-terminal terminal))
      (show-terminal app terminal)
      (cond ((and shown terminal)
             (unless (eq terminal (observed-terminal app))
               (incf (gethash terminal *terminal-readers* 0))
               (setf (observed-terminal app) terminal))
             (when attach-p
               (setf (term-note app) (if attached "" (or problem "")))
               (fill (term-key node) -1)
               (ui-invalidate node))
             (when (and (auto-claim-p app) (fboundp 'maybe-auto-claim-terminal))
               (funcall 'maybe-auto-claim-terminal app)))
            (t (release-observed-terminal app))))
    (let ((btn (widget app :term-session)))
      (set-text btn
                (if terminal
                    (if (> (length terminals) 1)
                        (format nil "~A  (~D/~D)" (terminal-name terminal)
                                (1+ (or (position terminal terminals) 0)) (length terminals))
                        (terminal-name terminal))
                    (if (and terminals (reconnect-choice app)) "SELECT A SHELL" "NO TERMINAL")))
      (set-enabled btn (not (null (or terminal terminals))))
      (when (typep btn 'term-session-button)
        (%sync-term-session-tooltip btn terminal)))
    (when (widget app :term-zoom-reset)
      (set-text (widget app :term-zoom-reset) (%zoom-reset-label)))
    (let ((strip (widget app :term-chips))
          (objects (and terminal
                        (remove nil (list (side2-terminal-agent terminal) terminal)))))
      (unless (equal objects (mapcar #'ui-object (ui-children strip)))
        (ui-rebuild-children
         strip (loop for object in objects
                     collect (make-instance 'ui-presentation-chip
                                            :object object :ptype (present-object object))))
        (ui-invalidate strip :layout t)))
    ;; The foreground agent may change while the same shell is selected.
    (let ((chat-available (not (nanocoder-terminal-p terminal))))
      (dolist (key '(:term-chat-toggle :view-opt-chat))
        (let ((button (widget app key)))
          (when button (set-enabled button chat-available))))
      (if (and (not chat-available) (eq (term-view-mode app) :chat))
          (set-side2-terminal-view-mode app :pty)
          (sync-chat-watch app)))
    (when (and (activity-overlay-open-p app) (fboundp 'refresh-side2-activity-overlay))
      (funcall 'refresh-side2-activity-overlay app))
    (refresh-terminal-status app)))

(defun cycle-terminal (app)
  (let* ((terminals (if (and (detach-scope app) (fboundp 'scoped-terminals))
                        (funcall 'scoped-terminals (detach-scope app))
                        (all-terminals)))
         (cur (term-terminal (widget app :terminal-view)))
         (rest (cdr (member cur terminals))))
    (cond
      ((and cur (<= (length terminals) 1))
       (focus-terminal app))
      (terminals
       (setf (term-choice app) (or (first rest) (first terminals)))
       (refresh-terminal app)
       (if (eq (term-view-mode app) :chat)
           (focus-chat-input app)
           (focus-terminal app))))))

(defun terminal-step (app node)
  "Once per compositor step while the Terminal tab is shown. With no new frame
and no new layout this compares two counters."
  (let ((serial (side2-terminal-serial)) (layouts (term-layouts node)))
    (unless (and (= serial (term-serial node)) (= layouts (term-seen-layouts node)))
      (let ((resized (/= layouts (term-seen-layouts node))) (terminal (term-terminal node)))
        (setf (term-serial node) serial (term-seen-layouts node) layouts)
        (when (and terminal (side2-terminal-attached-p terminal))
          ;; Auto-claim when enabled and terminal becomes ready/laid out.
          (when (and (auto-claim-p app)
                     (not (eq terminal (term-claim app)))
                     (fboundp 'maybe-auto-claim-terminal))
            (funcall 'maybe-auto-claim-terminal app))
          ;; A claimed terminal follows the view's size.
          (when (and resized (eq terminal (term-claim app)) (claim-terminal-size app))
            (refresh-terminal-status app))
          (multiple-value-bind (cols rows state offset total) (side2-terminal-geometry terminal)
            (let ((key (term-key node)))
              (unless (and (= cols (aref key +tk-shown-cols+)) (= rows (aref key +tk-shown-rows+))
                           (= state (aref key +tk-shown-state+))
                           (= offset (aref key +tk-offset+)) (= total (aref key +tk-total+)))
                (refresh-terminal-status app)))
            ;; The host owns damage tracking and clipping for an embedded grid.
            (let ((root (ui-root-of node)))
              (if (eq root (ui-app-root app))
                  (terminal-paint-dirty app node terminal cols rows state)
                  (invalidate-embedded-terminal node root terminal cols rows state)))))))))

;;; ---------------------------------------------------------------------------
;;; Compact Chrome, Master-Detail View Selector & Terminal Focus
;;; ---------------------------------------------------------------------------

(defparameter *view-choices*
  '((:terminal "Terminal (PTY)" 4)
    (:chat     "Chat (Transcript)" 4)
    (:agents   "Agents" 0)
    (:reviewer "Reviewer" 3)
    (:status   "Status" 1)
    (:prompts  "Prompts" 2))
  "Views exposed in the Master-Detail View Selector dropdown: (key label tab-index).")

(defun %view-short-name (view)
  (case view
    (:terminal "Terminal")
    (:chat "Chat")
    (:agents "Agents")
    (:reviewer "Reviewer")
    (:status "Status")
    (:prompts "Prompts")
    (t "Terminal")))

(defun %view-option-id (view)
  (case view
    (:terminal :view-opt-terminal)
    (:chat :view-opt-chat)
    (:agents :view-opt-agents)
    (:reviewer :view-opt-reviewer)
    (:status :view-opt-status)
    (:prompts :view-opt-prompts)))

(defun %sync-active-view-from-tab (app tab-index)
  (setf (active-view app)
        (case tab-index
          (0 :agents)
          (1 :status)
          (2 :prompts)
          (3 :reviewer)
          (4 (if (eq (term-view-mode app) :chat) :chat :terminal))
          (t :agents))))

(defun build-view-selector (app)
  "Master-Detail header at the top of the left sidebar: View dropdown + Scope breadcrumb.
Visible only in compact chrome / Workbench mode."
  (let* ((selector (control app 'ui-button :view-selector :label "VIEW: Terminal ▾" :weight 1
                            :action (lambda (node)
                                      (declare (ignore node))
                                      (setf (view-menu-open-p app) (not (view-menu-open-p app)))
                                      (apply-chrome-visibility app))))
         (menu (control app 'ui-vstack :view-menu :padding 2 :visible-p nil
                        :children
                        (loop for (key label nil) in *view-choices*
                              collect (let ((k key))
                                        (control app 'ui-button (%view-option-id k) :label label
                                                 :action (lambda (node)
                                                           (declare (ignore node))
                                                           (set-side2-active-view app k)))))))
         (scope-bar (control app 'ui-hstack :scope-bar :padding 0
                             :children
                             (list (control app 'ui-badge :scope-label :text "Scope: All" :weight 1)
                                   (control app 'ui-button :scope-clear :label "×" :min-w 22 :visible-p nil
                                            :action (lambda (node)
                                                      (declare (ignore node))
                                                      (clear-side2-scope app)))))))
    (control app 'side2-chrome-vbar :view-bar :rule-role :muted :padding 2 :visible-p nil
             :children (list (make-instance 'ui-hstack :padding 0 :children (list selector))
                             menu
                             scope-bar))))

(defun refresh-view-selector (app)
  "Update the View dropdown button, prompt count badge, and Scope breadcrumb."
  (let ((selector (widget app :view-selector))
        (prompts-opt (widget app :view-opt-prompts))
        (scope-lbl (widget app :scope-label))
        (scope-clr (widget app :scope-clear))
        (open-prompts (length (side2-open-prompts)))
        (view (active-view app)))
    (when selector
      (set-text selector
                (format nil "VIEW: ~A ~A~A"
                        (%view-short-name view)
                        (if (view-menu-open-p app) "▴" "▾")
                        (if (and (plusp open-prompts) (not (eq view :prompts)))
                            (format nil "  [~D!]" open-prompts)
                            ""))))
    (when prompts-opt
      (set-text prompts-opt
                (if (plusp open-prompts)
                    (format nil "Prompts (~D)" open-prompts)
                    "Prompts")))
    (when scope-lbl
      (set-text scope-lbl (scope-display-label (scope-target app))))
    (when scope-clr
      (setf (ui-visible-p scope-clr) (not (null (scope-target app)))))))

(defun side2-active-view (target)
  "Active Master-Detail view keyword on TARGET (:TERMINAL, :CHAT, :AGENTS, :REVIEWER, :STATUS, :PROMPTS)."
  (let ((app (%resolve-mc-app target)))
    (if app (active-view app) :agents)))

(defun set-side2-active-view (target view)
  "Switch TARGET's active Master-Detail view and synchronize the underlying tab and terminal/chat mode."
  (let ((app (%resolve-mc-app target))
        (spec (assoc view *view-choices*)))
    (when (and app spec)
      (let ((tab-index (third spec))
            (tabs (widget app :tabs)))
        (setf (active-view app) view
              (view-menu-open-p app) nil)
        (when (and (term-focused-p app) (not (member view '(:terminal :chat))))
          (set-side2-terminal-focus app nil))
        (when (and tabs (not (eql (ui-selected-index tabs) tab-index)))
          (setf (ui-selected-index tabs) tab-index
                (last-tab app) tab-index))
        (cond
          ((eq view :chat)
           (unless (eq (term-view-mode app) :chat)
             (set-side2-terminal-view-mode app :chat)))
          ((eq view :terminal)
           (unless (eq (term-view-mode app) :pty)
             (set-side2-terminal-view-mode app :pty))))
        (refresh app)
        (apply-chrome-visibility app)
        (cond
          ((eq (active-view app) :terminal) (focus-terminal app))
          ((eq (active-view app) :chat) (focus-chat-input app)))
        (active-view app)))))

(defun side2-scope-target (target)
  "Current Master-Detail scope object on TARGET (Space, Tab, Daemon, Endpoint, or NIL for All)."
  (let ((app (%resolve-mc-app target)))
    (and app (scope-target app))))

(defun set-side2-scope-target (target object)
  "Scope TARGET's detail views (Agents, Status, Reviewer, Prompts) to OBJECT (or NIL for All)."
  (let ((app (%resolve-mc-app target)))
    (when app
      (setf (scope-target app) object)
      (refresh app)
      (apply-chrome-visibility app)
      object)))

(defun clear-side2-scope (target)
  "Reset TARGET's Master-Detail scope back to All."
  (set-side2-scope-target target nil))

(defun side2-nav-open-p (target)
  "True when TARGET's left navigation sidebar is expanded."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (nav-open-p app))))))

(defun set-side2-nav-open (target open-p)
  "Expand or collapse TARGET's left navigation sidebar (leaving an 8px reopen sash in compact mode)."
  (let ((app (%resolve-mc-app target)))
    (when app
      (setf (nav-open-p app) (not (null open-p)))
      (apply-chrome-visibility app)
      (nav-open-p app))))

(defun toggle-side2-nav (target)
  "Toggle TARGET's left navigation sidebar."
  (set-side2-nav-open target (not (side2-nav-open-p target))))

(defun apply-chrome-visibility (app)
  "Synchronize chrome visibility with COMPACT-CHROME-P, Master-Detail state, and TERM-FOCUSED-P."
  (let ((focused (term-focused-p app))
        (compact (compact-chrome-p app))
        (layout-open (layout-bar-open-p app))
        (nav-open (nav-open-p app))
        (hosts-open (hosts-drawer-open-p app))
        (tabs (widget app :tabs))
        (outer (widget app :outer)))
    (when (widget app :toolbar)
      (setf (ui-visible-p (widget app :toolbar)) (not focused)))
    (when (widget app :nav-toggle)
      (setf (ui-visible-p (widget app :nav-toggle)) compact)
      (set-text (widget app :nav-toggle) (if nav-open "«" "»")))
    (when (widget app :hosts-toggle)
      (setf (ui-visible-p (widget app :hosts-toggle)) compact)
      (set-text (widget app :hosts-toggle) (if compact "+HOST" "+ HOST"))
      (set-toggle (widget app :hosts-toggle) hosts-open))
    (let* ((tb (widget app :toolbar))
           (resnap (or (widget app :resnapshot)
                       (and tb (find :resnapshot (ui-children tb) :key #'ui-id))))
           (reconn (or (widget app :reconnect)
                       (and tb (find :reconnect (ui-children tb) :key #'ui-id))))
           (pop-out (or (widget app :pop-out)
                        (and tb (find :pop-out (ui-children tb) :key #'ui-id)))))
      (when resnap
        (setf (ui-visible-p resnap) (not compact)))
      (when reconn
        (set-text reconn (if compact "↻" "RECONNECT ALL")))
      (when pop-out
        (set-text pop-out (if compact "↗" "DETACH"))))
    (when (widget app :sync-activities)
      (set-text (widget app :sync-activities) (if compact "SYNC" "SYNC ACTIVITIES")))
    (when (widget app :hosts-bar)
      (setf (ui-visible-p (widget app :hosts-bar))
            (and (not focused) (or (not compact) hosts-open))))
    (when (widget app :chips)
      (setf (ui-visible-p (widget app :chips)) (and (not focused) (not compact))))
    (when (widget app :term-chips)
      (setf (ui-visible-p (widget app :term-chips)) (not compact)))
    (when (widget app :claim-size)
      (set-text (widget app :claim-size) (if compact "CLAIM" "CLAIM SIZE")))
    (when (widget app :follow-tail)
      (set-text (widget app :follow-tail) (if compact "TAIL" "FOLLOW TAIL")))
    (when (widget app :view-bar)
      (setf (ui-visible-p (widget app :view-bar)) compact))
    (when (widget app :view-menu)
      (setf (ui-visible-p (widget app :view-menu)) (and compact (view-menu-open-p app))))
    (when (widget app :layout-toggle)
      (setf (ui-visible-p (widget app :layout-toggle)) compact)
      (set-text (widget app :layout-toggle) (if layout-open "LAYOUT ▴" "LAYOUT ▾")))
    (when (widget app :layout-buttons)
      (setf (ui-visible-p (widget app :layout-buttons)) (or (not compact) layout-open)))
    (when (widget app :compact-toggle)
      (set-text (widget app :compact-toggle) (if compact "CMPT" "COMPACT"))
      (set-toggle (widget app :compact-toggle) compact))
    (when (widget app :tree)
      (let ((want-hdr (if compact '("Spaces & Shells") '("Daemons / Spaces / Tabs / Shells"))))
        (unless (equal want-hdr (table-headers (widget app :tree)))
          (setf (table-headers (widget app :tree)) want-hdr)
          (ui-invalidate (widget app :tree)))))
    (when (and tabs (typep tabs 'focusable-tab-view))
      (setf (tab-strip-hidden-p tabs) (or focused compact)))
    (when (and outer (typep outer 'collapsible-split))
      (when (and (typep outer 'side2-nav-split) (nav-drag-start outer)
                 (or focused (and compact (not nav-open))))
        (ui-handle-pointer outer :cancel 0 0 272 0))
      (cond
        (focused
         (setf (split-only-child outer) :second
               (split-reopen-strip-p outer) nil))
        ((and compact (not nav-open))
         (setf (split-only-child outer) :second
               (split-reopen-strip-p outer) t))
        (t
         (setf (split-only-child outer) nil
               (split-reopen-strip-p outer) nil))))
    (when (fboundp 'apply-detach-chrome-visibility)
      (funcall 'apply-detach-chrome-visibility app))
    (when (fboundp 'apply-cleanup-chrome-visibility)
      (funcall 'apply-cleanup-chrome-visibility app))
    (refresh-view-selector app)
    (let* ((body (widget app :body))
           (root (or (and body (ui-root-of body)) (ui-app-root app))))
      (when root
        (ui-repair-root root)
        (ui-invalidate root :layout t)))))

(defun side2-compact-chrome-p (target)
  "True when TARGET uses Master-Detail compact chrome."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (compact-chrome-p app))))))

(defun set-side2-compact-chrome (target compact-p)
  "Enable or disable compact Master-Detail chrome on TARGET."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((on (not (null compact-p))))
        (setf (compact-chrome-p app) on)
        (unless on
          (setf (layout-bar-open-p app) nil
                (view-menu-open-p app) nil
                (hosts-drawer-open-p app) nil
                (nav-open-p app) t))
        (apply-chrome-visibility app)
        (refresh app)
        on))))

(defun toggle-side2-compact-chrome (target)
  "Toggle compact chrome on TARGET."
  (set-side2-compact-chrome target (not (side2-compact-chrome-p target))))

(defun side2-terminal-focused-p (target)
  "True when TARGET's Terminal view is expanded to fill the full Side2 workspace."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (term-focused-p app))))))

(defun set-side2-terminal-focus (target focused-p)
  "Expand or restore TARGET's Terminal view to fill all of Side2's center UI space."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((on (not (null focused-p)))
             (tabs (widget app :tabs))
             (outer (widget app :outer))
             (right (widget app :right))
             (body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (when (and on tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
          (setf (ui-selected-index tabs) *terminal-tab*
                (last-tab app) *terminal-tab*)
          (%sync-active-view-from-tab app *terminal-tab*))
        (setf (term-focused-p app) on
              (prompt-force-in-focus-p app) nil)
        (when (and outer (eq (type-of outer) 'ui-split-pane))
          (change-class outer 'collapsible-split))
        (when (and right (eq (type-of right) 'ui-split-pane))
          (change-class right 'collapsible-split))
        (when (typep right 'collapsible-split)
          (unless (typep right 'side2-prompt-dock-split)
            (setf (split-only-child right) (if on :first nil)))
          (sync-prompt-sheet-visibility app))
        (when (and tabs (eq (type-of tabs) 'ui-tab-view))
          (change-class tabs 'focusable-tab-view))
        (when (widget app :term-focus)
          (set-toggle (widget app :term-focus) on))
        (apply-chrome-visibility app)
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t))
        (when on
          (refresh-terminal app)
          (if (eq (term-view-mode app) :chat) (focus-chat-input app) (focus-terminal app)))
        (unless on
          (refresh-terminal-status app)
          (when (terminal-shown-p app)
            (if (eq (term-view-mode app) :chat) (focus-chat-input app) (focus-terminal app))))
        on))))

(defun toggle-side2-terminal-focus (target)
  "Toggle Side2 Terminal Focus mode on TARGET."
  (set-side2-terminal-focus target (not (side2-terminal-focused-p target))))

(defclass term-session-button (ui-button)
  ((max-w :initarg :max-w :initform 280 :accessor button-max-w)
   (elide-source :initform nil :accessor button-elide-source)
   (elide-width :initform -1 :accessor button-elide-width)
   (elide-font-size :initform -1 :accessor button-elide-font-size)
   (elide-text :initform "" :accessor button-elide-text)
   (tooltip-key :initform nil :accessor button-tooltip-key)
   (tooltip-spec :initform nil :accessor button-tooltip-spec))
  (:default-initargs :font :ui-bold :align :left)
  (:documentation "Prominent width-clamped terminal session identity & switcher button with cached hover tooltip (0 B steady-state GC)."))

(defmethod ui-tooltip ((n term-session-button))
  (button-tooltip-spec n))

(defun %sync-term-session-tooltip (btn terminal)
  "Refresh BTN's cached hover tooltip plist when TERMINAL identity or metadata changes (0 B steady)."
  (if (null terminal)
      (when (button-tooltip-key btn)
        (setf (button-tooltip-key btn) nil
              (button-tooltip-spec btn) nil))
      (let* ((name (terminal-name terminal))
             (daemon (side2-object-daemon terminal))
             (ep (and daemon (side2-daemon-endpoint daemon)))
             (host (and ep (endpoint-label ep)))
             (pane (side2-terminal-pane terminal))
             (tab (and pane (side2-pane-tab pane)))
             (space (and tab (side2-tab-space tab)))
             (sp-name (and space (side2-space-name space)))
             (tb-name (and tab (side2-tab-title tab)))
             (cwd (or (and pane (side2-pane-cwd pane))
                      (and space (side2-space-cwd space))))
             (agent (side2-terminal-agent terminal))
             (status (cond ((and agent (side2-agent-question-pending-p agent)) "prompt waiting")
                           (agent (string-downcase (symbol-name (side2-agent-state agent))))
                           ((side2-terminal-alive-p terminal) "shell")
                           (t "exited")))
             (key (list terminal name host sp-name tb-name cwd status)))
        (unless (equal key (button-tooltip-key btn))
          (let* ((loc (remove nil (list host sp-name
                                        (when (and tb-name (not (equal tb-name name))) tb-name))))
                 (loc-str (when loc (format nil "~{~A~^ / ~}" loc)))
                 (parts (remove nil (list loc-str status
                                          (when (and cwd (plusp (length cwd))) cwd))))
                 (body (if parts (format nil "~{~A~^ · ~}" parts) "")))
            (setf (button-tooltip-key btn) key
                  (button-tooltip-spec btn)
                  (list :title name
                        :body body
                        :shortcut "Click: cycle · F2: rename")))))))

(defmethod ui-measure ((n term-session-button) w h)
  (declare (ignore w h))
  (values (min (button-max-w n)
               (+ 22 (if (ui-button-icon n) 20 0)
                  (measure-text (ui-label-text n) :font (ui-button-font n))))
          (ui-control-height)))

(defmethod ui-render :after ((n term-session-button) c theme root)
  (when (and (button-tooltip-spec n) (plusp (ui-w n)) (plusp (ui-h n)))
    (let ((x (ui-draw-x n root))
          (y (ui-draw-y n root))
          (h (ui-h n)))
      (canvas-fill-rect c (+ x 1) (+ y 2) 3 (max 1 (- h 4)) (theme-signal-accent theme)))))

(defun %elide-button-text (text max-px font)
  (let ((len (length text)))
    (cond
      ((or (zerop len) (<= (measure-text text :font font) max-px))
       text)
      ((<= max-px 8) "…")
      (t
       (let ((lo 0)
             (hi len)
             (ell-w (measure-text "…" :font font)))
         (loop while (< lo hi)
               for mid = (ceiling (+ lo hi) 2)
               do (if (<= (+ (measure-text (subseq text 0 mid) :font font) ell-w) max-px)
                      (setf lo mid)
                      (setf hi (1- mid))))
         (if (plusp lo)
             (concatenate 'string (subseq text 0 lo) "…")
             "…"))))))

(defmethod generix.ui::control-label ((n term-session-button))
  (let* ((raw (ui-label-text n))
         (w (ui-w n))
         (box-w (if (plusp w) w (button-max-w n)))
         (avail (max 8 (- box-w 12)))
         (fsize generix.canvas:*ui-font-size*))
    (unless (and (eq raw (button-elide-source n))
                 (= avail (button-elide-width n))
                 (= fsize (button-elide-font-size n)))
      (setf (button-elide-source n) raw
            (button-elide-width n) avail
            (button-elide-font-size n) fsize
            (button-elide-text n) (%elide-button-text raw avail (ui-button-font n))))
    (button-elide-text n)))

(defclass side2-terminal-bar (side2-chrome-bar) ()
  (:documentation "Wrap the terminal controls when the sidebar leaves too little room for one row."))

(defun arrange-terminal-bar (bar w h &optional x y)
  "Measure and optionally place controls using the same row breaks. The final status fills its row."
  (let* ((pad (generix.ui::stack-padding bar))
         (gap (generix.ui::stack-gap bar))
         (width (max 0 (- w (* 2 pad))))
         (left 0) (top pad) (row-height 0))
    (dolist (child (ui-children bar))
      (when (ui-visible-p child)
        (multiple-value-bind (cw ch) (ui-measure child width h)
          (when (and (plusp left) (> (+ left cw) width))
            (incf top (+ row-height gap))
            (setf left 0 row-height 0))
          (let ((extent (if (plusp (ui-weight child)) (- width left) (min cw width))))
            (when x (ui-layout child (+ x pad left) (+ y top) extent ch))
            (incf left (+ extent gap))
            (setf row-height (max row-height ch))))))
    (values w (+ top row-height pad))))

(defmethod ui-measure ((bar side2-terminal-bar) w h)
  (arrange-terminal-bar bar w h))

(defmethod ui-layout ((bar side2-terminal-bar) x y w h)
  (arrange-terminal-bar bar w h x y))

(defun build-terminal (app)
  "The Terminal tab: responsive header, optional chips strip (classic mode), live grid, and Chat view."
  (let ((view (control app 'ui-side2-terminal :terminal-view
                       :owner-app app
                       :on-focus-toggle (lambda () (toggle-side2-terminal-focus app))
                       :on-zoom (lambda (delta)
                                  (zoom-side2-terminal delta app)
                                  (focus-terminal app))
                       :on-input (lambda (sent problem)
                                   (let ((note (if sent "" (or problem ""))))
                                     (unless (string= note (term-note app))
                                       (setf (term-note app) note)
                                       (refresh-terminal-status app))))))
        (rename-bar (when (fboundp 'build-terminal-rename-bar)
                      (funcall 'build-terminal-rename-bar app))))
    (control
     app 'ui-vstack :terminal
     :children
     (append
      (list (control app 'side2-terminal-bar :term-bar :rule-role :muted :gap 3 :padding 3
                     :children
                     (list (control app 'term-session-button :term-session :label "NO TERMINAL"
                                    :max-w 280 :font :ui-bold :align :left
                                    :hint "Active shell (click to cycle, hover for full name & path)"
                                    :action (lambda (node) (declare (ignore node)) (cycle-terminal app)))
                           (control app 'ui-button :term-rename-btn :label "REN" :min-w 34
                                    :action (lambda (node) (declare (ignore node))
                                              (when (fboundp 'side2-begin-rename-terminal)
                                                (funcall 'side2-begin-rename-terminal app))))
                           (control app 'ui-toggle :term-chat-toggle :label "CHAT"
                                    :action (lambda (node)
                                              (set-side2-terminal-view-mode
                                               app (if (ui-value node) :chat :pty))))
                           (control app 'ui-toggle :claim-size :label "CLAIM SIZE"
                                    :action (lambda (node) (toggle-terminal-claim app (ui-value node))))
                           (control app 'ui-toggle :follow-tail :label "FOLLOW TAIL"
                                    :action (lambda (node)
                                              (declare (ignore node))
                                              (let ((terminal (term-terminal view)))
                                                (when terminal (side2-scroll-terminal terminal :tail)))
                                              (refresh-terminal-status app)
                                              (focus-terminal app)))
                           (control app 'ui-toggle :term-focus :label "FOCUS"
                                    :action (lambda (node)
                                              (set-side2-terminal-focus app (ui-value node))))
                           (control app 'ui-button :term-zoom-out :label "-" :min-w 22
                                    :action (lambda (node) (declare (ignore node))
                                              (zoom-side2-terminal -1 app)
                                              (focus-terminal app)))
                           (control app 'ui-button :term-zoom-reset :label (%zoom-reset-label) :min-w 44
                                    :action (lambda (node) (declare (ignore node))
                                              (set-side2-terminal-font-size :auto app)
                                              (focus-terminal app)))
                           (control app 'ui-button :term-zoom-in :label "+" :min-w 22
                                    :action (lambda (node) (declare (ignore node))
                                              (zoom-side2-terminal 1 app)
                                              (focus-terminal app)))
                           (control app 'ui-badge :term-status :weight 1))))
      (when rename-bar (list rename-bar))
      (list (control app 'ui-hstack :term-chips)
            view
            (build-chat-pane app))))))

(defun ensure-terminal (app)
  "Give a Mission Control built before the Terminal tab existed its fifth tab."
  (unless (widget app :terminal)
    (let ((tabs (widget app :tabs)))
      (ui-attach tabs (build-terminal app))
      (setf (slot-value tabs 'generix.ui::titles) (copy-list *tab-titles*)))))

(defun close-terminal (app)
  (chat-stop-watch app)
  (let ((node (widget app :terminal-view)))
    (when node
      (let ((terminal (term-terminal node)))
        (when (and terminal (eq terminal (term-claim app)))
          (release-terminal-claim app)))
      (release-observed-terminal app)
      (setf (term-terminal node) nil)
      (release-terminal-view node))))

;;; ---------------------------------------------------------------------------
;;; Hosts bar
;;; ---------------------------------------------------------------------------

(defparameter *led-on* #x9ECE6AFF)
(defparameter *led-busy* #xE0AF68FF)
(defparameter *led-fault* #xF7768EFF)
(defparameter *led-off* #x565F89FF)

(defun managed-host-p (endpoint)
  (and (typep endpoint 'side2-forwarded-endpoint) (endpoint-managed-p endpoint)))

(defun host-state (endpoint)
  "Values: one word for ENDPOINT's link and tunnel/mesh, and the colour of its light."
  (%host-state-ext endpoint))

(defun known-hosts ()
  "The endpoints of the Hosts bar: the connected ones, then the remote hosts
that were disconnected and not forgotten."
  (let ((live (side2-endpoints)))
    (append live (remove-if (lambda (endpoint) (member endpoint live)) (side2-remote-hosts)))))

;;; A host's button: a status light, the host's name and a word for its state.
(defclass host-chip (ui-button)
  ((led :initform *led-off* :accessor chip-led)
   (selected :initform nil :accessor chip-selected-p)))
(defmethod ui-measure ((node host-chip) width height)
  (declare (ignore width height))
  (values (+ 30 (measure-text (ui-label-text node) :font :ui)) (ui-control-height)))
(defmethod ui-render ((node host-chip) canvas theme root)
  (let* ((x (ui-draw-x node root)) (y (ui-draw-y node root))
         (w (ui-w node)) (h (ui-h node))
         (selected (chip-selected-p node))
         (hovered (eq node (ui-hovered-node root))))
    (if (litho-theme-p theme)
        (let ((bg (cond (selected (if (theme-chrome-light-p theme)
                                      (theme-hairline theme)
                                      (theme-surface-2 theme)))
                        ((or hovered (ui-pressed-p node)) (theme-surface-2 theme))
                        (t (theme-surface-0 theme))))
              (fg (if selected
                      (if (theme-chrome-light-p theme)
                          (theme-surface-2 theme)
                          (theme-well-fg theme))
                      (bevel-ramp-fg (theme-chrome-ramp theme))))
              (border (if selected (theme-hairline theme) (theme-rule-muted theme))))
          (canvas-fill-rect canvas x y w h bg)
          (canvas-stroke-rect canvas x y w h 1 border)
          (when (and selected (> w 2) (> h 2))
            (canvas-fill-rect canvas (+ x 1) (+ y h -2) (- w 2) 2 (theme-signal-accent theme)))
          (canvas-fill-rect canvas (+ x 6) (+ y 6) 12 12 (theme-hairline theme))
          (canvas-fill-rect canvas (+ x 7) (+ y 7) 10 10 (chip-led node))
          (with-widget-clip (canvas (+ x 22) y (max 0 (- w 24)) h)
            (canvas-draw-text canvas (ui-label-text node) (+ x 24) (+ y 4) fg :font :ui)))
        (let ((ramp (if (or selected hovered)
                        (theme-active-ramp theme)
                        (theme-chrome-ramp theme))))
          (paint-bevel canvas x y w h (bevel-ramp-base ramp)
                       (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                       :sunken-p (or selected (ui-pressed-p node)))
          (canvas-fill-rect canvas (+ x 6) (+ y 6) 12 12 (bevel-ramp-lo ramp))
          (canvas-fill-rect canvas (+ x 7) (+ y 7) 10 10 (chip-led node))
          (with-widget-clip (canvas (+ x 22) y (max 0 (- w 24)) h)
            (canvas-draw-text canvas (ui-label-text node) (+ x 24) (+ y 4) (bevel-ramp-fg ramp)
                              :font :ui))))))

(defun host-detail (endpoint)
  "One line on ENDPOINT for the Hosts bar's status field."
  (%host-detail-ext endpoint))

(defun %target-endpoint-for-obj (obj)
  "Return the SIDE2-ENDPOINT owning OBJ (endpoint, daemon, or side2-object), or NIL."
  (typecase obj
    (side2-endpoint obj)
    (side2-daemon (side2-daemon-endpoint obj))
    (side2-object (let ((d (side2-object-daemon obj)))
                    (and d (side2-daemon-endpoint d))))
    (otherwise nil)))

(defun select-host (app endpoint)
  (setf (selected-host app) endpoint (host-note app) "")
  (when (and endpoint (not (eq endpoint (%target-endpoint-for-obj (layout-target app)))))
    (setf (layout-target app) (or (endpoint-daemon endpoint) endpoint)
          (layout-note app) ""))
  (refresh-hosts app)
  (refresh-layout app)
  (when (fboundp 'refresh-side2-dialogs)
    (funcall 'refresh-side2-dialogs app)))

(defun refresh-hosts (app)
  (let* ((hosts (known-hosts)) (table (host-chip-table app)) (strip (widget app :hosts)))
    (unless (member (selected-host app) hosts) (setf (selected-host app) (first hosts)))
    (maphash (lambda (endpoint chip) (declare (ignore chip))
               (unless (member endpoint hosts) (remhash endpoint table)))
             table)
    (let ((chips (loop for endpoint in hosts
                       collect
                       (let ((endpoint endpoint))
                         (or (gethash endpoint table)
                             (setf (gethash endpoint table)
                                   (make-instance 'host-chip :object endpoint
                                                  :ptype (present-object endpoint)
                                                  :action (lambda (node) (declare (ignore node))
                                                            (select-host app endpoint)))))))))
      (loop for chip in chips
            for endpoint in hosts
            do (multiple-value-bind (word led) (host-state endpoint)
                 (set-text chip (display-text (format nil "~A  ~A" (endpoint-name endpoint) word)
                                              40))
                 (setf (chip-led chip) led
                       (chip-selected-p chip) (eq endpoint (selected-host app)))))
      (unless (equal chips (ui-children strip)) (ui-rebuild-children strip chips))
      (ui-invalidate strip :layout t))
    (let ((host (selected-host app)))
      (set-enabled (widget app :host-reconnect) host)
      (set-enabled (widget app :host-disconnect) host)
      (set-text (widget app :host-disconnect)
                (if (and host (managed-host-p host) (eq (endpoint-state host) :closed))
                    "FORGET"
                    "DISCONNECT"))
      (set-text (widget app :host-status)
                (cond ((plusp (length (host-note app))) (display-text (host-note app) 110))
                      (host (host-detail host))
                      (t "No side2d host. Type a name ssh knows and press + ADD HOST."))))
    (setf (sync-shown app) (and *side2-sync-activities-p* t))
    (set-toggle (widget app :sync-activities) (sync-shown app))))

(defun add-host (app) (%add-host-ext app))

(defun reconnect-host (app) (%reconnect-host-ext app))

(defun disconnect-host (app) (%disconnect-host-ext app))

(defun build-hosts-bar (app)
  (flet ((action (id text thunk)
           (control app 'ui-button id :label text
                    :action (lambda (node) (declare (ignore node)) (funcall thunk)))))
    (control
     app 'side2-chrome-bar :hosts-bar :rule-role :muted
     :children
     (list (ui-lbl "HOSTS")
           (control app 'ui-hstack :hosts :padding 0)
           ;; Enter in the field adds the host, as the button does.
           (control app 'ui-text-input :host-name :min-w 120
                    :action (lambda (node) (declare (ignore node)) (add-host app)))
           (action :host-add "+ ADD HOST" (lambda () (add-host app)))
           (action :host-reconnect "RECONNECT" (lambda () (reconnect-host app)))
           (action :host-disconnect "DISCONNECT" (lambda () (disconnect-host app)))
           (control app 'ui-badge :host-status :weight 1)))))

(defun build-sync-toggle (app)
  "The checkbox for pairing side2 Spaces with Activities. Unchecked unless the
user turned pairing on."
  (control app 'ui-toggle :sync-activities :label "SYNC ACTIVITIES"
           :value (and *side2-sync-activities-p* t)
           :action (lambda (node)
                     (setf *side2-sync-activities-p* (and (ui-value node) t)
                           (sync-shown app) (and (ui-value node) t)))))

(defun build-nav-toggle (app)
  "Compact-mode button to collapse or expand the left navigation sidebar."
  (control app 'ui-button :nav-toggle :label "«" :visible-p nil
           :hint "Hide or show Spaces & Agents navigation tree"
           :action (lambda (node) (declare (ignore node)) (toggle-side2-nav app))))

(defun build-hosts-toggle (app)
  "Compact-mode toggle to open or close the Hosts bar drawer."
  (control app 'ui-toggle :hosts-toggle :label "+ HOST" :visible-p nil
           :value (and (hosts-drawer-open-p app) t)
           :action (lambda (node)
                     (setf (hosts-drawer-open-p app) (not (null (ui-value node))))
                     (apply-chrome-visibility app))))

(defun build-compact-toggle (app)
  "Compact Chrome toggle on the toolbar: switches between classic and Master-Detail layout."
  (control app 'ui-toggle :compact-toggle :label "COMPACT"
           :value (and (compact-chrome-p app) t)
           :action (lambda (node)
                     (set-side2-compact-chrome app (ui-value node)))))

;;; ---------------------------------------------------------------------------
;;; Layout buttons
;;; ---------------------------------------------------------------------------
;;;
;;; They act on the row picked in the tree. side2d makes the change and its
;;; broadcast redraws the tree, so nothing here edits the model.

(defun layout-space (target)
  (typecase target
    (side2-space target)
    (side2-tab (side2-tab-space target))
    (side2-pane (side2-tab-space (side2-pane-tab target)))
    (side2-daemon (and (side2-daemon-live-p target) (side2-daemon-active-space target)))))

(defun layout-tab (target)
  (typecase target
    (side2-tab target)
    (side2-pane (side2-pane-tab target))))

(defun layout-pane (target)
  (typecase target
    (side2-pane target)
    (side2-tab (and (side2-tab-editable-p target) (side2-tab-active-pane target)))))

(defun %active-shell-tab-for-app (app)
  "Resolve the active SIDE2-TAB for flat shell commands (+ Shell, Next/Prev Shell)."
  (or (layout-tab (layout-target app))
      (let* ((tv (widget app :terminal-view))
             (term (or (term-choice app) (and tv (term-terminal tv))))
             (pane (and term (side2-terminal-pane term))))
        (and pane (side2-pane-tab pane)))
      (let* ((sh (selected-host app))
             (d (or (and sh (endpoint-daemon sh) (side2-daemon-live-p (endpoint-daemon sh))
                         (endpoint-daemon sh))
                    (find-if #'side2-daemon-live-p (side2-daemons))))
             (sp (and d (or (side2-daemon-active-space d) (first (side2-daemon-spaces d))))))
        (and sp (or (side2-space-active-tab sp) (first (side2-space-tabs sp)))))))

(defun %activate-shell-in-app (app pane &key (notify-daemon t))
  "Switch APP's single active shell viewport to PANE and optionally sync active shell on side2d."
  (when (typep pane 'side2-pane)
    (let ((term (side2-pane-terminal pane))
          (tree (widget app :tree)))
      (setf (layout-target app) pane
            (layout-note app) "")
      (when term
        (setf (term-choice app) term))
      (when tree
        (setf (ui-value tree) pane))
      (refresh app)
      (when notify-daemon
        (generix.side2::%select-view-pane pane))
      (when (terminal-shown-p app)
        (if (eq (term-view-mode app) :chat)
            (focus-chat-input app)
            (focus-terminal app)))
      pane)))

(defun side2-add-shell-in-active-tab (target &key template cwd continuation)
  "Append a new flat shell to TARGET's active tab and make it the active shell."
  (let* ((app (%resolve-mc-app target))
         (tab (and app (%active-shell-tab-for-app app))))
    (when (and app tab)
      (setf (layout-note app) "")
      (side2-add-shell
       tab :template template :cwd cwd
       :continuation
       (lambda (result problem)
         (unless (closed-p app)
           (cond ((eq result :committed)
                  (setf (layout-note app) problem)
                  (refresh-layout app))
                 ((typep result 'side2-tab)
                  (let ((new-pane (side2-tab-active-pane result)))
                    (if new-pane
                        (%activate-shell-in-app app new-pane :notify-daemon nil)
                        (progn
                          (setf (layout-target app) result)
                          (refresh app)))))
                 (result
                  (refresh app))
                 (t
                  (setf (layout-note app) (format nil "+ SHELL: ~A" problem))
                  (refresh-layout app))))
         (when continuation (funcall continuation result problem)))))))

(defun %step-shell-in-active-tab (target delta)
  "Move to the next (+1) or previous (-1) shell inside TARGET's active tab."
  (let* ((app (%resolve-mc-app target))
         (tab (and app (%active-shell-tab-for-app app)))
         (shells (and tab (side2-tab-panes tab)))
         (count (length shells)))
    (when (and app (> count 1))
      (let* ((cur (or (and (typep (layout-target app) 'side2-pane)
                           (eq tab (side2-pane-tab (layout-target app)))
                           (layout-target app))
                      (let* ((tv (widget app :terminal-view))
                             (term (or (term-choice app) (and tv (term-terminal tv))))
                             (p (and term (side2-terminal-pane term))))
                        (and p (eq tab (side2-pane-tab p)) p))
                      (side2-tab-active-pane tab)))
             (pos (or (position cur shells :test #'eq) (side2-tab-active-leaf tab) 0))
             (next-idx (mod (+ pos delta) count))
             (next-pane (nth next-idx shells)))
        (when next-pane
          (%activate-shell-in-app app next-pane :notify-daemon t))))))

(defun side2-next-shell-in-tab (target)
  "Switch to the next shell inside TARGET's active tab (wrapping around)."
  (%step-shell-in-active-tab target 1))

(defun side2-prev-shell-in-tab (target)
  "Switch to the previous shell inside TARGET's active tab (wrapping around)."
  (%step-shell-in-active-tab target -1))

(defun layout-target-text (target)
  (display-text
   (typecase target
     (side2-space (format nil "Space ~A" (side2-space-name target)))
     (side2-tab (format nil "Tab ~A: ~D shell~:P" (side2-tab-title target)
                        (length (side2-tab-panes target))))
     (side2-pane (format nil "Shell ~A in ~A" (side2-pane-label target)
                         (side2-tab-title (side2-pane-tab target))))
     (side2-daemon "Daemon: + TAB adds to its active Space")
     (t "Pick a Space, tab or shell."))
   64))

(defun refresh-layout (app)
  (let ((target (layout-target app)))
    ;; A row that left the tree is no longer picked.
    (unless (typecase target
              (null t)
              (side2-endpoint (member target (side2-endpoints)))
              (side2-daemon (member (side2-daemon-endpoint target) (side2-endpoints)))
              (side2-object (and (side2-object-current-p target)
                                 (member (side2-daemon-endpoint (side2-object-daemon target))
                                         (side2-endpoints)))))
      (setf target nil (layout-target app) nil))
    (let* ((live (and target
                      (typep target 'side2-object)
                      (side2-daemon-live-p (side2-object-daemon target))
                      (or (side2-cl-endpoint-p (side2-daemon-endpoint (side2-object-daemon target)))
                          (side2-layout-available-p))))
           (tab (and live (layout-tab target)))
           (pane (and live (layout-pane target)))
           (multi-shell (and tab (> (length (side2-tab-panes tab)) 1))))
      (set-enabled (widget app :layout-add-space)
                   (and (side2-layout-available-p)
                        (not (null (some #'side2-daemon-live-p (side2-daemons))))))
      (set-enabled (widget app :layout-add-tab)
                   (or (and live (layout-space target))
                       (and (typep target 'side2-daemon) (layout-space target))))
      (set-enabled (widget app :layout-close-tab) (not (null tab)))
      (set-enabled (widget app :layout-select)
                   (and live (typep target '(or side2-space side2-tab side2-pane))))
      (set-enabled (widget app :layout-add-shell) (not (null tab)))
      (set-enabled (widget app :layout-prev-shell) (not (null multi-shell)))
      (set-enabled (widget app :layout-next-shell) (not (null multi-shell)))
      (set-enabled (widget app :layout-close-shell) (not (null pane))))
    (set-text (widget app :layout-status)
              (if (plusp (length (layout-note app)))
                  (display-text (layout-note app) 64)
                  (layout-target-text target)))))

(defun layout-act (app action)
  "Run one flat workspace/shell action button. The reply moves selection to what the edit made."
  (let* ((target (layout-target app))
         (space (layout-space target)) (tab (layout-tab target)) (pane (layout-pane target)))
    (labels ((after (verb choose)
               (lambda (result problem)
                 (unless (closed-p app)
                   (cond ((eq result :committed) (setf (layout-note app) problem))
                         (result
                          (setf (layout-note app) "")
                          (let ((next (funcall choose result)))
                            (when next
                              (setf (layout-target app) next)
                              (when (typep next 'side2-pane)
                                (let ((tm (side2-pane-terminal next)))
                                  (when tm (setf (term-choice app) tm))))
                              (let ((tree (widget app :tree)))
                                (when tree (setf (ui-value tree) next))))))
                         (t (setf (layout-note app) (format nil "~A: ~A" verb problem))))
                   (refresh app))))
             (active-pane (result) (and (typep result 'side2-tab) (side2-tab-active-pane result)))
             (same (result) (declare (ignore result)) nil))
      (setf (layout-note app) "")
      (ecase action
        (:add-tab (when space
                    (side2-create-tab space :continuation
                                      (after "+ TAB" (lambda (result)
                                                       (and (typep result 'side2-tab) result))))))
        (:close-tab (when tab
                      (if (fboundp 'side2-open-tree-ops-dialog)
                          (funcall 'side2-open-tree-ops-dialog app
                                   :mode :delete :kind :tab
                                   :space (side2-tab-space tab)
                                   :tab tab)
                          (let ((home (side2-tab-space tab)))
                            (side2-close-tab tab (after "CLOSE TAB"
                                                        (lambda (result) (declare (ignore result))
                                                          home)))))))
        (:select (typecase target
                   (side2-space (side2-select-space target (after "SELECT" #'same)))
                   (side2-tab (side2-select-tab target (after "SELECT" #'same)))
                   (side2-pane (side2-select-shell target :select-tab t
                                                          :continuation (after "SELECT" #'active-pane)))))
        (:add-shell (when tab
                      (side2-add-shell tab :continuation (after "+ SHELL" #'active-pane))))
        (:prev-shell (side2-prev-shell-in-tab app))
        (:next-shell (side2-next-shell-in-tab app))
        (:close-shell (when pane
                        (if (fboundp 'side2-open-tree-ops-dialog)
                            (let* ((ptab (side2-pane-tab pane))
                                   (psp (and ptab (side2-tab-space ptab))))
                              (funcall 'side2-open-tree-ops-dialog app
                                       :mode :delete :kind :shell
                                       :space psp :tab ptab :pane pane
                                       :terminal (side2-pane-terminal pane)))
                            (let ((home (side2-pane-tab pane)))
                              (side2-close-shell
                               pane (after "CLOSE SHELL"
                                           (lambda (result)
                                             (cond ((typep result 'side2-tab)
                                                    (side2-tab-active-pane result))
                                                   (t (side2-tab-space home)))))))))))
      (refresh-layout app))))

(defun build-layout-bar (app)
  "The flat Space/Tab/Shell action buttons below the tree, and the status line.
In compact chrome mode the rows collapse behind :LAYOUT-TOGGLE."
  (flet ((action (id text key &optional tooltip)
           (control app 'ui-button id :label text :tooltip tooltip
                    :action (lambda (node) (declare (ignore node)) (layout-act app key)))))
    (let* ((toggle (control app 'ui-button :layout-toggle :label "LAYOUT ▾"
                            :visible-p nil
                            :action (lambda (node)
                                      (declare (ignore node))
                                      (setf (layout-bar-open-p app) (not (layout-bar-open-p app)))
                                      (apply-chrome-visibility app)
                                      (refresh app))))
           (buttons (control app 'ui-vstack :layout-buttons :padding 0
                             :children
                             (list (make-instance 'ui-hstack :padding 0
                                                  :children (list (control app 'ui-button :layout-add-space
                                                                           :label "+ SPACE"
                                                                           :action (lambda (node)
                                                                                     (declare (ignore node))
                                                                                     (when (fboundp 'side2-begin-add-space)
                                                                                       (funcall 'side2-begin-add-space app))))
                                                                  (action :layout-add-tab "+ TAB" :add-tab)
                                                                  (action :layout-close-tab "CLOSE TAB" :close-tab
                                                                          "Delete selected tab with confirmation (Ctrl+Shift+D)")
                                                                  (action :layout-select "SELECT" :select)))
                                   (make-instance 'ui-hstack :padding 0
                                                  :children (list (action :layout-add-shell "+ SHELL" :add-shell
                                                                          "Append a new shell to the active tab (Ctrl+Shift+T)")
                                                                  (action :layout-prev-shell "< SHELL" :prev-shell
                                                                          "Previous shell in active tab (Ctrl+Shift+[)")
                                                                  (action :layout-next-shell "SHELL >" :next-shell
                                                                          "Next shell in active tab (Ctrl+Shift+])")
                                                                  (action :layout-close-shell "CLOSE SHELL" :close-shell
                                                                          "Delete selected shell with confirmation (Ctrl+Shift+D)")))
                                   (control app 'ui-badge :layout-status)))))
      (control app 'ui-vstack :layout-bar :padding 0
               :children (append (list toggle buttons)
                                 (when (fboundp 'build-add-space-bar)
                                   (list (funcall 'build-add-space-bar app))))))))

(defun ensure-workspace-controls (app)
  "Give a Mission Control built before the Hosts bar, layout buttons, or Master-Detail
controls existed all of them."
  (let* ((main (or (widget app :body) (first (ui-children (ui-app-root app)))))
         (rows (and main (ui-children main)))
         (toolbar (first rows)))
    (when rows
      (unless (widget app :sync-activities)
        ;; After RECONNECT and RESNAPSHOT, before the two status fields.
        (let ((kids (ui-children toolbar)))
          (ui-rebuild-children toolbar (append (subseq kids 0 (min 2 (length kids)))
                                               (list (build-sync-toggle app))
                                               (nthcdr 2 kids)))))
      (unless (widget app :nav-toggle)
        (ui-rebuild-children toolbar (cons (build-nav-toggle app) (ui-children toolbar))))
      (unless (widget app :hosts-toggle)
        (let* ((kids (ui-children toolbar))
               (pos (position :sync-activities kids :key #'ui-id)))
          (ui-rebuild-children toolbar
                               (if pos
                                   (append (subseq kids 0 (1+ pos))
                                           (list (build-hosts-toggle app))
                                           (nthcdr (1+ pos) kids))
                                   (append kids (list (build-hosts-toggle app)))))))
      (unless (widget app :compact-toggle)
        (let* ((kids (ui-children toolbar))
               (pop-out (find :pop-out kids :key #'ui-id))
               (toggle (build-compact-toggle app)))
          (ui-rebuild-children toolbar
                               (if pop-out
                                   (append (remove pop-out kids) (list toggle pop-out))
                                   (append kids (list toggle))))))
      (unless (widget app :hosts-bar)
        (ui-rebuild-children main (list* toolbar (build-hosts-bar app) (rest rows))))))
  (unless (widget app :layout-bar)
    (let* ((outer (widget app :outer))
           (left (and outer (first (ui-children outer))))
           (right (and outer (second (ui-children outer)))))
      (when (and left right)
        (let ((vbar (or (widget app :view-bar) (build-view-selector app)))
              (bar (build-layout-bar app)))
          (setf (ui-weight left) 1)
          (ui-rebuild-children outer (list (make-instance 'ui-vstack :padding 0 :min-w 80
                                                                     :children (list vbar left bar))
                                           right)))))))

;;; ---------------------------------------------------------------------------
;;; Refresh
;;; ---------------------------------------------------------------------------

(defun expand-new-branches (app tree rows)
  "Open each daemon, Space and Tab the first time it appears. The user's later
collapses are theirs to keep."
  (labels ((visit (row)
             (when (cddr row)
               (unless (gethash (first row) (auto-expanded app))
                 (setf (gethash (first row) (auto-expanded app)) t)
                 (pushnew (first row) (tree-expanded tree)))
               (mapc #'visit (cddr row)))))
    (mapc #'visit rows)))

(defun refresh-chips (app)
  "One retained chip per live object of interest: daemons, busy agents, prompts."
  (let* ((objects (remove-duplicates
                   (append (loop for endpoint in (side2-endpoints)
                                 collect (or (endpoint-daemon endpoint) endpoint))
                           (remove-if-not (lambda (agent)
                                            (member (side2-session-display-state agent) '(:blocked :working)))
                                          (stable-sort (side2-all-agents) #'< :key #'agent-rank))
                           (side2-open-prompts))
                   :test #'eq :from-end t))
         (shown (subseq objects 0 (min 6 (length objects))))
         (table (chip-table app)))
    (maphash (lambda (object chip) (declare (ignore chip))
               (unless (member object shown) (remhash object table)))
             table)
    (let ((chips (loop for object in shown
                       collect (or (gethash object table)
                                   (setf (gethash object table)
                                         (make-instance 'ui-presentation-chip :object object
                                                        :ptype (present-object object)))))))
      (unless (equal chips (ui-children (widget app :chips)))
        (ui-rebuild-children (widget app :chips) chips))
      ;; Chip captions are live presentations; their widths follow the model.
      (ui-invalidate (widget app :chips) :layout t))))

(defun %ui-descendant-p (node ancestor)
  (when (and node ancestor)
    (loop for cur = node then (ui-parent cur)
          while cur
          thereis (eq cur ancestor))))

(defun effective-prompt-target (app)
  "Return the session target (terminal or agent) currently in focus for prompt scoping."
  (if (terminal-shown-p app)
      (let ((tv (widget app :terminal-view)))
        (or (and tv (term-terminal tv))
            (term-choice app)
            (prompt-target app)))
      (prompt-target app)))

(defun effective-prompt-scope (app)
  "A visible PTY or Chat owns its prompt even if the detail lists still filter
another space or tab. Keep the outer boundary of a detached window intact."
  (let* ((tv (and (terminal-shown-p app) (widget app :terminal-view)))
         (term (and tv (term-terminal tv))))
    (cond ((and tv (reconnect-choice app)) :detach-unavailable)
          ((null term) (effective-scope app))
          ((null (detach-scope app)) term)
          ((and (fboundp 'scoped-terminals)
                (member term (funcall 'scoped-terminals (detach-scope app)))) term)
          (t :detach-unavailable))))

(defun current-prompt (app &optional (scope (effective-prompt-scope app)))
  ;; A target can have no prompt. Never substitute a different session in that case.
  (let ((target (effective-prompt-target app)))
    (setf (selected-prompt app)
          (if target
              (and (object-in-scope-p scope target) (open-session-prompt target))
              (let ((open (side2-open-prompts)))
                (if (and (member (selected-prompt app) open)
                         (object-in-scope-p scope (selected-prompt app)))
                    (selected-prompt app)
                    (find-if (lambda (p) (object-in-scope-p scope p)) open)))))))

(defun prompt-sheet-state (app)
  "Return (VALUES PROMPT BLOCKED) scoped strictly to APP's active session/view.
Both REFRESH-CARD and docked prompt-sheet visibility use this single source of truth."
  (let* ((scope (effective-prompt-scope app))
         (prompt (current-prompt app scope))
         (target (effective-prompt-target app))
         (viewed-pty (and (terminal-shown-p app)
                          (eq (term-view-mode app) :pty)
                          (let ((tv (widget app :terminal-view)))
                            (and tv (term-terminal tv)))))
         (blocked
           (and (null prompt)
                (fboundp 'side2-blocked-agents-for-card)
                (loop for agent in (funcall 'side2-blocked-agents-for-card)
                      for aterm = (side2-agent-terminal agent)
                      when (and (object-in-scope-p scope agent)
                                (or (null target)
                                    (eq agent target)
                                    (eq aterm target))
                                (not (and viewed-pty (eq aterm viewed-pty))))
                        collect agent))))
    (values prompt blocked)))

(defun prompt-hidden-p (app prompt blocked)
  "True when the user locally minimized the currently active prompt or blocked card."
  (cond
    (prompt
     (and (eq prompt (prompt-hidden-prompt app))
          (eql (side2-prompt-epoch prompt) (prompt-hidden-epoch app))))
    (blocked
     (not (null (prompt-hidden-blocked-p app))))
    (t nil)))

(defun clear-prompt-hidden (app)
  "Clear any local minimize/hide state on APP's prompt sheet."
  (setf (prompt-hidden-prompt app) nil
        (prompt-hidden-epoch app) -1
        (prompt-hidden-blocked-p app) nil))

(defun %restore-focus-after-prompt-hide (app)
  (let* ((body (widget app :body))
         (root (or (and body (ui-root-of body)) (ui-app-root app)))
         (card-scroll (or (widget app :card-scroll) (widget app :card)))
         (cur (and root (ui-focused-node root))))
    (when (and root (%ui-descendant-p cur card-scroll))
      (let ((prev (shiftf (prompt-prev-focus app) nil)))
        (cond
          ((and prev (eq (ui-root-of prev) root) (ui-visible-p prev) (ui-enabled-p prev)
                (not (%ui-descendant-p prev card-scroll)))
           (ui-focus root prev))
          ((terminal-shown-p app)
           (if (eq (term-view-mode app) :chat)
               (focus-chat-input app)
               (focus-terminal app)))
          ((widget app :tabs)
           (ui-focus root (widget app :tabs))))))))

(defun %focus-prompt-sheet (app &optional (mode :default))
  (let* ((card (widget app :card))
         (card-scroll (or (widget app :card-scroll) card))
         (body (widget app :body))
         (root (or (and body (ui-root-of body)) (ui-app-root app))))
    (when (and root card)
      (let ((cur (ui-focused-node root)))
        (when (and cur (not (%ui-descendant-p cur card-scroll)))
          (setf (prompt-prev-focus app) cur)))
      (let* ((items (%prompt-sheet-focusables card))
             (choice (find-if (lambda (n) (typep n 'side2-prompt-choice-button)) items))
             (custom (ui-find-node card :prompt-custom-input))
             (submit (ui-find-node card :prompt-submit))
             (target (ecase mode
                       (:submit (or (and submit (ui-enabled-p submit) submit) choice custom (first items) card))
                       (:custom (or (and custom (ui-enabled-p custom) custom) choice (first items) card))
                       (:default (or choice
                                     (and custom (ui-enabled-p custom) custom)
                                     (first items)
                                     card)))))
        (ui-focus root target)))))

(defun sync-prompt-sheet-visibility (app &optional (prompt nil prompt-p) (blocked nil blocked-p))
  "Synchronize :RIGHT docked sheet collapse state and Show Prompt reopen pills with APP's scoped prompt state."
  (multiple-value-bind (p b)
      (if (and prompt-p blocked-p)
          (values prompt blocked)
          (prompt-sheet-state app))
    ;; Clear stale hidden state once its prompt is no longer open.
    (when (and (prompt-hidden-prompt app)
               (not (side2-prompt-open-p (prompt-hidden-prompt app))))
      (setf (prompt-hidden-prompt app) nil
            (prompt-hidden-epoch app) -1))
    (unless b
      (setf (prompt-hidden-blocked-p app) nil))
    (let* ((has-content (not (null (or p b))))
           (hidden (and has-content (prompt-hidden-p app p b)))
           (focus-suppressed (and has-content (term-focused-p app) (not (prompt-force-in-focus-p app))))
           (collapse (or (not has-content) hidden focus-suppressed))
           (right (widget app :right))
           (show-reopen (and has-content collapse))
           (reopen-bar (widget app :prompt-reopen-bar))
           (reopen-lbl (widget app :prompt-reopen-label)))
      (unless has-content
        (setf (prompt-force-in-focus-p app) nil))
      (when (and right (typep right 'collapsible-split))
        (unless (eq collapse (and (split-collapsed-p right) t))
          (setf (split-collapsed-p right) collapse)
          (when (and collapse (typep right 'side2-prompt-dock-split))
            (setf (prompt-dock-user-height right) nil))
          (when collapse
            (%restore-focus-after-prompt-hide app))
          (let ((root (or (ui-root-of right) (ui-app-root app))))
            (when root
              (ui-repair-root root)
              (ui-invalidate root :layout t)))))
      (when (and reopen-lbl show-reopen)
        (set-text reopen-lbl
                  (if p
                      (display-text (format nil "Prompt waiting — ~A" (prompt-agent-label p)) 64)
                      (format nil "~D waiting agent~:P" (length b)))))
      (when reopen-bar
        (unless (eq show-reopen (and (ui-visible-p reopen-bar) t))
          (setf (ui-visible-p reopen-bar) show-reopen)
          (ui-invalidate reopen-bar :layout t)))
      (not collapse))))

(defun hide-prompt-sheet (app)
  "Minimize APP's docked prompt sheet locally without cancelling the agent's MCP prompt."
  (multiple-value-bind (prompt blocked) (prompt-sheet-state app)
    (cond
      (prompt
       (setf (prompt-hidden-prompt app) prompt
             (prompt-hidden-epoch app) (side2-prompt-epoch prompt)))
      (blocked
       (setf (prompt-hidden-blocked-p app) t)))
    (setf (prompt-force-in-focus-p app) nil)
    (sync-prompt-sheet-visibility app prompt blocked)
    nil))

(defun show-prompt-sheet (app &key (focus t))
  "Unhide and expand APP's docked prompt sheet if an open prompt or waiting agent exists in scope."
  (clear-prompt-hidden app)
  (when (term-focused-p app)
    (setf (prompt-force-in-focus-p app) t))
  (refresh-card app)
  (let ((shown (sync-prompt-sheet-visibility app)))
    (when (and shown focus)
      (%focus-prompt-sheet app))
    shown))

(defun toggle-prompt-sheet (app)
  "Toggle APP's docked prompt sheet between expanded and locally hidden (never cancels the prompt)."
  (let ((right (widget app :right)))
    (if (and right (not (split-collapsed-p right)))
        (hide-prompt-sheet app)
        (show-prompt-sheet app :focus t))))

(defun side2-prompt-sheet-visible-p (target)
  "True when TARGET's docked prompt sheet is currently expanded and visible."
  (let* ((app (%resolve-mc-app target))
         (right (and app (widget app :right))))
    (and right (not (split-collapsed-p right)))))

(defun side2-hide-prompt-sheet (target)
  "Locally minimize TARGET's docked prompt sheet without cancelling any open agent prompt."
  (let ((app (%resolve-mc-app target)))
    (when app (hide-prompt-sheet app))))

(defun side2-show-prompt-sheet (target &key (focus t))
  "Restore and optionally focus TARGET's docked prompt sheet when an in-scope prompt is waiting."
  (let ((app (%resolve-mc-app target)))
    (when app (show-prompt-sheet app :focus focus))))

(defun side2-toggle-prompt-sheet (target)
  "Toggle TARGET's docked prompt sheet visibility without cancelling any open agent prompt."
  (let ((app (%resolve-mc-app target)))
    (when app (toggle-prompt-sheet app))))

(defun %prompt-trimmed-text (text)
  (if (stringp text)
      (string-trim '(#\Space #\Tab #\Newline #\Return) text)
      ""))

(defun ensure-prompt-draft (app prompt)
  "Return the per-prompt draft state keyed by (PROMPT-ID . PROMPT-EPOCH), creating or resetting as needed."
  (if (or (null prompt) (not (side2-prompt-open-p prompt)))
      (setf (prompt-draft app) nil)
      (let* ((questions (side2-prompt-effective-questions prompt))
             (q-count (max 1 (length questions)))
             (pid (side2-object-id prompt))
             (epoch (side2-prompt-epoch prompt))
             (cur (prompt-draft app)))
        (if (and cur
                 (eq (prompt-draft-prompt cur) prompt)
                 (= (prompt-draft-prompt-id cur) pid)
                 (= (prompt-draft-prompt-epoch cur) epoch)
                 (= (length (prompt-draft-steps cur)) q-count))
            cur
            (let ((steps (make-array q-count)))
              (dotimes (i q-count)
                (setf (svref steps i) (cons nil "")))
              (setf (prompt-draft app)
                    (make-side2-prompt-draft :prompt prompt
                                             :prompt-id pid
                                             :prompt-epoch epoch
                                             :active-step 0
                                             :steps steps)))))))

(defun %prompt-step-entry (draft step-idx)
  (let ((steps (prompt-draft-steps draft)))
    (when (and (integerp step-idx) (< -1 step-idx (length steps)))
      (svref steps step-idx))))

(defun %prompt-step-answered-p (draft step-idx)
  (let ((entry (%prompt-step-entry draft step-idx)))
    (and entry
         (or (plusp (length (car entry)))
             (plusp (length (%prompt-trimmed-text (cdr entry))))))))

(defun %prompt-answered-count (draft)
  (loop for i below (length (prompt-draft-steps draft))
        count (%prompt-step-answered-p draft i)))

(defun %prompt-all-answered-p (draft)
  (and draft (= (%prompt-answered-count draft) (length (prompt-draft-steps draft)))))

(defun %prompt-next-unanswered-step (draft from-step)
  (let ((n (length (prompt-draft-steps draft))))
    (or (loop for i from (1+ from-step) below n
              unless (%prompt-step-answered-p draft i) return i)
        (loop for i from 0 below from-step
              unless (%prompt-step-answered-p draft i) return i))))

(defun %prompt-step-pill-label (q idx answered-p)
  (let* ((raw-hdr (cl-side2:prompt-question-header q))
         (hdr (if (and (stringp raw-hdr) (plusp (length raw-hdr)))
                  (display-text raw-hdr 18)
                  (format nil "Q~D" (1+ idx)))))
    (if answered-p
        (format nil "~D. ~A ✓" (1+ idx) hdr)
        (format nil "~D. ~A" (1+ idx) hdr))))

(defun %prompt-submit-label (draft questions)
  (let ((n (length questions)))
    (cond
      ((> n 1)
       (format nil "Submit All (~D/~D)" (%prompt-answered-count draft) n))
      ((and (first questions) (cl-side2:prompt-question-multi-select-p (first questions)))
       (let ((k (length (car (%prompt-step-entry draft 0)))))
         (if (plusp k)
             (format nil "Submit (~D selected)" k)
             "Submit")))
      (t "Send reply"))))

(defun %prompt-submit-ready-p (draft questions)
  (if (> (length questions) 1)
      (%prompt-all-answered-p draft)
      (%prompt-step-answered-p draft 0)))

(defun %sync-prompt-sheet-controls (app prompt)
  "Update choice checkboxes, step pills, and submit button in place without rebuilding :CARD."
  (let* ((card (widget app :card))
         (draft (ensure-prompt-draft app prompt))
         (questions (and prompt (side2-prompt-effective-questions prompt)))
         (open (and prompt (eq (side2-prompt-status prompt) :open))))
    (when (and card draft questions)
      (let* ((step (prompt-draft-active-step draft))
             (entry (%prompt-step-entry draft step))
             (sel (and entry (car entry))))
        ;; Sync choice button selection states in place.
        (let ((active-q (nth step questions)))
          (when active-q
            (loop for idx below (length (cl-side2:prompt-question-options active-q))
                  for btn = (ui-find-node card (list :option idx))
                  when (typep btn 'side2-prompt-choice-button)
                    do (let ((want (and (member idx sel) t)))
                         (unless (eq want (and (prompt-choice-selected-p btn) t))
                           (setf (prompt-choice-selected-p btn) want))))))
        ;; Sync step pill labels in place when batched.
        (when (> (length questions) 1)
          (loop for q in questions for i from 0
                for pill = (ui-find-node card (list :prompt-step i))
                when pill
                  do (let ((lbl (%prompt-step-pill-label q i (%prompt-step-answered-p draft i))))
                       (unless (string= lbl (ui-label-text pill))
                         (setf (ui-label-text pill) lbl)
                         (ui-invalidate pill :layout t)))))
        ;; Sync primary Submit button label & enabled state.
        (let ((submit-btn (ui-find-node card :prompt-submit)))
          (when submit-btn
            (let ((lbl (%prompt-submit-label draft questions))
                  (ready (and open (%prompt-submit-ready-p draft questions))))
              (unless (string= lbl (ui-label-text submit-btn))
                (setf (ui-label-text submit-btn) lbl)
                (ui-invalidate submit-btn :layout t))
              (set-enabled submit-btn ready))))))))

(defun prompt-set-step (app prompt step-idx &key (focus-mode :default))
  "Switch the active step of a batched Prompt V2 sheet while preserving all drafts."
  (let* ((draft (ensure-prompt-draft app prompt))
         (questions (and prompt (side2-prompt-effective-questions prompt)))
         (n (length questions)))
    (when (and draft (> n 1))
      (let ((clamped (max 0 (min (1- n) step-idx))))
        (setf (prompt-draft-active-step draft) clamped)
        (refresh-card app)
        (let ((scroll (widget app :card-scroll)))
          (when scroll (setf (ui-scroll-y scroll) 0)))
        (let* ((root (or (and (widget app :body) (ui-root-of (widget app :body)))
                         (ui-app-root app))))
          (when root
            (ui-repair-root root)
            (ui-invalidate root :layout t)))
        (%focus-prompt-sheet app focus-mode)))))

(defun prompt-submit-draft (app prompt)
  "Validate and send PROMPT's current draft (single-select, multi-select, custom, or batched)."
  (unless (and prompt (eq prompt (current-prompt app)) (eq (side2-prompt-status prompt) :open))
    (return-from prompt-submit-draft nil))
  (let* ((draft (ensure-prompt-draft app prompt))
         (questions (side2-prompt-effective-questions prompt))
         (n (length questions)))
    (unless (and draft (%prompt-submit-ready-p draft questions))
      (return-from prompt-submit-draft nil))
    (multiple-value-bind (sent problem)
        (if (> n 1)
            (let ((answers
                    (loop for q in questions for i from 0
                          for entry = (%prompt-step-entry draft i)
                          for sel = (car entry)
                          for raw = (cdr entry)
                          for has-text = (plusp (length (%prompt-trimmed-text raw)))
                          for qid = (cl-side2:prompt-question-id q)
                          for multi = (cl-side2:prompt-question-multi-select-p q)
                          collect
                          (let ((item (list :question-index i)))
                            (when (and (stringp qid) (plusp (length qid)))
                              (setf item (append (list :id qid) item)))
                            (cond
                              (multi
                               (when sel
                                 (setf item (append item (list :selected-indices sel)))))
                              (sel
                               (setf item (append item (list :option-index (first sel))))))
                            (when has-text
                              (setf item (append item (list :custom-text raw))))
                            item))))
              (side2-send-prompt-answer-v2 prompt :answers answers))
            (let* ((q (first questions))
                   (entry (%prompt-step-entry draft 0))
                   (sel (car entry))
                   (raw (cdr entry))
                   (has-text (plusp (length (%prompt-trimmed-text raw))))
                   (multi (cl-side2:prompt-question-multi-select-p q)))
              (if multi
                  (side2-send-prompt-answer-v2 prompt
                                               :selected-indices sel
                                               :custom-text (when has-text raw))
                  (side2-send-prompt-answer-v2 prompt
                                               :option-index (first sel)
                                               :custom-text (when has-text raw)))))
      (setf (note app) (if sent "Answer sent to side2d" (or problem "The answer was not sent")))
      (refresh app)
      sent)))

(defun prompt-submit-from-input (app prompt)
  "Handle Enter / Ctrl+Enter inside the multiline custom reply input."
  (unless (and prompt (eq prompt (current-prompt app)) (eq (side2-prompt-status prompt) :open))
    (return-from prompt-submit-from-input nil))
  (let* ((draft (ensure-prompt-draft app prompt))
         (questions (side2-prompt-effective-questions prompt)))
    (when draft
      (if (> (length questions) 1)
          (cond
            ((%prompt-all-answered-p draft)
             (prompt-submit-draft app prompt))
            ((%prompt-step-answered-p draft (prompt-draft-active-step draft))
             (let ((next (%prompt-next-unanswered-step draft (prompt-draft-active-step draft))))
               (when next (prompt-set-step app prompt next)))))
          (when (%prompt-step-answered-p draft 0)
            (prompt-submit-draft app prompt))))))

(defun prompt-activate-choice (app prompt idx)
  "Handle clicking or key-picking option IDX on the active prompt question."
  (unless (and prompt (eq prompt (current-prompt app)) (eq (side2-prompt-status prompt) :open))
    (return-from prompt-activate-choice nil))
  (let* ((draft (ensure-prompt-draft app prompt))
         (questions (side2-prompt-effective-questions prompt))
         (n (length questions))
         (step (if draft (prompt-draft-active-step draft) 0))
         (active-q (nth step questions))
         (entry (and draft (%prompt-step-entry draft step))))
    (when (and draft active-q entry (< -1 idx (length (cl-side2:prompt-question-options active-q))))
      (let* ((multi (cl-side2:prompt-question-multi-select-p active-q))
             (has-text (plusp (length (%prompt-trimmed-text (cdr entry))))))
        (cond
          ;; Multi-select: toggle index without submitting.
          (multi
           (let ((sel (car entry)))
             (setf (car entry)
                   (if (member idx sel)
                       (remove idx sel)
                       (sort (cons idx (copy-list sel)) #'<))))
           (%sync-prompt-sheet-controls app prompt))
          ;; Single-question single-select with no drafted custom text: immediate 1-click submit!
          ((and (= n 1) (not has-text))
           (answer app prompt idx))
          ;; Single-question single-select with custom text drafted: toggle selection for combined submit.
          ((= n 1)
           (setf (car entry) (if (equal (car entry) (list idx)) nil (list idx)))
           (%sync-prompt-sheet-controls app prompt))
          ;; Batched single-select: record selection and auto-advance to next unanswered step (or focus Submit All).
          (t
           (setf (car entry) (list idx))
           (let ((next (%prompt-next-unanswered-step draft step)))
             (if next
                 (prompt-set-step app prompt next :focus-mode :default)
                 (progn
                   (%sync-prompt-sheet-controls app prompt)
                   (%focus-prompt-sheet app :submit))))))))))

(defun answer (app prompt index &optional chat-p)
  ;; A retained button can outlive its selection while the view catches up.
  (unless (eq prompt (if chat-p (chat-current-prompt app) (current-prompt app)))
    (return-from answer nil))
  (multiple-value-bind (sent problem)
      (if (minusp index)
          (invoke-command 'side2-cancel-prompt prompt)
          (invoke-command 'side2-answer-prompt prompt index))
    (setf (note app) (if sent "Answer sent to side2d" (or problem "The answer was not sent")))
    (refresh app)))

(defun refresh-card (app)
  (multiple-value-bind (prompt blocked) (prompt-sheet-state app)
    (let* ((draft (ensure-prompt-draft app prompt))
           (active-step (if draft (prompt-draft-active-step draft) 0))
           (identity (cond (prompt (list :prompt prompt (side2-prompt-epoch prompt)))
                           (blocked (cons :blocked blocked))
                           (t :empty)))
           (key (cond (prompt (list prompt (side2-prompt-epoch prompt)
                                    (side2-prompt-status prompt) active-step))
                      (blocked (loop for a in blocked
                                     collect (list a (side2-agent-source a) (side2-agent-detail a))))
                      (t :empty))))
      (unless (equal identity (prompt-last-identity app))
        (setf (prompt-last-identity app) identity)
        (let ((right (widget app :right))
              (scroll (widget app :card-scroll)))
          (when (typep right 'side2-prompt-dock-split)
            (setf (prompt-dock-user-height right) nil))
          (when scroll
            (setf (ui-scroll-y scroll) 0))))
      (unless (equal key (card-key app))
        (setf (card-key app) key)
        (ui-rebuild-children
         (widget app :card)
         (cond
           (prompt
            (let* ((agent (side2-prompt-agent prompt))
                   (open (eq (side2-prompt-status prompt) :open))
                   (questions (side2-prompt-effective-questions prompt))
                   (q-count (length questions))
                   (batched-p (> q-count 1))
                   (step (min active-step (max 0 (1- q-count))))
                   (active-q (nth step questions))
                   (opts (and active-q (cl-side2:prompt-question-options active-q)))
                   (multi-p (and active-q (cl-side2:prompt-question-multi-select-p active-q)))
                   (allow-custom-p (and active-q
                                        (or (cl-side2:prompt-question-allow-custom-p active-q)
                                            (null opts))))
                   (any-rec-p (some #'cl-side2:prompt-option-recommended-p opts))
                   (entry (and draft (%prompt-step-entry draft step)))
                   (step-sel (and entry (car entry)))
                   (step-text (if entry (cdr entry) ""))
                   (title-str (side2-prompt-title prompt))
                   (header-text (if (plusp (length title-str))
                                    (format nil "~A · ~A" (prompt-agent-label prompt) title-str)
                                    (format nil "~A asks:" (prompt-agent-label prompt))))
                   (q-text (let ((qt (and active-q (cl-side2:prompt-question-text active-q))))
                             (if (and (stringp qt) (plusp (length qt)))
                                 qt
                                 (side2-prompt-question prompt))))
                   (header-row
                     (make-instance
                      'ui-hstack :padding 0 :gap 6 :align :center
                      :children
                      (append
                       (loop for object in (list prompt agent)
                             when object
                               collect (multiple-value-bind (ptype caption) (present-object object)
                                         (make-instance 'ui-presentation-chip
                                                        :object object :ptype ptype :label caption)))
                       (list (make-instance 'ui-label
                                            :id :prompt-header-label
                                            :text header-text
                                            :font :ui-bold :weight 1))
                       (when batched-p
                         (list (make-instance 'ui-label
                                              :id :prompt-step-counter
                                              :text (format nil "Step ~D/~D" (1+ step) q-count)
                                              :font :ui-small :color-role :muted)))
                       (list (ui-btn "× Hide" (lambda () (hide-prompt-sheet app))
                                     :id :prompt-hide
                                     :hint "Minimize prompt sheet without cancelling (Esc / Ctrl+Shift+Q)")))))
                   (steps-bar
                     (when batched-p
                       (make-instance
                        'ui-hstack :id :prompt-steps-bar :padding 0 :gap 4 :align :center
                        :children
                        (loop for q in questions for i from 0
                              collect (let ((target-step i))
                                        (make-instance
                                         'ui-button
                                         :id (list :prompt-step i)
                                         :label (%prompt-step-pill-label
                                                 q i (and draft (%prompt-step-answered-p draft i)))
                                         :font :ui-small
                                         :primary (= i step)
                                         :latched (= i step)
                                         :enabled-p open
                                         :hint (format nil "Jump to question ~D of ~D" (1+ i) q-count)
                                         :on-click (lambda ()
                                                     (prompt-set-step app prompt target-step))))))))
                   (question-lbl
                     (make-instance 'ui-wrapped-label
                                    :id :prompt-question
                                    :text q-text))
                   (choices
                     (loop for opt in opts for index from 0
                           collect (let* ((choice index)
                                          (rec (cl-side2:prompt-option-recommended-p opt))
                                          (desc (or (cl-side2:prompt-option-description opt) "")))
                                     (make-instance 'side2-prompt-choice-button
                                                    :id (list :option index)
                                                    :choice-index index
                                                    :label (cl-side2:prompt-option-label opt)
                                                    :description desc
                                                    :recommended-p rec
                                                    :multi-select-p multi-p
                                                    :selected-p (and (member index step-sel) t)
                                                    :enabled-p open
                                                    :primary (and (not multi-p)
                                                                  (or rec (and (not any-rec-p) (zerop index))))
                                                    :hint (cond
                                                            (multi-p
                                                             (if (< index 9)
                                                                 (format nil "Toggle option ~D (press ~D or Space)" (1+ index) (1+ index))
                                                                 (format nil "Toggle option ~D" (1+ index))))
                                                            ((< index 9)
                                                             (format nil "Select option ~D (press ~D)" (1+ index) (1+ index)))
                                                            (t (format nil "Select option ~D" (1+ index))))
                                                    :on-click (lambda ()
                                                                (prompt-activate-choice app prompt choice))))))
                   (custom-section
                     (when allow-custom-p
                       (let* ((ph (or (and active-q (cl-side2:prompt-question-custom-placeholder active-q))
                                      (side2-prompt-custom-placeholder prompt)
                                      ""))
                              (lbl-text (if opts
                                            "Other / custom reply (Shift+Enter newline · Enter submit):"
                                            "Your reply (Shift+Enter newline · Enter submit):"))
                              (on-change (lambda (node new-val)
                                           (declare (ignore node))
                                           (let ((d (prompt-draft app)))
                                             (when (and d (eq (prompt-draft-prompt d) prompt))
                                               (let ((e (%prompt-step-entry d step)))
                                                 (when e
                                                   (setf (cdr e) new-val)
                                                   (%sync-prompt-sheet-controls app prompt)))))))
                              (on-submit (lambda (node)
                                           (declare (ignore node))
                                           (prompt-submit-from-input app prompt)))
                              (input (if (fboundp 'make-side2-prompt-custom-input)
                                         (funcall 'make-side2-prompt-custom-input
                                                  :id :prompt-custom-input
                                                  :value step-text
                                                  :placeholder ph
                                                  :enabled-p open
                                                  :on-change on-change
                                                  :action on-submit)
                                         (make-instance 'ui-text-input
                                                        :id :prompt-custom-input
                                                        :value step-text
                                                        :enabled-p open
                                                        :on-change on-change
                                                        :action on-submit
                                                        :weight 1))))
                         (list (make-instance 'ui-label
                                              :id :prompt-custom-label
                                              :text lbl-text
                                              :font :ui-small :color-role :muted)
                               input))))
                   (show-submit-p (or batched-p multi-p allow-custom-p (null opts)))
                   (status-hint
                     (cond
                       ((not open) "Sending answer to side2d...")
                       (batched-p "1–9 pick · [/] or Tab steps · o custom · Esc hide")
                       (multi-p "1–9/Space toggle · o custom · Enter submit · Esc hide")
                       ((null opts) "Shift+Enter newline · Enter/Ctrl+Enter submit · Esc hide")
                       (allow-custom-p "1–9 quick-pick · o custom · Esc hide")
                       (t "1–9 quick-pick · Esc hide")))
                   (footer-row
                     (make-instance
                      'ui-hstack :id :prompt-footer :padding 0 :gap 6 :align :center
                      :children
                      (append
                       (when batched-p
                         (list (ui-btn "← Back" (lambda () (prompt-set-step app prompt (1- step)))
                                       :id :prompt-back :enabled-p (and open (> step 0))
                                       :hint "Previous question ([ / Shift+Tab)")
                               (ui-btn "Next →" (lambda () (prompt-set-step app prompt (1+ step)))
                                       :id :prompt-next :enabled-p (and open (< step (1- q-count)))
                                       :hint "Next question (] / Tab)")))
                       (when show-submit-p
                         (list (make-instance 'ui-button
                                              :id :prompt-submit
                                              :label (if draft (%prompt-submit-label draft questions) "Submit")
                                              :primary t
                                              :enabled-p (and open draft (%prompt-submit-ready-p draft questions))
                                              :hint (if batched-p
                                                        "Submit all answers atomically"
                                                        "Submit your answer")
                                              :on-click (lambda () (prompt-submit-draft app prompt)))))
                       (list (ui-btn "Cancel question" (lambda () (answer app prompt -1))
                                     :id :cancel-prompt :enabled-p open
                                     :hint "Cancel the agent's waiting question")
                             (make-instance 'ui-label
                                            :id :prompt-status-label
                                            :text status-hint
                                            :font :ui-small :color-role :muted :weight 1))))))
              (append (list header-row)
                      (when steps-bar (list steps-bar))
                      (list question-lbl)
                      choices
                      custom-section
                      (list footer-row))))
           ((and blocked (fboundp 'side2-build-blocked-agent-card-widgets))
            (cons (make-instance
                   'ui-hstack :padding 0 :gap 6 :align :center
                   :children
                   (list (make-instance 'ui-label :text "WAITING AGENTS"
                                        :font :ui-bold :color-role :warn :weight 1)
                         (ui-btn "× Hide" (lambda () (hide-prompt-sheet app))
                                 :id :prompt-hide
                                 :hint "Minimize waiting-agent sheet (Esc / Ctrl+Shift+Q)")))
                  (funcall 'side2-build-blocked-agent-card-widgets app blocked)))
           (t nil)))
        (let ((right (widget app :right)))
          (when right (ui-invalidate right :layout t))))
      (sync-prompt-sheet-visibility app prompt blocked))))

(defun refresh (app)
  (when (fboundp 'side2-update-agent-unread-state)
    (funcall 'side2-update-agent-unread-state))
  (ensure-reviewer app)
  (ensure-terminal app)
  (ensure-workspace-controls app)
  ;; Clear a stale Master-Detail scope if its daemon/object disappeared.
  (let ((st (scope-target app)))
    (unless (typecase st
              (null t)
              (side2-endpoint (member st (side2-endpoints)))
              (side2-daemon (member (side2-daemon-endpoint st) (side2-endpoints)))
              (side2-object (and (side2-object-current-p st)
                                 (member (side2-daemon-endpoint (side2-object-daemon st))
                                         (side2-endpoints)))))
      (setf (scope-target app) nil)))
  (let* ((compact (compact-chrome-p app))
         (scope (effective-scope app))
         (tree (widget app :tree))
         (rows (if (fboundp 'side2-sorted-filtered-tree-rows)
                   (funcall 'side2-sorted-filtered-tree-rows app compact)
                   (tree-rows compact (layout-bar-open-p app) (detach-scope app)))))
    (expand-new-branches app tree rows)
    (unless (equal rows (ui-rows tree)) (setf (ui-rows tree) rows))
    (ui-invalidate tree)
    (set-rows (widget app :agents) (agent-rows scope))
    (set-rows (widget app :terminals) (terminal-rows scope))
    (set-rows (widget app :buffers) (buffer-rows scope))
    (set-rows (widget app :prompts) (prompt-rows scope)))
  (refresh-chips app)
  (refresh-terminal app)
  (refresh-card app)
  (refresh-reviewer app)
  (refresh-hosts app)
  (refresh-layout app)
  (refresh-view-selector app)
  (when (fboundp 'refresh-side2-dialogs) (funcall 'refresh-side2-dialogs app))
  (when (fboundp 'refresh-side2-detach-controls) (funcall 'refresh-side2-detach-controls app))
  (when (fboundp 'refresh-side2-cleanup-controls) (funcall 'refresh-side2-cleanup-controls app))
  (let* ((compact (compact-chrome-p app))
         (endpoints (side2-endpoints))
         (endpoint (or (find "local" endpoints :key #'endpoint-name :test #'string=)
                       (first endpoints))))
    (set-text (widget app :link)
              (if endpoint
                  (if compact
                      (multiple-value-bind (word led) (host-state endpoint)
                        (display-text (format nil "~A ~A ~A"
                                              (if (eql led *led-on*) "●" "○")
                                              (endpoint-name endpoint) word)
                                      32))
                      (display-text (format nil "~A  ~A" (endpoint-label endpoint) (link-text endpoint)) 48))
                  "No side2d endpoint"))
    (set-text (widget app :detail)
              (cond ((null endpoint) "Connect to a side2d to see its spaces and agents.")
                    ((member (endpoint-state endpoint) '(:disconnected :unavailable))
                     (format nil "~A  ~A" (endpoint-socket-path endpoint)
                             (endpoint-message endpoint)))
                    ((plusp (length (endpoint-message endpoint))) (endpoint-message endpoint))
                    (compact
                     (multiple-value-bind (blocked working idle prompts) (side2-agent-summary)
                       (declare (ignore idle))
                       (format nil "~D BLK · ~D RUN~[~:; · ~:*~D WAIT~]"
                               blocked working prompts)))
                    (t (multiple-value-bind (blocked working idle prompts) (side2-agent-summary)
                         (format nil "~D blocked   ~D working   ~D idle   ~D open prompt~:P"
                                 blocked working idle prompts)))))))

(defun mission-control-sync (app)
  "Compositor thread only. An unchanged model leaves the retained tree untouched.
While nothing changed this reads one counter, one tab index, two slots and the
Activity pairing switch, and with the Terminal tab shown two counters more."
  (let ((generation (side2-model-generation)) (changed nil))
    ;; The pairing switch can be set from the REPL or a hook.
    (unless (eq (sync-shown app) (and *side2-sync-activities-p* t))
      (setf (seen-generation app) -1))
    (when (active-job app)
      (when (poll-job app) (setf changed t)))
    (let ((tab (ui-selected-index (widget app :tabs))))
      (unless (eql tab (last-tab app))
        (setf (last-tab app) tab
              (seen-generation app) -1)
        (%sync-active-view-from-tab app tab)
        (when (and (term-focused-p app) (not (eql tab *terminal-tab*)))
          (set-side2-terminal-focus app nil))))
    (unless (= generation (the fixnum (seen-generation app)))
      (setf (seen-generation app) generation)
      (refresh app)
      (setf changed t))
    (when (and (terminal-shown-p app)
               (eql (last-tab app) *terminal-tab*)
               (eq (term-view-mode app) :pty))
      (let ((node (widget app :terminal-view)))
        (when node (terminal-step app node))))
    (when (fboundp 'sync-detach-focus-claim)
      (when (funcall 'sync-detach-focus-claim app)
        (setf changed t)))
    (when (fboundp 'side2-tick-status-spinner)
      (when (funcall 'side2-tick-status-spinner app)
        (setf changed t)))
    (when (fboundp 'side2-sync-age-badges)
      (when (funcall 'side2-sync-age-badges app)
        (setf changed t)))
    changed))

(defmethod app-render :before ((app mission-control-app) pane)
  (setf (render-engine app) (pane-ctx-engine pane)))

;;; The window repaints all of itself after any key or wheel event its app
;;; handled. Input the terminal took changes nothing but the terminal's own
;;; rows, which it paints as their frames arrive, so for that input an empty
;;; damage rectangle stands in for the whole-window repaint.
(defun call-with-terminal-input (app win handler)
  (let ((node (widget app :terminal-view)))
    (if (and node win (not (native-window-dirty-p win)))
        (progn
          (setf (term-took-input node) nil)
          (let ((handled (funcall handler)))
            (when (and handled (term-took-input node) (not (native-window-dirty-p win)))
              (setf (native-window-dirty-p win) t
                    (generix.windows::window-damage win)
                    (list (ui-x node) (ui-y node) (ui-x node) (ui-y node))))
            handled))
        (funcall handler))))

(defmethod app-handle-key :around ((app mission-control-app) win eng kc ks mods state)
  (cond
    ((and (= state 1) (= (logand mods #x4d) 4) (member ks '(#x6b #x4b))
          (fboundp 'toggle-side2-finder))
     (funcall 'toggle-side2-finder app) t)
    ((and (= state 1) (= (logand mods #x4d) 5) (member ks '(#x51 #x71)))
     (toggle-prompt-sheet app) t)
    ((and (= state 1) (= (logand mods #x4d) 5) (member ks '(#x41 #x61))
          (fboundp 'toggle-side2-activity-overlay))
     (funcall 'toggle-side2-activity-overlay app) t)
    ((and (fboundp 'side2-handle-dialog-shortcut)
          (funcall 'side2-handle-dialog-shortcut app ks mods state))
     t)
    (t (call-with-terminal-input app win #'call-next-method))))

(defmethod app-handle-scroll :around ((app mission-control-app) win eng dx dy discrete)
  (call-with-terminal-input app win #'call-next-method))

(defun describe-selection (app object)
  ;; A session picked anywhere is the one the Terminal tab shows.
  (let ((terminal (typecase object
                    (side2-terminal object)
                    (side2-agent (side2-agent-terminal object))
                    (side2-pane (side2-pane-terminal object)))))
    (when terminal (setf (term-choice app) terminal))
    (setf (prompt-target app) (if (typep object 'side2-agent) object terminal))
    (setf (note app) (nth-value 1 (present-object object)))
    (setf (card-key app) :unset)
    (refresh-card app)
    terminal))

(defun pick-tree-row (app object)
  "A row of the tree was picked: the layout buttons and the Hosts bar follow.
In compact Master-Detail mode:
- Picking a Daemon, Endpoint, Space or Tab scopes the active view (Agents, Status,
  Reviewer, Prompts) to that container, and if Terminal/Chat is active switches to
  a terminal inside that Space/Tab when available.
- Picking an Agent, Terminal or Pane displays that terminal/chat directly."
  (when (and (boundp '*side2-empty-filter-row*) (eq object (symbol-value '*side2-empty-filter-row*)))
    (return-from pick-tree-row nil))
  (when (and (fboundp 'side2-handle-unread-tree-pick)
             (funcall 'side2-handle-unread-tree-pick app object))
    (return-from pick-tree-row nil))
  (when (and (sidebar-only-p app)
             (fboundp 'handle-sidebar-only-tree-pick)
             (funcall 'handle-sidebar-only-tree-pick app object))
    (return-from pick-tree-row nil))
  (setf (layout-target app) object (layout-note app) "")
  (let ((endpoint (typecase object
                    (side2-endpoint object)
                    (side2-daemon (side2-daemon-endpoint object)))))
    (when (and endpoint (member endpoint (known-hosts)))
      (setf (selected-host app) endpoint (host-note app) "")
      (refresh-hosts app)))
  (refresh-layout app)
  (let ((terminal (describe-selection app object)))
    (cond
      ((and (compact-chrome-p app)
            (typep object '(or side2-endpoint side2-daemon side2-space side2-tab)))
       (setf (scope-target app) object)
       (when (member (active-view app) '(:terminal :chat))
         (let ((terms (typecase object
                        (side2-space (space-terminals object))
                        (side2-tab (tab-terminals object))
                        (t (let ((d (scope-daemon object)))
                             (and d (side2-daemon-terminals d)))))))
           (when (and terms (not (member (term-choice app) terms)))
             (setf (term-choice app)
                   (or (when (typep object 'side2-tab)
                         (let ((ap (side2-tab-active-pane object)))
                           (and ap (side2-pane-terminal ap))))
                       (find-if #'side2-terminal-alive-p terms)
                       (first terms))))))
       (refresh app))
      ((and terminal (compact-chrome-p app))
       (let ((tabs (widget app :tabs)))
         (setf (active-view app) (if (eq (term-view-mode app) :chat) :chat :terminal))
         (when (and tabs (not (eql (ui-selected-index tabs) *terminal-tab*)))
           (setf (ui-selected-index tabs) *terminal-tab*
                 (last-tab app) *terminal-tab*)))
       (refresh-view-selector app)
       (refresh-terminal app)
       (if (eq (term-view-mode app) :chat)
           (focus-chat-input app)
           (focus-terminal app)))
      ;; Full chrome keeps the current tab and keyboard focus. The daemon
      ;; may have nothing to announce when this shell is already active.
      ((and terminal (terminal-shown-p app))
       (refresh-terminal app))))
  ;; Start observing before sending workspace edits. An already active
  ;; leaf needs no tab rewrite or the accompanying workspace readback.
  (when (typep object 'side2-pane)
    (generix.side2::%select-view-pane object)))

(defmethod initialize-instance :after ((app mission-control-app)
                                       &key embedded on-pop-out (auto-claim-p nil auto-claim-supplied-p))
  (declare (ignore auto-claim-p))
  (let* ((tree (control app 'side2-nav-tree :tree :owner-app app
                        :headers '("Daemons / Spaces / Tabs / Shells")
                        :action (lambda (n) (pick-tree-row app (ui-value n)))))
         (agents (control app 'ui-table :agents :headers '("Agent" "State" "Detail")
                          :action (lambda (n)
                                    (describe-selection app (ui-value n)))))
         (status (ui-col
                  (control app 'ui-table :terminals :headers '("Terminal" "Size" "Status")
                           :action (lambda (n) (describe-selection app (ui-value n))))
                  (control app 'ui-table :buffers :headers '("Buffer" "Revision" "State")
                           :action (lambda (n) (describe-selection app (ui-value n))))))
         (prompts (control app 'ui-table :prompts :headers '("Prompt" "Agent" "Question")
                           :action (lambda (n)
                                     (clear-prompt-hidden app)
                                     (setf (prompt-target app) nil
                                           (selected-prompt app) (ui-value n)
                                           (card-key app) :unset)
                                     (refresh-card app))))
         (tabs (control app 'focusable-tab-view :tabs :weight 1 :min-w 120 :min-h 72
                        :titles (copy-list *tab-titles*)
                        :children (append (mapcar #'ui-scroll (list agents status prompts))
                                          (list (build-reviewer app) (build-terminal app)))))
         (reopen-bar (control app 'side2-chrome-bar :prompt-reopen-bar
                              :rule-role :hairline :gap 6 :padding 4 :align :center :visible-p nil
                              :children
                              (list (control app 'ui-label :prompt-reopen-label
                                             :text "Prompt waiting" :font :ui-bold :color-role :warn :weight 1)
                                    (make-instance 'ui-label :text "Ctrl+Shift+Q"
                                                   :font :ui-small :color-role :muted)
                                    (control app 'ui-button :prompt-reopen-btn :label "Show Prompt"
                                             :primary t
                                             :hint "Reopen hidden prompt sheet (Ctrl+Shift+Q)"
                                             :action (lambda (node) (declare (ignore node))
                                                       (show-prompt-sheet app :focus t))))))
         (main-col (control app 'ui-vstack :main-col :padding 0 :gap 0 :weight 1
                            :children (append (when (fboundp 'build-side2-finder-panel)
                                                (list (funcall 'build-side2-finder-panel app)))
                                              (list tabs reopen-bar))))
         (main-stage (control app (if (find-class 'side2-overlay-stage nil)
                                      'side2-overlay-stage
                                      'ui-container)
                              :main-stage :weight 1
                              :children (list main-col)))
         (card (control app 'ui-scroll-view :card-scroll :weight 1 :shrink-p t :auto-hide-p t
                        :children (list (control app 'side2-prompt-sheet :card :owner-app app))))
         (right (control app 'side2-prompt-dock-split :right :collapsed-p t
                         :children (list main-stage card)))
         (outer (control app 'side2-nav-split :outer :weight 1
                         :on-reopen (lambda () (set-side2-nav-open app t))
                         :children (list (make-instance
                                          'ui-vstack :padding 0
                                          :children (list (build-view-selector app)
                                                          (make-instance 'flex-scroll-view
                                                                         :min-w 80 :weight 1
                                                                         :children (list tree))
                                                          (build-layout-bar app)))
                                         right)))
         (toolbar (control app 'side2-chrome-bar :toolbar :rule-role :hairline :gap 3 :padding 3
                           :children
                           (append
                            (list (build-nav-toggle app))
                            (when (fboundp 'build-side2-finder-btn)
                              (list (funcall 'build-side2-finder-btn app)))
                            (list
                                 (control app 'ui-button :reconnect :label "RECONNECT ALL"
                                          :action (lambda (node) (declare (ignore node))
                                                    (dolist (endpoint (or (side2-endpoints) (ensure-side2-connection)))
                                                      (invoke-command 'side2-reconnect endpoint))))
                                 (control app 'ui-button :resnapshot :label "RESNAPSHOT"
                                          :action (lambda (node) (declare (ignore node))
                                                    (dolist (endpoint (side2-endpoints))
                                                      (invoke-command 'side2-refresh endpoint))))
                                 (build-sync-toggle app)
                                 (build-hosts-toggle app)
                                 (control app 'ui-badge :link)
                                 (control app 'ui-badge :detail :weight 1)
                                 (build-compact-toggle app))))))
    (when on-pop-out
      (ui-attach toolbar (ui-btn "DETACH" on-pop-out :id :pop-out
                                 :hint "Open Side2 Mission Control in its own standalone window")))
    (let ((body (control app 'ui-vstack :body :weight 1 :children
                         (list toolbar (build-hosts-bar app) (control app 'ui-hstack :chips) outer))))
      (unless embedded (ui-attach (ui-app-root app) body)))
    (unless (compact-chrome-p app)
      (setf (compact-chrome-p app) (not (null (or embedded (detach-scope app))))))
    (unless auto-claim-supplied-p
      (setf (auto-claim-p app) (not (null (compact-chrome-p app)))))
    (when (or embedded (detach-scope app))
      (setf (active-view app) :terminal
            (ui-selected-index tabs) *terminal-tab*
            (last-tab app) *terminal-tab*))
    (when (eq :agent (getf (detach-scope app) :kind))
      (setf (nav-open-p app) nil))
    (when (fboundp 'ensure-side2-dialogs) (funcall 'ensure-side2-dialogs app))
    (when (fboundp 'ensure-side2-detach-controls) (funcall 'ensure-side2-detach-controls app))
    (when (fboundp 'ensure-side2-cleanup-controls) (funcall 'ensure-side2-cleanup-controls app))
    (when (fboundp 'ensure-side2-activity-overlay) (funcall 'ensure-side2-activity-overlay app))
    (apply-chrome-visibility app)
    (mission-control-sync app)
    (unless embedded (ui-focus (ui-app-root app) tabs))))

(defmethod app-window-closing :after ((app mission-control-app) win)
  (close-reviewer app)
  (close-terminal app)
  (when (on-close app) (funcall (shiftf (on-close app) nil) win)))

(define-application side2-mission-control
    (:title "Side2 Mission Control" :default-activity :dev)
  "Watch side2d spaces, tabs and coding agents live, and answer their questions."
  (make-instance 'mission-control-app))

;;; Keep foreign terminal storage and review jobs only for mounted views.
;;; Standalone windows continue to use their window close and session sync hooks.
(defclass workbench-mission-control (ui-vstack)
  ((app :initarg :app :reader embedded-control))
  (:default-initargs :weight 1 :gap 0 :padding 0))

(defvar *mounted-controls* nil)
