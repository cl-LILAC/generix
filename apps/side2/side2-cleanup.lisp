;;;; apps/side2/side2-cleanup.lisp — Hierarchy-Preserving Tree Sort/Filter,
;;;; Cached Age Badges, and Safe Stale Thread Cleanup Modal
;;;;
;;;; Features:
;;;;   - Sidebar header controls: Sort cycler (Default / Active / Recent / Stale>48h),
;;;;     Filter toggle (All / Active / Stale>48h), and CLEANUP button.
;;;;   - Hierarchy-preserving sort & filter on both full tree-rows and detached scoped-tree-rows
;;;;     (Host -> Space -> Tab -> Shell nesting, parent bubbling, zero orphan empty parents).
;;;;   - Compact cached ASCII age badges (now, 4m, 3h, 3d) refreshed only on model generation
;;;;     or minute-bucket rollover (0 B steady-state idle render; dimmed :muted when >= 48h).
;;;;   - Safe Stale Thread Cleanup Modal (side2-cleanup-dialog-panel):
;;;;     * Editable hours threshold (default 24h) + 12h / 24h / 48h / 7d presets
;;;;     * Respects detached host/space/tab scope when opened from a detached window
;;;;     * Skips :working / :blocked / :done-unread by default with explicit opt-in toggle
;;;;     * Per-row [x]/[ ] exclusion checkboxes (click or Space), ALL/NONE quick-toggles
;;;;     * CANCEL focused by default; sequential TerminalClose (SIGHUP) + pane removal
;;;;     * Prunes ONLY newly-emptied tabs (side2-close-tab) and spaces (side2-delete-space)
;;;;       never touching partially-excluded tabs or spaces.

(in-package #:generix.side2-ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*side2-tree-sort-modes*
            *side2-tree-filter-modes*
            side2-tree-sort-mode
            set-side2-tree-sort-mode
            cycle-side2-tree-sort-mode
            side2-tree-filter-mode
            set-side2-tree-filter-mode
            cycle-side2-tree-filter-mode
            side2-tree-search-query
            set-side2-tree-search-query
            open-side2-tree-search
            close-side2-tree-search
            side2-format-age-badge
            side2-format-cleanup-age
            side2-refresh-age-badge-cache
            side2-cached-row-age-badge
            side2-sync-age-badges
            side2-sorted-filtered-tree-rows
            side2-empty-filter-row
            side2-cleanup-dialog-panel
            side2-cleanup-list-widget
            side2-cleanup-candidate
            cleanup-candidate-terminal
            cleanup-candidate-daemon
            cleanup-candidate-pane
            cleanup-candidate-tab
            cleanup-candidate-space
            cleanup-candidate-age-ms
            cleanup-candidate-age-label
            cleanup-candidate-state-label
            cleanup-candidate-protected-p
            side2-cleanup-candidates
            side2-open-cleanup-dialog
            side2-close-cleanup-dialog
            side2-cleanup-set-threshold-hours
            side2-cleanup-set-include-active
            side2-cleanup-toggle-candidate
            side2-cleanup-select-all
            side2-cleanup-select-none
            side2-cleanup-included-candidates
            side2-cleanup-excluded-count
            side2-cleanup-execute
            ensure-side2-cleanup-controls
            refresh-side2-cleanup-controls
            open-side2-cleanup)))

;;; ---------------------------------------------------------------------------
;;; 1. Sort & Filter Mode Definitions
;;; ---------------------------------------------------------------------------

(defparameter *side2-tree-sort-modes* '(:default :active :recent :stale-48h)
  "Ordered cycle of Side2 navigation tree sort modes.")

(defparameter *side2-tree-filter-modes* '(:all :active :stale-48h)
  "Ordered cycle of Side2 navigation tree filter modes.")

(defclass side2-empty-filter-row () ()
  (:documentation "Non-interactive sentinel object for empty filtered Side2 tree messages."))

(defvar *side2-empty-filter-row* (make-instance 'side2-empty-filter-row)
  "Singleton placeholder object shown when a Side2 tree filter matches zero threads.")

(defun %sort-mode-button-label (mode)
  (case mode
    (:active    "SORT: Active")
    (:recent    "SORT: Recent")
    (:stale-48h "SORT: Stale>48h")
    (otherwise  "SORT: Default")))

(defun %filter-mode-button-label (mode)
  (case mode
    (:active    "SHOW: Active")
    (:stale-48h "SHOW: Stale>48h")
    (otherwise  "SHOW: All")))

(defun side2-tree-sort-mode (target)
  "Return the current tree sort mode keyword for TARGET (:DEFAULT, :ACTIVE, :RECENT, or :STALE-48H)."
  (let ((app (%resolve-mc-app target)))
    (if app (tree-sort-mode app) :default)))

(defun set-side2-tree-sort-mode (target mode)
  "Set TARGET's navigation tree sort mode to MODE (:DEFAULT, :ACTIVE, :RECENT, or :STALE-48H) and refresh."
  (let ((app (%resolve-mc-app target))
        (norm (if (member mode *side2-tree-sort-modes*) mode :default)))
    (when app
      (unless (eq norm (tree-sort-mode app))
        (setf (tree-sort-mode app) norm
              (tree-rows-cache-key app) nil)
        (refresh app))
      norm)))

(defun cycle-side2-tree-sort-mode (target)
  "Cycle TARGET's tree sort mode: Default -> Active -> Recent -> Stale>48h -> Default."
  (let* ((app (%resolve-mc-app target))
         (cur (if app (tree-sort-mode app) :default))
         (pos (or (position cur *side2-tree-sort-modes*) 0))
         (next (nth (mod (1+ pos) (length *side2-tree-sort-modes*)) *side2-tree-sort-modes*)))
    (if app (set-side2-tree-sort-mode app next) next)))

(defun side2-tree-filter-mode (target)
  "Return the current tree filter mode keyword for TARGET (:ALL, :ACTIVE, or :STALE-48H)."
  (let ((app (%resolve-mc-app target)))
    (if app (tree-filter-mode app) :all)))

(defun set-side2-tree-filter-mode (target mode)
  "Set TARGET's navigation tree filter mode to MODE (:ALL, :ACTIVE, or :STALE-48H) and refresh."
  (let ((app (%resolve-mc-app target))
        (norm (if (member mode *side2-tree-filter-modes*) mode :all)))
    (when app
      (unless (eq norm (tree-filter-mode app))
        (setf (tree-filter-mode app) norm
              (tree-rows-cache-key app) nil)
        (refresh app))
      norm)))

(defun cycle-side2-tree-filter-mode (target)
  "Cycle TARGET's tree filter mode: All -> Active -> Stale>48h -> All."
  (let* ((app (%resolve-mc-app target))
         (cur (if app (tree-filter-mode app) :all))
         (pos (or (position cur *side2-tree-filter-modes*) 0))
         (next (nth (mod (1+ pos) (length *side2-tree-filter-modes*)) *side2-tree-filter-modes*)))
    (if app (set-side2-tree-filter-mode app next) next)))

;;; ---------------------------------------------------------------------------
;;; 2. Compact Cached Age Badges (0 B Steady-State Idle Render & Sync)
;;; ---------------------------------------------------------------------------

(defun side2-format-age-badge (age-ms)
  "Format AGE-MS (milliseconds) as a compact ASCII badge: \"now\", \"4m\", \"3h\", \"3d\", or NIL."
  (when (and (integerp age-ms) (>= age-ms 0))
    (let ((secs (truncate age-ms 1000)))
      (cond
        ((< secs 60) "now")
        ((< secs 3600) (format nil "~Dm" (truncate secs 60)))
        ((< secs 86400) (format nil "~Dh" (truncate secs 3600)))
        (t (format nil "~Dd" (truncate secs 86400)))))))

(defun side2-format-cleanup-age (age-ms)
  "Format AGE-MS (milliseconds) for the Stale Thread Cleanup list: hours up to 48h (e.g. \"36h\"), days at >=48h (\"3d\")."
  (when (and (integerp age-ms) (>= age-ms 0))
    (let ((secs (truncate age-ms 1000)))
      (cond
        ((< secs 60) "now")
        ((< secs 3600) (format nil "~Dm" (truncate secs 60)))
        ((< secs 172800) (format nil "~Dh" (truncate secs 3600)))
        (t (format nil "~Dd" (truncate secs 86400)))))))

(defstruct (age-badge-entry (:constructor %make-age-badge-entry))
  (text nil :type (or null string))
  (width 0 :type fixnum)
  (stale-p nil :type boolean)
  (ts -1 :type integer))

(defvar *side2-age-badge-cache* (make-hash-table :test #'eq)
  "Maps live Side2 tree objects -> AGE-BADGE-ENTRY for 0 B steady-state ui-render.")
(declaim (type fixnum *side2-age-badge-gen* *side2-age-badge-minute* *side2-age-badge-font-px*))
(defvar *side2-age-badge-gen* -1
  "Model generation at which *SIDE2-AGE-BADGE-CACHE* was last populated.")
(defvar *side2-age-badge-minute* -1
  "Minute bucket (truncate now-ms 60000) at which *SIDE2-AGE-BADGE-CACHE* was last populated.")
(defvar *side2-age-badge-font-px* -1
  "Tree font pixel size at which *SIDE2-AGE-BADGE-CACHE* widths were measured.")
(defvar *side2-age-badge-font-loaded-p* :unset
  "Font library loaded state at which *SIDE2-AGE-BADGE-CACHE* widths were measured.")

(defun %measure-age-badge-width (text fonts-loaded-p)
  (cond ((null text) 0)
        (fonts-loaded-p (measure-text text :font *side2-tree-age-font*))
        (t (* 7 (length text)))))

(defun %cache-object-age-badge (object now-ms fonts-loaded-p)
  (let ((ts (side2-object-last-activity-ms object)))
    (when (integerp ts)
      (let* ((age (max 0 (- now-ms ts)))
             (text (side2-format-age-badge age))
             (w (%measure-age-badge-width text fonts-loaded-p))
             (stale-p (>= age +side2-stale-threshold-ms+))
             (entry (gethash object *side2-age-badge-cache*)))
        (if entry
            (setf (age-badge-entry-text entry) text
                  (age-badge-entry-width entry) w
                  (age-badge-entry-stale-p entry) stale-p
                  (age-badge-entry-ts entry) ts)
            (setf (gethash object *side2-age-badge-cache*)
                  (%make-age-badge-entry :text text :width w :stale-p stale-p :ts ts)))))))

(defun side2-refresh-age-badge-cache (&optional (now-ms (side2-now-ms)) force-p)
  "Refresh cached tree-row age badges when model generation, minute bucket, or tree font size changes.
Returns T if rebuilt, NIL with 0 B allocation when already current."
  (let* ((fonts-loaded-p (and (boundp 'generix.canvas::*font-lib-loaded*)
                              (not (null generix.canvas::*font-lib-loaded*))))
         (gen (side2-model-generation))
         (minute (truncate (the fixnum now-ms) 60000))
         (fpx (side2-tree-font-size)))
    (when fonts-loaded-p
      (%ensure-side2-tree-font-cache))
    (when (and (not force-p)
               (= gen *side2-age-badge-gen*)
               (= minute *side2-age-badge-minute*)
               (= fpx *side2-age-badge-font-px*)
               (eq fonts-loaded-p *side2-age-badge-font-loaded-p*))
      (return-from side2-refresh-age-badge-cache nil))
    (setf *side2-age-badge-gen* gen
          *side2-age-badge-minute* minute
          *side2-age-badge-font-px* fpx
          *side2-age-badge-font-loaded-p* fonts-loaded-p)
    (clrhash *side2-age-badge-cache*)
    (dolist (ep (side2-endpoints))
      (let ((daemon (endpoint-daemon ep)))
        (when daemon
          (%cache-object-age-badge daemon now-ms fonts-loaded-p)
          (%cache-object-age-badge ep now-ms fonts-loaded-p)
          (dolist (term (side2-daemon-terminals daemon))
            (%cache-object-age-badge term now-ms fonts-loaded-p))
          (dolist (agent (side2-daemon-agents daemon))
            (%cache-object-age-badge agent now-ms fonts-loaded-p))
          (dolist (sp (side2-daemon-spaces daemon))
            (%cache-object-age-badge sp now-ms fonts-loaded-p)
            (dolist (tb (side2-space-tabs sp))
              (%cache-object-age-badge tb now-ms fonts-loaded-p)
              (dolist (pane (side2-tab-panes tb))
                (%cache-object-age-badge pane now-ms fonts-loaded-p)))))))
    (maphash (lambda (term entry)
               (let ((ts (side2-object-last-activity-ms term)))
                 (when (integerp ts)
                   (let* ((age (max 0 (- now-ms ts)))
                          (text (side2-format-age-badge age))
                          (w (%measure-age-badge-width text fonts-loaded-p)))
                     (setf (gethash entry *side2-age-badge-cache*)
                           (%make-age-badge-entry :text text :width w
                                                  :stale-p (>= age +side2-stale-threshold-ms+)
                                                  :ts ts))))))
             *unread-entry-cache*)
    t))

(defun side2-cached-row-age-badge (object)
  "Return (VALUES TEXT WIDTH-PX STALE-P) for OBJECT from the precomputed age-badge cache.
Allocates 0 B on steady-state ui-render frames."
  (let ((fonts-loaded-p (and (boundp 'generix.canvas::*font-lib-loaded*)
                             (not (null generix.canvas::*font-lib-loaded*)))))
    (unless (eq fonts-loaded-p *side2-age-badge-font-loaded-p*)
      (side2-refresh-age-badge-cache)))
  (let ((entry (gethash object *side2-age-badge-cache*)))
    (if entry
        (values (age-badge-entry-text entry)
                (age-badge-entry-width entry)
                (age-badge-entry-stale-p entry))
        (values nil 0 nil))))

(defun side2-sync-age-badges (app)
  "Called from MISSION-CONTROL-SYNC. Checks minute-bucket rollover with 0 B steady-state allocation;
refreshes cached age badges and invalidates the nav tree only when the minute bucket or model changes."
  (let* ((now-ms (side2-now-ms))
         (minute (truncate (the fixnum now-ms) 60000))
         (gen (side2-model-generation)))
    (when (and (= minute (the fixnum (age-badge-minute-bucket app)))
               (= gen *side2-age-badge-gen*))
      (return-from side2-sync-age-badges nil))
    (setf (age-badge-minute-bucket app) minute)
    (side2-refresh-age-badge-cache now-ms)
    (let ((tree (widget app :tree)))
      (when tree (ui-invalidate tree)))
    (when (or (not (eq (tree-filter-mode app) :all))
              (let ((p (widget app :side2-cleanup-dialog)))
                (and p (ui-visible-p p) (not (cleanup-dialog-busy-p p)))))
      (setf (tree-rows-cache-key app) nil)
      (refresh app))
    t))

;;; ---------------------------------------------------------------------------
;;; 3. Hierarchy-Preserving Sort & Filter (Full & Detached Scoped Trees)
;;; ---------------------------------------------------------------------------

(defun %row-terminal (object)
  (typecase object
    (side2-terminal object)
    (side2-pane (side2-pane-terminal object))
    (side2-agent (side2-agent-terminal object))
    (side2-unread-entry (unread-entry-terminal object))
    (otherwise nil)))

(defun %terminal-activity-rank (term)
  "Priority rank for :ACTIVE sort:
:blocked (5) > :working (4) > :done-unread (3) > :idle (2) > :exited (1) > :unknown (0)."
  (if (null term)
      0
      (let* ((agent (side2-terminal-agent term))
             (astate (and agent (side2-agent-state agent)))
             (alive (side2-terminal-alive-p term)))
        (cond
          ((or (%terminal-has-open-prompt-p term) (eq astate :blocked)) 5)
          ((eq astate :working) 4)
          ((side2-terminal-done-unread-p term) 3)
          ((or (eq astate :idle) (and (null agent) alive)) 2)
          ((or (not alive) (eq astate :exited)) 1)
          (t 0)))))

(defun %terminal-active-for-filter-p (term now-ms)
  "True when TERM passes the :ACTIVE tree filter:
working/blocked/unread/open-prompt, or alive with activity within 48h (not stale >=48h)."
  (when (typep term 'side2-terminal)
    (let* ((agent (side2-terminal-agent term))
           (astate (and agent (side2-agent-state agent)))
           (alive (side2-terminal-alive-p term)))
      (cond
        ((or (%terminal-has-open-prompt-p term)
             (eq astate :blocked)
             (eq astate :working)
             (side2-terminal-done-unread-p term))
         t)
        ((or (not alive) (eq astate :exited))
         nil)
        (t
         (not (side2-object-stale-p term :threshold-ms +side2-stale-threshold-ms+ :now-ms now-ms)))))))

(defun %terminal-stale-for-filter-p (term now-ms)
  "True when TERM has no activity for >= 48h (passes the :STALE-48H tree filter)."
  (and (typep term 'side2-terminal)
       (side2-object-stale-p term :threshold-ms +side2-stale-threshold-ms+ :now-ms now-ms)))

(defun %container-object-p (object)
  (typep object '(or side2-daemon side2-endpoint side2-space side2-tab side2-unread-section)))

(defun %filter-tree-rows (rows filter-mode now-ms)
  "Recursively filter tree ROWS while strictly preserving Host -> Space -> Tab -> Shell nesting
and removing any empty orphan parent containers."
  (if (eq filter-mode :all)
      rows
      (labels ((keep-leaf-p (obj)
                 (let ((term (%row-terminal obj)))
                   (when term
                     (ecase filter-mode
                       (:active (%terminal-active-for-filter-p term now-ms))
                       (:stale-48h (%terminal-stale-for-filter-p term now-ms))))))
               (filter-row (row)
                 (let ((obj (first row))
                       (label (second row))
                       (children (cddr row)))
                   (cond
                     (children
                      (let ((kept (loop for child in children
                                        for res = (filter-row child)
                                        when res collect res)))
                        (when kept
                          (list* obj label kept))))
                     ((%container-object-p obj)
                      ;; Never emit an empty orphan parent container when filtering.
                      nil)
                     (t
                      (when (keep-leaf-p obj)
                        row))))))
        (loop for row in rows
              for res = (filter-row row)
              when res collect res))))

(defun %row-sort-metrics (row)
  "Compute (VALUES max-activity-rank max-ts min-ts) across ROW's visible subtree."
  (let ((obj (first row))
        (children (cddr row)))
    (if children
        (let ((best-rank 0)
              (max-ts nil)
              (min-ts nil))
          (dolist (ch children)
            (multiple-value-bind (r mx mn) (%row-sort-metrics ch)
              (when (> r best-rank) (setf best-rank r))
              (when (and mx (or (null max-ts) (> mx max-ts))) (setf max-ts mx))
              (when (and mn (or (null min-ts) (< mn min-ts))) (setf min-ts mn))))
          (values best-rank max-ts min-ts))
        (let* ((term (%row-terminal obj))
               (rank (%terminal-activity-rank term))
               (ts (side2-object-last-activity-ms (or term obj))))
          (values rank ts ts)))))

(defun %sort-siblings (rows sort-mode)
  "Sort one level of sibling tree ROWS according to SORT-MODE without breaking hierarchy."
  (if (or (eq sort-mode :default) (null (rest rows)))
      rows
      (let* ((annotated
               (loop for row in rows
                     collect (multiple-value-bind (rank max-ts min-ts)
                                 (%row-sort-metrics row)
                               (list row rank max-ts min-ts))))
             (sorted
               (stable-sort
                annotated
                (ecase sort-mode
                  (:active
                   (lambda (a b)
                     (let ((ra (second a)) (rb (second b)))
                       (cond
                         ((/= ra rb) (> ra rb))
                         (t
                          (let ((ta (third a)) (tb (third b)))
                            (cond ((and ta tb) (> ta tb))
                                  (ta t)
                                  (t nil))))))))
                  (:recent
                   (lambda (a b)
                     (let ((ta (third a)) (tb (third b)))
                       (cond ((and ta tb) (> ta tb))
                             (ta t)
                             (t nil)))))
                  (:stale-48h
                   (lambda (a b)
                     (let ((ta (fourth a)) (tb (fourth b)))
                       (cond ((and ta tb) (< ta tb))
                             (ta t)
                             (t nil)))))))))
        (mapcar #'first sorted))))

(defun %flat-row-label (obj multi-host-p)
  "Format a concise flat-list label for leaf OBJ with space/host context."
  (let* ((term (%row-terminal obj))
         (name (or (and term
                        (fboundp 'side2-terminal-display-name)
                        (funcall 'side2-terminal-display-name term))
                   (and term (terminal-name term))
                   (and (typep obj 'side2-agent) (side2-agent-name obj))
                   "shell"))
         (pane (cond ((typep obj 'side2-pane) obj)
                     (term (side2-terminal-pane term))
                     (t nil)))
         (tab (and pane (side2-pane-tab pane)))
         (space (and tab (side2-tab-space tab)))
         (daemon (and (typep obj 'side2-object) (side2-object-daemon obj)))
         (ep (and daemon (side2-daemon-endpoint daemon)))
         (sp-name (and space (side2-space-name space)))
         (host-name (and multi-host-p ep (endpoint-label ep)))
         (ctx (cond ((and host-name sp-name (plusp (length sp-name)))
                     (format nil "~A/~A" host-name sp-name))
                    ((and sp-name (plusp (length sp-name))) sp-name)
                    (host-name host-name)
                    (t nil)))
         (raw (if ctx (format nil "~A  [~A]" name ctx) name)))
    (%question-label (or term obj) (display-text raw 64))))

(defun %flatten-agent-rows (rows)
  "Extract individual agent/shell leaf rows from tree ROWS for flat non-default sorting."
  (let* ((seen (make-hash-table :test #'eq))
         (live-daemons (count-if #'side2-daemon-live-p (side2-daemons)))
         (multi-host-p (> live-daemons 1))
         (out nil))
    (labels ((walk (list)
               (dolist (row list)
                 (let ((obj (first row))
                       (children (cddr row)))
                   (cond
                     ((typep obj 'side2-unread-section) nil)
                     ((or (typep obj 'side2-pane)
                          (typep obj 'side2-terminal)
                          (typep obj 'side2-agent))
                      (let* ((term (%row-terminal obj))
                             (key (or term obj)))
                        (unless (gethash key seen)
                          (setf (gethash key seen) t)
                          (push (list obj (%flat-row-label obj multi-host-p)) out))))
                     (children (walk children)))))))
      (walk rows))
    (nreverse out)))

(defun %sort-tree-rows (rows sort-mode)
  "Keep Host -> Space -> Tab -> Shell nesting for :DEFAULT sort; for non-default sorts
(:ACTIVE, :RECENT, :STALE-48H), flatten into globally sorted individual agent/shell units
while keeping the Unread section pinned at top."
  (if (eq sort-mode :default)
      rows
      (let ((pinned nil)
            (regular nil))
        (dolist (r rows)
          (if (typep (first r) 'side2-unread-section)
              (let ((children (cddr r)))
                (push (if children
                          (list* (first r) (second r) (%sort-siblings children sort-mode))
                          r)
                      pinned))
              (push r regular)))
        (append (nreverse pinned)
                (%sort-siblings (%flatten-agent-rows (nreverse regular)) sort-mode)))))

(defun side2-tree-search-query (target)
  "Return the current inline sidebar tree filter text for TARGET."
  (let ((app (%resolve-mc-app target)))
    (if app (or (tree-search-query app) "") "")))

(defun set-side2-tree-search-query (target query)
  "Set TARGET's inline sidebar tree filter text to QUERY and refresh."
  (let* ((app (%resolve-mc-app target))
         (norm (if (stringp query) query "")))
    (when app
      (unless (string= norm (or (tree-search-query app) ""))
        (setf (tree-search-query app) norm
              (tree-rows-cache-key app) nil)
        (let ((input (widget app :tree-search-input)))
          (when (and input (not (string= norm (or (ui-value input) ""))))
            (setf (ui-value input) norm)))
        (refresh app))
      norm)))

(defun %first-selectable-tree-leaf (rows)
  "Return the first leaf shell/agent object in tree ROWS, or the first non-empty-sentinel row."
  (labels ((walk (list)
             (dolist (row list)
               (let ((obj (first row))
                     (children (cddr row)))
                 (cond
                   ((eq obj *side2-empty-filter-row*) nil)
                   ((typep obj '(or side2-pane side2-terminal side2-agent side2-unread-entry))
                    (return-from walk obj))
                   (children
                    (let ((found (walk children)))
                      (when found (return-from walk found)))))))))
    (or (walk rows)
        (let ((first-obj (first (first rows))))
          (unless (eq first-obj *side2-empty-filter-row*) first-obj)))))

(defun open-side2-tree-search (target &optional initial-query)
  "Show and focus the inline `/` filter bar above TARGET's Side2 navigation tree."
  (let ((app (%resolve-mc-app target)))
    (when app
      (ensure-side2-cleanup-controls app)
      (let ((bar (widget app :tree-search-bar))
            (input (widget app :tree-search-input)))
        (when (and bar input)
          (unless (ui-visible-p bar)
            (setf (ui-visible-p bar) t))
          (when (stringp initial-query)
            (set-side2-tree-search-query app initial-query))
          (let* ((val (or (tree-search-query app) ""))
                 (root (or (ui-root-of bar) (ui-app-root app))))
            (unless (string= val (or (ui-value input) ""))
              (setf (ui-value input) val))
            (ui-text-set-caret input (length val))
            (when root
              (ui-invalidate root :layout t)
              (ui-focus root input)))
          t)))))

(defun close-side2-tree-search (target &key (clear t) (focus-tree t))
  "Hide TARGET's inline `/` sidebar tree filter bar, optionally clearing the query and refocusing the tree."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let ((bar (widget app :tree-search-bar))
            (input (widget app :tree-search-input))
            (tree (widget app :tree)))
        (when clear
          (set-side2-tree-search-query app ""))
        (when (and bar (ui-visible-p bar))
          (setf (ui-visible-p bar) nil)
          (let ((root (or (ui-root-of bar) (ui-app-root app))))
            (when root
              (ui-repair-root root)
              (ui-invalidate root :layout t)
              (when (and focus-tree tree (not (eq (ui-focused-node root) input)))
                (ui-focus root tree))
              (when (and focus-tree tree (null (ui-focused-node root)))
                (ui-focus root tree)))))
        t))))

(defun %row-matches-search-p (obj label needle)
  "Case-insensitive substring match of NEEDLE against tree row LABEL and OBJ metadata."
  (flet ((hit (s) (and (stringp s) (plusp (length s)) (search needle s :test #'char-equal))))
    (or (hit label)
        (let* ((term (%row-terminal obj))
               (pane (cond ((typep obj 'side2-pane) obj)
                           ((typep obj 'side2-unread-entry) (unread-entry-pane obj))
                           (term (side2-terminal-pane term))))
               (tab (cond ((typep obj 'side2-tab) obj)
                          (pane (side2-pane-tab pane))))
               (space (cond ((typep obj 'side2-space) obj)
                            (tab (side2-tab-space tab))))
               (daemon (and (typep (or term obj) 'side2-object)
                            (side2-object-daemon (or term obj))))
               (ep (cond ((typep obj 'side2-endpoint) obj)
                         (daemon (side2-daemon-endpoint daemon))))
               (agent (cond ((typep obj 'side2-agent) obj)
                            (term (side2-terminal-agent term)))))
          (or (and term (hit (side2-terminal-display-name term)))
              (and agent (hit (side2-agent-name agent)))
              (and agent (let ((hk (side2-node-harness-kind obj)))
                           (and hk (hit (symbol-name hk)))))
              (and pane (hit (side2-pane-cwd pane)))
              (and tab (hit (side2-tab-title tab)))
              (and space (or (hit (side2-space-name space)) (hit (side2-space-cwd space))))
              (and ep (hit (endpoint-label ep))))))))

(defun %search-filter-tree-rows (rows query)
  "Filter tree ROWS by trimmed search QUERY, preserving matching subtrees and dropping empty orphans."
  (let ((needle (string-trim '(#\Space #\Tab #\Newline #\Return) (or query ""))))
    (if (zerop (length needle))
        rows
        (labels ((filter-row (row)
                   (let ((obj (first row))
                         (label (second row))
                         (children (cddr row)))
                     (cond
                       (children
                        (let ((kept (loop for ch in children
                                          for res = (filter-row ch)
                                          when res collect res)))
                          (cond
                            (kept (list* obj label kept))
                            ((and (not (typep obj 'side2-unread-section))
                                  (%row-matches-search-p obj label needle))
                             row)
                            (t nil))))
                       ((%container-object-p obj) nil)
                       (t (when (%row-matches-search-p obj label needle) row))))))
          (loop for row in rows
                for res = (filter-row row)
                when res collect res)))))

(defun side2-sorted-filtered-tree-rows (app &optional (compact-p (compact-chrome-p app)))
  "Build, filter, sort, and cache navigation tree rows for APP (supporting both full and detached scopes).
Preserves Host -> Space -> Tab -> Shell nesting for :DEFAULT sort, flattens individual agents/shells for
non-default sorts, applies inline `/` search filtering, and caches by generation + minute-bucket + mode."
  (let* ((now-ms (side2-now-ms))
         (minute (truncate (the fixnum now-ms) 60000))
         (gen (side2-model-generation))
         (sort-mode (tree-sort-mode app))
         (filter-mode (tree-filter-mode app))
         (search-q (or (tree-search-query app) ""))
         (dscope (detach-scope app))
         (key (list gen minute sort-mode filter-mode search-q (not (null compact-p)) dscope)))
    (setf (age-badge-minute-bucket app) minute)
    (side2-refresh-age-badge-cache now-ms)
    (when (equal key (tree-rows-cache-key app))
      (return-from side2-sorted-filtered-tree-rows (tree-rows-cache app)))
    (let* ((base (tree-rows compact-p (layout-bar-open-p app) dscope))
           (filtered (%filter-tree-rows base filter-mode now-ms))
           (searched (%search-filter-tree-rows filtered search-q))
           (sorted (%sort-tree-rows searched sort-mode))
           (final (cond
                    (sorted sorted)
                    ((plusp (length (string-trim '(#\Space #\Tab) search-q)))
                     (list (list *side2-empty-filter-row*
                                 (format nil "No threads matching \"~A\"" (display-text search-q 24)))))
                    ((eq filter-mode :stale-48h)
                     (list (list *side2-empty-filter-row* "No stale threads (>48h)")))
                    ((eq filter-mode :active)
                     (list (list *side2-empty-filter-row* "No active threads")))
                    (t nil))))
      (setf (tree-rows-cache-key app) key
            (tree-rows-cache app) final)
      final)))

;;; ---------------------------------------------------------------------------
;;; 4. Sidebar Header Controls Bar (Wrapping, 0 B Steady-State Render)
;;; ---------------------------------------------------------------------------

(defclass side2-nav-controls-bar (side2-chrome-bar) ()
  (:default-initargs :rule-role :muted :gap 3 :padding 3)
  (:documentation "Wrapping sidebar header bar holding Sort, Filter, and Cleanup controls (0 B render)."))

(defun %arrange-nav-controls-bar (bar w &optional x y)
  (let* ((pad (generix.ui::stack-padding bar))
         (gap (generix.ui::stack-gap bar))
         (avail (max 40 (- w (* 2 pad))))
         (left 0)
         (top pad)
         (row-h 0)
         (max-w 0))
    (dolist (child (ui-children bar))
      (when (ui-visible-p child)
        (multiple-value-bind (cw ch) (ui-measure child avail 0)
          (let ((fit-w (min cw avail)))
            (when (and (plusp left) (> (+ left gap fit-w) avail))
              (incf top (+ row-h gap))
              (setf left 0 row-h 0))
            (when (and x y)
              (ui-layout child (+ x pad left) (+ y top) fit-w ch))
            (incf left (+ fit-w gap))
            (setf row-h (max row-h ch)
                  max-w (max max-w (- left gap)))))))
    (values (+ max-w (* 2 pad))
            (+ top row-h pad))))

(defmethod ui-measure ((node side2-nav-controls-bar) w h)
  (declare (ignore h))
  (%arrange-nav-controls-bar node (if (plusp w) w 240)))

(defmethod ui-layout ((node side2-nav-controls-bar) x y w h)
  (declare (ignore h))
  (%arrange-nav-controls-bar node w x y))

(defun build-tree-controls-bar (app)
  "Construct the sidebar header controls: Sort cycler, Filter toggle, and CLEANUP button."
  (control
   app 'side2-nav-controls-bar :tree-controls-bar
   :children
   (list
    (control app 'ui-button :tree-sort-btn
             :label (%sort-mode-button-label (tree-sort-mode app))
             :font :ui-small
             :hint "Cycle tree sort: Default -> Active -> Recent -> Stale>48h"
             :action (lambda (node)
                       (declare (ignore node))
                       (cycle-side2-tree-sort-mode app)))
    (control app 'ui-button :tree-filter-btn
             :label (%filter-mode-button-label (tree-filter-mode app))
             :font :ui-small
             :hint "Cycle tree filter: All -> Active -> Stale>48h"
             :action (lambda (node)
                       (declare (ignore node))
                       (cycle-side2-tree-filter-mode app)))
    (control app 'ui-button :tree-search-btn
             :label "/"
             :font :ui-small
             :min-w 24
             :hint "Filter sidebar tree (/)"
             :action (lambda (node)
                       (declare (ignore node))
                       (let ((bar (widget app :tree-search-bar)))
                         (if (and bar (ui-visible-p bar))
                             (close-side2-tree-search app :clear t :focus-tree t)
                             (open-side2-tree-search app)))))
    (control app 'ui-button :tree-cleanup-btn
             :label "CLEANUP"
             :font :ui-small
             :hint "Open Stale Thread Cleanup modal"
             :action (lambda (node)
                       (declare (ignore node))
                       (let ((p (widget app :side2-cleanup-dialog)))
                         (if (and p (ui-visible-p p))
                             (side2-close-cleanup-dialog app)
                             (side2-open-cleanup-dialog app))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Stale Thread Cleanup Candidates & Modal Panel (0 B Steady-State Render)
;;; ---------------------------------------------------------------------------

(defstruct (side2-cleanup-candidate (:constructor %make-cleanup-candidate))
  "One stale terminal/shell candidate listed in SIDE2-CLEANUP-DIALOG-PANEL with cached ASCII row labels."
  (terminal nil)
  (daemon nil)
  (pane nil)
  (tab nil)
  (space nil)
  (host-label "" :type string)
  (space-label "" :type string)
  (tab-label "" :type string)
  (name-label "" :type string)
  (state-label "" :type string)
  (age-ms 0 :type integer)
  (age-label "" :type string)
  (protected-p nil :type boolean)
  (text-included "" :type string)
  (text-excluded "" :type string))

(defun cleanup-candidate-terminal (candidate)
  "Return the SIDE2-TERMINAL represented by cleanup CANDIDATE."
  (side2-cleanup-candidate-terminal candidate))

(defun cleanup-candidate-daemon (candidate)
  "Return the owning SIDE2-DAEMON of cleanup CANDIDATE."
  (side2-cleanup-candidate-daemon candidate))

(defun cleanup-candidate-pane (candidate)
  "Return the SIDE2-PANE (or NIL) of cleanup CANDIDATE."
  (side2-cleanup-candidate-pane candidate))

(defun cleanup-candidate-tab (candidate)
  "Return the SIDE2-TAB (or NIL) containing cleanup CANDIDATE."
  (side2-cleanup-candidate-tab candidate))

(defun cleanup-candidate-space (candidate)
  "Return the SIDE2-SPACE (or NIL) containing cleanup CANDIDATE."
  (side2-cleanup-candidate-space candidate))

(defun cleanup-candidate-age-ms (candidate)
  "Return the elapsed inactivity age in milliseconds of cleanup CANDIDATE."
  (side2-cleanup-candidate-age-ms candidate))

(defun cleanup-candidate-age-label (candidate)
  "Return the cached ASCII age label (e.g. \"36h\", \"3d\") of cleanup CANDIDATE."
  (side2-cleanup-candidate-age-label candidate))

(defun cleanup-candidate-state-label (candidate)
  "Return the compact ASCII state tag (e.g. \"IDLE\", \"WORK\", \"EXIT\") of cleanup CANDIDATE."
  (side2-cleanup-candidate-state-label candidate))

(defun cleanup-candidate-protected-p (candidate)
  "True when cleanup CANDIDATE is active/blocked/unread and skipped unless opt-in is enabled."
  (side2-cleanup-candidate-protected-p candidate))

(defun %terminal-protected-for-cleanup-p (term)
  "True when TERM is :working, :blocked, :done-unread, or has an open prompt."
  (let* ((agent (side2-terminal-agent term))
         (astate (and agent (side2-agent-state agent))))
    (not (null (or (%terminal-has-open-prompt-p term)
                   (eq astate :working)
                   (eq astate :blocked)
                   (side2-terminal-done-unread-p term))))))

(defun %terminal-cleanup-state-tag (term)
  (let* ((agent (side2-terminal-agent term))
         (astate (and agent (side2-agent-state agent))))
    (cond
      ((or (%terminal-has-open-prompt-p term) (eq astate :blocked)) "BLK")
      ((eq astate :working) "WORK")
      ((side2-terminal-done-unread-p term) "UNREAD")
      ((not (side2-terminal-alive-p term)) "EXIT")
      ((eq astate :idle) "IDLE")
      ((eq astate :exited) "EXIT")
      (t "SHELL"))))

(defun side2-cleanup-candidates (&key (threshold-hours 24) include-active-p scope (now-ms (side2-now-ms)))
  "Return the ordered list of SIDE2-CLEANUP-CANDIDATE structs whose age >= THRESHOLD-HOURS
across live daemons (or strictly within detach SCOPE when supplied).
By default skips :WORKING, :BLOCKED, :DONE-UNREAD, and open-prompt sessions unless INCLUDE-ACTIVE-P is true."
  (let* ((threshold-ms (max 0 (round (* (max 0 threshold-hours) 3600000))))
         (terminals (if scope
                        (scoped-terminals scope)
                        (loop for d in (side2-daemons)
                              when (side2-daemon-live-p d)
                                append (copy-list (side2-daemon-terminals d)))))
         (out nil))
    (dolist (term terminals)
      (let* ((daemon (side2-object-daemon term))
             (age-ms (side2-object-age-ms term now-ms)))
        (when (and daemon (side2-daemon-live-p daemon)
                   (integerp age-ms) (>= age-ms threshold-ms))
          (let ((protected-p (%terminal-protected-for-cleanup-p term)))
            (when (or include-active-p (not protected-p))
              (let* ((ep (side2-daemon-endpoint daemon))
                     (pane (side2-terminal-pane term))
                     (tab (and pane (side2-pane-tab pane)))
                     (space (and tab (side2-tab-space tab)))
                     (host-lbl (display-text (%endpoint-display-name ep) 14))
                     (space-lbl (display-text (if space (side2-space-name space) "-") 14))
                     (tab-lbl (display-text (if tab (side2-tab-title tab) "-") 14))
                     (name-lbl (display-text (or (side2-terminal-custom-name term)
                                                 (terminal-name term))
                                             20))
                     (state-lbl (%terminal-cleanup-state-tag term))
                     (age-lbl (or (side2-format-cleanup-age age-ms) "0m"))
                     (body (format nil "~A / ~A / ~A / ~A  [~A]  ~A"
                                   host-lbl space-lbl tab-lbl name-lbl state-lbl age-lbl)))
                (push (%make-cleanup-candidate
                       :terminal term
                       :daemon daemon
                       :pane pane
                       :tab tab
                       :space space
                       :host-label host-lbl
                       :space-label space-lbl
                       :tab-label tab-lbl
                       :name-label name-lbl
                       :state-label state-lbl
                       :age-ms age-ms
                       :age-label age-lbl
                       :protected-p protected-p
                       :text-included (concatenate 'string "[x] " body)
                       :text-excluded (concatenate 'string "[ ] " body))
                      out)))))))
    (stable-sort (nreverse out) #'> :key #'side2-cleanup-candidate-age-ms)))

(defun %parse-cleanup-hours (text)
  "Parse custom threshold TEXT (e.g. \"24\", \"12h\", \"7d\", \"0.5\") into positive hours or NIL."
  (let ((s (%trim-ws (or text ""))))
    (when (plusp (length s))
      (let* ((last-ch (char-downcase (char s (1- (length s)))))
             (mult (cond ((char= last-ch #\d) 24)
                         ((char= last-ch #\h) 1)
                         (t nil)))
             (num-str (if mult (%trim-ws (subseq s 0 (1- (length s)))) s)))
        (when (and (plusp (length num-str))
                   (every (lambda (ch) (or (digit-char-p ch) (char= ch #\.))) num-str)
                   (<= (count #\. num-str) 1)
                   (some #'digit-char-p num-str))
          (let ((val (ignore-errors
                       (with-standard-io-syntax
                         (let ((*read-eval* nil))
                           (read-from-string num-str))))))
            (when (and (realp val) (> val 0) (<= val 87600))
              (* val (or mult 1)))))))))

(defun %format-hours-input (hours)
  (if (and (realp hours) (= hours (truncate hours)))
      (format nil "~D" (truncate hours))
      (format nil "~,1F" hours)))

;;; Candidate list widget with click & Space exclusion checkboxes (0 B steady-state render)

(defclass side2-cleanup-list-widget (ui-node)
  ((candidates :initform #() :accessor cleanup-list-candidates)
   (excluded :initarg :excluded :initform (make-hash-table :test #'eq) :accessor cleanup-list-excluded)
   (cursor :initform 0 :accessor cleanup-list-cursor)
   (scroll-offset :initform 0 :accessor cleanup-list-scroll-offset)
   (line-h :initform 18 :accessor cleanup-list-line-h)
   (cached-gen :initform -1 :accessor cleanup-list-cached-gen)
   (empty-text :initform "No stale threads match the current threshold." :accessor cleanup-list-empty-text)
   (on-toggle :initarg :on-toggle :initform nil :accessor cleanup-list-on-toggle)
   (on-escape :initarg :on-escape :initform nil :accessor cleanup-list-on-escape))
  (:default-initargs :min-w 240 :min-h 84 :weight 0 :focusable-p t)
  (:documentation "Interactive candidate list with [x]/[ ] exclusion checkboxes for Stale Thread Cleanup (0 B steady-state render)."))

(defun %ensure-cleanup-list-metrics (node)
  (let ((gen (theme-generation)))
    (unless (eql gen (cleanup-list-cached-gen node))
      (multiple-value-bind (_cw ch _asc) (generix.canvas:font-metrics :font :mono-small)
        (declare (ignore _cw _asc))
        (setf (cleanup-list-line-h node) (max 18 (+ ch 5))
              (cleanup-list-cached-gen node) gen))))
  (cleanup-list-line-h node))

(defmethod ui-measure ((node side2-cleanup-list-widget) w h)
  (declare (ignore h))
  (let* ((lh (%ensure-cleanup-list-metrics node))
         (n (max 2 (min 8 (length (cleanup-list-candidates node))))))
    (values (max (ui-min-w node) (if (plusp w) w 360))
            (max (ui-min-h node) (+ 10 (* n lh))))))

(defun %cleanup-list-visible-rows (node)
  (let ((lh (%ensure-cleanup-list-metrics node)))
    (max 1 (floor (max 0 (- (ui-h node) 8)) lh))))

(defun %cleanup-list-clamp-view (node)
  (let* ((count (length (cleanup-list-candidates node)))
         (vis (%cleanup-list-visible-rows node))
         (max-off (max 0 (- count vis))))
    (cond
      ((zerop count)
       (setf (cleanup-list-cursor node) 0
             (cleanup-list-scroll-offset node) 0))
      (t
       (setf (cleanup-list-cursor node) (max 0 (min (1- count) (cleanup-list-cursor node))))
       (when (< (cleanup-list-cursor node) (cleanup-list-scroll-offset node))
         (setf (cleanup-list-scroll-offset node) (cleanup-list-cursor node)))
       (when (>= (cleanup-list-cursor node) (+ (cleanup-list-scroll-offset node) vis))
         (setf (cleanup-list-scroll-offset node) (max 0 (- (cleanup-list-cursor node) vis -1))))
       (setf (cleanup-list-scroll-offset node)
             (max 0 (min max-off (cleanup-list-scroll-offset node))))))))

(defmethod ui-handle-pointer ((node side2-cleanup-list-widget) phase x y button mods)
  (declare (ignore x mods))
  (when (and (eq phase :down) (= button 272))
    (let* ((cands (cleanup-list-candidates node))
           (count (length cands))
           (lh (%ensure-cleanup-list-metrics node))
           (rel-y (- y (+ (ui-y node) 4)))
           (idx (+ (cleanup-list-scroll-offset node) (floor rel-y lh))))
      (when (and (plusp count) (<= 0 idx) (< idx count))
        (setf (cleanup-list-cursor node) idx)
        (when (cleanup-list-on-toggle node)
          (funcall (cleanup-list-on-toggle node) (svref cands idx)))
        (ui-invalidate node)
        t))))

(defmethod ui-handle-scroll ((node side2-cleanup-list-widget) dx dy discrete)
  (declare (ignore dx discrete))
  (let* ((count (length (cleanup-list-candidates node)))
         (vis (%cleanup-list-visible-rows node))
         (max-off (max 0 (- count vis))))
    (when (plusp max-off)
      (let ((step (if (minusp dy) -2 2)))
        (setf (cleanup-list-scroll-offset node)
              (max 0 (min max-off (+ (cleanup-list-scroll-offset node) step))))
        (ui-invalidate node)
        t))))

(defmethod ui-handle-key ((node side2-cleanup-list-widget) kc ks mods state)
  (declare (ignore kc mods))
  (when (= state 1)
    (let* ((cands (cleanup-list-candidates node))
           (count (length cands)))
      (cond
        ((= ks #xff1b)
         (when (cleanup-list-on-escape node)
           (funcall (cleanup-list-on-escape node))
           t))
        ((and (plusp count) (member ks '(#x20 #xff0d)))
         (let ((idx (max 0 (min (1- count) (cleanup-list-cursor node)))))
           (when (cleanup-list-on-toggle node)
             (funcall (cleanup-list-on-toggle node) (svref cands idx)))
           (ui-invalidate node)
           t))
        ((and (plusp count) (member ks '(#xff52 #x6b))) ; Up / k
         (setf (cleanup-list-cursor node) (max 0 (1- (cleanup-list-cursor node))))
         (%cleanup-list-clamp-view node)
         (ui-invalidate node)
         t)
        ((and (plusp count) (member ks '(#xff54 #x6a))) ; Down / j
         (setf (cleanup-list-cursor node) (min (1- count) (1+ (cleanup-list-cursor node))))
         (%cleanup-list-clamp-view node)
         (ui-invalidate node)
         t)
        (t nil)))))

(defmethod ui-render ((node side2-cleanup-list-widget) canvas theme root)
  (let* ((x (ui-draw-x node root))
         (y (ui-draw-y node root))
         (w (ui-w node))
         (h (ui-h node))
         (lh (%ensure-cleanup-list-metrics node))
         (litho-p (and (fboundp 'litho-theme-p) (litho-theme-p theme))))
    (when (and (plusp w) (plusp h))
      (if litho-p
          (progn
            (canvas-fill-rect canvas x y w h (theme-well-base theme))
            (when (and (> w 1) (> h 1))
              (canvas-stroke-rect canvas x y w h 1 (theme-rule-muted theme))))
          (let ((r (theme-chrome-ramp theme)))
            (paint-bevel canvas x y w h (theme-well-base theme)
                         (bevel-ramp-hi r) (bevel-ramp-lo r)
                         :bevel 1 :sunken-p t)))
      (let ((clip-x (+ x 6))
            (clip-y (+ y 4))
            (clip-w (max 0 (- w 12)))
            (clip-h (max 0 (- h 8))))
        (when (and (plusp clip-w) (plusp clip-h))
          (with-widget-clip (canvas clip-x clip-y clip-w clip-h)
            (let* ((cands (cleanup-list-candidates node))
                   (count (length cands))
                   (excl (cleanup-list-excluded node))
                   (cur (cleanup-list-cursor node))
                   (focused-p (eq node (ui-focused-node root)))
                   (start (max 0 (cleanup-list-scroll-offset node)))
                   (ry clip-y)
                   (max-y (+ clip-y clip-h)))
              (if (zerop count)
                  (canvas-draw-text canvas (cleanup-list-empty-text node)
                                    clip-x (+ ry 2)
                                    (theme-semantic-fg theme :muted :surface :well)
                                    :font :mono-small)
                  (loop for idx from start below count
                        while (< ry max-y)
                        do (let* ((cand (svref cands idx))
                                  (excluded-p (gethash (side2-cleanup-candidate-terminal cand) excl))
                                  (cursor-p (and focused-p (= idx cur)))
                                  (text (if excluded-p
                                            (side2-cleanup-candidate-text-excluded cand)
                                            (side2-cleanup-candidate-text-included cand)))
                                  (wash (cond
                                          (cursor-p (theme-cur-line-bg theme))
                                          ((not excluded-p) (theme-diff-del-bg theme))
                                          (t nil)))
                                  (role (cond
                                          (excluded-p :muted)
                                          ((side2-cleanup-candidate-protected-p cand) :warn)
                                          (t :fg)))
                                  (fg (theme-semantic-fg theme role :surface :well)))
                             (when wash
                               (canvas-fill-rect canvas (- clip-x 2) ry (+ clip-w 4) lh wash))
                             (canvas-draw-text canvas text clip-x (+ ry 2) fg :font :mono-small)
                             (incf ry lh)))))))))))

;;; Stale Thread Cleanup Dialog Panel

(defclass side2-cleanup-dialog-panel (side2-dialog-panel)
  ((threshold-hours :initarg :threshold-hours :initform 24 :accessor cleanup-dialog-threshold-hours)
   (include-active-p :initarg :include-active-p :initform nil :accessor cleanup-dialog-include-active-p)
   (candidates :initform nil :accessor cleanup-dialog-candidates)
   (excluded :initform (make-hash-table :test #'eq) :reader cleanup-dialog-excluded)
   (busy-p :initform nil :accessor cleanup-dialog-busy-p)
   (suppress-change-p :initform nil :accessor cleanup-dialog-suppress-change-p)
   (status-text :initform "" :accessor cleanup-dialog-status-text)
   (invalid-hours-p :initform nil :accessor cleanup-dialog-invalid-hours-p))
  (:default-initargs :danger-p t :padding 8 :gap 5 :visible-p nil)
  (:documentation "Safe Stale Thread Cleanup modal with threshold presets, opt-in active/unread guard, per-row exclusion checkboxes, and empty-only tab/space pruning."))

(defun side2-cleanup-included-candidates (target)
  "Return the list of currently checked (non-excluded) SIDE2-CLEANUP-CANDIDATE items in TARGET's Cleanup modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when panel
      (let ((excl (cleanup-dialog-excluded panel)))
        (remove-if (lambda (c) (gethash (side2-cleanup-candidate-terminal c) excl))
                   (cleanup-dialog-candidates panel))))))

(defun side2-cleanup-excluded-count (target)
  "Return the number of listed cleanup candidates currently excluded (unchecked) in TARGET's Cleanup modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (if panel
        (let ((excl (cleanup-dialog-excluded panel)))
          (count-if (lambda (c) (gethash (side2-cleanup-candidate-terminal c) excl))
                    (cleanup-dialog-candidates panel)))
        0)))

(defun %cleanup-set-hours-input (app panel text)
  (let ((inp (widget app :side2-cleanup-hours-input)))
    (when inp
      (setf (cleanup-dialog-suppress-change-p panel) t)
      (unwind-protect
           (progn
             (setf (ui-value inp) text)
             (ui-text-set-caret inp (length text) nil))
        (setf (cleanup-dialog-suppress-change-p panel) nil)))))

(defun %cleanup-scope-caption (app)
  (let ((scope (detach-scope app)))
    (if scope
        (format nil "(Scope: ~A)" (display-text (compute-detach-header-text scope) 32))
        "(All live hosts)")))

(defun %refresh-cleanup-dialog-ui (app &optional status-override)
  "Recompute eligible candidates and update all cached Cleanup modal labels/buttons."
  (let ((panel (widget app :side2-cleanup-dialog)))
    (when panel
      (when status-override
        (setf (cleanup-dialog-status-text panel) status-override))
      (let* ((hours (cleanup-dialog-threshold-hours panel))
             (inc-active (cleanup-dialog-include-active-p panel))
             (cands (if (cleanup-dialog-invalid-hours-p panel)
                        nil
                        (side2-cleanup-candidates :threshold-hours hours
                                                  :include-active-p inc-active
                                                  :scope (detach-scope app))))
             (excl (cleanup-dialog-excluded panel))
             (list-w (widget app :side2-cleanup-list))
             (idle (not (cleanup-dialog-busy-p panel))))
        ;; Prune stale entries from excluded table that are no longer in candidates.
        (let ((present (make-hash-table :test #'eq))
              (drop nil))
          (dolist (c cands) (setf (gethash (side2-cleanup-candidate-terminal c) present) t))
          (maphash (lambda (k v) (declare (ignore v))
                     (unless (gethash k present) (push k drop)))
                   excl)
          (dolist (k drop) (remhash k excl)))
        (setf (cleanup-dialog-candidates panel) cands)
        (when list-w
          (setf (cleanup-list-candidates list-w) (coerce cands 'simple-vector)
                (cleanup-list-excluded list-w) excl)
          (%cleanup-list-clamp-view list-w)
          (ui-invalidate list-w :layout t))
        (let* ((total (length cands))
               (excl-n (count-if (lambda (c) (gethash (side2-cleanup-candidate-terminal c) excl)) cands))
               (inc-n (- total excl-n))
               (scope-lbl (widget app :side2-cleanup-scope-lbl))
               (inc-btn (widget app :side2-cleanup-include-active))
               (sum-lbl (widget app :side2-cleanup-summary))
               (stat-lbl (widget app :side2-cleanup-status))
               (exec-btn (widget app :side2-cleanup-execute))
               (all-btn (widget app :side2-cleanup-all-btn))
               (none-btn (widget app :side2-cleanup-none-btn))
               (cancel-btn (widget app :side2-cleanup-cancel)))
          (when scope-lbl
            (set-text scope-lbl (%cleanup-scope-caption app)))
          (dolist (pair '((:side2-cleanup-preset-12h . 12)
                          (:side2-cleanup-preset-24h . 24)
                          (:side2-cleanup-preset-48h . 48)
                          (:side2-cleanup-preset-7d  . 168)))
            (let ((btn (widget app (car pair))))
              (when btn
                (%set-btn-selected btn (and (not (cleanup-dialog-invalid-hours-p panel))
                                            (= hours (cdr pair))))
                (set-enabled btn idle))))
          (when inc-btn
            (set-text inc-btn (if inc-active
                                  "[x] Include active/unread"
                                  "[ ] Include active/unread"))
            (set-enabled inc-btn idle))
          (when all-btn (set-enabled all-btn (and idle (plusp total))))
          (when none-btn (set-enabled none-btn (and idle (plusp total))))
          (when cancel-btn (set-enabled cancel-btn idle))
          (when sum-lbl
            (set-text sum-lbl (format nil "Remove ~D old thread~:P (~D excluded)" inc-n excl-n)))
          (when exec-btn
            (set-text exec-btn (cond
                                 ((cleanup-dialog-busy-p panel) "CLEANING UP...")
                                 ((= inc-n 1) "REMOVE 1 THREAD")
                                 (t (format nil "REMOVE ~D THREADS" inc-n))))
            (set-enabled exec-btn (and idle (not (cleanup-dialog-invalid-hours-p panel)) (plusp inc-n))))
          (when stat-lbl
            (let ((st (or (cleanup-dialog-status-text panel) "")))
              (set-text stat-lbl st)
              (setf (ui-visible-p stat-lbl) (plusp (length st))))))))))

(defun side2-cleanup-set-threshold-hours (target hours)
  "Set the stale age threshold in HOURS on TARGET's Cleanup modal and recompute candidates."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when (and panel (realp hours) (plusp hours))
      (setf (cleanup-dialog-threshold-hours panel) hours
            (cleanup-dialog-invalid-hours-p panel) nil
            (cleanup-dialog-status-text panel) "")
      (%cleanup-set-hours-input app panel (%format-hours-input hours))
      (%refresh-cleanup-dialog-ui app)
      (%dialog-root-repair app)
      hours)))

(defun side2-cleanup-set-include-active (target include-p)
  "Enable or disable inclusion of :WORKING / :BLOCKED / :DONE-UNREAD threads in TARGET's Cleanup modal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when panel
      (setf (cleanup-dialog-include-active-p panel) (not (null include-p)))
      (%refresh-cleanup-dialog-ui app)
      (%dialog-root-repair app)
      (cleanup-dialog-include-active-p panel))))

(defun side2-cleanup-toggle-candidate (target terminal-or-candidate)
  "Toggle exclusion ([x] <-> [ ]) for TERMINAL-OR-CANDIDATE in TARGET's Cleanup modal.
Returns T when now excluded (kept), NIL when marked for removal."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog)))
         (term (typecase terminal-or-candidate
                 (side2-cleanup-candidate (side2-cleanup-candidate-terminal terminal-or-candidate))
                 (side2-terminal terminal-or-candidate)
                 (side2-pane (side2-pane-terminal terminal-or-candidate))
                 (otherwise nil))))
    (when (and panel term)
      (let ((excl (cleanup-dialog-excluded panel)))
        (if (gethash term excl)
            (remhash term excl)
            (setf (gethash term excl) t))
        (%refresh-cleanup-dialog-ui app)
        (not (null (gethash term excl)))))))

(defun side2-cleanup-select-all (target)
  "Mark every listed candidate in TARGET's Cleanup modal for removal (clear all exclusions)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when panel
      (clrhash (cleanup-dialog-excluded panel))
      (%refresh-cleanup-dialog-ui app)
      t)))

(defun side2-cleanup-select-none (target)
  "Exclude every listed candidate in TARGET's Cleanup modal (mark none for removal)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when panel
      (let ((excl (cleanup-dialog-excluded panel)))
        (dolist (c (cleanup-dialog-candidates panel))
          (setf (gethash (side2-cleanup-candidate-terminal c) excl) t)))
      (%refresh-cleanup-dialog-ui app)
      t)))

(defun side2-open-cleanup-dialog (target &key (threshold-hours 24 threshold-supplied-p))
  "Open the Safe Stale Thread Cleanup modal on TARGET with CANCEL focused by default."
  (let ((app (%resolve-mc-app target)))
    (when app
      (ensure-side2-cleanup-controls app)
      (let ((panel (widget app :side2-cleanup-dialog)))
        (when panel
          (%close-other-side2-overlays app :except :cleanup)
          (clrhash (cleanup-dialog-excluded panel))
          (setf (cleanup-dialog-busy-p panel) nil
                (cleanup-dialog-invalid-hours-p panel) nil
                (cleanup-dialog-status-text panel) ""
                (cleanup-dialog-include-active-p panel) nil)
          (when threshold-supplied-p
            (setf (cleanup-dialog-threshold-hours panel) threshold-hours))
          (%cleanup-set-hours-input app panel (%format-hours-input (cleanup-dialog-threshold-hours panel)))
          (setf (ui-visible-p panel) t)
          (%refresh-cleanup-dialog-ui app)
          ;; Focus CANCEL by default so accidental Enter never deletes threads.
          (%dialog-root-repair app (widget app :side2-cleanup-cancel))
          panel)))))

(defun side2-close-cleanup-dialog (target)
  "Close the Safe Stale Thread Cleanup modal without deleting any threads."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (when (and panel (ui-visible-p panel))
      (setf (cleanup-dialog-busy-p panel) nil
            (ui-visible-p panel) nil)
      (%dialog-root-repair app)
      t)))

;;; Safe Sequential Execution + Strict Empty-Only Tab & Space Pruning

(defun side2-cleanup-execute (target &key on-complete)
  "Execute safe cleanup for all checked (non-excluded) candidates in TARGET's Cleanup modal.
For each selected shell calls SIDE2-DELETE-TERMINAL (SIGHUP + :REMOVE-PANE T) sequentially.
Tracks affected tabs and spaces: ONLY prunes a tab if all of its panes were removed,
and ONLY prunes a space if all of its tabs were pruned/emptied.
Invokes optional ON-COMPLETE with a summary plist (:REMOVED-SHELLS :PRUNED-TABS :PRUNED-SPACES
:EXCLUDED :SKIPPED :FAILED :SUMMARY)."
  (let* ((app (%resolve-mc-app target))
         (panel (and app (widget app :side2-cleanup-dialog))))
    (unless (and panel (ui-visible-p panel) (not (cleanup-dialog-busy-p panel)))
      (return-from side2-cleanup-execute nil))
    (let* ((included (side2-cleanup-included-candidates app))
           (excluded-n (side2-cleanup-excluded-count app)))
      (when (null included)
        (%refresh-cleanup-dialog-ui app "No threads selected for removal.")
        (return-from side2-cleanup-execute nil))
      (setf (cleanup-dialog-busy-p panel) t
            (cleanup-dialog-status-text panel)
            (format nil "Removing ~D thread~:P..." (length included)))
      (%refresh-cleanup-dialog-ui app)
      (let ((removed-shells 0)
            (pruned-tabs 0)
            (pruned-spaces 0)
            (skipped 0)
            (failed 0)
            (errors nil)
            ;; Ordered unique lists of (daemon . id) affected by at least one removed shell.
            (affected-tabs nil)
            (affected-spaces nil)
            ;; Tabs/spaces tainted by an error or uncertain :committed delete (never auto-pruned!).
            (tainted-tabs (make-hash-table :test #'equal))
            (tainted-spaces (make-hash-table :test #'equal)))
        (labels ((record-error (msg)
                   (when (and (stringp msg) (plusp (length msg)))
                     (push msg errors)))
                 (note-affected (daemon tab space)
                   (when (and daemon tab)
                     (let ((tk (cons daemon (side2-object-id tab))))
                       (unless (member tk affected-tabs :test #'equal)
                         (push tk affected-tabs))))
                   (when (and daemon space)
                     (let ((sk (cons daemon (side2-object-id space))))
                       (unless (member sk affected-spaces :test #'equal)
                         (push sk affected-spaces)))))
                 (taint (daemon tab space)
                   (when (and daemon tab)
                     (setf (gethash (cons daemon (side2-object-id tab)) tainted-tabs) t))
                   (when (and daemon space)
                     (setf (gethash (cons daemon (side2-object-id space)) tainted-spaces) t)))
                 (finish-all ()
                   (let* ((summary
                            (with-output-to-string (out)
                              (format out "Removed ~D shell~:P" removed-shells)
                              (when (plusp pruned-tabs)
                                (format out ", pruned ~D tab~:P" pruned-tabs))
                              (when (plusp pruned-spaces)
                                (format out ", ~D space~:P" pruned-spaces))
                              (when (plusp excluded-n)
                                (format out " (~D excluded kept)" excluded-n))
                              (when (plusp skipped)
                                (format out ", ~D skipped" skipped))
                              (when (plusp failed)
                                (format out ", ~D failed" failed)
                                (when errors
                                  (format out ": ~A" (display-text (first (last errors)) 64))))))
                          (report (list :removed-shells removed-shells
                                        :pruned-tabs pruned-tabs
                                        :pruned-spaces pruned-spaces
                                        :excluded excluded-n
                                        :skipped skipped
                                        :failed failed
                                        :errors (nreverse errors)
                                        :summary summary)))
                     (unless (closed-p app)
                       (setf (cleanup-dialog-busy-p panel) nil
                             (layout-note app) summary)
                       (refresh app)
                       (%refresh-cleanup-dialog-ui app summary)
                       (%dialog-root-repair app (widget app :side2-cleanup-cancel)))
                     (when on-complete
                       (ignore-errors (funcall on-complete report)))))
                 (prune-spaces (remaining)
                   (if (null remaining)
                       (finish-all)
                       (destructuring-bind (daemon . sp-id) (first remaining)
                         (let ((rest-spaces (rest remaining)))
                           (handler-case
                               (let ((cur-sp (and daemon (side2-daemon-live-p daemon)
                                                  (not (gethash (cons daemon sp-id) tainted-spaces))
                                                  (side2-find-space daemon sp-id))))
                                 (cond
                                   ((null cur-sp)
                                    (prune-spaces rest-spaces))
                                   ((null (side2-space-tabs cur-sp))
                                    (side2-delete-space
                                     cur-sp
                                     (lambda (ok problem)
                                       (if ok
                                           (incf pruned-spaces)
                                           (progn
                                             (incf failed)
                                             (record-error (or problem "Could not prune empty space"))))
                                       (prune-spaces rest-spaces))))
                                   (t
                                    ;; Space still has remaining tabs: never prune.
                                    (prune-spaces rest-spaces))))
                             (error (e)
                               (incf failed)
                               (record-error (princ-to-string e))
                               (prune-spaces rest-spaces)))))))
                 (prune-tabs (remaining)
                   (if (null remaining)
                       (prune-spaces (nreverse affected-spaces))
                       (destructuring-bind (daemon . tab-id) (first remaining)
                         (let ((rest-tabs (rest remaining)))
                           (handler-case
                               (if (or (not (side2-daemon-live-p daemon))
                                       (gethash (cons daemon tab-id) tainted-tabs))
                                   (prune-tabs rest-tabs)
                                   (let ((cur-tab (side2-find-tab daemon tab-id)))
                                     (cond
                                       ((null cur-tab)
                                        ;; Last pane removal via side2-delete-terminal already closed this tab.
                                        (incf pruned-tabs)
                                        (prune-tabs rest-tabs))
                                       ((null (side2-tab-panes cur-tab))
                                        ;; Tab still exists with 0 panes: explicitly prune it.
                                        (let ((parent-sp (side2-tab-space cur-tab)))
                                          (side2-close-tab
                                           cur-tab
                                           (lambda (ok problem)
                                             (if ok
                                                 (incf pruned-tabs)
                                                 (progn
                                                   (incf failed)
                                                   (when parent-sp
                                                     (taint daemon nil parent-sp))
                                                   (record-error (or problem "Could not prune empty tab"))))
                                             (prune-tabs rest-tabs)))))
                                       (t
                                        ;; Tab still has excluded/remaining panes: never prune.
                                        (prune-tabs rest-tabs)))))
                             (error (e)
                               (incf failed)
                               (record-error (princ-to-string e))
                               (prune-tabs rest-tabs)))))))
                 (step-shells (remaining)
                   (if (null remaining)
                       (prune-tabs (nreverse affected-tabs))
                       (let* ((cand (first remaining))
                              (rest-cands (rest remaining))
                              (term (side2-cleanup-candidate-terminal cand))
                              (daemon (side2-object-daemon term))
                              (cur-pane (and term (side2-terminal-pane term)))
                              (cur-tab (or (and cur-pane (side2-pane-tab cur-pane))
                                           (side2-cleanup-candidate-tab cand)))
                              (cur-space (or (and cur-tab (side2-tab-space cur-tab))
                                             (side2-cleanup-candidate-space cand))))
                         (handler-case
                             (cond
                               ((not (and daemon (side2-daemon-live-p daemon)
                                          (side2-object-current-p term)))
                                (incf skipped)
                                (step-shells rest-cands))
                               ((generix.side2::%terminal-delete-status term)
                                (incf skipped)
                                (taint daemon cur-tab cur-space)
                                (step-shells rest-cands))
                               (t
                                (note-affected daemon cur-tab cur-space)
                                (side2-delete-terminal
                                 term :signal 0 :remove-pane t
                                 :continuation
                                 (lambda (ok problem)
                                   (cond
                                     ((eq ok t)
                                      (incf removed-shells)
                                      (when (eq term (term-choice app))
                                        (setf (term-choice app) nil)))
                                     ((eq ok :committed)
                                      (incf failed)
                                      (taint daemon cur-tab cur-space)
                                      (record-error (or problem "Close committed; pane state unconfirmed")))
                                     (t
                                      (incf failed)
                                      (taint daemon cur-tab cur-space)
                                      (record-error (or problem "Could not close terminal"))))
                                   (step-shells rest-cands)))))
                           (error (e)
                             (incf failed)
                             (taint daemon cur-tab cur-space)
                             (record-error (princ-to-string e))
                             (step-shells rest-cands)))))))
          (step-shells included)
          t)))))

;;; Build Cleanup Dialog Panel

(defun build-side2-cleanup-dialog (app)
  "Construct the hidden Safe Stale Thread Cleanup modal panel for APP."
  (let* ((close-fn (lambda () (side2-close-cleanup-dialog app)))
         (panel
           (control
            app 'side2-cleanup-dialog-panel :side2-cleanup-dialog
            :on-escape close-fn
            :children
            (list
             ;; 1. Header row
             (make-instance
              'ui-hstack :gap 6 :padding 0 :align :center
              :children
              (list
               (make-instance 'ui-label :text "STALE THREAD CLEANUP"
                              :font :ui-bold :color-role :warn)
               (control app 'ui-label :side2-cleanup-scope-lbl
                        :text "(All live hosts)" :font :ui-small :color-role :muted :weight 1)
               (control app 'ui-button :side2-cleanup-close-x :label "[x]" :font :ui-small
                        :hint "Close cleanup modal (Esc)"
                        :action (lambda (n) (declare (ignore n)) (funcall close-fn)))))
             ;; 2. Threshold controls row (presets + editable hours input)
             (make-instance
              'ui-hstack :gap 4 :padding 0 :align :center
              :children
              (list
               (make-instance 'ui-label :text "Older than (h):" :font :ui-small :color-role :muted)
               (control app 'side2-dialog-input :side2-cleanup-hours-input
                        :value "24" :min-w 56 :weight 0
                        :on-cancel close-fn
                        :on-change (lambda (node val)
                                     (declare (ignore node))
                                     (let ((p (widget app :side2-cleanup-dialog)))
                                       (when (and p (not (cleanup-dialog-suppress-change-p p)))
                                         (let ((parsed (%parse-cleanup-hours val)))
                                           (if parsed
                                               (setf (cleanup-dialog-threshold-hours p) parsed
                                                     (cleanup-dialog-invalid-hours-p p) nil
                                                     (cleanup-dialog-status-text p) "")
                                               (setf (cleanup-dialog-invalid-hours-p p) t
                                                     (cleanup-dialog-status-text p)
                                                     "Enter positive hours (e.g. 12, 24, 48, 7d)."))
                                           (%refresh-cleanup-dialog-ui app)))))
                        :action (lambda (node)
                                  (declare (ignore node))
                                  (let ((btn (widget app :side2-cleanup-cancel)))
                                    (when btn (%dialog-root-repair app btn)))))
               (control app 'ui-button :side2-cleanup-preset-12h :label "12h" :font :ui-small
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-set-threshold-hours app 12)))
               (control app 'ui-button :side2-cleanup-preset-24h :label "24h" :font :ui-small
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-set-threshold-hours app 24)))
               (control app 'ui-button :side2-cleanup-preset-48h :label "48h" :font :ui-small
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-set-threshold-hours app 48)))
               (control app 'ui-button :side2-cleanup-preset-7d :label "7d" :font :ui-small
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-set-threshold-hours app 168)))))
             ;; 3. Safety toggle & ALL/NONE quick-toggles
             (make-instance
              'ui-hstack :gap 6 :padding 0 :align :center
              :children
              (list
               (control app 'ui-button :side2-cleanup-include-active
                        :label "[ ] Include active/unread" :font :ui-small
                        :hint "Safety default skips working, blocked, and unread threads"
                        :action (lambda (n)
                                  (declare (ignore n))
                                  (let ((p (widget app :side2-cleanup-dialog)))
                                    (when p
                                      (side2-cleanup-set-include-active
                                       app (not (cleanup-dialog-include-active-p p)))))))
               (make-instance 'ui-label :text "" :weight 1)
               (control app 'ui-button :side2-cleanup-all-btn :label "ALL" :font :ui-small
                        :hint "Mark all listed threads for removal"
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-select-all app)))
               (control app 'ui-button :side2-cleanup-none-btn :label "NONE" :font :ui-small
                        :hint "Exclude all listed threads"
                        :action (lambda (n) (declare (ignore n)) (side2-cleanup-select-none app)))))
             ;; 4. Candidate list with click/Space exclusion checkboxes
             (control app 'side2-cleanup-list-widget :side2-cleanup-list
                      :on-escape close-fn
                      :on-toggle (lambda (cand)
                                   (side2-cleanup-toggle-candidate app cand)))
             ;; 5. Live summary & status
             (control app 'ui-label :side2-cleanup-summary
                      :text "Remove 0 old threads (0 excluded)" :font :ui-bold)
             (control app 'ui-label :side2-cleanup-status
                      :text "" :font :ui-small :color-role :warn :visible-p nil)
             ;; 6. Action footer (CANCEL focused by default)
             (make-instance
              'ui-hstack :gap 6 :padding 0 :align :center
              :children
              (list
               (control app 'ui-button :side2-cleanup-cancel :label "CANCEL" :primary t
                        :hint "Close without deleting any threads (Esc)"
                        :action (lambda (n) (declare (ignore n)) (funcall close-fn)))
               (control app 'ui-button :side2-cleanup-execute :label "REMOVE 0 THREADS"
                        :enabled-p nil
                        :hint "Close selected stale threads and prune newly-emptied tabs/spaces"
                        :action (lambda (n)
                                  (declare (ignore n))
                                  (side2-cleanup-execute app)))))))))
    panel))

;;; ---------------------------------------------------------------------------
;;; 6. Mounting, Chrome Visibility, Refresh & Desktop Command
;;; ---------------------------------------------------------------------------

(defclass side2-tree-search-input (ui-text-input)
  ((owner-app :initarg :owner-app :initform nil :reader search-input-app))
  (:documentation "Inline `/` filter text input above the Side2 navigation tree."))

(defmethod ui-handle-key ((node side2-tree-search-input) kc ks mods state)
  (let ((app (search-input-app node)))
    (cond
      ((and (= state 1) (= ks #xff1b) app) ; Esc clears & closes
       (close-side2-tree-search app :clear t :focus-tree t)
       t)
      ((and (= state 1) (= ks #xff0d) app) ; Enter jumps to first matching agent/shell
       (let* ((tree (widget app :tree))
              (hit (and tree (%first-selectable-tree-leaf (ui-rows tree)))))
         (close-side2-tree-search app :clear t :focus-tree (null hit))
         (when hit
           (setf (ui-value tree) hit)
           (pick-tree-row app hit)))
       t)
      ((and (= state 1) (or (= ks #xff54) (and (logbitp 2 mods) (= ks #x6e))) app) ; Down / Ctrl+N -> tree
       (let* ((tree (widget app :tree))
              (root (and tree (or (ui-root-of tree) (ui-app-root app)))))
         (when root (ui-focus root tree)))
       t)
      (t (call-next-method)))))

(defun build-tree-search-bar (app)
  "Construct the hidden inline `/` search bar mounted right below :TREE-CONTROLS-BAR."
  (control
   app 'side2-chrome-bar :tree-search-bar
   :rule-role :muted :gap 4 :padding 3 :visible-p nil
   :children
   (list
    (make-instance 'ui-label :text "/" :font :ui-bold :color-role :accent)
    (control app 'side2-tree-search-input :tree-search-input
             :owner-app app :weight 1 :value ""
             :on-change (lambda (node val)
                          (declare (ignore node))
                          (set-side2-tree-search-query app val)))
    (control app 'ui-button :tree-search-clear
             :label "×" :font :ui-small :min-w 22
             :hint "Clear & close filter (Esc)"
             :action (lambda (node)
                       (declare (ignore node))
                       (close-side2-tree-search app :clear t :focus-tree t))))))

(defun ensure-side2-cleanup-controls (app)
  "Idempotently mount the sidebar Sort/Filter/Cleanup header bar, inline `/` search bar, and hidden Stale Thread Cleanup modal."
  (let ((outer (widget app :outer))
        (main-col (widget app :main-col)))
    (when (and outer (not (widget app :tree-controls-bar)))
      (let ((left-col (first (ui-children outer))))
        (when (typep left-col 'ui-vstack)
          (let* ((kids (ui-children left-col))
                 (view-pos (position :view-bar kids :key #'ui-id))
                 (bar (build-tree-controls-bar app))
                 (sbar (build-tree-search-bar app)))
            (ui-rebuild-children
             left-col
             (if view-pos
                 (append (subseq kids 0 (1+ view-pos)) (list bar sbar) (nthcdr (1+ view-pos) kids))
                 (list* bar sbar kids)))))))
    (when (and main-col (not (widget app :side2-cleanup-dialog)))
      (let* ((kids (ui-children main-col))
             (tabs-pos (position :tabs kids :key #'ui-id))
             (panel (build-side2-cleanup-dialog app)))
        (ui-rebuild-children
         main-col
         (if tabs-pos
             (append (subseq kids 0 tabs-pos) (list panel) (nthcdr tabs-pos kids))
             (cons panel kids)))))))

(defun refresh-side2-cleanup-controls (app)
  "Update Sort/Filter button captions and refresh the Cleanup modal if currently open (0 B when hidden)."
  (let ((sort-btn (widget app :tree-sort-btn))
        (filt-btn (widget app :tree-filter-btn))
        (clean-btn (widget app :tree-cleanup-btn))
        (panel (widget app :side2-cleanup-dialog)))
    (when sort-btn
      (set-text sort-btn (%sort-mode-button-label (tree-sort-mode app))))
    (when filt-btn
      (set-text filt-btn (%filter-mode-button-label (tree-filter-mode app))))
    (when clean-btn
      (let ((any-live nil))
        (dolist (ep generix.side2::*endpoints*)
          (let ((d (endpoint-daemon ep)))
            (when (and d (side2-daemon-live-p d))
              (setf any-live t)
              (return))))
        (set-enabled clean-btn any-live)))
    (when (and panel (ui-visible-p panel) (not (cleanup-dialog-busy-p panel)))
      (%refresh-cleanup-dialog-ui app))))

(defun apply-cleanup-chrome-visibility (app)
  "Keep the sidebar Sort/Filter/Cleanup header and inline search bar aligned with sidebar visibility."
  (let ((bar (widget app :tree-controls-bar))
        (sbar (widget app :tree-search-bar)))
    (when bar
      (let* ((scope (detach-scope app))
             (kind (and scope (getf scope :kind)))
             (hide-p (or (term-focused-p app)
                         (and (eq kind :agent) (not (nav-open-p app))))))
        (setf (ui-visible-p bar) (not hide-p))
        (when (and hide-p sbar (ui-visible-p sbar))
          (setf (ui-visible-p sbar) nil))))))

(define-command open-side2-cleanup ((target presentation-object)) ()
  "Open the Side2 Stale Thread Cleanup modal on TARGET (or the active/primary Side2 window)."
  (let ((app (or (%resolve-mc-app target)
                 (when (fboundp '%active-side2-source-app)
                   (funcall '%active-side2-source-app)))))
    (unless app
      (ignore-errors (invoke-command 'open-side2-mission-control nil))
      (setf app (when (fboundp '%active-side2-source-app)
                  (funcall '%active-side2-source-app))))
    (when app
      (side2-open-cleanup-dialog app))))
