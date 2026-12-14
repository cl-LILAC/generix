(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Workbench Quick-Jump (Ctrl+P) & Session State Persistence
;;; ---------------------------------------------------------------------------

(defvar *workbench-state-path* nil
  "Optional override pathname for persisted Workbench UI state.
When NIL, uses XDG_CONFIG_HOME/generix/workbench-state.sexp.")

(defstruct jump-item
  kind     ; "PIN" | "MODE" | "BUF" | "NOTE" | "SHELL" | "TERM" | "ACT"
  label
  detail
  action)  ; thunk of 0 args

(defstruct jump-state
  app
  items       ; currently filtered list of jump-item
  selected    ; integer 0..n-1
  bar         ; ui-vstack (visible-p nil when closed)
  input       ; quick-jump-input
  table)      ; viewport-table

(defvar *jump-states* (make-hash-table :test #'eq :weakness :key))
(defun %get-jump-state (app) (gethash app *jump-states*))

(defun %fuzzy-subseq-p (query text)
  (let ((qlen (length query)) (tlen (length text)))
    (cond ((zerop qlen) t)
          ((> qlen tlen) nil)
          ((search query text :test #'char-equal) t)
          (t
           (loop with qi = 0
                 for ti from 0 below tlen
                 when (char-equal (char query qi) (char text ti))
                   do (incf qi)
                 when (= qi qlen) return t
                 finally (return nil))))))

(defun %collect-jump-candidates (app)
  (let ((out nil))
    (flet ((add (kind label detail thunk)
             (push (make-jump-item :kind kind :label label :detail (or detail "") :action thunk) out)))
      ;; 1. Pinned items
      (dolist (pin (list-workbench-pins))
        (let ((p pin))
          (add "PIN" (workbench-pin-label p)
               (format nil "~(~A~): ~A" (workbench-pin-kind p) (workbench-pin-target p))
               (lambda () (activate-workbench-pin app p)))))
      ;; 2. Modes
      (dolist (spec (published-modes app))
        (let ((id (extension-id spec)))
          (add "MODE" (extension-label spec) (or (extension-key-chord spec) "")
               (lambda () (select-mode app id)))))
      ;; 3. Open Editor buffers
      (dolist (buf (documents app))
        (let ((b buf))
          (add "BUF" (ed:buffer-name b)
               (if (ed:buffer-pathname b) (namestring (ed:buffer-pathname b)) "buffer")
               (lambda () (select-buffer app b)))))
      ;; 4. Notes pages (when notebook loaded)
      (when (notes-model app)
        (let ((state (notes-model app)))
          (dolist (page (append (local-pages state) (remote-pages state)))
            (let ((pg page))
              (add "NOTE" (page-title pg) (or (page-id pg) "note")
                   (lambda () (select-mode app :notes) (visit-note app pg)))))))
      ;; 5. Live Lisp Shell & Terminal tabs
      (dolist (kind '(:lisp-shell :terminal))
        (let ((host (%get-term-host app kind)))
          (when host
            (loop for tab in (term-host-tabs host) for idx from 0 do
              (let ((h host) (i idx) (k kind))
                (add (if (eq k :lisp-shell) "SHELL" "TERM")
                     (%tab-display-title tab)
                     (or (term-tab-cwd tab) "")
                     (lambda () (select-mode app k) (select-terminal-tab h i))))))))
      ;; 6. Workbench actions
      (add "ACT" "Toggle Mode Rail" "Ctrl+Shift+\\" (lambda () (toggle-rail app)))
      (add "ACT" "Toggle Slim Icon Rail" "Ctrl+Alt+B" (lambda () (toggle-slim-rail app)))
      (add "ACT" "Toggle Context Drawer" "Ctrl+\\" (lambda () (toggle-drawer app)))
      (add "ACT" "Toggle Notes Pages Sidebar" "Alt+P" (lambda () (select-mode app :notes) (toggle-notes-sidebar app)))
      (add "ACT" "Toggle Zen Focus Mode" "F11" (lambda () (toggle-zen-mode app)))
      (add "ACT" "Pin / Unpin Current Item" "Rail Dock" (lambda () (pin-current-context app)))
      (add "ACT" "Send Selection to Lisp Shell (glish)" "Ctrl+Shift+G" (lambda () (send-to-lisp-shell app)))
      (add "ACT" "Open Workbench Settings" "Ctrl+8 / Ctrl+," (lambda () (select-mode app :settings))))
    (nreverse out)))

(defun %refresh-jump-matches (state)
  (let* ((app (jump-state-app state))
         (query (string-trim '(#\Space #\Tab) (ui-value (jump-state-input state))))
         (all (%collect-jump-candidates app))
         (matched (loop for item in all
                        when (or (zerop (length query))
                                 (%fuzzy-subseq-p query (jump-item-label item))
                                 (%fuzzy-subseq-p query (jump-item-kind item))
                                 (%fuzzy-subseq-p query (jump-item-detail item)))
                          collect item))
         (capped (subseq matched 0 (min 8 (length matched))))
         (sel (if capped (max 0 (min (1- (length capped)) (jump-state-selected state))) 0)))
    (setf (jump-state-items state) capped
          (jump-state-selected state) sel
          (ui-rows (jump-state-table state))
          (loop for item in capped for idx from 0
                collect (list item
                              (if (= idx sel) (format nil "▶ ~A" (jump-item-kind item))
                                  (format nil "  ~A" (jump-item-kind item)))
                              (jump-item-label item)
                              (jump-item-detail item))))
    (when capped
      (setf (ui-value (jump-state-table state)) (nth sel capped)))
    (ui-invalidate (ui-app-root app) :layout t)))

(defun %close-quick-jump (state &key (restore-focus t))
  (setf (ui-visible-p (jump-state-bar state)) nil)
  (generix.ui::repair-root (ui-app-root (jump-state-app state)))
  (when restore-focus (focus-workspace (jump-state-app state)))
  (ui-invalidate (ui-app-root (jump-state-app state)) :layout t))

(defun %activate-jump-item (state item)
  (when item
    (%close-quick-jump state :restore-focus nil)
    (funcall (jump-item-action item))
    (generix.jewel:jewel-sound :click)
    t))

(defclass quick-jump-input (ui-text-input)
  ((state :initarg :state :reader jump-input-state)))

(defmethod (setf ui-value) :after (val (field quick-jump-input))
  (declare (ignore val))
  (let ((st (jump-input-state field)))
    (when (and st (ui-visible-p (jump-state-bar st)))
      (setf (jump-state-selected st) 0)
      (%refresh-jump-matches st))))

(defmethod ui-handle-key ((field quick-jump-input) kc ks mods state)
  (let ((st (jump-input-state field)))
    (cond
      ((and (= state 1) (= ks #xFF1B)) ; Esc
       (%close-quick-jump st)
       t)
      ((and (= state 1) (= ks #xFF0D)) ; Enter
       (let ((item (nth (jump-state-selected st) (jump-state-items st))))
         (if item (%activate-jump-item st item) (%close-quick-jump st)))
       t)
      ((and (= state 1) (= ks #xFF52)) ; Up
       (when (jump-state-items st)
         (setf (jump-state-selected st)
               (mod (1- (jump-state-selected st)) (length (jump-state-items st))))
         (%refresh-jump-matches st))
       t)
      ((and (= state 1) (= ks #xFF54)) ; Down
       (when (jump-state-items st)
         (setf (jump-state-selected st)
               (mod (1+ (jump-state-selected st)) (length (jump-state-items st))))
         (%refresh-jump-matches st))
       t)
      (t (call-next-method)))))

(defclass quick-jump-frame (ui-vstack) ())
(defmethod ui-render ((node quick-jump-frame) canvas theme root)
  (let ((ramp (theme-chrome-ramp theme)))
    (generix.jewel:jewel-bevel canvas (ui-draw-x node root) (ui-draw-y node root)
                               (ui-w node) (ui-h node)
                               (bevel-ramp-base ramp) (bevel-ramp-hi ramp) (bevel-ramp-lo ramp)
                               :bevel 2 :accent-top-rgba (theme-warn-fg theme)))
  (call-next-method))

(defmethod build-quick-jump-bar ((app workbench-app))
  (let* ((st (make-jump-state :app app :selected 0))
         (input (control app 'quick-jump-input :quick-jump-input :state st :value "" :weight 1))
         (table (control app 'viewport-table :quick-jump-results
                         :headers '("Type" "Target" "Details")
                         :action (lambda (n) (%activate-jump-item st (ui-value n)))))
         (bar (control app 'quick-jump-frame :quick-jump-bar :visible-p nil :padding 6 :gap 4
                       :children (list (strip (control app 'toolbar-badge :quick-jump-badge :text "QUICK JUMP")
                                              input
                                              (button "×" (lambda () (%close-quick-jump st))
                                                      :id :quick-jump-close :hint "Esc · close Quick-Jump"))
                                       table))))
    (setf (jump-state-bar st) bar
          (jump-state-input st) input
          (jump-state-table st) table
          (gethash app *jump-states*) st)
    bar))

(defmethod quick-jump-open-p ((app workbench-app))
  (let ((st (%get-jump-state app)))
    (and st (ui-visible-p (jump-state-bar st)) t)))

(defmethod toggle-quick-jump ((app workbench-app))
  (let ((st (%get-jump-state app)))
    (when st
      (if (ui-visible-p (jump-state-bar st))
          (%close-quick-jump st)
          (progn
            (setf (ui-visible-p (jump-state-bar st)) t
                  (jump-state-selected st) 0
                  (ui-value (jump-state-input st)) "")
            (%refresh-jump-matches st)
            (ui-focus (ui-app-root app) (jump-state-input st))
            (generix.jewel:jewel-sound :click)))
      (quick-jump-open-p app))))

;;; ---------------------------------------------------------------------------
;;; Session State Persistence (~/.config/generix/workbench-state.sexp)
;;; ---------------------------------------------------------------------------

(defun effective-workbench-state-path ()
  (or (and *workbench-state-path* (pathname *workbench-state-path*))
      (let ((xdg (sb-ext:posix-getenv "XDG_CONFIG_HOME")))
        (if (and xdg (plusp (length xdg)))
            (merge-pathnames "generix/workbench-state.sexp"
                             (uiop:ensure-directory-pathname xdg))
            (merge-pathnames ".config/generix/workbench-state.sexp"
                             (user-homedir-pathname))))))

(defmethod save-workbench-state ((app workbench-app))
  "Persist Workbench layout, font sizes, and element preferences atomically."
  (let* ((path (effective-workbench-state-path))
         (tmp (make-pathname :name (format nil ".~A.tmp" (pathname-name path)) :defaults path))
         (code (workbench-code app))
         (nview (widget app :note-view))
         (ls-view (active-terminal-view app :lisp-shell))
         (tm-view (active-terminal-view app :terminal))
         (zen (gethash app *zen-snapshots*))
         (snap (list :schema :generix-workbench-state
                     :version 2
                     :rail-mode (if zen (getf zen :rail-mode :full) (rail-mode app))
                     :drawer-open (if zen (getf zen :drawer t) (drawer-open-p app))
                     :notes-sidebar-open (if zen (getf zen :notes-sidebar t) (notes-sidebar-open-p app))
                     :ui-font-size generix.canvas:*ui-font-size*
                     :code-font-size (and code (ed:editor-effective-font-size code))
                     :note-font-size (and nview (ed:editor-effective-font-size nview))
                     :repl-font-size generix.shell:*shell-font-size*
                     :lisp-shell-font-size (if ls-view (term:terminal-font-size ls-view) *lisp-shell-default-font-size*)
                     :terminal-font-size (if tm-view (term:terminal-font-size tm-view) *terminal-default-font-size*)
                     :term-font-size (if tm-view (term:terminal-font-size tm-view) *terminal-default-font-size*)
                     :notes-prose-max-width *notes-prose-max-width*
                     :sparks-enabled (not (null *workbench-sparks-enabled-p*))
                     :notes-idle-sync-ms *notes-idle-sync-ms*
                     :notes-max-sync-ms *notes-max-sync-ms*
                     :logs-tail-interval-ms *logs-tail-interval-ms*
                     :logs-max-rows *logs-max-rows*
                     :last-mode (ignore-errors (workbench-mode app)))))
    (handler-case
        (progn
          (ensure-directories-exist path)
          (with-open-file (out tmp :direction :output :if-exists :supersede
                                   :if-does-not-exist :create :external-format :utf-8)
            (let ((*print-pretty* t) (*print-circle* nil) (*print-readably* nil)
                  (*package* (find-package :keyword)))
              (prin1 snap out)
              (terpri out)))
          (rename-file tmp path)
          path)
      (error () nil))))

(defmethod restore-workbench-state ((app workbench-app))
  "Restore persisted Workbench layout, font sizes, and element preferences if the state file exists."
  (let ((path (effective-workbench-state-path)))
    (when (ignore-errors (probe-file path))
      (handler-case
          (with-open-file (in path :external-format :utf-8)
            (let* ((*read-eval* nil)
                   (*package* (find-package :keyword))
                   (form (read in nil nil)))
              (when (and (listp form) (eq (getf form :schema) :generix-workbench-state))
                (let ((rm (getf form :rail-mode))
                      (upx (getf form :ui-font-size))
                      (cpx (getf form :code-font-size))
                      (npx (getf form :note-font-size))
                      (rpx (getf form :repl-font-size))
                      (lpx (getf form :lisp-shell-font-size))
                      (tpx (or (getf form :terminal-font-size) (getf form :term-font-size)))
                      (last (getf form :last-mode)))
                  (when (member rm '(:full :slim :hidden))
                    (setf (rail-mode app) rm))
                  (when (member :drawer-open form)
                    (setf (drawer-open-p app) (not (null (getf form :drawer-open)))))
                  (when (member :notes-sidebar-open form)
                    (setf (notes-sidebar-open-p app) (not (null (getf form :notes-sidebar-open)))))
                  (when (integerp upx)
                    (setf (setting-value :ui-font-size :by :workbench) (max 9 (min 22 upx))))
                  (when (integerp cpx)
                    (ed:editor-set-font-size (workbench-code app) cpx)
                    (refresh-zoom-label (workbench-code app)))
                  (when (and (integerp npx) (widget app :note-view))
                    (ed:editor-set-font-size (widget app :note-view) npx)
                    (refresh-zoom-label (widget app :note-view)))
                  (when (integerp rpx)
                    (generix.shell:shell-set-font-size rpx))
                  (when (integerp lpx)
                    (set-terminal-host-font-size app :lisp-shell lpx))
                  (when (integerp tpx)
                    (set-terminal-host-font-size app :terminal tpx))
                  (when (member :notes-prose-max-width form)
                    (let ((pw (getf form :notes-prose-max-width)))
                      (when (or (null pw) (and (integerp pw) (<= 480 pw 1600)))
                        (setf *notes-prose-max-width* pw))))
                  (when (member :sparks-enabled form)
                    (setf *workbench-sparks-enabled-p* (not (null (getf form :sparks-enabled)))))
                  (let ((ims (getf form :notes-idle-sync-ms)))
                    (when (and (integerp ims) (<= 1000 ims 120000))
                      (setf *notes-idle-sync-ms* ims)))
                  (let ((mms (getf form :notes-max-sync-ms)))
                    (when (and (integerp mms) (<= 30000 mms 3600000))
                      (setf *notes-max-sync-ms* mms)))
                  (let ((tms (getf form :logs-tail-interval-ms)))
                    (when (and (integerp tms) (<= 200 tms 10000))
                      (setf *logs-tail-interval-ms* tms)))
                  (let ((lrows (getf form :logs-max-rows)))
                    (when (and (integerp lrows) (<= 50 lrows 5000))
                      (setf *logs-max-rows* lrows)))
                  (when (and (keywordp last) (find-workbench-mode last)
                             ;; Never auto-spawn PTY/network modes silently on restore unless requested.
                             (member last '(:code :docs :settings)))
                    (select-mode app last)))
                t)))
        (error () nil)))))
