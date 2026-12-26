(in-package #:generix.workbench)

;;; ---------------------------------------------------------------------------
;;; Super-Workbench Terminal & Lisp Shell (glish) Workspaces
;;;
;;; Both :lisp-shell (defaults to glish) and :terminal (defaults to $SHELL)
;;; share the same native VT100/xterm/Kitty-keyboard PTY widget with multi-tab
;;; management, font zoom, OSC 0/2/7/133 metadata, and 0 B idle polling.
;;;
;;; A tab whose shell is on another host (an interactive ssh, mosh or telnet in
;;; the foreground, or a non-local OSC 7 host) is marked in that host's accent
;;; color: a frame around the viewport, "@host" and a stripe on its tab button,
;;; and a REMOTE badge in the status bar.
;;; ---------------------------------------------------------------------------

(defstruct term-tab
  id
  index
  kind          ; :lisp-shell or :terminal
  label
  view          ; generix.terminal:ui-terminal-view
  argv
  cwd
  extra-env
  exited-p
  exit-code)

(defstruct term-host
  app
  kind          ; :lisp-shell or :terminal
  tabs          ; list of term-tab
  active-index  ; integer 0..n-1
  next-seq      ; monotonically increasing tab number
  tab-strip     ; ui-hstack
  deck          ; ui-deck
  zoom-btn      ; ui-button showing "13px"
  info-label    ; ui-label showing pid/cwd/grid
  remote-badge) ; ui-badge shown while the active tab's shell is on another host

(defvar *terminal-hosts* (make-hash-table :test #'eq :weakness :key)
  "Map WORKBENCH-APP -> alist of ((:lisp-shell . host) (:terminal . host)).")
(defvar *lisp-shell-default-font-size* 13
  "Default pixel font size for new Lisp Shell (glish) tabs (9..28 px).")
(defvar *terminal-default-font-size* 13
  "Default pixel font size for new Terminal ($SHELL) tabs (9..28 px).")

(defun %default-term-font-size (kind)
  (if (eq kind :lisp-shell) *lisp-shell-default-font-size* *terminal-default-font-size*))

(defun (setf %default-term-font-size) (px kind)
  (let ((clamped (max 9 (min 28 (round px)))))
    (if (eq kind :lisp-shell)
        (setf *lisp-shell-default-font-size* clamped)
        (setf *terminal-default-font-size* clamped))))

(defun %normalize-term-kind (kind)
  (if (eq kind :terminal) :lisp-shell kind))

(defun set-terminal-host-font-size (app kind px)
  "Set the font pixel size for KIND (:lisp-shell / glish; :terminal aliases to :lisp-shell)."
  (let* ((kind (%normalize-term-kind kind))
         (clamped (setf (%default-term-font-size kind) px))
         (host (%get-term-host app kind)))
    (when host
      (dolist (tab (term-host-tabs host))
        (term:terminal-set-font-size (term-tab-view tab) clamped))
      (%refresh-term-info host)
      (ui-invalidate (ui-app-root app) :layout t))
    clamped))

(defun %get-term-host (app kind)
  (cdr (assoc kind (gethash app *terminal-hosts*))))

(defun %set-term-host (app kind host)
  (let* ((alist (gethash app *terminal-hosts*))
         (cell (assoc kind alist)))
    (if cell
        (setf (cdr cell) host)
        (setf (gethash app *terminal-hosts*) (acons kind host alist)))
    host))

(defun %active-term-tab (host)
  (when (and host (term-host-tabs host))
    (nth (max 0 (min (1- (length (term-host-tabs host))) (term-host-active-index host)))
         (term-host-tabs host))))

(defun %short-cwd (path)
  (if (or (null path) (zerop (length path)))
      ""
      (let* ((home (or (sb-ext:posix-getenv "HOME") ""))
             (clean (if (and (plusp (length home))
                             (uiop:string-prefix-p home path))
                        (concatenate 'string "~" (subseq path (length home)))
                        path)))
        (if (> (length clean) 36)
            (concatenate 'string "..." (subseq clean (- (length clean) 33)))
            clean))))

(defun %clip-host (host limit)
  (if (> (length host) limit)
      (concatenate 'string (subseq host 0 (- limit 3)) "...")
      host))

(defun %tab-remote-host (tab)
  "Return the host TAB's shell is on when that is not this machine, else NIL."
  (and tab (term:terminal-remote-host (term-tab-view tab))))

(defclass term-tab-button (ui-button)
  ((tab :initarg :tab :reader term-tab-button-tab))
  (:documentation "Shell tab selector. While its tab's shell is on another host, the button
carries a stripe in that host's accent color beside the @host label."))

(defmethod ui-render :after ((n term-tab-button) c theme root)
  (let ((accent (term:terminal-remote-accent (term-tab-view (term-tab-button-tab n)) theme)))
    (when (and accent (> (ui-w n) 8) (> (ui-h n) 4))
      (let ((x (+ (ui-draw-x n root) 1))
            (y (+ (ui-draw-y n root) 1))
            (h (- (ui-h n) 2)))
        (canvas-fill-rect c x y 3 h accent)
        ;; The button under the stripe may be light or dark (latched, hovered), so a
        ;; one-pixel edge in the opposite tone keeps the stripe readable on both.
        (canvas-fill-rect c (+ x 3) y 1 h (auto-contrast-fg accent))))))

(defun %tab-display-title (tab)
  (let* ((view (term-tab-view tab))
         (osc-title (term:terminal-title view))
         (remote (%tab-remote-host tab))
         (base (cond (remote (concatenate 'string "@" (%clip-host remote 20)))
                     ((and osc-title (plusp (length osc-title)))
                      (if (> (length osc-title) 24)
                          (concatenate 'string (subseq osc-title 0 21) "...")
                          osc-title))
                     (t (term-tab-label tab)))))
    (if (term-tab-exited-p tab)
        (format nil "~A [exit ~D]" base (term-tab-exit-code tab))
        base)))

(defun %refresh-remote-badge (host tab)
  "Show HOST's REMOTE badge while TAB's shell is on another machine, and hide it otherwise."
  (let ((badge (term-host-remote-badge host)))
    (when badge
      (let ((remote (%tab-remote-host tab)))
        (cond
          (remote
           (let ((text (concatenate 'string "REMOTE " (%clip-host remote 28))))
             (unless (equal text (ui-label-text badge))
               (setf (ui-label-text badge) text
                     (ui-badge-hint badge)
                     (format nil "This tab's shell is on ~A, not this machine" remote))))
           (unless (ui-visible-p badge)
             (setf (ui-visible-p badge) t)))
          ((ui-visible-p badge)
           (setf (ui-visible-p badge) nil)))))))

(defun %refresh-term-info (host)
  (let* ((tab (%active-term-tab host))
         (lbl (term-host-info-label host))
         (zbtn (term-host-zoom-btn host)))
    (%refresh-remote-badge host tab)
    (when (and tab zbtn)
      (let ((ztxt (format nil "~Dpx" (term:terminal-font-size (term-tab-view tab)))))
        (unless (equal ztxt (ui-label-text zbtn))
          (setf (ui-label-text zbtn) ztxt))))
    (when lbl
      (let ((text
              (if tab
                  (let* ((view (term-tab-view tab))
                         (cwd (let ((c (term:terminal-cwd view)))
                                (if (plusp (length c)) c (or (term-tab-cwd tab) ""))))
                         (state (if (term-tab-exited-p tab)
                                    (format nil "exited (~D)" (term-tab-exit-code tab))
                                    (let ((pid (term:terminal-child-pid view)))
                                      (if (> pid 0) (format nil "pid ~D" pid) "ready")))))
                    (format nil "~A · ~A · ~Dx~D~@[ · ~A~]~A"
                            (term-tab-label tab)
                            state
                            (term:terminal-cols view)
                            (term:terminal-rows view)
                            (let ((sc (%short-cwd cwd))) (when (plusp (length sc)) sc))
                            (if (eq (term-host-kind host) :lisp-shell)
                                "   |   Alt+L λ( · Alt+M λ> · Ctrl+=/-/0 Zoom"
                                "   |   Ctrl+=/-/0 Zoom · Ctrl+Shift+C/V Copy/Paste")))
                  "No active shell tab. Click + to open one.")))
        (unless (equal text (ui-label-text lbl))
          (setf (ui-label-text lbl) text))))))

(defun %rebuild-term-strip (host)
  (let ((strip (term-host-tab-strip host))
        (deck (term-host-deck host))
        (tabs (term-host-tabs host)))
    (when (and strip deck)
      (let ((buttons
              (loop for tab in tabs for idx from 0
                    collect (let ((i idx) (this-tab tab))
                              (make-instance 'term-tab-button
                                :tab this-tab
                                :id (list :term-tab (term-host-kind host) (term-tab-id this-tab))
                                :label (%tab-display-title this-tab)
                                :hint (let ((remote (%tab-remote-host this-tab)))
                                        (if remote
                                            (format nil "Switch to this shell tab (on ~A)" remote)
                                            "Switch to this shell tab"))
                                :active-fn (lambda () (= i (term-host-active-index host)))
                                :on-click (lambda () (select-terminal-tab host i)))))))
        (ui-rebuild-children
         strip
         (append buttons
                 (list (button "+" (lambda () (add-terminal-tab host))
                               :id (list :term-add (term-host-kind host))
                               :hint "Open a new tab")
                       (button "×" (lambda () (close-active-terminal-tab host))
                               :id (list :term-close (term-host-kind host))
                               :hint "Close the active tab"))))
        (dolist (tab tabs)
          (let ((v (term-tab-view tab)))
            (when (and (ui-parent v) (not (eq (ui-parent v) deck)))
              (ui-detach v))))
        (ui-rebuild-children deck (mapcar #'term-tab-view tabs))
        (when tabs
          (let ((clamped (max 0 (min (1- (length tabs)) (term-host-active-index host)))))
            (setf (term-host-active-index host) clamped
                  (ui-selected-index deck) clamped)))
        (%refresh-term-info host)
        (ui-invalidate (ui-app-root (term-host-app host)) :layout t)))))

(defun select-terminal-tab (host index)
  (let ((tabs (term-host-tabs host)))
    (when (and tabs (<= 0 index (1- (length tabs))))
      (setf (term-host-active-index host) index
            (ui-selected-index (term-host-deck host)) index)
      (%refresh-term-info host)
      (ui-focus (ui-app-root (term-host-app host))
                (term-tab-view (nth index tabs)))
      (ui-invalidate (ui-app-root (term-host-app host)) :layout t))))

(defun %default-argv-for-kind (kind)
  (ecase kind
    (:lisp-shell
     (let ((glish (term:find-glish-executable)))
       (if glish
           (values (list glish) "glish" t)
           (values (list (term:default-system-shell)) "sh (no glish)" nil))))
    (:terminal
     (let* ((sh (term:default-system-shell))
            (base (or (file-namestring (pathname sh)) "sh")))
       (values (list sh) base t)))))

(defun %spawn-tab-process (host tab)
  (let* ((view (term-tab-view tab))
         (argv (term-tab-argv tab))
         (cwd (or (term-tab-cwd tab) (namestring (uiop:getcwd))))
         (extra-env (term-tab-extra-env tab)))
    (setf (term-tab-exited-p tab) nil
          (term-tab-exit-code tab) 0)
    (cond
      ((not (term:terminal-handle view))
       (setf (term-tab-exited-p tab) t (term-tab-exit-code tab) -1))
      (t
       (unless (term:terminal-spawn view argv :cwd cwd :extra-env extra-env)
         (term:terminal-feed view (format nil "Failed to spawn ~A~C~%" (first argv) #\Return))
         (setf (term-tab-exited-p tab) t (term-tab-exit-code tab) 127))))
    (%refresh-term-info host)))

(defun %live-session-display-env ()
  "Return live WAYLAND_DISPLAY / DISPLAY env assignments from *active-session* when available."
  (let* ((sess (and (boundp 'generix.session:*active-session*)
                    generix.session:*active-session*))
         (be (and sess (generix.session:session-backend sess)))
         (disp (and be (ignore-errors (generix.hal:backend-display-name be))))
         (xdisp (and be (ignore-errors (generix.hal:backend-xwayland-display be))))
         (real-wl-p (and (stringp disp) (plusp (length disp))
                         (not (and (>= (length disp) 4)
                                   (string= "kms-" disp :end2 4)))
                         (not (member disp '("mock" "framebuffer") :test #'string=)))))
    (append (when real-wl-p
              (list (format nil "WAYLAND_DISPLAY=~A" disp)
                    "XDG_SESSION_TYPE=wayland"
                    "MOZ_ENABLE_WAYLAND=1"
                    "QT_QPA_PLATFORM=wayland"
                    "WINIT_UNIX_BACKEND=wayland"))
            (when (and real-wl-p (stringp xdisp) (plusp (length xdisp)))
              (list (format nil "DISPLAY=~A" xdisp))))))

(defun add-terminal-tab (host &key argv label cwd extra-env (spawn-p t))
  "Create and activate a new tab in HOST."
  (let* ((kind (term-host-kind host))
         (seq (incf (term-host-next-seq host)))
         (cur-tab (%active-term-tab host))
         (inherit-cwd (or cwd
                          (and cur-tab
                               (let ((c (term:terminal-cwd (term-tab-view cur-tab))))
                                 (when (plusp (length c)) c)))
                          (namestring (uiop:getcwd))))
         (env (append (%live-session-display-env)
                      (or extra-env
                          (when (eq kind :lisp-shell)
                            '("GLISH_WORKBENCH=1"))))))
    (multiple-value-bind (def-argv def-base found-preferred-p) (%default-argv-for-kind kind)
      (let* ((use-argv (or argv def-argv))
             (use-label (or label (format nil "~A ~D" def-base seq)))
             (font-px (if cur-tab
                          (term:terminal-font-size (term-tab-view cur-tab))
                          (%default-term-font-size kind)))
             (view (make-instance 'term:ui-terminal-view
                     :id (list :term-view kind seq)
                     :font-size font-px
                     :label-prefix use-label))
             (tab (make-term-tab :id seq :index (length (term-host-tabs host))
                                 :kind kind :label use-label :view view
                                 :argv use-argv :cwd inherit-cwd :extra-env env)))
        (setf (term:terminal-on-meta view)
              (lambda (v)
                (declare (ignore v))
                (%rebuild-term-strip host))
              (term:terminal-on-exit view)
              (lambda (v code)
                (declare (ignore v))
                (setf (term-tab-exited-p tab) t
                      (term-tab-exit-code tab) code)
                (term:terminal-feed view (format nil "~C~%[process exited with status ~D]~C~%"
                                                 #\Return code #\Return))
                (%rebuild-term-strip host))
              (term:terminal-on-zoom view)
              (lambda (v px)
                (declare (ignore v))
                (setf (%default-term-font-size kind) px)
                (%refresh-term-info host)
                (status (term-host-app host) (format nil "~A zoom ~Dpx" use-label px)))
              (term:terminal-on-open-path view)
              (lambda (v path line)
                (declare (ignore v))
                (open-file-at-line (term-host-app host) path line))
              (term::%term-on-resize view)
              (lambda (v cols rows)
                (declare (ignore v cols rows))
                (%refresh-term-info host)))
        (when (and (eq kind :lisp-shell) (not found-preferred-p) (null argv))
          (term:terminal-feed
           view
           (format nil ";;; glish not found on PATH or ~~/Repos/lilac/glish/build/glish; falling back to ~A~C~%"
                   (first use-argv) #\Return)))
        (setf (term-host-tabs host) (append (term-host-tabs host) (list tab))
              (term-host-active-index host) (1- (length (term-host-tabs host))))
        ;; Attach and lay out the view before spawning so the PTY starts at the
        ;; real viewport geometry rather than default 80x24.
        (%rebuild-term-strip host)
        (let* ((app (term-host-app host))
               (root (ui-app-root app))
               (deck (term-host-deck host)))
          (cond
            ((and deck (> (ui-w deck) 16) (> (ui-h deck) 16))
             (ui-layout view (ui-x deck) (ui-y deck) (ui-w deck) (ui-h deck)))
            ((and root (plusp (ui-w root)) (plusp (ui-h root)))
             (generix.ui::ensure-layout root (ui-w root) (ui-h root)))))
        (when spawn-p
          (%spawn-tab-process host tab))
        (%refresh-term-info host)
        (ui-focus (ui-app-root (term-host-app host)) view)
        tab))))

(defun close-active-terminal-tab (host)
  (let* ((tabs (term-host-tabs host))
         (tab (%active-term-tab host)))
    (when tab
      (term:terminal-destroy (term-tab-view tab))
      (setf (term-host-tabs host) (remove tab tabs :test #'eq)
            (term-host-active-index host)
            (max 0 (min (1- (length (term-host-tabs host))) (term-host-active-index host))))
      (%rebuild-term-strip host)
      (let ((next (%active-term-tab host)))
        (when next
          (ui-focus (ui-app-root (term-host-app host)) (term-tab-view next)))))))

(defun restart-active-terminal-tab (host)
  (let ((tab (%active-term-tab host)))
    (if tab
        (progn
          (term:terminal-clear (term-tab-view tab) :scrollback nil)
          (%spawn-tab-process host tab)
          (%rebuild-term-strip host)
          (ui-focus (ui-app-root (term-host-app host)) (term-tab-view tab)))
        (add-terminal-tab host))))

(defun clear-active-terminal-tab (host)
  (let ((tab (%active-term-tab host)))
    (when tab
      (term:terminal-clear (term-tab-view tab) :scrollback t)
      (ui-focus (ui-app-root (term-host-app host)) (term-tab-view tab)))))

(defun zoom-active-terminal-tab (host action)
  (let ((tab (%active-term-tab host)))
    (when tab
      (ecase action
        (:in    (term:terminal-zoom-in (term-tab-view tab)))
        (:out   (term:terminal-zoom-out (term-tab-view tab)))
        (:reset (term:terminal-zoom-reset (term-tab-view tab))))
      (%refresh-term-info host)
      (ui-focus (ui-app-root (term-host-app host)) (term-tab-view tab)))))

(defun build-terminal-body (app kind)
  (let* ((strip (make-instance 'ui-hstack :padding 2 :gap 4))
         (deck (make-instance 'ui-deck :weight 1))
         (info (make-instance 'ui-label :text "" :font :mono-small :color-role :muted))
         (host (or (%get-term-host app kind)
                   (%set-term-host app kind
                                   (make-term-host :app app :kind kind :active-index 0 :next-seq 0))))
         ;; The tint follows the active tab and the live theme at paint time.
         (badge (make-instance 'ui-badge
                  :id (list :term-remote kind) :text "REMOTE" :surface :pill
                  :color-role :warn :visible-p nil
                  :tint (lambda (theme)
                          (let ((tab (%active-term-tab host)))
                            (and tab (term:terminal-remote-accent (term-tab-view tab) theme)))))))
    (setf (term-host-tab-strip host) strip
          (term-host-deck host) deck
          (term-host-info-label host) info
          (term-host-remote-badge host) badge)
    (%rebuild-term-strip host)
    (make-instance 'ui-vstack :padding 0 :gap 2 :weight 1
                   :children (list strip deck (ui-status-bar badge info)))))

(defun build-terminal-header (app kind)
  (let* ((host (or (%get-term-host app kind)
                   (%set-term-host app kind
                                   (make-term-host :app app :kind kind :active-index 0 :next-seq 0))))
         (add-lbl (if (eq kind :lisp-shell) "+ GLISH" "+ TAB"))
         (add-hint (if (eq kind :lisp-shell)
                       "Open a new glish Lisp Shell tab"
                       "Open a new system shell terminal tab"))
         (zbtn (make-instance 'ui-button
                 :id (list :term-zoom-reset kind)
                 :label "13px"
                 :hint "Ctrl+0 · reset terminal font size"
                 :on-click (lambda () (zoom-active-terminal-tab host :reset)))))
    (setf (term-host-zoom-btn host) zbtn)
    (make-instance 'ui-hstack :padding 0 :gap 4 :children
      (list (button add-lbl (lambda () (add-terminal-tab host))
                    :id (list :term-new kind) :primary t :hint add-hint)
            (button "CLEAR" (lambda () (clear-active-terminal-tab host))
                    :id (list :term-clear kind) :hint "Clear terminal screen and scrollback")
            (button "RESTART" (lambda () (restart-active-terminal-tab host))
                    :id (list :term-restart kind) :hint "Restart the shell process in this tab")
            (button "-" (lambda () (zoom-active-terminal-tab host :out))
                    :id (list :term-zoom-out kind) :hint "Ctrl+- · decrease terminal font size")
            zbtn
            (button "+" (lambda () (zoom-active-terminal-tab host :in))
                    :id (list :term-zoom-in kind) :hint "Ctrl+= · increase terminal font size")))))

(defun enter-terminal-mode (app kind)
  (let ((host (%get-term-host app kind)))
    (when host
      (unless (term-host-tabs host)
        (add-terminal-tab host))
      (let ((tab (%active-term-tab host)))
        (when tab
          (ui-focus (ui-app-root app) (term-tab-view tab)))))))

(defmethod poll-terminal-host ((app workbench-app) kind)
  "Poll all live tabs in KIND host. Allocates 0 B on idle frames."
  (let ((host (%get-term-host app kind)))
    (when host
      (let ((changed nil))
        (dolist (tab (term-host-tabs host))
          (when (term:terminal-poll (term-tab-view tab))
            (setf changed t)))
        (when (and changed (not (eq (workbench-mode app) kind)))
          (set-mode-led app kind #x52D17AFF))))))

(defmethod close-all-terminals ((app workbench-app))
  "Terminate and free every terminal tab owned by APP."
  (let ((alist (gethash app *terminal-hosts*)))
    (dolist (pair alist)
      (let ((host (cdr pair)))
        (dolist (tab (term-host-tabs host))
          (term:terminal-destroy (term-tab-view tab)))
        (setf (term-host-tabs host) nil)))
    (remhash app *terminal-hosts*)))

(defun focus-terminal-workspace (app kind)
  (let* ((host (%get-term-host app kind))
         (tab (%active-term-tab host)))
    (when tab
      (ui-focus (ui-app-root app) (term-tab-view tab)))))

(defmethod active-terminal-view ((app workbench-app) &optional (kind (workbench-mode app)))
  "Return the active UI-TERMINAL-VIEW for KIND (:LISP-SHELL / glish; :TERMINAL aliases) in APP, or NIL."
  (let* ((host (%get-term-host app (%normalize-term-kind kind)))
         (tab (%active-term-tab host)))
    (and tab (term-tab-view tab))))

(defmethod send-to-lisp-shell ((app workbench-app) &optional text)
  "Send TEXT (or Editor selection / form at point / current line) to the active glish tab."
  (let* ((view (workbench-code app))
         (buf (and (slot-boundp view 'buffer) (code-buffer view)))
         (raw (or text
                  (and buf
                       (or (ed:buffer-selection-text buf)
                           (ed:buffer-form-at-point buf)
                           (aref (ed:buffer-lines buf) (ed:buffer-cursor-line buf))))))
         (trimmed (and raw (string-trim '(#\Space #\Tab #\Newline #\Return) raw))))
    (unless (and trimmed (plusp (length trimmed)))
      (status app "Nothing to send to Lisp Shell")
      (return-from send-to-lisp-shell nil))
    ;; Wrap bare S-expressions with glish's quasiquote prefix ',' unless already prefixed.
    (let* ((payload (if (and (char= (char trimmed 0) #\()
                             (not (uiop:string-prefix-p ",(" trimmed)))
                        (concatenate 'string "," trimmed)
                        trimmed)))
      (select-mode app :lisp-shell)
      ;; The glish workspace also hosts pinned programs and a fallback shell.
      ;; Neither the workspace name nor a mutable terminal title is a recipient.
      (let* ((host (%get-term-host app :lisp-shell))
             (tab (%active-term-tab host))
             (tview (and tab (term-tab-view tab)))
             (glish (term:find-glish-executable)))
        (unless (and glish tview (equal (term-tab-argv tab) (list glish))
                     (not (term-tab-exited-p tab)) (term:terminal-alive-p tview))
          (status app "Nothing sent. Select a running glish tab or open + GLISH.")
          (return-from send-to-lisp-shell nil))
        (let* ((line (format nil "~A~C" payload #\Return))
               (written (term:terminal-write-string tview line)))
          (unless (and written (= written (length (sb-ext:string-to-octets line :external-format :utf-8))))
            (status app "Incomplete write. Inspect the glish prompt before retrying.")
            (return-from send-to-lisp-shell nil)))
        (generix.jewel:jewel-pulse-lambda :eval)
        (generix.jewel:jewel-sound :eval)
        ;; Say so when the keystrokes went to a session on another host.
        (let ((remote (%tab-remote-host tab)))
          (status app (if remote
                          (format nil "Sent to the remote shell on ~A" remote)
                          "Sent to the glish terminal")))
        payload))))

(define-command open-workbench-lisp-shell ((target presentation-object)) ()
  "Open the Workbench glish shell."
  (open-mode target :lisp-shell))

(define-command open-workbench-terminal ((target presentation-object)) ()
  "Alias for OPEN-WORKBENCH-LISP-SHELL (glish)."
  (open-mode target :lisp-shell))

(let ((*registering-builtins* t))
  (define-workbench-mode :lisp-shell :label "glish" :order 25 :key-chord "Ctrl+5" :icon :lisp-shell
    :description "Ctrl+5 · Interactive glish Lisp Shell"
    :header-builder (lambda (app) (build-terminal-header app :lisp-shell))
    :body-builder   (lambda (app) (build-terminal-body app :lisp-shell))
    :on-enter       (lambda (app) (enter-terminal-mode app :lisp-shell))
    :poll-fn        (lambda (app) (poll-terminal-host app :lisp-shell))))
