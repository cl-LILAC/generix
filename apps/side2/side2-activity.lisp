;;;; apps/side2/side2-activity.lisp — In-View Floating Agent Activity / Thinking Overlay
;;;;
;;;; Press Ctrl+Shift+A inside Side2 (Super-Workbench :SIDE2 mode, standalone, or
;;;; detached windows) to toggle a compact, right-anchored floating overlay showing
;;;; only the active agent's thinking blocks and tool actions without resizing the
;;;; underlying PTY or cluttering the main view.
;;;;
;;;; Key properties:
;;;;   - Zero PTY resize / SIGWINCH: anchored inside SIDE2-OVERLAY-STAGE over :MAIN-COL.
;;;;   - Default scope :TURN (current turn after last :USER message), with a 1-click
;;;;     or 'a'-key toggle to :ALL turns; latest :THINKING block auto-expands once.
;;;;   - Reuses CHAT-THINKING-CARD / CHAT-TOOL-CARD with an independent per-message
;;;;     cache so Chat mode and the overlay never fight over widget parents.
;;;;   - Strictly 0 B steady-state idle allocation (cached strings, no per-frame format).
;;;;   - Surface-aware Generix theme tokens across all 8 themes (dark & light wells).

(in-package #:generix.side2-ui)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(side2-overlay-stage
            side2-activity-overlay
            side2-activity-overlay-open-p
            open-side2-activity-overlay
            close-side2-activity-overlay
            toggle-side2-activity-overlay
            side2-activity-overlay-scope
            set-side2-activity-overlay-scope
            toggle-side2-activity-overlay-scope
            side2-activity-overlay-messages
            refresh-side2-activity-overlay)))

;;; ---------------------------------------------------------------------------
;;; 1. Zero-PTY-Resize Overlay Stage Container (0 B steady-state)
;;; ---------------------------------------------------------------------------

(defclass side2-overlay-stage (ui-container)
  ()
  (:default-initargs :weight 1)
  (:documentation "Overlay stage holding the primary :MAIN-COL child at full bounds and an optional
floating SIDE2-ACTIVITY-OVERLAY anchored on the right edge without resizing the PTY underneath."))

(defmethod ui-measure ((stage side2-overlay-stage) w h)
  (let ((base (first (ui-children stage))))
    (if base
        (ui-measure base w h)
        (values (max 0 w) (max 0 h)))))

(defun %activity-overlay-bounds (stage-x stage-y stage-w stage-h)
  "Compute anchored floating bounds (X Y W H) for the right-edge activity overlay."
  (let* ((pad-x (if (>= stage-w 560) 12 6))
         (pad-top (if (>= stage-h 320) 38 8))
         (pad-bot (if (>= stage-h 240) 12 6))
         (max-w (max 200 (- stage-w (* 2 pad-x))))
         (pref-w (max 340 (min 480 (round (* stage-w 52) 100))))
         (ow (min max-w pref-w))
         (oh (max 140 (- stage-h pad-top pad-bot)))
         (ox (+ stage-x (max pad-x (- stage-w ow pad-x))))
         (oy (+ stage-y pad-top)))
    (values ox oy ow oh)))

(defmethod ui-layout ((stage side2-overlay-stage) x y w h)
  (let* ((kids (ui-children stage))
         (base (first kids))
         (overlay (second kids)))
    (when base
      (ui-layout base x y w h))
    (when (and overlay (ui-visible-p overlay))
      (multiple-value-bind (ox oy ow oh) (%activity-overlay-bounds x y w h)
        (ui-measure overlay ow oh)
        (ui-layout overlay ox oy ow oh)))))

;;; ---------------------------------------------------------------------------
;;; 2. Floating Activity Overlay Panel Widget (0 B render, theme-aware)
;;; ---------------------------------------------------------------------------

(defclass side2-activity-overlay (ui-vstack)
  ((owner-app :initarg :owner-app :initform nil :accessor activity-overlay-owner))
  (:default-initargs :padding 0 :gap 0 :visible-p nil :min-w 200 :min-h 140)
  (:documentation "In-view floating Side2 overlay displaying only the active agent's thinking
and tool actions with Esc/Ctrl+Shift+A dismiss, j/k scrolling, and a Turn/All toggle."))

(defmethod ui-focusable-p ((n side2-activity-overlay))
  (and (ui-visible-p n) (ui-enabled-p n)))

(defmethod ui-render :around ((n side2-activity-overlay) canvas theme root)
  (when (ui-visible-p n)
    (let ((*ui-well-context-p* t))
      (call-next-method))))

(defmethod ui-render :before ((n side2-activity-overlay) canvas theme root)
  (let* ((x (ui-draw-x n root))
         (y (ui-draw-y n root))
         (w (ui-w n))
         (h (ui-h n))
         (r (theme-chrome-ramp theme))
         (light-p (theme-well-light-p theme))
         (bg (theme-well-base theme))
         (border (if (litho-theme-p theme)
                     (theme-hairline theme)
                     (bevel-ramp-lo r)))
         (accent (theme-signal-accent theme)))
    ;; Elevated floating card surface (0 B allocation, surface-aware across all 8 themes).
    (if (litho-theme-p theme)
        (progn
          (canvas-fill-rect canvas x y w h bg)
          (canvas-stroke-rect canvas x y w h 1 border)
          (when (> h 3)
            (canvas-fill-rect canvas (+ x 1) (+ y 1) (max 0 (- w 2)) 2 accent)))
        (paint-bevel canvas x y w h bg (bevel-ramp-hi r) (bevel-ramp-lo r)
                     :bevel 1 :sheen-p nil :accent-top-rgba accent))
    ;; Crisp subtle inner side-rim so the overlay separates cleanly from an identical well underneath.
    (let ((rim (if light-p (mix-rgba border bg 0.35) (mix-rgba (bevel-ramp-hi r) bg 0.30))))
      (when (> w 4)
        (canvas-fill-rect canvas (+ x 1) (+ y 3) 1 (max 0 (- h 4)) rim)))))

(defun %activity-overlay-scroll-by (app delta)
  "Scroll the activity overlay body by DELTA logical pixels."
  (let ((scroll (and app (widget app :activity-overlay-scroll))))
    (when scroll
      (when (ui-scroll-to scroll :y (+ (ui-scroll-y scroll) delta))
        (ui-invalidate scroll)))))

(defun %activity-overlay-scroll-to-tail (app)
  "Scroll the activity overlay body to the latest entry."
  (let ((scroll (and app (widget app :activity-overlay-scroll))))
    (when scroll
      (let* ((content (first (ui-children scroll)))
             (content-h (if content (ui-h content) 0))
             (target (max 0 (max content-h (ui-h scroll)))))
        (when (ui-scroll-to scroll :y target)
          (ui-invalidate scroll))))))

(defun %activity-overlay-following-p (app)
  "True when the activity overlay scroll viewport is at or near the live tail."
  (let ((scroll (and app (widget app :activity-overlay-scroll))))
    (if (null scroll)
        t
        (let* ((content (first (ui-children scroll)))
               (content-h (if content (ui-h content) 0))
               (max-y (max 0 (- content-h (ui-h scroll)))))
          (or (zerop max-y) (>= (ui-scroll-y scroll) (max 0 (- max-y 36))))))))

(defmethod ui-handle-key ((node side2-activity-overlay) kc ks mods state)
  (declare (ignore kc))
  (when (= state 1)
    (let ((app (activity-overlay-owner node))
          (clean (logand mods #x4d)))
      (cond
        ;; Ctrl+Shift+A or Escape -> close overlay and restore prior focus.
        ((or (and (= clean 5) (member ks '(#x41 #x61)))
             (and (zerop clean) (= ks #xff1b)))
         (when app (close-side2-activity-overlay app :focus t))
         t)
        ;; 'a' / 'A' (unmodified / shift) -> toggle TURN / ALL scope.
        ((and (zerop (logand clean #x4c)) (member ks '(#x61 #x41)))
         (when app (toggle-side2-activity-overlay-scope app))
         t)
        ;; j / Down -> scroll down.
        ((and (zerop clean) (member ks '(#x6a #xff54)))
         (%activity-overlay-scroll-by app 48)
         t)
        ;; k / Up -> scroll up.
        ((and (zerop clean) (member ks '(#x6b #xff52)))
         (%activity-overlay-scroll-by app -48)
         t)
        ;; PageDown / Space -> page down.
        ((and (zerop clean) (member ks '(#xff56 #x20)))
         (%activity-overlay-scroll-by app 220)
         t)
        ;; PageUp -> page up.
        ((and (zerop clean) (= ks #xff55))
         (%activity-overlay-scroll-by app -220)
         t)
        ;; G / End -> jump to live tail.
        ((or (and (= clean 1) (= ks #x47))
             (and (zerop clean) (= ks #xff57)))
         (%activity-overlay-scroll-to-tail app)
         t)
        ;; g / Home -> jump to top.
        ((and (zerop clean) (member ks '(#x67 #xff50)))
         (%activity-overlay-scroll-by app -1000000)
         t)
        (t nil)))))

;;; ---------------------------------------------------------------------------
;;; 3. Activity Filtering & Dedicated Card Cache
;;; ---------------------------------------------------------------------------

(defun %activity-entry-p (msg)
  "True when CHAT-MESSAGE MSG represents agent thinking, a tool action, or a compaction divider."
  (let ((role (chat-message-role msg)))
    (or (eq role :thinking)
        (eq role :tool)
        (and (eq role :system) (%checkpoint-text-p (or (chat-message-text msg) ""))))))

(defun side2-activity-overlay-messages (target &optional (scope :auto))
  "Return two values for TARGET's active transcript: the filtered list of activity
CHAT-MESSAGEs (:THINKING, :TOOL, and compaction checkpoints) for SCOPE (:TURN, :ALL,
or :AUTO to use TARGET's current overlay scope), and the total count across all turns."
  (let* ((app (%resolve-mc-app target))
         (all-msgs (and app (chat-messages-data app)))
         (eff-scope (if (eq scope :auto)
                        (if app (activity-overlay-scope app) :turn)
                        scope))
         (all-activity (loop for m in all-msgs when (%activity-entry-p m) collect m))
         (total (length all-activity)))
    (if (eq eff-scope :all)
        (values all-activity total)
        ;; :TURN scope — take activity entries strictly after the last :USER message.
        (let ((tail all-msgs))
          (loop for cell on all-msgs
                when (eq (chat-message-role (car cell)) :user)
                  do (setf tail (cdr cell)))
          (values (loop for m in tail when (%activity-entry-p m) collect m)
                  total)))))

(defun %activity-state-label-and-role (terminal)
  "Return (VALUES LABEL COLOR-ROLE) summarizing TERMINAL's live agent state."
  (let* ((agent (and terminal (side2-terminal-agent terminal)))
         (st (and agent (side2-session-display-state agent))))
    (cond
      ((null terminal) (values "NO SHELL" :muted))
      ((nanocoder-terminal-p terminal) (values "PTY ONLY" :muted))
      ((eq st :blocked) (values "BLOCKED" :err))
      ((eq st :working) (values "WORKING" :warn))
      ((eq st :done-unread) (values "DONE" :ok))
      ((eq st :exited) (values "EXITED" :muted))
      ((eq st :idle) (values "IDLE" :ok))
      (t (values "SHELL" :muted)))))

(defun %build-activity-card (msg expand-p)
  "Build a dedicated overlay card for activity CHAT-MESSAGE MSG."
  (cond
    ((eq (chat-message-role msg) :thinking)
     (let ((*chat-thinking-default-expanded-p* expand-p))
       (%build-chat-thinking-card msg)))
    ((eq (chat-message-role msg) :tool)
     (%build-chat-tool-card msg))
    (t
     (make-instance 'chat-checkpoint-divider
                    :caption (or (chat-message-text msg) "Context compacted")))))

(defun %activity-update-tool-card (card msg)
  "Refresh an existing overlay CHAT-TOOL-CARD in place when live output/status arrives."
  (let* ((err-p (not (null (chat-message-tool-error-p msg))))
         (has-res (or (and (stringp (chat-message-tool-output msg))
                           (plusp (length (chat-message-tool-output msg))))
                      (not (null (chat-message-tool-diff msg)))
                      (not (null (chat-message-images msg)))))
         (hdr (tool-card-header card))
         (drawer (tool-card-drawer card)))
    (setf (tool-card-error-p card) err-p)
    (when hdr
      (setf (tool-header-status-kind hdr)
            (cond (err-p :error) (has-res :ok) (t :neutral))))
    (when drawer
      (ui-rebuild-children drawer (%build-tool-drawer-children msg)))
    (ui-invalidate card :layout t)))

(defun %activity-overlay-signature (terminal scope items total-count state-label status-text)
  "Build a structural comparison key so unchanged refreshes do zero widget rebuilds."
  (list terminal
        scope
        state-label
        status-text
        total-count
        (length items)
        (loop for m in items
              collect (list m
                            (chat-message-rev m)
                            (chat-message-status m)
                            (length (or (chat-message-text m) ""))
                            (length (or (chat-message-tool-output m) ""))
                            (not (null (chat-message-tool-error-p m)))))))

;;; ---------------------------------------------------------------------------
;;; 4. Overlay Construction & Live Refresh
;;; ---------------------------------------------------------------------------

(defun build-side2-activity-overlay (app)
  "Construct (once) the floating SIDE2-ACTIVITY-OVERLAY widget tree for APP."
  (let* ((title (control app 'ui-label :activity-overlay-title
                         :text "ACTIVITY" :font :ui-bold :color-role :accent))
         (spacer (make-instance 'ui-label :text "" :weight 1))
         (state-lbl (control app 'ui-badge :activity-overlay-state
                             :text "IDLE" :surface :pill :color-role :muted))
         (scope-btn (control app 'ui-button :activity-overlay-scope-btn
                             :label "TURN"
                             :tooltip "Switch between current turn and all turns (a)"
                             :action (lambda (node)
                                       (declare (ignore node))
                                       (toggle-side2-activity-overlay-scope app))))
         (tail-btn (control app 'ui-button :activity-overlay-tail-btn
                            :label "↓"
                            :min-w 24
                            :tooltip "Jump to latest activity (G)"
                            :action (lambda (node)
                                      (declare (ignore node))
                                      (%activity-overlay-scroll-to-tail app))))
         (close-btn (control app 'ui-button :activity-overlay-close-btn
                             :label "×"
                             :min-w 24
                             :tooltip "Close Activity Overlay (Esc / Ctrl+Shift+A)"
                             :action (lambda (node)
                                       (declare (ignore node))
                                       (close-side2-activity-overlay app :focus t))))
         (header (control app 'side2-chrome-bar :activity-overlay-header
                          :rule-role :muted :gap 4 :padding 5 :align :center
                          :children (list title state-lbl spacer scope-btn tail-btn close-btn)))
         (session (control app 'ui-label :activity-overlay-session
                           :text "" :font :ui-small :color-role :muted :weight 1))
         (subbar (control app 'side2-chrome-bar :activity-overlay-subbar
                          :rule-role :hairline :gap 4 :padding 4 :align :center
                          :children (list session)))
         (items-box (control app 'ui-vstack :activity-overlay-items
                             :padding 6 :gap 5))
         (scroll (control app 'flex-scroll-view :activity-overlay-scroll
                          :weight 1 :well-p t :auto-hide-p t
                          :children (list items-box)))
         (footer (control app 'ui-label :activity-overlay-footer
                          :text "Ctrl+Shift+A / Esc close · a turn/all · j/k scroll"
                          :font :ui-small :color-role :muted))
         (footer-bar (control app 'side2-chrome-bar :activity-overlay-footer-bar
                              :rule-role :muted :gap 4 :padding 4
                              :children (list footer))))
    (control app 'side2-activity-overlay :activity-overlay
             :owner-app app
             :visible-p nil
             :children (list header subbar scroll footer-bar))))

(defun ensure-side2-activity-overlay (app)
  "Ensure APP has a SIDE2-OVERLAY-STAGE around :MAIN-COL with its floating overlay attached."
  (when app
    (let ((overlay (widget app :activity-overlay))
          (stage (widget app :main-stage)))
      (when (and stage (null overlay))
        (setf overlay (build-side2-activity-overlay app))
        (ui-attach stage overlay))
      overlay)))

(defun refresh-side2-activity-overlay (target &key force scroll-to-end)
  "Synchronize TARGET's floating Activity/Thinking overlay with the active terminal's
live transcript stream. Allocates nothing when the overlay is closed."
  (let ((app (%resolve-mc-app target)))
    (when (and app (activity-overlay-open-p app))
      (let ((overlay (ensure-side2-activity-overlay app)))
        (when overlay
          (let* ((tv (widget app :terminal-view))
                 (terminal (or (and tv (term-terminal tv)) (term-choice app)))
                 (scope (activity-overlay-scope app))
                 (nano-p (and terminal (nanocoder-terminal-p terminal)))
                 (status-text (or (chat-status-text app) "")))
            (multiple-value-bind (items total-count)
                (if nano-p (values nil 0) (side2-activity-overlay-messages app scope))
              (multiple-value-bind (state-label state-role)
                  (%activity-state-label-and-role terminal)
                (let ((sig (%activity-overlay-signature terminal scope items total-count
                                                        state-label status-text)))
                  (when (or force (not (equal sig (activity-overlay-signature app))))
                    (let* ((follow (or scroll-to-end (%activity-overlay-following-p app)))
                           (cache (activity-overlay-widgets app))
                           (items-box (widget app :activity-overlay-items))
                           (latest-thinking (loop with found = nil
                                                  for m in items
                                                  when (eq (chat-message-role m) :thinking)
                                                    do (setf found m)
                                                  finally (return found))))
                      ;; Reset widget cache on terminal switch so stale cards never linger.
                      (unless (eq terminal (activity-overlay-terminal app))
                        (clrhash cache)
                        (setf (activity-overlay-terminal app) terminal
                              (activity-overlay-auto-expanded app) nil))
                      ;; Update header controls.
                      (set-text (widget app :activity-overlay-session)
                                (if terminal
                                    (display-text (terminal-name terminal) 40)
                                    "No shell"))
                      (let ((badge (widget app :activity-overlay-state)))
                        (when badge
                          (setf (ui-badge-color-role badge) state-role)
                          (set-text badge state-label)))
                      (set-text (widget app :activity-overlay-scope-btn)
                                (if (eq scope :turn)
                                    (format nil "TURN (~D)" (length items))
                                    (format nil "ALL (~D)" total-count)))
                      ;; Rebuild/update item cards using an isolated per-message cache.
                      (multiple-value-bind (*chat-source-daemon* *chat-base-dir*)
                          (%chat-app-context app)
                        (let ((children nil))
                          (cond
                            ((null terminal)
                             (push (make-instance 'ui-label
                                                  :text "Select a terminal or agent shell to inspect activity."
                                                  :font :ui-small :color-role :muted)
                                   children))
                            (nano-p
                             (push (make-instance 'ui-label
                                                  :text "No live transcript stream for Nanocoder (PTY-only live view)."
                                                  :font :ui-small :color-role :muted)
                                   children))
                            ((null items)
                             (let ((msg (cond
                                          ((and (plusp (length status-text))
                                                (not (string-equal status-text "Transcript"))
                                                (not (uiop:string-prefix-p "Transcript " status-text)))
                                           status-text)
                                          ((and (eq scope :turn) (plusp total-count))
                                           "No thinking or tool actions in this turn yet.")
                                          (t "Waiting for thinking or tool actions…"))))
                               (push (make-instance 'ui-wrapped-label
                                                    :text msg :font :ui-small :color-role :muted)
                                     children)
                               (when (and (eq scope :turn) (plusp total-count))
                                 (push (make-instance
                                        'ui-button
                                        :label (format nil "SHOW ALL (~D)" total-count)
                                        :action (lambda (node)
                                                  (declare (ignore node))
                                                  (set-side2-activity-overlay-scope app :all)))
                                       children))))
                            (t
                             (dolist (m items)
                               (let* ((rev (or (chat-message-rev m) 1))
                                      (entry (gethash m cache))
                                      (is-latest-think (eq m latest-thinking))
                                      (should-auto-expand
                                        (and is-latest-think
                                             (not (eq m (activity-overlay-auto-expanded app)))))
                                      (card
                                        (cond
                                          ((null entry)
                                           (let ((w (%build-activity-card m is-latest-think)))
                                             (setf (gethash m cache) (cons rev w))
                                             (when is-latest-think
                                               (setf (activity-overlay-auto-expanded app) m))
                                             w))
                                          ((not (eql (car entry) rev))
                                           (let ((w (cdr entry)))
                                             (cond
                                               ((and (eq (chat-message-role m) :tool)
                                                     (typep w 'chat-tool-card))
                                                (%activity-update-tool-card w m)
                                                (setf (car entry) rev)
                                                w)
                                               (t
                                                (let* ((keep-exp
                                                         (or should-auto-expand
                                                             (and (typep w 'chat-thinking-card)
                                                                  (chat-thinking-card-expanded-p w))))
                                                       (nw (%build-activity-card m keep-exp)))
                                                  (setf (gethash m cache) (cons rev nw))
                                                  (when should-auto-expand
                                                    (setf (activity-overlay-auto-expanded app) m))
                                                  nw)))))
                                          (t
                                           (let ((w (cdr entry)))
                                             (when (and should-auto-expand
                                                        (typep w 'chat-thinking-card)
                                                        (not (chat-thinking-card-expanded-p w)))
                                               (toggle-chat-thinking-card w t)
                                               (setf (activity-overlay-auto-expanded app) m))
                                             w)))))
                                 (push card children)))))
                          (when items-box
                            (ui-rebuild-children items-box (nreverse children))
                            (ui-invalidate items-box :layout t))))
                      (setf (activity-overlay-signature app) sig)
                      (let* ((body (widget app :body))
                             (root (or (and body (ui-root-of body)) (ui-app-root app))))
                        (when root
                          (ui-repair-root root)
                          (ui-invalidate root :layout t)))
                      (when follow
                        (%activity-overlay-scroll-to-tail app)))))))))))))

;;; ---------------------------------------------------------------------------
;;; 5. Public Toggle, Open, Close, Scope API & Shortcut Hook
;;; ---------------------------------------------------------------------------

(defun side2-activity-overlay-open-p (target)
  "Return T when TARGET's floating Activity/Thinking overlay is currently open."
  (let ((app (%resolve-mc-app target)))
    (and app (not (null (activity-overlay-open-p app))))))

(defun side2-activity-overlay-scope (target)
  "Return TARGET's Activity/Thinking overlay scope (:TURN or :ALL)."
  (let ((app (%resolve-mc-app target)))
    (if app (activity-overlay-scope app) :turn)))

(defun set-side2-activity-overlay-scope (target scope)
  "Set TARGET's Activity/Thinking overlay scope to :TURN or :ALL and refresh if open."
  (let ((app (%resolve-mc-app target))
        (norm (if (eq scope :all) :all :turn)))
    (when app
      (setf (activity-overlay-scope app) norm
            (activity-overlay-signature app) :unset)
      (when (activity-overlay-open-p app)
        (refresh-side2-activity-overlay app :force t :scroll-to-end t)))
    norm))

(defun toggle-side2-activity-overlay-scope (target)
  "Toggle TARGET's Activity/Thinking overlay scope between :TURN and :ALL."
  (set-side2-activity-overlay-scope
   target (if (eq (side2-activity-overlay-scope target) :all) :turn :all)))

(defun open-side2-activity-overlay (target &key (focus t))
  "Open TARGET's floating Activity/Thinking overlay without resizing the underlying PTY."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((overlay (ensure-side2-activity-overlay app))
             (body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (when overlay
          (unless (activity-overlay-open-p app)
            (when root
              (setf (activity-overlay-prev-focus app) (ui-focused-node root))))
          (setf (activity-overlay-open-p app) t
                (activity-overlay-signature app) :unset
                (ui-visible-p overlay) t)
          (sync-chat-watch app)
          (refresh-side2-activity-overlay app :force t :scroll-to-end t)
          (when (and focus root)
            (ui-repair-root root)
            (ui-focus root overlay))
          overlay)))))

(defun close-side2-activity-overlay (target &key (focus t))
  "Close TARGET's floating Activity/Thinking overlay and restore prior focus."
  (let ((app (%resolve-mc-app target)))
    (when app
      (let* ((overlay (widget app :activity-overlay))
             (prev (activity-overlay-prev-focus app))
             (body (widget app :body))
             (root (or (and body (ui-root-of body)) (ui-app-root app))))
        (setf (activity-overlay-open-p app) nil
              (activity-overlay-prev-focus app) nil
              (activity-overlay-signature app) :unset)
        (when overlay
          (setf (ui-visible-p overlay) nil))
        (sync-chat-watch app)
        (when root
          (ui-repair-root root)
          (ui-invalidate root :layout t))
        (when (and focus root)
          (cond
            ((and prev (eq root (ui-root-of prev)) (ui-visible-p prev) (ui-focusable-p prev))
             (ui-focus root prev))
            ((terminal-shown-p app)
             (if (eq (term-view-mode app) :chat)
                 (focus-chat-input app)
                 (focus-terminal app)))))
        t))))

(defun toggle-side2-activity-overlay (target)
  "Toggle TARGET's floating Activity/Thinking overlay open or closed. Returns T if now open."
  (if (side2-activity-overlay-open-p target)
      (progn (close-side2-activity-overlay target :focus t) nil)
      (progn (open-side2-activity-overlay target :focus t) t)))

(defun side2-handle-activity-shortcut (node)
  "Invoke TOGGLE-SIDE2-ACTIVITY-OVERLAY for the MISSION-CONTROL-APP owning widget NODE."
  (let ((app (%app-for-ui-node node)))
    (when app
      (toggle-side2-activity-overlay app)
      t)))
