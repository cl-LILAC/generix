(in-package #:generix.session)

(defmethod app-wants-keyboard-grab-p ((app lisp-editor-app)) t)
(defmethod app-wants-keyboard-grab-p ((app lisp-shell-app)) t)
(defmethod app-wants-keyboard-grab-p ((app command-palette-app)) t)
(defmethod app-wants-keyboard-grab-p ((app run-launcher-app)) t)
(defmethod app-wants-keyboard-grab-p ((app meta-run-app)) t)
(defmethod app-wants-keyboard-grab-p ((app wm-settings-app)) t)
(defmethod app-wants-keyboard-grab-p ((app presentation-listener-app)) (listener-app-focused-p app))
(defmethod app-repeatable-key-p ((app lisp-editor-app) ks mods)
  (and (not (logtest mods #x4c))
       (not (generix.editor::%editor-pending-prefix app))
       (or (member ks '(#xff08 #xffff #xff51 #xff52 #xff53 #xff54))
           (and (<= #x20 ks #x7e)
                (or (editor-minibuffer-active-p app) (eq (editor-mode app) :insert)
                    (find (code-char ks) "hjkl"))))))
(defmethod app-capturing-chords-p ((app wm-settings-app)) (settings-capturing-p app))

(defun focused-entry (eng)
  (loop for i below (engine-surface-count eng) for e = (engine-surface-at eng i)
        when (and (surface-entry-active-p e) (eq (engine-active-activity eng) (surface-entry-activity e))
                  (= (engine-focused-surface-id eng) (surface-entry-id e))) return e))

(defun %modal-input-p (session)
  (or (session-screensaver session)
      (engine-locked-p (session-engine session))
      (generix.desktop-menu:desktop-menu-open-p (session-desktop-menu session))
      (generix.presentation-menu:presentation-menu-open-p (session-presentation-menu session))
      (generix.keymap-overlay:keymap-overlay-open-p (session-keymap-overlay session))
      (generix.palette:meta-run-target-pick-active-p)
      (quit-confirmation-p session) (menu-target session) (switcher-ids session)
      (generix.overview:overview-active-p (session-overview session))
      (generix.screenshot-overlay:screenshot-overlay-active-p (session-screenshot-overlay session))
      (generix.palette:meta-run-window)))

(defun sync-input-grab (session)
  (let* ((eng (session-engine session)) (entry (focused-entry eng))
         (win (and entry (surface-entry-peer entry)))
         (modal (%modal-input-p session))
         (inspect (and (session-hud session) (hud-probe-mode-p (session-hud session))))
         (keyboard (or modal (and (session-front-panel session) (generix.front-panel::rename-target (session-front-panel session))) inspect (and entry (surface-shaded-p entry))
                       (and (typep win 'native-lisp-window)
                            (app-wants-keyboard-grab-p (native-window-app win)))))
         (pointer (or modal inspect (session-wake-button session) (inspect-press session) (capture-window session) (%session-drag-mode session))))
    (backend-set-input-grab (engine-backend eng)
                            (logior (if modal +hal-hide-popups+ 0)
                                    (if keyboard +hal-grab-keyboard+ 0)
                                    (if pointer +hal-grab-pointer+ 0)))))

(defun cancel-ui-capture (session &key released)
  (let ((node (capture-target session))
        (button (capture-button session))
        (win (capture-window session)))
    (when node
      (unless released (pushnew button (cancelled-buttons session)))
      (setf (capture-target session) nil (capture-button session) nil (capture-window session) nil)
      (unwind-protect
           (unless released
             (with-native-window-input-guard (session win :phase :input-cancel)
               (generix.ui:ui-handle-pointer node :cancel 0 0 button 0)))
        (sync-input-grab session)))))

(defun validate-input-owners (session)
  (let ((win (capture-window session)) (eng (session-engine session)))
    (when win
      (let ((root (generix.ui:ui-app-root (native-window-app win))))
        (unless (and (native-window-live-p win) (eq win (generix.ui::root-window root))
                     (eq (window-activity win) (engine-active-activity eng))
                     (generix.ui::eligible-p (capture-target session) root))
          (cancel-ui-capture session))))
    (when (%session-repeat-active-p session)
      (let ((win (repeat-window session))
            (mapped (gethash (%session-repeat-kc session) (session-mapped-keys session))))
        (unless (if mapped
                    (%mapped-repeat-current-p session mapped)
                    (and (native-window-live-p win) (eq (window-entry win) (focused-entry eng))
                         (eq (repeat-target session) (app-repeat-target (native-window-app win)))))
          (%disarm-key-repeat session))))))

(defmethod generix.ui::host-repair-input ((session desktop-session) root)
  (when (null (generix.ui::root-window root))
    (when (and (typep (repeat-target session) 'generix.ui:ui-node)
               (eq root (generix.ui:ui-root-of (repeat-target session))))
      (%disarm-key-repeat session))
    (let ((win (hover-window session)))
      (when (and win (typep (native-window-app win) 'generix.ui:ui-window-app)
                 (eq root (generix.ui:ui-app-root (native-window-app win))))
        (%change-hover-window session nil))))
  (validate-input-owners session))

(defun %presentation-action (session object type label action)
  (let ((*active-session* session))
    (ecase action
      (:inspect (when (invoke-command 'open-inspector nil)
                  (%session-inspect session object type)))
      (:splice (let ((win (invoke-command 'open-listener nil)))
                 (when win
                   (listener-app-splice-object (native-window-app win) object label)
                   (setf (native-window-dirty-p win) t)))))))

(defun shelf-row-p (node)
  (let ((parent (generix.ui:ui-parent node)))
    (and parent (eq (generix.ui:ui-id parent) :shelf-table))))

(defmethod generix.ui::host-presentation-action ((session desktop-session) node action)
  (when (shelf-row-p node)
    (let ((entry (generix.ui:ui-object node)))
      (when (generix.shelf:item-p entry)
        (generix.shelf:show-actions session entry)))
    (return-from generix.ui::host-presentation-action t))
  (%presentation-action session (generix.ui:ui-object node) (generix.ui:ui-ptype node)
                        (nth-value 0 (generix.ui:ui-mouse-doc node)) action))

(defmethod generix.ui::host-open-presentation-menu ((session desktop-session) node sx sy)
  (when (shelf-row-p node)
    (let ((entry (generix.ui:ui-object node)))
      (when (generix.shelf:item-p entry)
        (generix.shelf:show-actions session entry sx sy)))
    (return-from generix.ui::host-open-presentation-menu t))
  (open-presentation-menu session sx sy
                          (generix.ui:ui-object node)
                          (generix.ui:ui-ptype node)
                          :label (nth-value 0 (generix.ui:ui-mouse-doc node))))

(defun remember-focus (session entry)
  ;; Store generation-bearing handles, never the recyclable SURFACE-ENTRY slots.
  (let ((id (surface-entry-id entry)))
    (unless (eql id (first (mru-history session)))
      (setf (mru-history session)
            (cons id (loop for previous in (mru-history session)
                           when (and (/= previous id)
                                     (generix.tier1::%find-surface-entry (session-engine session) previous))
                             collect previous))))))

(defun cycle-switcher (session reverse-p)
  (let ((eng (session-engine session)))
    (unless (switcher-ids session)
      (let* ((all (mapcar #'surface-entry-id (engine-list-all-active-surfaces eng)))
             (order (remove-if-not (lambda (id) (member id all))
                                   (cons (engine-focused-surface-id eng) (mru-history session)))))
        (setf (switcher-ids session) (remove-duplicates (append order all) :from-end t)
              (switcher-index session) (if (member (engine-focused-surface-id eng) all) 0 -1)))
      (%disarm-key-repeat session)
      (sync-input-grab session))
    (when (switcher-ids session)
      (setf (switcher-index session)
            (mod (+ (switcher-index session) (if reverse-p -1 1)) (length (switcher-ids session))))
      (draw-switcher session))))

(defun finish-switcher (session commit)
  (let* ((eng (session-engine session)) (ids (switcher-ids session))
         (old-act (engine-active-activity eng))
         (old-foc (engine-focused-surface-id eng))
         (target (and commit (find (nth (switcher-index session) ids)
                                   (engine-list-all-active-surfaces eng) :key #'surface-entry-id))))
    (setf (switcher-ids session) nil (engine-overlay-texture eng) +hal-handle-null+
          (getf (engine-ext eng) :switcher) nil)
    (when target
      (unless (eq (engine-active-activity eng) (surface-entry-activity target))
        (engine-set-activity eng (surface-entry-activity target)))
      (setf (engine-focused-surface-id eng) (surface-entry-id target))
      (when (surface-entry-floating-p target) (engine-raise-window eng (surface-entry-id target))))
    (%sync-focus-to-backend session)
    (cond
      ((not (eq old-act (engine-active-activity eng)))
       (%mark-all-native-dirty session))
      (target
       (%mark-focus-transition-dirty session old-foc (surface-entry-id target)))
      (t
       (%mark-bar-dirty session)))))

(defun %sync-focus-to-backend (session &key empty-output)
  (let* ((eng (session-engine session))
         (empty (and empty-output (engine-find-output eng empty-output)))
         (entry (unless empty (or (focused-entry eng) (first (engine-list-active-surfaces eng)))))
         (listener (session-listener-win session)))
    ;; Closing a modal on an explicitly selected empty display must not
    ;; implicitly focus a client on a different monitor.
    (when empty
      (setf (engine-focused-output-id eng) empty-output
            (engine-focused-surface-id eng) +hal-handle-null+))
    (when entry
      (setf (engine-focused-output-id eng) (surface-entry-output-id entry)
            (engine-focused-surface-id eng) (surface-entry-id entry))
      (let ((o (engine-find-output eng (surface-entry-output-id entry))))
        (when (and o (not (surface-entry-floating-p entry)))
          (setf (getf (output-entry-ext o) :selected) (surface-entry-id entry))))
      (remember-focus session entry))
    (when (and listener (not (eq (and entry (surface-entry-peer entry)) listener)))
      (setf (listener-app-focused-p (native-window-app listener)) nil))
    (validate-input-owners session)
    (backend-focus-surface (engine-backend eng) 0
                           (cond
                             ((or (null entry) (surface-shaded-p entry) (engine-locked-p eng))
                              +hal-handle-null+)
                             ((eq (surface-entry-kind entry) :foreign)
                              (surface-entry-id entry))
                             ((and (/= (surface-entry-embedded-foreign-id entry) +hal-handle-null+)
                                   (not (and (typep (surface-entry-peer entry) 'native-lisp-window)
                                             (app-wants-keyboard-grab-p (native-window-app (surface-entry-peer entry))))))
                              (surface-entry-embedded-foreign-id entry))
                             (t +hal-handle-null+)))
    (sync-input-grab session)))

(defun end-activity-rename (s fp)
  (setf (generix.front-panel::rename-target fp) nil (front-panel-dirty-p fp) t)
  (sync-input-grab s))

(defun activity-rename-key (s fp ks mods state)
  (when (= state +hal-key-pressed+)
    (let ((text (generix.front-panel::rename-text fp)))
      (case ks
        (#xff1b (end-activity-rename s fp))
        (#xff0d
         (let ((name (string-upcase (string-trim " " text))))
           (unless (zerop (length name))
             (let* ((eng (session-engine s)) (key (intern name :keyword))
                    (target (generix.front-panel::rename-target fp))
                    (existing (engine-find-activity eng key)))
               (cond ((not (engine-find-activity eng target)) (end-activity-rename s fp))
                     ((or (null existing) (eq existing target))
                      (rename-activity target key :session s)
                      (end-activity-rename s fp))
                     (t (front-panel-set-mouse-doc fp "Name already in use" nil nil nil)))))))
        (#xff08 (when (plusp (length text))
                  (setf (generix.front-panel::rename-text fp) (subseq text 0 (1- (length text))))))
        (t (when (and (< (length text) 48) (<= 32 ks 126) (zerop (logand mods #x4c)))
             (setf (generix.front-panel::rename-text fp) (concatenate 'string text (string (code-char ks)))))))
      (setf (front-panel-dirty-p fp) t))))

(defun quit-confirmation-input (s kind a b c d)
  (case kind
    (:key (when (= d +hal-key-pressed+)
            (cond ((or (= b #xff0d) (and (= b #xff1b) (logtest c #x40))) (quit-session :force))
                  ((= b #xff1b) (dismiss-quit-confirmation s)))))
    (:pointer-button
     (when (and (= c 272) (= d 1))
       (let* ((rect (engine-overlay-rect (session-engine s)))
              (x (- a (aref rect 0))) (y (- b (aref rect 1)))
              (half (floor (aref rect 2) 2)))
         (when (and (<= 48 y) (< y 80))
           (cond ((and (<= 8 x) (< x (- half 8))) (quit-session :force))
                 ((and (<= (+ half 8) x) (< x (- (* 2 half) 8)))
                  (pushnew c (cancelled-buttons s))
                  (dismiss-quit-confirmation s)))))))))

(defun %hit-test-boxes (boxes sx sy)
  (let ((ix (truncate sx))
        (iy (truncate sy)))
    (dolist (b boxes)
      (when (and (>= ix (presentation-box-x b))
                 (< ix (+ (presentation-box-x b) (presentation-box-w b)))
                 (>= iy (presentation-box-y b))
                 (< iy (+ (presentation-box-y b) (presentation-box-h b))))
        (return-from %hit-test-boxes b)))
    nil))

(defun dispatch-media-command (action)
  "Invoke *MEDIA-COMMAND-FN* with ACTION (:play-pause, :pause, :stop, :next, :prev)
and post a crisp status/HUD cue when active. Clean no-op returning NIL when unbound."
  (let ((fn *media-command-fn*))
    (when (or (functionp fn) (and (symbolp fn) fn (fboundp fn)))
      (let ((result (funcall fn action)))
        (ignore-errors (generix.sound:play-ui-sound :click))
        (let ((s *active-session*))
          (when s
            (let ((fp (session-front-panel s)))
              (when fp
                (front-panel-set-mouse-doc
                 fp
                 (format nil "[MEDIA] ~A" (string-upcase (symbol-name action)))
                 "Transport / Open Deck" "Splice track" "Super+Right: inspect" nil)
                (%invalidate-mouse-doc-cache s)))
            (let ((hud (session-hud s)))
              (when hud
                (setf (hud-last-action hud)
                      (format nil "[MEDIA] ~A" (string-upcase (symbol-name action)))
                      (hud-dirty-p hud) t)))
            (%mark-bar-dirty s)))
        (values result t)))))

;; Only ordinary workspace presses supply a physical trigger. Meta-Run,
;; the lock screen, command palettes and programmatic invocation do not.
(defvar *trigger-keycode* nil)
(defvar *trigger-mods* 0)

(defun %handle-global-chord (session keysym mods &optional keycode)
  "Dispatch a key chord through *GLOBAL-KEYMAP*. Returns T if consumed."
  (let* ((*active-session* session)
         (clean-mods (logand mods #x4D)))
    (multiple-value-bind (cmd arg found-p)
        (lookup-key *global-keymap* clean-mods keysym)
      (when (and (not found-p) (<= #x41 keysym #x5A))
        (multiple-value-setq (cmd arg found-p)
          (lookup-key *global-keymap* clean-mods (+ keysym 32))))
      (when found-p
        (let ((*trigger-keycode* keycode) (*trigger-mods* clean-mods))
          (invoke-command cmd arg))
        (let ((fp (session-front-panel session)))
          (when fp
            (front-panel-set-mouse-doc
             fp
             (format nil "[WM] ~A -> ~A"
                     (format-key-chord clean-mods keysym)
                     (string-downcase (symbol-name cmd)))
             "Focus / Interact" "Splice into Listener" "Inspect / Actions" nil)
            (%invalidate-mouse-doc-cache session)))
        t))))

(defun session-handle-gesture-swipe (session phase fingers dx dy cancelled)
  "Accept relative deltas on :BEGIN/:UPDATE/:END. END may omit the finger count (0 or NIL).
CANCELLED accepts a Lisp boolean or a zero/nonzero HAL flag."
  (cond ((or (if (integerp cancelled) (not (zerop cancelled)) cancelled)
             (if (eq phase :begin) (not (eql fingers 3))
                 (not (member fingers '(nil 0 3)))) (engine-locked-p (session-engine session))
             (eq phase :cancel))
         (setf (swipe-active-p session) nil))
        ((eq phase :begin)
         (setf (swipe-active-p session) t (swipe-x session) (float dx 1f0) (swipe-y session) (float dy 1f0)))
        ((and (swipe-active-p session) (member phase '(:update :end)))
         (let ((x (incf (swipe-x session) (float dx 1f0)))
               (y (incf (swipe-y session) (float dy 1f0))))
           (when (eq phase :end)
             (setf (swipe-active-p session) nil)
             (let* ((*active-session* session) (eng (session-engine session))
                    (threshold (setting-value :swipe-threshold)))
               (cond ((and (> (abs x) (abs y)) (> (abs x) threshold))
                      (let* ((activities (engine-activities eng))
                             (index (position (engine-active-activity eng) activities)))
                        (switch-activity (nth (mod (+ index (if (minusp x) 1 -1)) (length activities)) activities))))
                     ((and (> (abs y) (abs x)) (> (abs y) threshold))
                      (if (minusp y) (generix.workbench:toggle-super-workbench nil)
                          (toggle-front-panel-reveal nil))))))))))

(defun %set-cursor-shape-cached (session shape)
  (when (session-screensaver session) (setf shape +hal-cursor-hidden+))
  (when (/= shape (%session-last-cursor-shape session))
    (setf (%session-last-cursor-shape session) shape)
    (backend-set-cursor-shape (session-backend session) 0 shape)))

(defun %modifier-keysym-p (ks)
  (or (= ks #xFFE1) (= ks #xFFE2) (= ks #xFFE3) (= ks #xFFE4)
      (= ks #xFFE9) (= ks #xFFEA) (= ks #xFFEB) (= ks #xFFEC)
      (= ks #xFFE5) (= ks #xFE03)))

(defun %disarm-key-repeat (session)
  (setf (%session-repeat-active-p session) nil (repeat-window session) nil (repeat-target session) nil))

(defun %arm-key-repeat (session win target kc ks mods)
  (setf (%session-repeat-active-p session) t (repeat-window session) win (repeat-target session) target
        (%session-repeat-kc session) kc (%session-repeat-ks session) ks (%session-repeat-mods session) mods
        (%session-repeat-next-ts session)
        (+ (get-internal-real-time)
           (truncate (* (setting-value :keyboard-repeat-delay) internal-time-units-per-second)
                     1000))))

(defun %dispatch-native-key-press (session win kc ks mods)
  ;; A handler can replace its subtree, enter another mode or move focus.
  ;; Only the original target and an originally repeatable key may arm repeat.
  (with-native-window-input-guard (session win :phase :input-key :on-fault (%disarm-key-repeat session))
    (let* ((app (native-window-app win)) (target (app-repeat-target app))
           (repeatable (and target (not (%modifier-keysym-p ks)) (app-repeatable-key-p app ks mods))))
      (when (window-handle-key win (session-engine session) kc ks mods +hal-key-pressed+)
        (when (and repeatable (native-window-live-p win) (eq target (app-repeat-target app))
                   (eq (window-entry win) (focused-entry (session-engine session))))
          (%arm-key-repeat session win target kc ks mods))
        t))))

(defun %tick-key-repeat (session)
  (when (%session-repeat-active-p session)
    (validate-input-owners session)
    (let ((now (get-internal-real-time)))
      (when (and (%session-repeat-active-p session) (>= now (%session-repeat-next-ts session)))
        ;; Native windows synthesize their own repeats. Use the same settings
        ;; as wl_keyboard.repeat_info and never replay missed ticks in a burst.
        (setf (%session-repeat-next-ts session)
              (+ now (max 1 (truncate internal-time-units-per-second
                                     (setting-value :keyboard-repeat-rate)))))
        (let ((*active-session* session) (generix.ui::*input-host* session))
          (if (repeat-window session)
              (let ((rwin (repeat-window session)))
                (with-native-window-input-guard (session rwin :phase :input-key-repeat
                                                         :on-fault (%disarm-key-repeat session))
                  (window-handle-key rwin (session-engine session)
                                     (%session-repeat-kc session) (%session-repeat-ks session)
                                     (%session-repeat-mods session) +hal-key-pressed+)))
              (unless (backend-tap-navigation-key (session-backend session) (repeat-target session)
                                                  (%session-repeat-ks session))
                (%disarm-key-repeat session))))))))

(defun double-title-click-p (session entry x y)
  (let* ((old (title-click session)) (now (get-internal-real-time))
         (double (and old (= (first old) (surface-entry-id entry))
                      (<= (- now (second old)) (* 2/5 internal-time-units-per-second))
                      (<= (abs (- x (third old))) 4) (<= (abs (- y (fourth old))) 4))))
    (setf (title-click session) (unless double (list (surface-entry-id entry) now x y)))
    double))

(defun frame-gadget-at (entry x y)
  (loop for rect in (getf (surface-entry-ext entry) :gadgets)
        for action in '(:menu :zoom :close)
        when (destructuring-bind (left top w h) rect
               (and (<= left x) (< x (+ left w)) (<= top y) (< y (+ top h))))
          return action))

(defun %begin-window-drag (session surf mode px py &optional (button 272))
  "Begin interactive move or resize on SURF (auto-floating it if currently tiled)."
  (let* ((eng (session-engine session))
         (sid (surface-entry-id surf))
         (was-floating (surface-entry-floating-p surf))
         (old-foc (engine-focused-surface-id eng)))
    (cancel-ui-capture session)
    (setf (drag-button session) button)
    (unless was-floating
      (engine-set-floating eng sid t
                           :x (surface-entry-x surf)
                           :y (surface-entry-y surf)
                           :width (surface-entry-width surf)
                           :height (surface-entry-height surf)))
    (engine-raise-window eng sid)
    (setf (engine-focused-surface-id eng) sid
          (%session-drag-mode session) mode
          (%session-drag-surface-id session) sid
          (%session-drag-start-px session) (float px 1.0f0)
          (%session-drag-start-py session) (float py 1.0f0)
          (%session-drag-orig-x session) (surface-entry-x surf)
          (%session-drag-orig-y session) (surface-entry-y surf)
          (%session-drag-orig-w session) (surface-entry-width surf)
          (%session-drag-orig-h session) (surface-entry-height surf))
    (sync-input-grab session)
    (%set-cursor-shape-cached session +hal-cursor-resize+)
    (if was-floating
        (progn
          (%mark-focus-transition-dirty session old-foc sid)
          (%mark-single-window-dirty session surf :preserve-damage-p t))
        (%mark-all-native-dirty session))))

(defun %end-window-drag (session)
  (setf (%session-pending-drag-surf session) nil)
  (when (%session-drag-mode session)
    (let ((mode (%session-drag-mode session))
          (drag-sid (%session-drag-surface-id session))
          (eng (session-engine session)))
      (setf (%session-drag-mode session) nil
            (%session-drag-surface-id session) +hal-handle-null+)
      (sync-input-grab session)
      (%set-cursor-shape-cached session +hal-cursor-default+)
      (if (eq mode :bsp-swap)
          (%mark-all-native-dirty session)
          (progn
            (%mark-bar-dirty session)
            (let ((entry (and eng (/= drag-sid +hal-handle-null+)
                              (generix.tier1::%find-surface-entry eng drag-sid))))
              (when entry
                (%mark-single-window-dirty session entry))))))))

(defun %send-window-button (session win x y button state mods)
  (multiple-value-bind (handled owner)
      (with-native-window-input-guard (session win :phase :input-pointer-button
                                               :on-fault (cancel-ui-capture session))
        (window-handle-pointer-button win (session-engine session) x y button state mods))
    (when (and owner (= state 1) (native-window-live-p win)
               (generix.ui::eligible-p owner (generix.ui:ui-app-root (native-window-app win))))
      (%end-window-drag session)
      (setf (capture-window session) win (capture-target session) owner (capture-button session) button)
      (sync-input-grab session))
    handled))

(defun %overlay-at-point (session x y)
  (unless (fullscreen-at-point (session-engine session) x y)
    (let ((fp (session-front-panel session)))
      (or (toast-hit-test x y)
          (and fp (front-panel-subpanel-hit-test fp x y))
          (and fp (front-panel-hit-test fp x y))
          (and fp (generix.front-panel::widget-hit-box fp :top-strip x y))
          (%hit-test-boxes *top-bar-hit-boxes* x y)
          (%hit-test-boxes *tab-bar-hit-boxes* x y)))))

(defun %change-hover-window (session win)
  (let ((old (hover-window session)))
    (unless (eq old win)
      (when (and old (typep (native-window-app old) 'generix.ui:ui-window-app))
        (with-native-window-input-guard (session old :phase :input-hover :motion-p t)
          (generix.ui::set-hover (generix.ui:ui-app-root (native-window-app old)) nil)))
      (setf (hover-window session) win))))

(defun %handle-workspace-input (session kind a b c d &optional (mods 0))
  (let ((generix.ui::*input-host* session) (completed nil))
    (unwind-protect
         (multiple-value-prog1 (%dispatch-workspace-input session kind a b c d mods)
           (setf completed t))
      (unless completed
        (cancel-ui-capture session)
        (%disarm-key-repeat session)
        (%end-window-drag session)))))

(defun close-window-menu (session)
  (when (menu-target session)
    (let ((eng (session-engine session)))
      (setf (menu-target session) nil (menu-activities-p session) nil
            (engine-overlay-texture eng) +hal-handle-null+ (getf (engine-ext eng) :switcher) nil)
      (engine-mark-dirty eng)
      (sync-input-grab session))))

(defun menu-items (session entry)
  (if (menu-activities-p session)
      (loop for name in (engine-activities (session-engine session))
            collect (cons (string-capitalize (symbol-name name)) name))
      (list (cons (if (surface-shaded-p entry) "Unshade" "Shade") :shade)
            (cons (if (surface-entry-floating-p entry) "Tile" "Float") :float)
            '("Move to Activity  >" . :move) '("Inspect Window" . :inspect)
            '("Park in Shadow Realm" . :park)
            (if (surface-park-on-close-p entry)
                '("Close without parking" . :close-permanently)
                '("Close" . :close)))))

(defun draw-window-menu (session entry)
  (let* ((eng (session-engine session)) (items (menu-items session entry))
         (px (surface-entry-x entry)) (py (surface-entry-y entry))
         (output (or (find-if (lambda (o)
                                (and (<= (output-entry-x o) px) (< px (+ (output-entry-x o) (output-entry-width o)))
                                     (<= (output-entry-y o) py) (< py (+ (output-entry-y o) (output-entry-height o)))))
                              (engine-list-outputs eng))
                     (first (engine-list-outputs eng))))
         (left (if output (output-entry-x output) 0)) (top (if output (output-entry-y output) 0))
         (ow (if output (output-entry-width output) (engine-output-width eng)))
         (oh (if output (output-entry-height output) (engine-output-height eng)))
         (rows (min (length items) (max 1 (floor (- oh 8) 26))))
         (w (min ow 228)) (h (+ 8 (* 26 rows)))
         (x (max left (min (+ px 4) (- (+ left ow) w))))
         (y (max top (min (+ py 24) (- (+ top oh) h))))
         (r (theme-chrome-ramp (active-theme))))
    (setf (menu-offset session) (max 0 (min (menu-offset session) (- (length items) rows))))
    (paint-workspace-popup
     session w h x y
     (lambda (canvas)
       (canvas-fill-bevel-rect canvas 0 0 w h (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))
       (loop for (label) in (nthcdr (menu-offset session) items) repeat rows for row from 4 by 26 do
         (canvas-fill-bevel-rect canvas 4 row (- w 8) 26 (bevel-ramp-base r) (bevel-ramp-hi r) (bevel-ramp-lo r))
         (canvas-draw-text canvas label 12 (+ row 5) (bevel-ramp-fg r) :font :ui))))))

(define-command open-window-menu ((entry desktop-window)) ()
  "Open the window's Motif action menu."
  (when (and *active-session* entry (not (engine-locked-p (session-engine *active-session*))))
    (let ((s *active-session*))
      (%disarm-key-repeat s)
      (setf (menu-target s) (surface-entry-id entry) (menu-activities-p s) nil (menu-offset s) 0)
      (draw-window-menu s entry)
      (sync-input-grab s))))

(defun window-menu-input (s entry kind x y button state)
  (case kind
    (:key (when (and (= y #xff1b) (= state 1)) (close-window-menu s)))
    (:pointer-axis (incf (menu-offset s) (signum (truncate button))) (draw-window-menu s entry))
    (:pointer-button
     (when (= state 1)
       (let* ((rect (engine-overlay-rect (session-engine s)))
              (lx (- x (aref rect 0))) (ly (- y (aref rect 1)))
              (activities (menu-activities-p s))
              (action (when (and (= button 272) (<= 4 lx) (< lx (- (aref rect 2) 4))
                                 (<= 4 ly) (< ly (- (aref rect 3) 4)))
                        (cdr (nth (+ (menu-offset s) (floor (- ly 4) 26)) (menu-items s entry))))))
         (if (and (not activities) (eq action :move))
             (progn (setf (menu-activities-p s) t (menu-offset s) 0) (draw-window-menu s entry))
             (progn (pushnew button (cancelled-buttons s))
                    (close-window-menu s)
                    (cond ((null action) nil)
                          (activities (invoke-command 'move-window-to-activity entry action))
                          ((eq action :inspect) (%presentation-action s entry 'desktop-window "" :inspect))
                          (t (invoke-command (ecase action (:shade 'toggle-shade-window)
                                                          (:float 'toggle-floating) (:park 'park-in-shadow-realm)
                                                          (:close-permanently 'close-window-without-parking)
                                                          (:close 'close-window))
                                             entry))))))))))

(defun inspect-at-point (session x y)
  (let* ((eng (session-engine session))
         (overlay (%overlay-at-point session x y))
         (entry (unless overlay (engine-surface-at-point eng x y)))
         (win (and entry (not (surface-shaded-p entry)) (surface-entry-peer entry)))
         (node (and (typep win 'native-lisp-window) (typep (native-window-app win) 'generix.ui:ui-window-app)
                    (with-native-window-input-guard (session win :phase :input-inspect)
                      (generix.ui::window-node-at win x y))))
         (box (or overlay
                  (and (typep win 'native-lisp-window) (native-window-hit-test win x y))
                  (and entry (eq (surface-entry-kind entry) :foreign)
                       (%foreign-strip-hit-test session entry
                                                (- (truncate x) (surface-entry-x entry))
                                                (- (truncate y) (surface-entry-y entry)))))))
    (when (hud-probe-mode-p (session-hud session)) (set-inspection-mode session nil))
    (cond (node (generix.ui::host-presentation-action session node :inspect))
          (box (let ((obj (presentation-box-object box)) (type (presentation-box-ptype box)))
                 (%presentation-action session (if (eq type 'desktop-activity) (engine-find-activity eng obj) obj)
                                       type (presentation-box-label box) :inspect)))
          (entry (%presentation-action session entry 'desktop-window "" :inspect))
          (t (%presentation-action session (active-theme) nil "Backdrop" :inspect)))))

(defun inside-chrome-rect-p (id rect x y)
  (and (plusp id)
       (<= (aref rect 0) x) (< x (+ (aref rect 0) (aref rect 2)))
       (<= (aref rect 1) y) (< y (+ (aref rect 1) (aref rect 3)))))

(defun backdrop-menu-allowed-p (session x y)
  (let ((eng (session-engine session)))
    (and (not (inside-chrome-rect-p (engine-top-bar-texture eng) (engine-top-bar-rect eng) x y))
         (not (and (session-front-panel session) (fp::extra-strip-at (session-front-panel session) x y)))
         (not (inside-chrome-rect-p (engine-front-panel-texture eng) (engine-front-panel-rect eng) x y))
         (not (inside-chrome-rect-p (engine-subpanel-texture eng) (engine-subpanel-rect eng) x y))
         (not (loop for e in (engine-list-active-surfaces eng)
                    thereis (generix.tier1::%modal-chooser-p e))))))

(defun route-desktop-menu-input (session kind a b c d)
  (let ((menu (session-desktop-menu session)))
    (when (and (generix.desktop-menu:desktop-menu-open-p menu)
               (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
      (unwind-protect
           (case kind
             (:key (unless (zerop d) (generix.desktop-menu:desktop-menu-handle-key menu b c)))
             (:pointer-motion (generix.desktop-menu:desktop-menu-handle-pointer-motion menu a b))
             (:pointer-button
              (when (zerop d)
                (let ((panel (session-front-panel session)))
                  (setf (generix.front-panel::pending-release panel)
                        (delete c (generix.front-panel::pending-release panel)))))
              (generix.desktop-menu:desktop-menu-handle-button menu a b c (plusp d))
              (when (and (plusp d) (not (generix.desktop-menu:desktop-menu-open-p menu)))
                (pushnew c (cancelled-buttons session)))))
        (unless (generix.desktop-menu:desktop-menu-open-p menu)
          (sync-desktop-menu session)
          (sync-input-grab session)))
      t)))

(defun route-presentation-menu-input (session kind a b c d)
  "Give the Presentation Action Menu overlay first refusal on pointer & keyboard events while open."
  (let ((menu (session-presentation-menu session)))
    (when (and (generix.presentation-menu:presentation-menu-open-p menu)
               (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
      (unwind-protect
           (case kind
             (:key
              (when (= d +hal-key-pressed+)
                (generix.presentation-menu:presentation-menu-handle-key menu b c)))
             (:pointer-motion
              (generix.presentation-menu:presentation-menu-handle-pointer-motion menu a b))
             (:pointer-button
              (generix.presentation-menu:presentation-menu-handle-button menu a b c (plusp d))
              (when (and (plusp d) (not (generix.presentation-menu:presentation-menu-open-p menu)))
                (pushnew c (cancelled-buttons session)))))
        (sync-presentation-menu session)
        (unless (generix.presentation-menu:presentation-menu-open-p menu)
          (sync-input-grab session)
          (%mark-bar-dirty session)))
      t)))

(defun route-keymap-overlay-input (session kind a b c d)
  "Give the Super+/ Contextual Keymap Cheat-Sheet overlay first refusal on input while open."
  (let ((ov (session-keymap-overlay session)))
    (when (and (generix.keymap-overlay:keymap-overlay-open-p ov)
               (not (engine-locked-p (session-engine session)))
               (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
      (unwind-protect
           (case kind
             (:key
              (when (or (= d +hal-key-pressed+) (= d +hal-key-repeat+))
                (generix.keymap-overlay:keymap-overlay-handle-key ov b c)))
             (:pointer-button
              (generix.keymap-overlay:keymap-overlay-handle-button ov a b c (plusp d))
              (when (and (plusp d) (not (generix.keymap-overlay:keymap-overlay-open-p ov)))
                (pushnew c (cancelled-buttons session))))
             (:pointer-axis
              (let ((delta (normalize-scroll-steps b c)))
                (unless (zerop delta)
                  (generix.keymap-overlay:keymap-overlay-handle-scroll ov delta)))))
        (sync-keymap-overlay session)
        (unless (generix.keymap-overlay:keymap-overlay-open-p ov)
          (sync-input-grab session)
          (%mark-bar-dirty session)))
      t)))

(defun route-target-pick-input (session kind a b c d)
  "Give Meta-Run Target-Pick Mode first refusal on pointer & keyboard events while active."
  (when (and (generix.palette:meta-run-target-pick-active-p)
             (not (engine-locked-p (session-engine session)))
             (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
    (unwind-protect
         (case kind
           (:pointer-motion
            (let ((hit (generix.palette:meta-run-target-pick-handle-pointer-motion session a b)))
              (%set-cursor-shape-cached session (if hit +hal-cursor-pointer+ +hal-cursor-probe+))))
           (:pointer-button
            (generix.palette:meta-run-target-pick-handle-button session a b c (plusp d))
            (when (and (plusp d) (not (generix.palette:meta-run-target-pick-active-p)))
              (pushnew c (cancelled-buttons session))))
           (:key
            (generix.palette:meta-run-target-pick-handle-key session b c d)))
      (unless (generix.palette:meta-run-target-pick-active-p)
        (%set-cursor-shape-cached session +hal-cursor-default+)
        (sync-input-grab session)
        (%mark-bar-dirty session)))
    t))

(defun %fresh-activity-keyword (eng)
  "Return the next unused :ACTIVITY-N keyword for ENG."
  (let ((taken (engine-activities eng)))
    (loop for n from (1+ (length taken))
          for name = (intern (format nil "ACTIVITY-~D" n) :keyword)
          unless (member name taken) return name)))

(defun %sync-after-overview-action (session prev-activity)
  "Reconcile Workbench, Side2, focus, and input grab after a Mission Control action."
  (let* ((eng (session-engine session))
         (ov (session-overview session))
         (now-act (engine-active-activity eng)))
    (unless (eq prev-activity now-act)
      (when (fboundp 'generix.workbench:sync-super-workbench-activity)
        (generix.workbench:sync-super-workbench-activity now-act))
      (when (fboundp 'generix.side2:side2-on-activity-switched)
        (generix.side2:side2-on-activity-switched now-act))
      (%sync-focus-to-backend session)
      (%mark-all-native-dirty session))
    (when (or (generix.overview:overview-closing-p ov)
              (not (generix.overview:overview-active-p ov)))
      (sync-input-grab session)
      (%mark-all-native-dirty session))))

(defun route-overview-input (session kind a b c d)
  "Give Mission Control first refusal on pointer and keyboard events while open and not closing."
  (let ((eng (session-engine session))
        (ov (session-overview session)))
    (when (and (not (engine-locked-p eng))
               (generix.overview:overview-active-p ov)
               (not (generix.overview:overview-closing-p ov))
               (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
      (let ((prev-act (engine-active-activity eng)))
        (case kind
          (:pointer-motion
           (generix.overview:overview-handle-pointer-motion ov eng a b))
          (:pointer-button
           (generix.overview:overview-handle-pointer-button
            ov eng a b c d
            :on-select-window (lambda (entry) (invoke-command 'focus-window entry))
            :on-close-window (lambda (entry) (invoke-command 'close-window entry))
            :on-move-window (lambda (entry activity)
                              (invoke-command 'move-window-to-activity entry activity))
            :on-create-activity (lambda ()
                                  (create-activity (%fresh-activity-keyword eng) :session session)))
           (%sync-after-overview-action session prev-act))
          (:key
           (generix.overview:overview-handle-key
            ov eng b c d
            :on-select-window (lambda (entry) (invoke-command 'focus-window entry))
            :on-close-window (lambda (entry) (invoke-command 'close-window entry)))
           (%sync-after-overview-action session prev-act))
          ((:pointer-axis :gesture-swipe) nil)))
      t)))

(defun %meta-run-allowed-global-chord-p (keysym mods)
  "True when (KEYSYM, MODS) is bound to a Meta-Run mode, QUIT-SESSION, or media keys."
  (let ((clean-mods (logand mods #x4D)))
    (multiple-value-bind (cmd arg found-p) (lookup-key *global-keymap* clean-mods keysym)
      (declare (ignore arg))
      (when (and (not found-p) (<= #x41 keysym #x5A))
        (multiple-value-setq (cmd arg found-p)
          (lookup-key *global-keymap* clean-mods (+ keysym 32))))
      (and found-p (member cmd '(open-meta-run open-object-shelf quit-session
                                 generix.workbench:switch-workbench-buffer
                                 generix.workbench:find-workbench-file
                                 media-play-pause media-pause media-stop
                                 media-next media-prev))))))

(defun open-screenshot-overlay (session)
  "Enter compositor-native interactive region screenshot overlay WITHOUT opening Screenshot Studio."
  (let ((eng (session-engine session)))
    (when (and eng (not (engine-locked-p eng)) (not (quit-confirmation-p session)))
      (%disarm-key-repeat session)
      (cancel-ui-capture session)
      (%end-window-drag session)
      (close-desktop-menu session)
      (close-presentation-menu session)
      (close-keymap-overlay session)
      (generix.palette:meta-run-cancel-target-pick eng)
      (when (menu-target session) (close-window-menu session))
      (when (switcher-ids session) (finish-switcher session nil))
      (when (session-front-panel session)
        (front-panel-close-drawers (session-front-panel session)))
      (generix.screenshot-overlay:screenshot-overlay-open
       (session-screenshot-overlay session) session (session-backend session) eng)
      (sync-input-grab session)
      (%set-cursor-shape-cached session +hal-cursor-probe+)
      (%sync-screenshot-overlay session :force t)
      (session-screenshot-overlay session))))

(defun close-screenshot-overlay (session &key cancel-p)
  "Dismiss or cancel the compositor-native screenshot region overlay cleanly."
  (let ((ov (session-screenshot-overlay session)))
    (when (generix.screenshot-overlay:screenshot-overlay-active-p ov)
      (if cancel-p
          (generix.screenshot-overlay:screenshot-overlay-cancel ov)
          (generix.screenshot-overlay:screenshot-overlay-close ov)))
    (%sync-screenshot-overlay session)
    (sync-input-grab session)
    (%set-cursor-shape-cached session +hal-cursor-default+)
    (%mark-all-native-dirty session)
    t))

(defun route-screenshot-overlay-input (session kind a b c d)
  "Give the screenshot region overlay first refusal on pointer & keyboard events while active."
  (let ((eng (session-engine session))
        (ov (session-screenshot-overlay session)))
    (when (and (not (engine-locked-p eng))
               (generix.screenshot-overlay:screenshot-overlay-active-p ov)
               (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe)))
      (flet ((reconcile-dismiss (reason)
               (declare (ignore reason))
               (%sync-screenshot-overlay session)
               (sync-input-grab session)
               (%set-cursor-shape-cached session +hal-cursor-default+)
               (%mark-all-native-dirty session)))
        (case kind
          (:pointer-motion
           (generix.screenshot-overlay:screenshot-overlay-handle-pointer-motion ov a b)
           (let ((phase (generix.screenshot-overlay:screenshot-overlay-phase ov)))
             (%set-cursor-shape-cached
              session
              (cond
                ((eq phase :pill)
                 (if (generix.screenshot-overlay:screenshot-overlay-hovered-button ov)
                     +hal-cursor-pointer+
                     +hal-cursor-default+))
                (t +hal-cursor-probe+)))))
          (:pointer-button
           (let ((was-active t))
             (generix.screenshot-overlay:screenshot-overlay-handle-pointer-button
              ov a b c d
              :backend (session-backend session)
              :on-save
              (lambda (sel)
                (let ((dest (generix.screenshot-overlay:save-selection-png sel)))
                  (when dest
                    (push-notification
                     :app-name "screenshot"
                     :summary "Screenshot Saved"
                     :body (format nil "~A (~Dx~D)"
                                   (file-namestring dest)
                                   (generix.screenshot-overlay:selection-width sel)
                                   (generix.screenshot-overlay:selection-height sel))
                     :timeout-ms 4500))
                  dest))
              :on-annotate
              (lambda (sel)
                (generix.screenshot-overlay:open-selection-in-studio sel session))
              :on-switchyard
              (lambda (sel)
                (let ((res (generix.screenshot-overlay:publish-selection-switchyard sel)))
                  (push-notification
                   :app-name "switchyard"
                   :summary "Published Screenshot"
                   :body (format nil "~A" (or res "Queued artifact publish"))
                   :timeout-ms 4500)
                  res))
              :on-agent
              (lambda (sel)
                (generix.screenshot-overlay:present-selection-to-agent sel)
                (push-notification
                 :app-name "agentic"
                 :summary "Sent Screenshot to Agent"
                 :body (format nil "Region ~Dx~D dispatched"
                               (generix.screenshot-overlay:selection-width sel)
                               (generix.screenshot-overlay:selection-height sel))
                 :timeout-ms 4500))
              :on-dismiss #'reconcile-dismiss)
             ;; Prevent a button release from leaking to background windows after a press dismissed the overlay
             (when (and was-active (= d 1)
                        (not (generix.screenshot-overlay:screenshot-overlay-active-p ov)))
               (pushnew c (cancelled-buttons session)))
             (when (eq (generix.screenshot-overlay:screenshot-overlay-phase ov) :pill)
               (%set-cursor-shape-cached
                session
                (if (generix.screenshot-overlay:screenshot-overlay-hovered-button ov)
                    +hal-cursor-pointer+
                    +hal-cursor-default+)))))
          (:key
           (generix.screenshot-overlay:screenshot-overlay-handle-key
            ov b c d :on-dismiss #'reconcile-dismiss))
          ((:pointer-axis :gesture-swipe) nil)))
      t)))

(defun %dispatch-workspace-input (session kind a b c d mods)
  (let ((*active-session* session)
        (eng (session-engine session))
        (hud (session-hud session)))
    (when (eq kind :pointer-motion)
      (setf (%session-pointer-moved-p session) t))
    (when (route-screenshot-overlay-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (when (route-keymap-overlay-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (when (route-presentation-menu-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (when (route-desktop-menu-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (when (route-target-pick-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (when (route-overview-input session kind a b c d)
      (return-from %dispatch-workspace-input t))
    (let ((fp (session-front-panel session)))
      (when (and fp (not (generix.palette:meta-run-window))
                 (generix.front-panel::route-bar-input fp kind a b c d mods))
        (return-from %dispatch-workspace-input t))
      (when (and fp (eq kind :key))
        (setf (generix.front-panel::super-held-p fp)
              (if (member b '(#xffeb #xffec)) (not (zerop d)) (logtest c #x40))))
      (when (and fp (generix.front-panel::rename-target fp))
        (cond ((engine-locked-p eng) (end-activity-rename session fp))
              ((eq kind :key)
               (activity-rename-key session fp b c d)
               (return-from %dispatch-workspace-input t))
              ((and (eq kind :pointer-button) (= d 1))
               (end-activity-rename session fp)))))

    (when (and (menu-target session) (member kind '(:key :pointer-motion :pointer-button :pointer-axis)))
      (let ((entry (generix.tier1::%find-surface-entry eng (menu-target session))))
        (if (and entry (eq (engine-active-activity eng) (surface-entry-activity entry)))
            (window-menu-input session entry kind a b c d)
            (close-window-menu session)))
      (return-from %dispatch-workspace-input))
    (when (and (inspect-press session) (eq kind :pointer-motion))
      (destructuring-bind (sid x y) (inspect-press session)
        (when (> (max (abs (- a x)) (abs (- b y))) 4)
          (let ((entry (and sid (generix.tier1::%find-surface-entry eng sid))))
            (setf (inspect-press session) nil)
            (when entry (%begin-window-drag session entry :resize x y 273))
            (sync-input-grab session)))))
    (when (and (switcher-ids session) (member kind '(:pointer-button :pointer-axis :pointer-motion)))
      (return-from %dispatch-workspace-input))
    (case kind
      (:output-changed
       (sync-session-xwayland-scaling session)
       (close-desktop-menu session)
       (close-presentation-menu session)
       (close-keymap-overlay session)
       (generix.palette:meta-run-cancel-target-pick eng)
       (when (generix.screenshot-overlay:screenshot-overlay-active-p (session-screenshot-overlay session))
         (close-screenshot-overlay session :cancel-p t))
       (when (quit-confirmation-p session) (draw-quit-confirmation session))
       ;; Initial discovery runs before the session has allocated its chrome.
       (when (session-top-bar-canvas session)
         (%resize-top-bar session a)
         ;; The first layout pass ran before the new head owned its strip.
         (engine-reconfigure-surfaces eng)
         (%sync-backdrop session)
         (%sync-front-panel session :force t)
         (when (generix.overview:overview-visible-p (session-overview session))
           (%sync-overview session :force t))
         (%mark-all-native-dirty session)))
      (:surface-parked
       (let ((entry (generix.tier1::%find-surface-entry eng a)))
         (when entry (finish-parking session entry))))
      (:surface-request
       ;; a=sid, b=req-kind, c=flags, d=edges
       (let ((surf (generix.tier1::%find-surface-entry eng a)))
         (when surf
           (cond
             ((surface-parked-p surf)
              ;; Decline activation, move and resize. xdg-shell still requires
              ;; a configure response for fullscreen and maximize requests.
              (when (or (= b +hal-req-fullscreen+) (= b +hal-req-maximize+))
                (generix.tier1::configure-entry eng surf (surface-entry-width surf)
                                                (surface-entry-height surf) 0)))
             ((= b +hal-req-fullscreen+)
              (engine-set-fullscreen eng a (/= c 0))
              (%mark-all-native-dirty session))
             ((= b +hal-req-maximize+)
              (let ((saved (getf (surface-entry-ext surf) :before-maximize)))
                (cond ((and (plusp c) (null saved))
                       (engine-snap-window eng a :maximize :force-maximize-p t))
                      ((and (zerop c) saved)
                       (remf (surface-entry-ext surf) :before-maximize)
                       (destructuring-bind (floating x y w h) saved
                         (engine-set-floating eng a floating :x x :y y :width w :height h)))
                      (t (engine-reconfigure-surfaces eng)))
                ;; Hidden workspaces skip ordinary layout/configure until activation.
                ;; xdg-shell still needs a response to this request now.
                (unless (eq (surface-entry-activity surf) (engine-active-activity eng))
                  (let ((floating (surface-entry-floating-p surf)))
                    (generix.tier1::configure-entry eng surf
                      (if floating (surface-entry-float-width surf) (surface-entry-width surf))
                      (if floating (surface-entry-float-height surf) (surface-entry-height surf))
                      (cond ((plusp c) 13) (floating 9) (t 1))))))
              (%mark-all-native-dirty session))
             ((= b +hal-req-move+)
              (%begin-window-drag session surf :move (engine-pointer-x eng) (engine-pointer-y eng)))
             ((= b +hal-req-resize+)
              (%begin-window-drag session surf :resize (engine-pointer-x eng) (engine-pointer-y eng)))
             ((= b +hal-req-activate+)
              (unless (eq (surface-entry-activity surf) (engine-active-activity eng))
                (invoke-command 'switch-activity (surface-entry-activity surf)))
              (invoke-command 'focus-window surf))))))
      (:pointer-motion
       (cond
         ((engine-locked-p eng) nil)
         ((capture-window session)
          (let ((cwin (capture-window session))
                (generix.ui::*captured-target* (capture-target session)))
            (with-native-window-input-guard (session cwin :phase :input-pointer-motion
                                                     :motion-p t
                                                     :on-fault (cancel-ui-capture session))
              (window-handle-pointer-motion cwin eng a b))))
         ;; Pending tiled-titlebar drag: trigger auto-float move only after deliberate > 18px drag
         ((and (null (%session-drag-mode session))
               (%session-pending-drag-surf session)
               (> (+ (abs (- a (%session-pending-drag-px session)))
                     (abs (- b (%session-pending-drag-py session))))
                  18.0f0))
          (let ((ps (%session-pending-drag-surf session))
                (px (%session-pending-drag-px session))
                (py (%session-pending-drag-py session)))
            (setf (%session-pending-drag-surf session) nil)
            (%begin-window-drag session ps :move px py)))
         ((eq (%session-drag-mode session) :bsp-swap) nil)
         ;; Active interactive floating move/resize drag
         ((%session-drag-mode session)
          (let* ((sid (%session-drag-surface-id session))
                 (dx (- (truncate a) (truncate (%session-drag-start-px session))))
                 (dy (- (truncate b) (truncate (%session-drag-start-py session))))
                 (entry (if (eq (%session-drag-mode session) :move)
                            (engine-move-floating eng sid
                                                  (+ (%session-drag-orig-x session) dx)
                                                  (+ (%session-drag-orig-y session) dy))
                            (engine-resize-floating eng sid
                                                    (+ (%session-drag-orig-w session) dx)
                                                    (+ (%session-drag-orig-h session) dy)))))
            (when (and entry (eq (surface-entry-kind entry) :native)
                       (typep (surface-entry-peer entry) 'native-lisp-window))
              (setf (native-window-dirty-p (surface-entry-peer entry)) t))))
         (t
          (%update-mouse-doc-for-point session a b)
          (let ((surf (unless (%overlay-at-point session a b) (engine-surface-at-point eng a b))))
            (%change-hover-window session (and surf (eq (surface-entry-kind surf) :native) (surface-entry-peer surf)))
            ;; Live :SLOPPY focus-follows-mouse policy (configurable in Settings Studio!)
            (when (and surf
                       (eq (setting-value :focus-policy) :sloppy)
                       (not (hud-probe-mode-p hud))
                       (not (generix.palette:meta-run-window))
                       (/= (surface-entry-id surf) (engine-focused-surface-id eng)))
              (let ((old-foc (engine-focused-surface-id eng))
                    (new-foc (surface-entry-id surf)))
                (setf (engine-focused-surface-id eng) new-foc)
                (%sync-focus-to-backend session)
                (%mark-focus-transition-dirty session old-foc new-foc)))
            (cond
              ((hud-probe-mode-p hud)
               (let ((old-hl (engine-highlighted-surface-id eng))
                     (hl (if surf (surface-entry-id surf) +hal-handle-null+)))
                 (when (/= hl old-hl)
                   (setf (engine-highlighted-surface-id eng) hl)
                   (%mark-focus-transition-dirty session old-hl hl))))
              ((and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                    (typep (surface-entry-peer surf) 'native-lisp-window))
               (%foreign-strip-hover session nil 0 0)
               (let ((nw (surface-entry-peer surf)))
                 (with-native-window-input-guard (session nw :phase :input-pointer-motion :motion-p t)
                   (window-handle-pointer-motion nw eng a b))))
              (t
               (when *foreign-strip-providers*
                 (let ((lx (if surf (- (truncate a) (surface-entry-x surf)) 0))
                       (ly (if surf (- (truncate b) (surface-entry-y surf)) 0)))
                   (when (%foreign-strip-hover session surf lx ly)
                     (engine-mark-dirty eng))))
               (when (/= (engine-highlighted-surface-id eng) +hal-handle-null+)
                 (setf (engine-highlighted-surface-id eng) +hal-handle-null+)
                 (engine-mark-dirty eng))))))))
      (:pointer-axis
       (when (or (engine-locked-p eng) (capture-window session) (%overlay-at-point session (engine-pointer-x eng) (engine-pointer-y eng)))
         (return-from %dispatch-workspace-input nil))
       (let ((surf (engine-surface-at-point eng (engine-pointer-x eng) (engine-pointer-y eng))))
         (cond
           ((and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                 (typep (surface-entry-peer surf) 'native-lisp-window))
            (let ((nw (surface-entry-peer surf)))
              (when (with-native-window-input-guard (session nw :phase :input-pointer-axis :motion-p t)
                      (window-handle-scroll nw eng a b c))
                (engine-mark-dirty eng))))
           ((and surf (eq (surface-entry-kind surf) :foreign))
            (let ((lx (- (truncate (engine-pointer-x eng)) (surface-entry-x surf)))
                  (ly (- (truncate (engine-pointer-y eng)) (surface-entry-y surf))))
              (when (%foreign-strip-scroll session surf lx ly (normalize-scroll-steps b c))
                (engine-mark-dirty eng)))))))
      (:gesture-swipe
       (session-handle-gesture-swipe session a b c d mods))
      (:pointer-button
       (let ((super-p (logtest mods #x40)))
         (when (member c (cancelled-buttons session))
           (setf (cancelled-buttons session) (delete c (cancelled-buttons session)))
           (when (zerop d) (return-from %dispatch-workspace-input nil)))
         (cond
           ((engine-locked-p eng) nil)
           ((capture-window session)
            (when (and (= d 1) (/= c (capture-button session))) (pushnew c (cancelled-buttons session)))
            (when (and (zerop d) (= c (capture-button session)))
              (let ((cwin (capture-window session))
                    (generix.ui::*captured-target* (capture-target session)))
                (unwind-protect
                     (with-native-window-input-guard (session cwin :phase :input-pointer-button)
                       (window-handle-pointer-button cwin eng a b c d mods))
                  (cancel-ui-capture session :released t)))
              (%dispatch-workspace-input session :pointer-motion a b 0 0 mods)))
           ((and (inspect-press session) (= c 273) (zerop d))
            (destructuring-bind (sid x y) (inspect-press session)
              (declare (ignore sid))
              (setf (inspect-press session) nil)
              (sync-input-grab session)
              (inspect-at-point session x y)))
           ((zerop d)
            (if (or (%session-drag-mode session) (%session-pending-drag-surf session))
                (when (= c (drag-button session))
                  (when (and (eq (%session-drag-mode session) :bsp-swap)
                             (not (%overlay-at-point session a b)))
                    (let ((target (engine-surface-at-point eng a b)))
                      (when (and target (engine-bsp-swap-windows eng (%session-drag-surface-id session)
                                                                 (surface-entry-id target)))
                        (%trigger-bsp-swap-flash session target))))
                  (%end-window-drag session))
                (unless (%overlay-at-point session a b)
                  (let ((surf (engine-surface-at-point eng a b)))
                    (when (and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native))
                      (%send-window-button session (surface-entry-peer surf) a b c d mods))))))
           ((%session-drag-mode session) nil)
           ;; Meta-Run strict modal focus lock: clicks outside dismiss immediately; clicks inside stay in Meta-Run.
           ((and (= d 1) (generix.palette:meta-run-window))
            (let* ((mr (generix.palette:meta-run-window))
                   (me (window-entry mr))
                   (mx (surface-entry-x me))
                   (my (surface-entry-y me))
                   (mw (surface-entry-width me))
                   (mh (surface-entry-height me)))
              (if (and (<= mx a) (< a (+ mx mw)) (<= my b) (< b (+ my mh)))
                  (let ((old-foc (engine-focused-surface-id eng))
                        (new-foc (surface-entry-id me)))
                    (setf (engine-focused-surface-id eng) new-foc)
                    (%sync-focus-to-backend session)
                    (%send-window-button session mr a b c d mods)
                    (if (/= old-foc new-foc)
                        (%mark-focus-transition-dirty session old-foc new-foc)
                        (%mark-single-window-dirty session mr :preserve-damage-p t)))
                  (progn
                    (pushnew c (cancelled-buttons session))
                    (generix.palette:meta-run-close-if-open (native-window-app mr))
                    (sync-input-grab session)
                    (%mark-bar-dirty session)))))
           ((and (= d 1) (member c '(272 273)) (hud-probe-mode-p hud))
            (pushnew c (cancelled-buttons session))
            (inspect-at-point session a b))
           ;; Super-drag swaps BSP tiles on release or moves a floating window.
           ((and (= d 1) (= c 272) super-p)
            (let ((surf (unless (%overlay-at-point session a b) (engine-surface-at-point eng a b))))
              (when surf
                (if (and (eq :bsp (engine-output-layout-mode eng (surface-entry-output-id surf)))
                         (not (surface-entry-floating-p surf))
                         (not (fullscreen-at-point eng a b)))
                    (progn
                      (setf (drag-button session) c (%session-drag-mode session) :bsp-swap
                            (%session-drag-surface-id session) (surface-entry-id surf))
                      (invoke-command 'focus-window surf)
                      (sync-input-grab session))
                    (%begin-window-drag session surf :move a b)))))
           ;; Disambiguate inspection from the existing Super+right drag-to-resize gesture.
           ((and (= d 1) (= c 273) super-p)
            (let ((surf (unless (%overlay-at-point session a b)
                          (engine-surface-at-point eng a b))))
              (setf (inspect-press session) (list (and surf (surface-entry-id surf)) a b))
              (sync-input-grab session)))
           ((and (member c '(273 274)) (= d 1))
            (let* ((overlay (%overlay-at-point session a b))
                   (tab (and overlay (%hit-test-boxes *tab-bar-hit-boxes* a b))))
              (cond ((and (= c 274) tab (eq tab overlay))
                     (let* ((obj (presentation-box-object tab))
                            (surf (if (and (consp obj) (eq (car obj) :tab-close)) (cdr obj) obj)))
                       (when (typep surf 'surface-entry)
                         (invoke-command 'toggle-floating surf))))
                    ((and (= c 273) overlay (eq (presentation-box-ptype overlay) 'desktop-activity))
                     (rename-current-activity (presentation-box-object overlay)))
                    ((and (= c 274) overlay (eq (presentation-box-ptype overlay) 'desktop-activity))
                     (let ((activity (engine-find-activity eng (presentation-box-object overlay))))
                       (when activity
                         (%presentation-action session activity 'desktop-activity (presentation-box-label overlay)
                                               :splice))))
                    ((or overlay (hud-probe-mode-p hud)) nil)
                    (t (let ((surf (engine-surface-at-point eng a b)))
                         (when (and (null surf) (= c 273) (backdrop-menu-allowed-p session a b))
                           (open-desktop-menu session a b))
                         (when (and surf (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native))
                           (%send-window-button session (surface-entry-peer surf) a b c d mods))
                         (when (and surf (eq (surface-entry-kind surf) :foreign))
                           (let ((lx (- (truncate a) (surface-entry-x surf)))
                                 (ly (- (truncate b) (surface-entry-y surf))))
                             (when (%foreign-strip-click session surf lx ly c mods)
                               (engine-mark-dirty eng)))))))))
           ;; Standard Left-click
           ((and (= c 272) (= d 1) (not (engine-locked-p eng)))
            (let ((box (%overlay-at-point session a b))
                  (fp (session-front-panel session)))
              (cond
                (box
                 (when (and fp (or (member box *top-bar-hit-boxes*) (member box *tab-bar-hit-boxes*)))
                   (front-panel-close-drawers fp))
                 (unless (and fp (member box *top-bar-hit-boxes*)
                              (let* ((fp::*extra-strip* (fp::extra-strip-at fp a b))
                                     (r (fp::strip-rect eng)))
                                (generix.bar-widgets:top-bar-widgets-handle-click
                                 fp (- a (aref r 0)) (- b (aref r 1)) c)))
                   (when (functionp (presentation-box-action-fn box))
                     (funcall (presentation-box-action-fn box) nil eng)))
                 (%mark-bar-dirty session))
                (t
                 (when fp (front-panel-close-drawers fp))
                 (let ((surf (engine-surface-at-point eng a b)))
                   (when surf
                     ;; Click-to-raise any floating window
                     (when (surface-entry-floating-p surf)
                       (engine-raise-window eng (surface-entry-id surf)))
                     (let ((old-foc (engine-focused-surface-id eng))
                           (new-foc (surface-entry-id surf)))
                       (cond
                         ((and (not (surface-shaded-p surf)) (eq (surface-entry-kind surf) :native)
                               (typep (surface-entry-peer surf) 'native-lisp-window))
                          (let* ((nw (surface-entry-peer surf))
                                 (box (native-window-hit-test nw a b))
                                 (on-titlebar-p (and (null box)
                                                     (generix.theme:show-window-titlebars-p)
                                                     (/= (engine-fullscreen-surface-id eng) new-foc)
                                                     (< (- (floor b) (surface-entry-y surf))
                                                        (nth-value 1 (frame-content-geometry
                                                                      (active-theme) (surface-entry-width surf)
                                                                      (surface-entry-height surf)))))))
                            (setf (engine-focused-surface-id eng) new-foc)
                            (%sync-focus-to-backend session)
                            (cond
                              ((and on-titlebar-p (double-title-click-p session surf a b))
                               (invoke-command 'toggle-shade-window surf))
                              ((and on-titlebar-p (surface-entry-floating-p surf))
                               (%begin-window-drag session surf :move a b))
                              (on-titlebar-p
                               (setf (drag-button session) c
                                     (%session-pending-drag-surf session) surf
                                     (%session-pending-drag-px session) (float a 1.0f0)
                                     (%session-pending-drag-py session) (float b 1.0f0))
                               (if (/= old-foc new-foc)
                                   (%mark-focus-transition-dirty session old-foc new-foc)
                                   (%mark-bar-dirty session)))
                              (t
                               (%send-window-button session nw a b c d mods)
                               (cond
                                 ((/= old-foc new-foc)
                                  (%mark-focus-transition-dirty session old-foc new-foc))
                                 ((not (typep (native-window-app nw) 'generix.ui:ui-window-app))
                                  (%mark-single-window-dirty session nw :preserve-damage-p t))
                                 (t
                                  (engine-mark-dirty eng)))))))
                         (t
                          ;; Foreign Wayland client with unified 5px Motif SSD frame!
                          (let* ((lx (- (truncate a) (surface-entry-x surf)))
                                 (ly (- (truncate b) (surface-entry-y surf)))
                                 (strip-handled-p (%foreign-strip-click session surf lx ly c mods))
                                 (title-p (and (not strip-handled-p)
                                               (/= (engine-fullscreen-surface-id eng) new-foc)
                                               (or (and (surface-shaded-p surf)
                                                        (< ly (surface-visible-height surf)))
                                                   (and (generix.theme:show-window-titlebars-p)
                                                        (not (surface-client-decorated-p surf))
                                                        (< ly (engine-foreign-inset-top eng))))))
                                 (gadget (and title-p (frame-gadget-at surf lx ly))))
                            ;; Unfocus native Listener prompt when clicking a Wayland client
                            (%disarm-key-repeat session)
                            (let ((lwin (session-listener-win session)))
                              (when (and lwin (listener-app-focused-p (native-window-app lwin)))
                                (setf (listener-app-focused-p (native-window-app lwin)) nil)
                                (%mark-single-window-dirty session lwin)))
                            (setf (engine-focused-surface-id eng) new-foc)
                            (%sync-focus-to-backend session)
                            (cond
                              (strip-handled-p
                               (if (/= old-foc new-foc)
                                   (%mark-focus-transition-dirty session old-foc new-foc)
                                   (engine-mark-dirty eng)))
                              ((eq gadget :close)
                               (invoke-command 'close-window surf))
                              ((eq gadget :zoom)
                               (invoke-command (if (surface-shaded-p surf) 'toggle-shade-window 'toggle-floating) surf))
                              ((eq gadget :menu) (open-window-menu surf))
                              ((and title-p (double-title-click-p session surf a b))
                               (invoke-command 'toggle-shade-window surf))
                              ((and title-p (surface-entry-floating-p surf))
                               (%begin-window-drag session surf :move a b))
                              (title-p
                               (setf (drag-button session) c
                                     (%session-pending-drag-surf session) surf
                                     (%session-pending-drag-px session) (float a 1.0f0)
                                     (%session-pending-drag-py session) (float b 1.0f0))
                               (if (/= old-foc new-foc)
                                   (%mark-focus-transition-dirty session old-foc new-foc)
                                   (%mark-single-window-dirty session surf)))
                              (t
                               (cond
                                 ((/= old-foc new-foc)
                                  (%mark-focus-transition-dirty session old-foc new-foc))
                                 ((surface-entry-floating-p surf)
                                  (engine-mark-dirty eng))))))))))))))))))
      (:key
       (cond
         ;; While locked, consume ALL keys directly in the lock screen dialog
         ((engine-locked-p eng)
          (when (= d +hal-key-pressed+)
            (cond
              ((or (= b #xFF0D) (= b #xFF8D)) ;; Return or keypad Enter
               (let ((expected (or (setting-value :lock-passphrase) "")))
                 (if (or (zerop (length expected))
                         (string= (%session-lock-input session) expected))
                     (invoke-command 'unlock-session nil)
                     (setf (%session-lock-input session) ""
                           (%session-lock-status session) "Incorrect passphrase — try again."
                           (%session-lock-dirty-p session) t))))
              ((= b #xFF08) ;; BackSpace
               (let ((in (%session-lock-input session)))
                 (when (> (length in) 0)
                   (setf (%session-lock-input session) (subseq in 0 (1- (length in)))
                         (%session-lock-dirty-p session) t))))
              ((= b #xFF1B) ;; Esc clears typed input
               (setf (%session-lock-input session) ""
                     (%session-lock-status session) ""
                     (%session-lock-dirty-p session) t))
              ((not (logtest c #x44))
               (let ((char (keysym-character b)))
                 (when char
                   (setf (%session-lock-input session)
                         (concatenate 'string (%session-lock-input session) (string char))
                         (%session-lock-status session) ""
                         (%session-lock-dirty-p session) t)))))))
         ((and (hud-probe-mode-p hud) (= b #xff1b))
          (when (= d +hal-key-pressed+) (set-inspection-mode session nil)))
         ((and (not (generix.palette:meta-run-window))
               (or (= d +hal-key-pressed+) (= d +hal-key-repeat+)) (member b '(#xff09 #xfe20)) (logtest c #x08))
          (cycle-switcher session (logtest c 1)))
         ((switcher-ids session)
          (cond ((and (= d +hal-key-released+) (member b '(#xffe9 #xffea))) (finish-switcher session t))
                ((and (= d +hal-key-pressed+) (= b #xff1b)) (finish-switcher session nil))))
         ;; Only the global toggle and quit chords bypass Meta-Run. It owns
         ;; Escape so Atlas can collapse before the next Escape closes the dialog.
         ((generix.palette:meta-run-window)
          (let ((mr (generix.palette:meta-run-window)))
            (cond
              ((= d +hal-key-released+)
               (when (and (%session-repeat-active-p session)
                          (= a (%session-repeat-kc session)))
                 (%disarm-key-repeat session))
               (with-native-window-input-guard (session mr :phase :input-key)
                 (window-handle-key mr eng a b c d)))
              ((= d +hal-key-pressed+)
               (%disarm-key-repeat session)
               (cond
                 ((%meta-run-allowed-global-chord-p b c)
                  (%handle-global-chord session b c))
                 ((= b #xFF1B)
                  (with-native-window-input-guard (session mr :phase :input-key)
                    (window-handle-key mr eng a b c d))
                  (sync-input-grab session)
                  (%mark-bar-dirty session))
                 (t
                  (setf (engine-focused-surface-id eng) (surface-entry-id (window-entry mr)))
                  (%dispatch-native-key-press session mr a b c)))))))
         ((= d +hal-key-released+)
          (when (and (%session-repeat-active-p session)
                     (= a (%session-repeat-kc session)))
            (%disarm-key-repeat session))
          (let* ((entry (focused-entry eng)) (win (and entry (surface-entry-peer entry))))
            (when (typep win 'native-lisp-window)
              (with-native-window-input-guard (session win :phase :input-key)
                (window-handle-key win eng a b c d)))))
         ((= d +hal-key-pressed+)
          (let* ((foc (focused-entry eng))
                 (foc-nw (and foc (not (surface-shaded-p foc)) (eq (surface-entry-kind foc) :native)
                              (typep (surface-entry-peer foc) 'native-lisp-window)
                              (surface-entry-peer foc)))
                 (capturing-p (and foc-nw
                                   (with-native-window-input-guard (session foc-nw :phase :input-key)
                                     (app-capturing-chords-p (native-window-app foc-nw))))))
            (%disarm-key-repeat session)
            (if capturing-p
                ;; Press-to-rebind capture intercepts ALL chords (including Super+...) before *global-keymap*!
                (when (with-native-window-input-guard (session foc-nw :phase :input-key)
                        (window-handle-key foc-nw eng a b c d))
                  (%mark-single-window-dirty session foc-nw :preserve-damage-p t)
                  (%mark-bar-dirty session))
                (or (%handle-global-chord session b c a)
                    (when (and foc-nw (%dispatch-native-key-press session foc-nw a b c))
                      (unless (typep (native-window-app foc-nw) 'generix.ui:ui-window-app)
                        (%mark-single-window-dirty session foc-nw :preserve-damage-p t))
                      t))))))))))

(defun %handle-session-input-body (session kind a b c d e)
  (when (member kind '(:key :pointer-motion :pointer-button :pointer-axis :gesture-swipe))
    (setf (session-last-input session) (get-internal-real-time))
    ;; Keep the HAL pointer grab through the matching release, including
    ;; over a foreign client. A second press recovers from a lost release.
    (when (and (eq kind :pointer-button) (eql c (session-wake-button session)))
      (setf (session-wake-button session) nil)
      (sync-input-grab session)
      (when (zerop d) (return-from %handle-session-input-body t)))
    (when (and (eq kind :key) (eql a (session-wake-key session)))
      (unless (= d +hal-key-repeat+) (setf (session-wake-key session) nil))
      (unless (= d +hal-key-pressed+) (return-from %handle-session-input-body t)))
    (when (session-screensaver session)
      (%screensaver-input session kind a c d)
      (return-from %handle-session-input-body t)))
  ;; Pair by physical key before routing a release to a new modal or window.
  (when (and (eq kind :key) (gethash a (session-mapped-keys session)))
    (cond ((= d +hal-key-released+)
           (%release-mapped-key session a)
           (return-from %handle-session-input-body t))
          ;; Recover after a lost release (e.g. keyboard unplugged).
          ((= d +hal-key-pressed+) (remhash a (session-mapped-keys session)))))
  (when (and (quit-confirmation-p session)
             (member kind '(:key :pointer-button :pointer-motion :pointer-axis :gesture-swipe)))
    (let ((*active-session* session))
      (quit-confirmation-input session kind a b c d))
    (return-from %handle-session-input-body t))
  (if (eq (session-workspace-mode session) :workspace)
      (%handle-workspace-input session kind a b c d e)
      ;; Legacy M1 bottom-HUD mode
      (let ((*active-session* session)
            (eng (session-engine session))
            (hud (session-hud session)))
        (case kind
          (:pointer-motion
           (hud-handle-pointer-motion hud eng a b))
          (:pointer-button
           (when (and (= c 272) (= d 1))
             (hud-handle-click hud eng a b)))
          (:key
           (when (= d +hal-key-pressed+)
             (cond
               ((%handle-global-chord session b c) t)
               ((hud-listener-focused-p hud)
                (cond
                  ((= b #xFF1B)
                   (setf (hud-listener-focused-p hud) nil
                         (hud-dirty-p hud) t)
                   (backend-set-input-grab (engine-backend eng) +hal-grab-none+))
                  ((= b #xFF0D)
                   (session-eval-listener-input session))
                  ((= b #xFF08)
                   (let ((buf (hud-input-buffer hud)))
                     (when (> (length buf) 0)
                       (setf (hud-input-buffer hud) (subseq buf 0 (1- (length buf)))
                             (hud-dirty-p hud) t))))
                  ((and (>= b #x20) (<= b #x7E))
                   (setf (hud-input-buffer hud)
                         (concatenate 'string (hud-input-buffer hud) (string (code-char b)))
                         (hud-dirty-p hud) t)))))))))))

(defun %handle-session-input (session kind a b c d &optional (e 0))
  "Dispatch one HAL input/workspace event inside a per-event fault guard so a single
failing event never aborts ENGINE-DRAIN-EVENTS or stalls remaining queued input (0 B healthy path)."
  (let ((faulted-cond nil))
    (block done
      (flet ((on-error (c)
               (unless (typep c 'sb-sys:interactive-interrupt)
                 (when (%session-fault-recordable-p session)
                   (ignore-errors (record-compositor-incident session c :input)))
                 (setf faulted-cond c)
                 (return-from done nil))))
        (declare (dynamic-extent #'on-error))
        (handler-bind ((error #'on-error))
          (return-from %handle-session-input
            (%handle-session-input-body session kind a b c d e)))))
    (when faulted-cond
      (ignore-errors (cancel-ui-capture session))
      (%disarm-key-repeat session)
      (%end-window-drag session)
      (%report-session-fault session faulted-cond :phase :input))
    nil))
