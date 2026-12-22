;;;; A single Workbench rail entry. Reparent the actual transport widgets
;;;; so that detaching never reopens a player, monitor or browser.
(in-package #:generix.lispamp)

(defvar generix.workbench::*shader-playground-requested* nil)
(defvar *editing-visual* nil)
(defvar *music-frames* (make-hash-table :test #'eq :weakness :key))
(defvar *player-owners* (make-hash-table :test #'eq :weakness :key))
(defstruct music-frame workbench pages header player dock deck (page :player) active)

(defclass player-frame (ui-vstack)
  ((frame :initarg :frame :reader containing-frame))
  (:default-initargs :focusable-p t :weight 1 :padding 0 :gap 4 :min-w 620 :min-h 260))

(defmethod ui-handle-key ((n player-frame) kc ks mods state)
  (declare (ignore kc))
  (let ((deck (music-frame-deck (containing-frame n))))
    (when deck (deck-key deck ks mods state))))

(declaim (ftype function select-page dock-player detach-player choose-deck))

(defun edit-patch (app)
  (let ((scene (visuals-scene (rack app))))
    (handler-case
        (if *patch-editor* (funcall *patch-editor* (and (patch-scene-p scene) (patch-scene-key scene)) app)
            (message-line app "Install Afterimage to edit patches."))
      (error (e) (message-line app (princ-to-string e))))))

(defun player-location (f)
  (let ((deck (music-frame-deck f)))
    (when (and deck (not (closed-p deck)))
      (if (eq (gethash (music-frame-workbench f) *embedded-players*) deck)
          :embedded :floating))))

(defun refresh-dock (f)
  (let ((button (music-frame-dock f)))
    (when button
      (setf (ui-label-text button)
            (case (player-location f)
              (:floating "Dock player") (:embedded "Detach player") (t "Open player"))))))

(defun empty-slot (f)
  (let ((wb (music-frame-workbench f)))
    (ui-rebuild-children (music-frame-player f)
      (if (eq :floating (player-location f))
          (list
           (ui-lbl "LispAmp is open in its own window." :font :mono-bold)
           (row (ui-btn "Dock here" (lambda () (dock-player f)) :id :dock-here :primary t)
                (ui-btn "Show player" (lambda ()
                                         (let ((win (app-window (music-frame-deck f))))
                                           (when win (session:reveal-window win)))))))
          (list (ui-btn "Open player" (lambda () (select-page wb :player)) :id :start-player))))
    (refresh-dock f)))

(defun player-closed (app)
  (let ((f (gethash app *player-owners*)))
    (when f
      (remhash app *player-owners*)
      (remhash (music-frame-workbench f) *embedded-players*)
      (setf (music-frame-deck f) nil)
      (empty-slot f))))

(defun own-player (f app)
  (setf (music-frame-deck f) app (gethash app *player-owners*) f))

(defun transfer-player (deck destination)
  ;; Destroy the quad associated with the old native surface. The program,
  ;; stream, spectrum, playlist and persistent settings remain on the deck.
  (when (inline-visual-p deck) (suspend-inline deck))
  ;; The player lives inside a vertical stack in Workbench. Let the
  ;; transport take its full share so GLisp gets all remaining height.
  (setf (ui-weight (widget deck :main)) 1)
  (ui-attach destination (widget deck :main))
  (ui-attach destination (widget deck :mini))
  (when (inline-visual-p deck)
    (shader-view-mark-dirty (visuals-view (rack deck))))
  (ui-invalidate destination :layout t))

(defun dock-player (f)
  (let* ((wb (music-frame-workbench f)) (app (music-frame-deck f))
         (win (and app (app-window app))) (slot (music-frame-player f)))
    (when (and app (not (closed-p app)))
      (unless (eq :embedded (player-location f))
        (when (win:native-window-live-p win)
          (let ((*docking* app))
            (invoke-command 'close-window-without-parking (win:window-entry win))))
        (when (win:native-window-live-p win) (error "Could not release the floating window."))
        (setf (gethash wb *embedded-players*) app (shade-geometry app) nil (full-height app) nil)
        (ui-rebuild-children slot nil)
        (transfer-player app slot))
      (setf (dormant-p app) nil)
      (refresh-dock f)
      (sync-monitor app)
      (when (eq :player (music-frame-page f)) (ui-focus (ui-app-root wb) slot))
      app)))

(defun float-player (app)
  (let* ((s session:*active-session*) (engine (session:session-engine s))
         (win (win:make-native-lisp-window engine app :title "LispAmp | Audio Deck"
                :app-id "lispamp" :activity (wm:engine-active-activity engine))))
    (push win (session:session-native-windows s))
    (setf (dormant-p app) nil)
    (transfer-player app (ui-app-root app))
    (wm:engine-set-floating engine (wm:surface-entry-id (win:window-entry win)) t
                            :width (max 640 (min 924 (- (wm:engine-output-width engine) 32)))
                            :height (if (or (drawer-p app) (inline-visual-p app)) 600 360) :y 62)
    (when (shaded-p app) (resize-deck app t))
    (sync-monitor app)
    (session:reveal-window win)))

(defun detach-player (f)
  (when (and session:*active-session* (eq :embedded (player-location f)))
    (let ((app (music-frame-deck f)) (wb (music-frame-workbench f)))
      (remhash wb *embedded-players*)
      (unwind-protect (float-player app)
        (if (app-window app) (empty-slot f) (dock-player f))))))

(defun choose-deck (f)
  (or (and (player-location f) (music-frame-deck f))
      (let ((existing (active-deck)))
        (cond ((and existing (not (gethash existing *player-owners*)))
               (own-player f existing)
               (empty-slot f)
               existing)
              (t
               (own-player f (make-instance 'lispamp-app :auto-select-p (null *initial-backend*)
                              :backend (or *initial-backend* (make-instance 'nyxt-ytm-backend))))
               (dock-player f))))))

(defun set-embedded-visibility (f visible)
  (let ((app (gethash (music-frame-workbench f) *embedded-players*)))
    (when (and app (not (eq (dormant-p app) (not visible))))
      (setf (dormant-p app) (not visible) (deck-focused-p app) nil)
      (when (inline-visual-p app)
        (if visible (shader-view-mark-dirty (visuals-view (rack app))) (suspend-inline app)))
      (sync-monitor app))))

(defun leave-workspace (wb)
  (let ((f (gethash wb *music-frames*)))
    (when f
      (case (music-frame-page f)
        (:remix (leave-remix wb))
        (:backdrop (let ((state (generix.workbench::%get-shader-state wb)))
                     (when state
                       (destroy-shader-view (generix.workbench::shader-playground-state-preview state))))))
      (set-embedded-visibility f nil)
      (setf (music-frame-active f) nil))))

(defun close-workspace (wb)
  (let* ((f (gethash wb *music-frames*))
         (app (and f (music-frame-deck f))))
    (when app
      (remhash app *player-owners*)
      (when (eq :embedded (player-location f))
        (remhash wb *embedded-players*)
        (win:app-window-closing app nil)))
    (remhash wb *music-frames*)
    (remhash wb *remixes*)))

(defun draft-changed-p (r)
  (and r (remix-original r)
       (or (not (equal (remix-source r) (scene-source (remix-original r))))
           (not (equalp (settings-for (view-controls (remix-preview r)))
                        (scene-settings (remix-original r)))))))

(defun select-page (wb page)
  (let ((f (gethash wb *music-frames*)))
    (when f
      (unless (eq page (music-frame-page f)) (leave-workspace wb))
      (setf (music-frame-page f) page (music-frame-active f) t
            (ui-selected-index (music-frame-pages f)) (ecase page (:player 0) (:remix 1) (:backdrop 2)))
      (ecase page
        (:player
         (choose-deck f)
         (set-embedded-visibility f t)
         (ui-focus (ui-app-root wb) (music-frame-player f)))
        (:remix
         (let* ((r (gethash wb *remixes*)) (app (choose-deck f)))
           (set-embedded-visibility f nil)
           (cond (*editing-visual*
                  (if (draft-changed-p r)
                      (progn (enter-remix wb) (remix-message r "Draft preserved  |  Load deck to replace it"))
                      (load-remix wb *editing-visual*)))
                 ((and (remix-original r)
                       (or (eq app (view-deck (remix-preview r))) (draft-changed-p r)))
                  (enter-remix wb))
                 ((patch-scene-p (visuals-scene (rack app)))
                  (remix-message r "Use Afterimage to edit a patch. Choose a LispAmp scene for Remix."))
                 (t (load-remix wb app)))))
        (:backdrop (generix.workbench::enter-shaders-mode wb)))
      (refresh-dock f)
      (ui-invalidate (ui-app-root wb) :layout t)
      page)))

(defun enter-workspace (wb)
  (let ((f (gethash wb *music-frames*)))
    (when (and f (not *editing-visual*))
      (select-page wb (if generix.workbench::*shader-playground-requested*
                          :backdrop (music-frame-page f))))))

(defun poll-workspace (wb)
  (let ((f (gethash wb *music-frames*)))
    (when f
      (unless (music-frame-active f) (enter-workspace wb))
      (case (music-frame-page f)
        (:backdrop (generix.workbench::poll-shaders-state wb))
        (:remix (resume-remix wb))))))

(defun show-hosted-player (win)
  (session:reveal-window win)
  (let ((wb (win:native-window-app win)))
    (generix.workbench:select-mode wb :shaders)
    (select-page wb :player))
  win)

(defun take-old-pane (wb mode part)
  ;; A hot upgrade may encounter an open shader draft in either former
  ;; rail entry. Keep the actual editor, undo history, selection and view.
  (let* ((old (find mode (generix.workbench::published-modes wb) :key #'generix.workbench:extension-id))
         (views (and old (gethash old (generix.workbench::extension-views wb))))
         (frame (nth part views)))
    (when (typep frame 'generix.workbench::extension-frame)
      (let ((content (first (ui-children frame))))
        (when content (ui-detach content) content)))))

(defun tools-page (tools content)
  (make-instance 'ui-vstack :padding 0 :gap 4 :weight 1 :children (list tools content)))

(defun workspace-body (wb)
  (let ((f (gethash wb *music-frames*)))
    (when f
      (let ((body (music-frame-pages f)))
        (ui-detach body)
        (return-from workspace-body body))))
  (let* ((f (make-music-frame :workbench wb
               :page (if (and (generix.workbench::%get-shader-state wb)
                              (or (eq :shaders (generix.workbench:workbench-mode wb))
                                  (eq :shaders (generix.workbench::workbench-split-mode wb))))
                         :backdrop :player)))
         (slot (make-instance 'player-frame :frame f :id :amp-player))
         (player (make-instance 'ui-scroll-view :weight 1 :auto-hide-p t :children (list slot)))
         (remix (or (and (gethash wb *remixes*) (take-old-pane wb :amp-shaders 0)) (build-remix wb)))
         (backdrop (or (and (generix.workbench::%get-shader-state wb) (take-old-pane wb :shaders 0))
                       (generix.workbench::build-shaders-body wb)))
         (header (or (take-old-pane wb :shaders 1) (generix.workbench::build-shaders-header wb)))
         (pages (make-instance 'ui-deck :weight 1 :id :amp-pages :selected-index 0
                  :children (list player (tools-page (remix-header wb) remix)
                                   (tools-page header backdrop)))))
    (setf (gethash wb *music-frames*) f (music-frame-player f) slot (music-frame-pages f) pages)
    pages))

(defun workspace-tools (wb)
  (let ((f (gethash wb *music-frames*)))
    (when (music-frame-header f)
      (let ((node (music-frame-header f))) (ui-detach node) (return-from workspace-tools node)))
    (labels ((tab (page text id)
               (ui-btn text (lambda () (select-page wb page)) :id id
                       :active-fn (lambda () (eq (music-frame-page f) page))))
             (toggle ()
               (case (player-location f)
                 (:floating (dock-player f) (select-page wb :player))
                 (:embedded (detach-player f))
                 (t (select-page wb :player)))))
      (setf (music-frame-dock f) (ui-btn "Open player" #'toggle :id :dock-player))
      (setf (music-frame-header f)
            (row (tab :player "Player" :player-page)
                 (tab :remix "Remix" :remix-page)
                 (tab :backdrop "Backdrop" :backdrop-page)
                 (music-frame-dock f)
                 (ui-btn "Afterimage" (lambda ()
                                        (if *patch-editor* (funcall *patch-editor* nil)
                                            (generix.workbench::status wb "Install Afterimage to use the patch editor.")))
                         :id :open-afterimage))))))

(defun edit-visual (app)
  (let* ((state (rack app)) (win (visuals-window state)))
    (when (and win (visual-fullscreen-p win)) (toggle-visual-fullscreen app))
    (when (patch-scene-p (visuals-scene state)) (return-from edit-visual (edit-patch app)))
    (let* ((*editing-visual* app)
           (window (invoke-command 'generix.workbench:pop-out-super-workbench nil))
           (wb (and window (win:native-window-app window))) (r (gethash wb *remixes*)))
      (when r
        (generix.workbench:select-mode wb :shaders)
        (select-page wb :remix)
        r))))

(defun install-workspace ()
  ;; Override the built-in descriptor. The original command, Ctrl+8,
  ;; sidebar pins and saved split configurations still use its stable ID.
  (let ((mode (generix.workbench:find-workbench-mode :shaders)))
    (generix.workbench:define-workbench-mode (generix.workbench:extension-id mode)
      :label "LispAmp" :order (generix.workbench:extension-order mode)
      :key-chord (generix.workbench::extension-key-chord mode)
      :icon (generix.workbench:workbench-mode-icon mode)
      :description "LispAmp | Player, visualizer remixes and desktop backdrops"
      :body-builder #'workspace-body :header-builder #'workspace-tools
      :on-enter #'enter-workspace :on-leave #'leave-workspace :poll-fn #'poll-workspace))
  (when (generix.workbench:find-workbench-mode :amp-shaders)
    (let ((active (loop for wb being the hash-keys of *music-frames*
                        when (eq :amp-shaders (generix.workbench:workbench-mode wb)) collect wb)))
      (generix.workbench:remove-workbench-mode :amp-shaders)
      (dolist (wb active)
        (setf (music-frame-page (gethash wb *music-frames*)) :remix)
        (generix.workbench:select-mode wb :shaders)))))

(install-workspace)
(when session:*active-session*
  (dolist (window (session:session-native-windows session:*active-session*))
    (let ((app (hosted-deck window)))
      (when app
        (upgrade-visual-tools app)
        (when (and (gethash app *player-owners*) (not (app-window app)))
          (setf (ui-weight (widget app :main)) 1)
          (ui-invalidate (widget app :main) :layout t))))))
