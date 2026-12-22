;;;; The lifetime of a window is shorter than the lifetime of a job. Session
;;;; pollers own completions and readiness checks even while Epoch is closed.
(in-package #:generix.epoch)

(defun trial-banner (app)
  (let* ((trial (ledger app :trial)) (os (os-selection app :trial-p))
         (next-login (pending-login-trial-p app))
         (next-boot (and os (ledger app :os-snapshot)
                         (not (equal os (ledger app :os-snapshot)))))
         (note (host-update-note app)))
    (when (or trial os note)
      (ui-col :padding 0 :gap 3
        (when (or trial os)
          (ui-row :padding 0 :gap 6
            (when trial
              (let ((label (if next-login
                               (format nil "Desktop trial  ~A  ·  Sign out and back in  ·  Fallback ~A"
                                       trial (or (ledger app :known-good) "—"))
                               (format nil "Desktop trial  ~A  ·  Fallback ~A"
                                       trial (or (ledger app :known-good) "—")))))
                (make-instance 'alert-banner :id :trial-banner :label label :role :warn
                               :weight 1 :tooltip label
                               :on-click (lambda () (guarded app (lambda () (show-page app :local :desktop trial)))))))
            (when os
              (let ((label (if next-boot
                               (format nil "OS trial  ~A  ·  Reboot to try  ·  Fallback ~A"
                                       os (or (os-selection app :known-good-p) "—"))
                               (format nil "OS trial  ~A  ·  Fallback ~A"
                                       os (or (os-selection app :known-good-p) "—")))))
                (make-instance 'alert-banner :id :os-banner :label label :role :warn
                               :weight 1 :tooltip label
                               :on-click (lambda () (guarded app (lambda () (show-page app :os :boot os)))))))))
        (when note
          (ui-well :padding 4 :gap 0
            (make-instance 'ui-wrapped-label :id :host-update-banner :text note
                           :font :mono-small :color-role :ok :tooltip note)))))))

(defun browser (app)
  (ecase (epoch-view app)
    (:map (map-page app))
    (:local (local-page app))
    (:herbarium (registry-page app))
    (:packages (packages-page app))
    (:os (os-page app))
    (:transfer (transfer-page app))
    (:activity (history-page app))))

(defun refresh-view (app)
  (case (epoch-view app)
    (:herbarium (fetch-index app :reload t))
    (:packages (fetch-packages app :reload t))
    (otherwise (epoch-refresh app)))
  (rebuild app))

(defun footer (app)
  (let ((text (message app)))
    (ui-status-bar :padding 3 :gap 6
      (ui-lbl (cond (world::*pending-job* "WORKING") ((loading app) "READING")
                    ((problem-p app) "ERROR") (t "EPOCH"))
              :color-role (if (problem-p app) :err :accent) :font :mono-small)
      (ui-lbl text :tooltip text :font :mono-small :color-role (when (problem-p app) :err)
              :shrink-p t :weight 1)
      (action app :refresh "Refresh" (lambda () (refresh-view app))
              :enabled (not (or world::*pending-job* (loading app))))
      (action app :details "Details" (lambda () (show-page app :activity)))
      (action app :help "?" (lambda () (toggle-guide app)) :hint "Keyboard shortcuts and guide"
              :enabled (not (or *active-approval* (pending-plan app)))))))

(defun rebuild (app)
  (unless (closed-p app)
    (let* ((root (ui-app-root app))
           (page (epoch-view app)) (focus (ui-focused-node root))
           (same (eq (last-browser app) page))
           (content (browser app))
           (browser (if (eq page :packages)
                        (make-instance 'package-viewport :id :browser :shrink-p t :auto-hide-p t
                          :weight 1 :children (list content)
                          :position (gethash (selection app) (catalog-positions (package-catalog app))))
                        (ui-scroll content :id :browser :shrink-p t :auto-hide-p t)))
           (selected (list page (selection app) (pending-plan app) *active-approval*))
           (same-detail (equal (last-inspector app) selected))
           (details (ui-scroll (inspector app) :id :inspector :shrink-p t :auto-hide-p t)))
      (flet ((keep-offset (scroll)
               (let ((old (ui-find-node root (ui-id scroll))))
                 (when old (setf (ui-scroll-y scroll) (ui-scroll-y old))))))
        (when same (keep-offset browser))
        (when same-detail (keep-offset details)))
      (setf (last-browser app) page (last-inspector app) selected)
      (ui-rebuild-children root
        (list
         (ui-col :padding 6 :gap 5 :weight 1
           (status-row app)
           (tabs app)
           (trial-banner app)
           (make-instance 'columns
             :children
             (list
               (ui-col :gap 3 :padding 0
                 (ui-row :padding 0
                   (ui-lbl (cdr (assoc page +pages+)) :font '(:ui-bold . 17) :shrink-p (not (eq page :packages))
                           :weight (if (eq page :packages) 0 1))
                   (ui-lbl (case page (:map "Select an object to inspect") (:herbarium "Signed releases")
                                       (:packages (package-results app))
                                       (:transfer "Choose what travels") (:os "System-wide") (t ""))
                           :font (if (eq page :packages) :mono-small :ui)
                           :tooltip (when (eq page :packages) (package-results app))
                           :color-role :muted :align :right :shrink-p t :weight 1))
                 (when (eq page :packages) (package-toolbar app))
                 browser)
               (ui-col :gap 3 :padding 0
                 (ui-row :padding 0
                   (ui-lbl "Inspector" :font '(:ui-bold . 17) :shrink-p t :weight 1)
                   (ui-lbl (cond ((pending-plan app) "Review") (*active-approval* "System approval")
                                 (t "Selected object")) :font :ui :color-role :muted :align :right))
                 details)))
           (footer app))))
      (ui-repair-root root)
      (when (and same focus (ui-id focus) (typep focus 'ui-text-input))
        (let ((new (ui-find-node root (ui-id focus))))
          (when new (ui-focus root new))))
      (ui-invalidate root :layout t)))
  app)

(defmethod initialize-instance :after ((app epoch-app) &key)
  (setf (seen app) world::*world-revision* (seen-entry app) world::*latest-definition*)
  (when (snapshot app)
    (install-inventory app (snapshot app))
    (feedback app (or (data app :notice) "Select an object to inspect it.")))
  (when world::*pending-job* (feedback app world::*world-message*))
  (world:install-world-tools)
  (session:register-session-poller :epoch 'poll-epoch)
  (rebuild app)
  (pushnew app *apps*)
  (epoch-refresh app))

(defmethod win:app-window-closing :after ((app epoch-app) window)
  (setf (closed-p app) t *apps* (remove app *apps*))
  (when (eq window *epoch-window*) (setf *epoch-window* nil)))

(defun package-key (app sym mods)
  (let* ((root (ui-app-root app)) (focus (ui-focused-node root))
         (input (ui-find-node root :pkg-search))
         (tree (ui-find-node root :pkg-tree)))
    (cond
      ((or (and (= mods 4) (member sym '(#x66 #x46)))
           (and (zerop mods) (= sym #x2f) (not (eq focus input))))
       (ui-focus root input)
       (ui-text-set-caret input 0)
       (ui-text-set-caret input (length (ui-value input)) t)
       t)
      ((not (zerop mods)) nil)
      ((eq focus input)
       (cond ((and tree (member sym '(#xff0d #xff54))) (ui-focus root tree) t)
             ((and (= sym #xff1b) (plusp (length (ui-value input))))
              (setf (ui-value input) "") t)))
      ((and tree (or (null focus) (eq focus tree) (eq (ui-parent focus) tree)
                     (eq focus (ui-parent tree))))
       (let ((item (ui-value tree)))
         (case sym
           ((#xff0d #x20) (choose-package app item t) t)
           (#xff51
            (cond ((pkg-item-version item)
                   (choose-package app (package-group (package-catalog app) (pkg-item-id item))))
                  ((pkg-item-open-p item) (choose-package app item t)))
            t)
           (#xff53
            (when (pkg-item-children item)
              (if (pkg-item-open-p item)
                  (table-move-selection tree 1)
                  (choose-package app item t)))
            t)
           ((#xff55 #xff56)
            (let ((step (max 1 (1- (floor (ui-h (ui-parent tree)) (table-row-height tree))))))
              (table-move-selection tree (if (= sym #xff55) (- step) step)))
            t)
           ((#xff52 #xff54 #xff50 #xff57) (ui-handle-key tree 0 sym 0 1))))))))

(defmethod win:app-handle-key ((app epoch-app) window engine code sym mods state)
  (let* ((root (ui-app-root app)) (text (typep (ui-focused-node root) 'ui-text-input)))
    (when (and (= state 1) (eq (epoch-view app) :packages)
               (not (or *active-approval* (pending-plan app) (eq (first (selection app)) :help)))
               (package-key app sym mods))
      (return-from win:app-handle-key t))
    (when (and (= state 1) (zerop (logand mods #x4c)))
      (cond ((= sym #xff1b)
             (cond ((pending-plan app) (setf (pending-plan app) nil) (rebuild app))
                   ((eq (first (selection app)) :help) (toggle-guide app))
                   (text (ui-focus root nil))
                   (t (return-from win:app-handle-key (call-next-method))))
             (return-from win:app-handle-key t))
            (text (return-from win:app-handle-key (call-next-method)))
            ((= sym #x3f) (toggle-guide app) (return-from win:app-handle-key t))
            ((<= #x31 sym (+ #x30 (length +pages+)))
             (guarded app (lambda () (show-page app (car (nth (- sym #x31) +pages+)))))
             (return-from win:app-handle-key t))
            ((member sym '(#x72 #x52))
             (guarded app (lambda () (refresh-view app)))
             (return-from win:app-handle-key t))))
    (call-next-method)))

(define-application epoch (:title "Generix Epoch" :default-activity :ops)
  "Inspect, save and try desktop generations, browse signed releases and manage OS recovery."
  (make-instance 'epoch-app))

(defun open-epoch (&key (view :map) backend service)
  "Open or focus Generix Epoch on VIEW. Retain SERVICE as the diagnostic context."
  (unless (boundp 'session:*active-session*) (return-from open-epoch nil))
  (let* ((*initial-backend* backend)
         (win (session:open-session-tool 'epoch :existing *epoch-window*)))
    (when (win:native-window-live-p win)
      (setf *epoch-window* win)
      (let ((app (win:native-window-app win)))
        (setf (service-context app) service)
        (when (and backend (not (eq backend (provider app))))
          (setf (provider app) backend (snapshot app) nil (loading app) nil)
          (epoch-refresh app))
        (if (eq view :review)
            (show-page app :map :review)
            (show-page app view))
        (when (and service (snapshot app))
          (install-inventory app (snapshot app))
          (rebuild app)))
      win)))

(setf world::*epoch-opener* #'open-epoch)

(define-command generix.front-panel::open-epoch ((object presentation-object)) ()
  "Open Generix Epoch to manage desktops, OS recovery and transfers."
  (declare (ignore object))
  (open-epoch))

(defun epoch-package-version ()
  "Return the semantic version string of the Generix Epoch live package."
  "0.2.0")

(defun epoch-package-self-check ()
  "Verify Epoch app instantiation and HiDPI vector icon rendering in an isolated worker."
  (let* ((app (make-instance 'epoch-app :auto-load nil :snapshot '(:provider :offline)))
         (canvas (make-rgba-canvas 64 64)))
    (unwind-protect
         (progn
           (draw-epoch-icon canvas (active-theme) :desktop 32 32 :size 48 :surface :well)
           (draw-epoch-icon canvas (active-theme) :package 32 32 :size 38 :surface :chrome)
           (assert (typep app 'epoch-app))
           (assert (not (null (ui-app-root app))))
           (setf (remote-packages app)
                 '((:id "example-1.0.0" :channel "pkg/example" :arch :any :latest-p t)))
           (show-page app :packages)
           (assert (= 1 (table-row-count (ui-find-node (ui-app-root app) :pkg-tree))))
           (list :ok t :app :epoch :version (epoch-package-version)))
      (destroy-rgba-canvas canvas)
      (win:app-window-closing app nil))))

;; When hot-loaded live over a running desktop, refresh any open Epoch window
;; so updated vector graphics and layout appear immediately without reopening.
(dolist (app *apps*)
  (unless (closed-p app)
    (ignore-errors (rebuild app))))
