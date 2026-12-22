;;;; Headless Meta-Run layout, navigation, dispatch and allocation checks.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.atlas-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.theme
        #:generix.windows #:generix.ui #:generix.palette #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:p #:generix.palette)))
(in-package #:generix.atlas-tests)

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 8)))

(defun press (s key &optional (mods 0))
  (dolist (state '(1 0)) (hal-inject-key (session-backend s) 0 key mods state))
  (pump s))

(defun point-at (s win node)
  (let ((entry (window-entry win)) (root (ui-app-root (native-window-app win))))
    (hal-inject-pointer-motion (session-backend s)
      (float (+ (surface-entry-x entry) (ui-draw-x node root) (floor (ui-w node) 2)) 1f0)
      (float (+ (surface-entry-y entry) (ui-draw-y node root) (floor (ui-h node) 2)) 1f0))
    (pump s)))

(defun click (s win node)
  (point-at s win node)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend s) 272 state 0)
    (pump s)))

(defun rect (win)
  (let ((e (window-entry win)))
    (list (surface-entry-float-x e) (surface-entry-float-y e)
          (surface-entry-float-width e) (surface-entry-float-height e))))

(defun current (app)
  (nth (meta-run-selected-index app) (meta-run-results app)))

(defun preview-text (root)
  (with-output-to-string (out)
    (dolist (node (ui-children (first (ui-children (ui-find-node root :atlas-preview)))))
      (map-text-runs node (lambda (text face &optional link)
                            (declare (ignore face link))
                            (write-string text out))))))

(defun budgets (s win)
  (generix.notifications:dismiss-notification :all)
  (pump s 20)
  (let ((root (ui-app-root (native-window-app win))) (canvas (native-window-canvas win)))
    (dolist (theme (list-themes))
      (dotimes (i 16) (ui-render root canvas theme root))
      (sb-ext:gc :full t)
      (let ((before (settled-heap-bytes)))
        (dotimes (i 128) (ui-render root canvas theme root))
        (let ((bytes (- (settled-heap-bytes) before)))
          (run-check (format nil "128 Atlas paints on ~A allocate ~D B" (theme-name theme) bytes)
            (zerop bytes))))))
  (sb-ext:gc :full t)
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (let ((before (settled-heap-bytes)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (settled-heap-bytes) before)))
      (run-check (format nil "4096 expanded idle ticks allocate ~D B" bytes) (zerop bytes)))))

(defvar *opened* nil)
(defvar *calls* 0)

(defun passages (engine &key editor-app)
  (declare (ignore engine editor-app))
  (incf *calls*)
  (loop for text in '("Under the canopy two pools of light should be enough. Leave the outer leaves in shadow."
                      "Under the canopy the footsteps should be soft, with an occasional drip."
                      "Keep the moss under the canopy a deep teal. Let the sun warm only the tips of the fern.")
        for line from 1 collect
        (let ((n line))
          (p::make-palette-item :kind :doc :label (if (= n 3) "Moss garden lighting" "Greenhouse study")
                             :detail text :object n :action-fn (lambda () (setf *opened* n))))))

(defun test-dialog (s)
  (let* ((query "?under the canopy")
         (win (meta-run-open-with-prefix query s))
         (app (native-window-app win)) (root (ui-app-root app))
         (field (p::chooser-field app)) (split (p::atlas-split app))
         (toggle (ui-find-node root :atlas-toggle)))
    (pump s)
    (run-check "Ordinary Meta-Run opens compact with three passage rows"
      (and (not (p::atlas-expanded-p app)) (ui-visible-p toggle) (= 3 (length (meta-run-results app)))))
    (press s #xff54)
    (press s #xff51)
    (let ((before (rect win)) (items (meta-run-results app))
          (choice (current app)) (caret (generix.ui::text-cursor field)) (calls *calls*))
      (press s #xffbf)
      (run-check "F2 expands the same window and preserves query, caret, rank and selected passage"
        (and (eq win (meta-run-window)) (p::atlas-expanded-p app)
             (eq field (ui-focused-node root)) (eq items (meta-run-results app))
             (= caret (generix.ui::text-cursor field)) (string= query (meta-run-query app))
             (eq :docs (meta-run-category app)) (eq choice (current app))
             (> (third (rect win)) (third before))))
      (run-check "Expanded preview has the selected detail and no activation"
        (and (search (palette-item-detail choice) (preview-text root)) (null *opened*)))
      (capture-session-png s "build/atlas.png")
      (press s #xff1b)
      (run-check "Escape restores the compact geometry and exact selection"
        (and (equal before (rect win)) (eq choice (current app)) (not (p::atlas-expanded-p app))))
      (click s win toggle)
      (run-check "Expand button and keyboard reuse the results without collecting again"
        (and (p::atlas-expanded-p app) (= calls *calls*) (eq items (meta-run-results app))))
      (click s win (first (ui-children (p::chooser-rows app))))
      (run-check "A click selects and previews without opening"
        (and (zerop (meta-run-selected-index app)) (null *opened*)
             (search (palette-item-detail (first items)) (preview-text root))))
      (press s #xff54)
      (run-check "Down previews the next passage of the same document"
        (and (string= (palette-item-label (first items)) (palette-item-label (current app)))
             (search (palette-item-detail choice) (preview-text root)))))
    (budgets s win)
    (set-active-theme :litho-stone)
    (pump s)
    (capture-session-png s "build/atlas-light.png")
    (let ((eng (session-engine s)) (sid (surface-entry-id (window-entry win))))
      (engine-set-floating eng sid t :x 10 :y 12 :width 620 :height 546)
      (pump s)
      (run-check "Narrow layout stacks the preview below the list"
        (and (eq :vertical (ui-split-orientation split))
             (> (ui-y (ui-find-node root :atlas-preview)) (ui-y (p::chooser-view app)))))
      (capture-session-png s "build/atlas-narrow.png"))
    (let ((line (palette-item-object (current app))))
      (press s #xff0d)
      (run-check "Return dismisses and runs the selected passage's action"
        (and (not (meta-run-window)) (eql line *opened*))))
    (set-active-theme :motif-crimson)
    (setf *opened* nil)
    (let* ((win (meta-run-open-with-prefix query s)) (app (native-window-app win))
           (root (ui-app-root app)))
      (pump s)
      (press s #xffbf)
      (press s #xff56)
      (run-check "Page Down clamps at the last passage" (= 2 (meta-run-selected-index app)))
      (click s win (ui-find-node root :atlas-open))
      (run-check "Preview button activates the exact selected result" (and (eql 3 *opened*) (null (meta-run-window)))))))

(defun test-boundaries (s)
  (let* ((win (meta-run-open-with-prefix ">open-" s)) (app (native-window-app win))
         (root (ui-app-root app)))
    (pump s)
    (press s #xffbf)
    (press s #xff56)
    (press s #xff56)
    (run-check "Long lists scroll to keep the expanded selection visible" (plusp (ui-scroll-y (p::chooser-view app))))
    (capture-session-png s "build/atlas-commands.png")
    (let ((selected (current app)))
      (press s #xffbf)
      (capture-session-png s "build/atlas-compact.png")
      (run-check "F2 returns to compact view on the same command"
        (and (not (p::atlas-expanded-p app)) (eq selected (current app))))
      (press s #xffbf)
      (run-check "Expanding again reveals the same command"
        (and (eq selected (current app)) (search (palette-item-label selected) (preview-text root))
             (plusp (ui-scroll-y (p::chooser-view app))))))
    (press s #xfe20 1)
    (run-check "Shift+Tab still changes category while expanded"
      (and (eq :apps (meta-run-category app)) (p::atlas-expanded-p app)))
    (p::edit-query app "?no-such-passage-xyzzzy")
    (pump s)
    (run-check "Filtering to no results clears preview and disables its action"
      (and (null (current app)) (search "No selection" (preview-text root))
           (not (ui-enabled-p (ui-find-node root :atlas-open)))))
    (let ((preview (ui-find-node root :atlas-preview)))
      (setf (meta-run-results app)
            (list (p::make-palette-item :kind :doc :label "Long passage"
                                        :detail (with-output-to-string (out)
                                                  (dotimes (i 50) (format out "Line ~D~%" i))))
                  (p::make-palette-item :kind :doc :label "Second passage" :detail "More text.")))
      (pump s)
      (point-at s win preview)
      (window-handle-scroll win (session-engine s) 0 15 120)
      (run-check "Scrolling a long preview keeps the current selection"
        (and (plusp (ui-scroll-y preview)) (zerop (meta-run-selected-index app))))
      (point-at s win (p::chooser-view app))
      (window-handle-scroll win (session-engine s) 0 15 120)
      (run-check "Scrolling on the list changes the selection and resets the preview"
        (and (= 1 (meta-run-selected-index app)) (zerop (ui-scroll-y preview))
             (search "More text." (preview-text root)))))
    (setf (meta-run-selected-index app) 0
          (meta-run-results app)
          (list (p::make-palette-item :kind :vault :label "hidden-label" :detail "hidden-detail")))
    (run-check "Vault rows never supply preview text"
      (and (search "Preview hidden" (preview-text root)) (not (search "hidden-" (preview-text root)))))
    (press s #xff1b)
    (press s #xff1b)
    (run-check "Second Escape dismisses Meta-Run" (null (meta-run-window))))
  (let* ((win (open-meta-run-picker "Object Shelf" nil "Empty"))
         (app (native-window-app win)))
    (pump s)
    (press s #xffbf)
    (run-check "Dedicated pickers do not expose Atlas"
      (and (eq :picker (meta-run-category app)) (not (p::atlas-expanded-p app))
           (not (ui-visible-p (p::atlas-toggle app)))))
    (press s #xff1b)))

(defun test-preview-dispatch (s)
  (let* ((win (meta-run-open-with-prefix "" s)) (app (native-window-app win))
         (root (ui-app-root app)) (button (ui-find-node root :atlas-open))
         (command (p::make-palette-item :kind :cmd :label "see-example"
                                       :detail "Find a remembered phrase in a notebook."
                                       :action-fn (lambda () (setf *opened* :command))))
         (*opened* nil))
    (pump s)
    (setf (p::%meta-run-all-items app) (list command (p::make-palette-item :kind :bin :label "true"
                                                                         :detail "Test executable")))
    (press s #xffbf)
    (p::edit-query app "no-such-thing-in-atlas")
    (press s #xff0d)
    (run-check "Return on an empty All search leaves Atlas open without invoking the shell"
      (and (null (current app)) (eq win (meta-run-window)) (not (ui-enabled-p button))))
    (p::edit-query app "!true --help")
    (press s #xff0d)
    (run-check "A program with arguments requires an explicit run-as-typed gesture"
      (and (eq win (meta-run-window)) (eq :bin (palette-item-kind (current app)))
           (not (ui-enabled-p button)) (search "Shift+Enter" (ui-label-text button))))
    (p::edit-query app ">remembered phrase")
    (pump s)
    (run-check "Typing a phrase from a command description selects and previews that command"
      (and (eq command (current app)) (ui-enabled-p button)
           (search (palette-item-detail command) (preview-text root))))
    (press s #xff0d)
    (run-check "Return runs the command matched by its description"
      (and (eq :command *opened*) (null (meta-run-window))))))

(with-checks ("Meta-Run Atlas")
  ;; This suite supplies its own passages. Keep the disk worker and any
  ;; locally installed Handbook out of its exact rank and allocation checks.
  (let ((p::*atlas-search-function* nil)
        (s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                   :width 1160 :height 740 :refresh-hz 60 :launch-listener-p nil
                                   :launch-inspector-p nil)))
    (unwind-protect
         (progn
           (define-meta-run-provider :field-notes :category :docs :badge "[NOTE]"
             :priority 10 :collector 'passages :documentation "Test passages for Atlas.")
           (test-dialog s)
           (test-boundaries s)
           (test-preview-dispatch s))
      (remove-meta-run-provider :field-notes)
      (destroy-desktop-session s))))
