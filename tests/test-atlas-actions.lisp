;;;; Headless action menu. Drive the actual compositor input route.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.atlas-action-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows
        #:generix.ui #:generix.palette #:generix.presentation-menu #:generix.session
        #:generix.test-helpers)
  (:local-nicknames (#:p #:generix.palette) (#:sh #:generix.shelf) (#:fb #:generix.file-browser)))
(in-package #:generix.atlas-action-tests)

(defun pump (s &optional (n 4))
  (dotimes (i n) (session-step s :timeout-ms 4)))

(defun press (s key)
  (dolist (state '(1 0)) (hal-inject-key (session-backend s) 0 key 0 state))
  (pump s))

(defun click (s x y)
  (hal-inject-pointer-motion (session-backend s) (float x 1f0) (float y 1f0))
  (pump s)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend s) 272 state 0)
    (pump s)))

(defun choose (s id)
  (multiple-value-bind (x y w h) (presentation-menu-item-rect (session-presentation-menu s) id)
    (assert x () "Missing action ~A" id)
    (click s (+ x (floor w 2)) (+ y (floor h 2)))))

(defun actions (s)
  (map 'list #'presentation-menu-item-id (presentation-menu-items (session-presentation-menu s))))

(defun current (app) (nth (meta-run-selected-index app) (meta-run-results app)))

(defun check-menu-budget (s)
  (let ((menu (session-presentation-menu s))
        (canvas (generix.session::session-presentation-menu-canvas s)))
    (generix.notifications:dismiss-notification :all)
    (pump s 16)
    (dolist (theme (generix.theme:list-themes))
      (dotimes (i 16) (presentation-menu-render menu canvas theme))
      (sb-ext:gc :full t)
      (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
      (let ((before (settled-heap-bytes)))
        (dotimes (i 128) (presentation-menu-render menu canvas theme))
        (let ((bytes (- (settled-heap-bytes) before)))
          (run-check (format nil "128 action menu paints on ~A allocate ~D B"
                             (generix.theme:theme-name theme) bytes)
            (zerop bytes)))))
    (sb-ext:gc :full t)
    (dotimes (i 64) (session-step s :timeout-ms 0))
    (let ((before (settled-heap-bytes)))
      (dotimes (i 4096) (session-step s :timeout-ms 0))
      (let ((bytes (- (settled-heap-bytes) before)))
        (run-check (format nil "4096 idle ticks with the action menu open allocate ~D B" bytes)
          (and (presentation-menu-open-p menu) (zerop bytes)))))))

(defun check-dialog (s)
  (let* ((win (meta-run-open-with-prefix ">open-" s)) (app (native-window-app win))
         (root (ui-app-root app)) (button (ui-find-node root :atlas-actions))
         (field (p::chooser-field app)) (menu (session-presentation-menu s)))
    (pump s)
    (press s #xff54)
    (let ((item (current app)) (pos (generix.ui::text-cursor field)))
      (press s #xffc1)
      (run-check "F4 opens commands for the highlighted descriptor in compact Meta-Run"
        (and (presentation-menu-open-p menu) (eq (presentation-menu-ptype menu) 'desktop-command)
             (eq (presentation-menu-object menu) (palette-item-object item))
             (eq :atlas-open (presentation-menu-item-id (presentation-menu-selected-item menu)))
             (member :pin (actions s))))
      (capture-session-png s "build/atlas-action-command.png")
      (check-menu-budget s)
      (press s #xff1b)
      (run-check "Escape preserves query, cursor, selection and compact layout"
        (and (null (actions s)) (eq win (meta-run-window)) (eq (current app) item)
             (string= ">open-" (meta-run-query app)) (= pos (generix.ui::text-cursor field))
             (eq field (ui-focused-node root)) (not (p::atlas-expanded-p app))))
      (press s #xffbf)
      (let ((entry (window-entry win)))
        (click s (+ (surface-entry-x entry) (ui-draw-x button root) 8)
                 (+ (surface-entry-y entry) (ui-draw-y button root) 8)))
      (run-check "Actions button works in expanded Atlas" (member :cancel (actions s)))
      (choose s :cancel)
      (run-check "Cancel returns to the same expanded result"
        (and (p::atlas-expanded-p app) (eq item (current app)) (null (actions s))))
      (press s #xffc1)
      (press s #xffc1)
      (run-check "F4 toggles the menu" (and (eq win (meta-run-window)) (null (actions s))))
      (press s #xffc1)
      (click s 5 5)
      (run-check "Clicking outside dismisses only the menu"
        (and (eq win (meta-run-window)) (null (actions s))))
      (press s #xffc1)
      (choose s :pin)
      (run-check "Pin to Shelf retains the command and releases the launcher"
        (and (not (meta-run-window)) (null (actions s))
             (eq (palette-item-object item)
                 (sh:resolve-item (first (sh:shelf-items (sh:session-shelf s) :pins)))))))))

(defvar *received* nil)
(define-command atlas-test-read-file ((file fb:fs-text-file)) ()
  "Remember a selected text file."
  (setf *received* file))

(defun file-menu (s path)
  (let* ((win (meta-run-open-with-prefix "@canopy" s)) (app (native-window-app win)))
    (setf (meta-run-results app) (list (p::%file-item "canopy.lisp" path "Open in Lisp Editor")))
    (pump s)
    (press s #xffc1)
    win))

(defun check-files (s root)
  (let ((path (merge-pathnames "canopy.lisp" root)) (*received* nil))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output) (write-line ";; First" out))
    (file-menu s path)
    (run-check "A Lisp file offers registered actions inherited from text files"
      (and (member 'atlas-test-read-file (actions s)) (member :copy (actions s))
           (member :pin (actions s)) (member 'fb:edit-lisp-file (actions s))
           (not (member 'fb::open-in-gbc-studio (actions s)))))
    (choose s 'atlas-test-read-file)
    (run-check "A registered action receives the typed object after dismissal"
      (and (not (meta-run-window)) (eq *received* (fb:intern-fs-entry path))))
    (file-menu s path)
    (choose s :copy)
    (run-check "Copy path writes a native path and remembers one typed file"
      (and (equal (sb-ext:native-namestring path) (backend-clipboard-get (session-backend s)))
           (eq (fb:intern-fs-entry path)
               (sh:resolve-item (first (sh:shelf-items (sh:session-shelf s) :recent))))))
    (setf *received* nil)
    (let ((win (file-menu s path)))
      (rename-file path (merge-pathnames "old.lisp" root))
      (with-open-file (out path :direction :output) (write-line ";; Replacement" out))
      (choose s 'atlas-test-read-file)
      (run-check "Replacing a file invalidates the action, leaving search open"
        (and (null *received*) (eq win (meta-run-window)) (null (actions s)))))
    (press s #xffc1)
    (choose s :inspect)
    (run-check "Inspect opens the file object, without retaining a launcher row"
      (and (not (meta-run-window))
           (eq (fb:intern-fs-entry path)
               (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))))))))

(defun check-window (s)
  (generix.notifications:dismiss-notification :all)
  (generix.theme:set-active-theme :litho-stone)
  (let* ((target (session-inspector-win s))
         (entry (window-entry target))
         (win (meta-run-open-with-prefix "#" s)) (app (native-window-app win))
         (index (position entry (meta-run-results app) :key #'palette-item-object)))
    (assert index)
    (p::select-candidate app index)
    (pump s)
    (press s #xffc1)
    (run-check "Window actions include Pull to this display and compatible single-argument commands"
      (and (member :bring (actions s)) (member 'generix.session:focus-window (actions s))
           (not (member 'generix.session::move-window-to-activity (actions s)))))
    (capture-session-png s "build/atlas-action-window.png")
    (invoke-command 'generix.session:close-window entry)
    (pump s)
    (press s #xff0d)
    (run-check "A closed window cannot receive a previously offered action"
      (and (not (native-window-live-p target)) (eq win (meta-run-window)) (null (actions s))))
    (press s #xff1b)
    (generix.theme:set-active-theme :motif-crimson)))

(defun check-boundaries (s)
  (let* ((win (meta-run-open-with-prefix "" s)) (app (native-window-app win))
         (button (p::atlas-actions app)) (calls 0)
         (row (p::make-palette-item :kind :cmd :label "tour" :detail "Remember two words"
                                    :action-fn (lambda () (incf calls)))))
    (setf (p::%meta-run-all-items app)
          (list row (p::make-palette-item :kind :bin :label "true")))
    (p::edit-query app "no-such-atlas-result")
    (press s #xffc1)
    (run-check "No actions without a selection" (and (null (actions s)) (not (ui-enabled-p button))))
    (p::edit-query app "!true --help")
    (press s #xffc1)
    (run-check "No action silently drops program arguments"
      (and (eq :bin (palette-item-kind (current app))) (null (actions s)) (not (ui-enabled-p button))))
    (setf (meta-run-results app) (list (p::make-palette-item :kind :vault :label "hidden")))
    (press s #xffc1)
    (run-check "No preview, copy or pin menu for vault rows"
      (and (null (actions s)) (not (ui-enabled-p button))))
    (p::edit-query app "two words")
    (press s #xffc1)
    (setf (meta-run-results app) (list (p::make-palette-item :kind :cmd :label "gone")))
    (press s #xff0d)
    (run-check "A replaced selection cannot run a stale action"
      (and (zerop calls) (eq win (meta-run-window))))
    (setf (meta-run-results app) (list row))
    (press s #xffc1)
    (press s #xff0d)
    (run-check "Primary runs only the chosen compact result for a multi-word query"
      (and (null (meta-run-window)) (= 1 calls)))
    (let* ((picker (open-meta-run-picker "Private picker" (list row) "Empty"))
           (picker-app (native-window-app picker)))
      (press s #xffc1)
      (run-check "Dedicated pickers have no action button or F4 menu"
        (and (null (actions s)) (not (ui-visible-p (p::atlas-actions picker-app)))))
      (press s #xff1b))))

(with-checks ("Atlas actions")
  (with-temp-dir (root "atlas-actions-" :in "build/")
    (let ((p::*atlas-search-function* nil)
          (s (make-workspace-session :library "build/libhal_wlroots.so" :nested-p nil :headless-p t
                                     :width 1160 :height 740 :refresh-hz 60 :launch-listener-p nil
                                     :launch-inspector-p nil)))
      (unwind-protect
           (progn (check-dialog s) (check-files s root) (check-window s) (check-boundaries s))
        (destroy-desktop-session s)))))
