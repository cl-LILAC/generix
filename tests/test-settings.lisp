(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.settings-test
  (:import-from #:generix.test-helpers #:settled-heap-bytes)
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.windows
        #:generix.ui #:generix.apps #:generix.settings #:generix.session))

(in-package #:generix.settings-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (progn
             (incf *passed*)
             (format t "  [PASS] ~A~%" ,label))
           (progn
             (incf *failed*)
             (format t "  [FAIL] ~A (returned NIL)~%" ,label)))
     (error (c)
       (incf *failed*)
       (format t "  [FAIL] ~A (error: ~A)~%" ,label c))))

(defun save-rgba-as-png (rgba width height png-path)
  (let ((raw-path (concatenate 'string png-path ".rgba")))
    (with-open-file (out raw-path :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (write-sequence rgba out))
    (let ((proc (sb-ext:run-program
                 "/usr/bin/python3"
                 (list "-c"
                       (format nil
                               "import struct, zlib, sys
w, h = ~D, ~D
raw = open(sys.argv[1], 'rb').read()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
rows = b''.join(b'\\x00' + raw[y*w*4:(y+1)*w*4] for y in range(h))
png = b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 6, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(rows, 6)) + chunk(b'IEND', b'')
open(sys.argv[2], 'wb').write(png)"
                               width height)
                       raw-path png-path)
                 :wait t)))
      (ignore-errors (delete-file raw-path))
      (zerop (sb-ext:process-exit-code proc)))))

(defun capture-png (session path)
  (session-sync-workspace session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defvar *session*)
(defvar *win*)
(defvar *root*)

(defun pump (&optional (count 3) (timeout-ms 16))
  (dotimes (i count) (session-step *session* :timeout-ms timeout-ms)))

(defun key (keysym &optional (mods 0))
  (let ((backend (session-backend *session*)))
    (hal-inject-key backend 0 keysym mods +hal-key-pressed+)
    (hal-inject-key backend 0 keysym mods +hal-key-released+)
    (pump)))

(defun widget (predicate &optional (node *root*))
  (or (and (funcall predicate node) node)
      (when (typep node 'ui-container)
        (loop for child in (ui-active-children node) thereis (widget predicate child)))))

(defun named-widget (name &optional (parent *root*))
  (or (widget (lambda (w) (equal name (ui-id w))) parent)
      (error "Missing active Settings widget ~S" name)))

(defun motion (node x y)
  (let ((entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (float (+ x (ui-draw-x node *root*) (surface-entry-x entry)) 1f0)
      (float (+ y (ui-draw-y node *root*) (surface-entry-y entry)) 1f0))
    (pump)))

(defun button (state &optional (which 272) (mods 0))
  (hal-inject-pointer-button (session-backend *session*) which state mods)
  (pump))

(defun click (node &key (x 5) (y 9) (which 272) (mods 0))
  (motion node x y)
  (assert (eq node (ui-hit-test *root* (+ x (ui-x node)) (+ y (ui-y node)))) ()
          "Clipped or obscured click target ~S" node)
  (button 1 which mods) (button 0 which mods))

(defun reveal (node)
  (let ((scroll (loop for p = (ui-parent node) then (ui-parent p) while p
                      when (typep p 'ui-scroll-view) return p)))
    (incf (ui-scroll-y scroll) (- (ui-y node) (ui-y scroll) 32))
    (pump))
  node)

(defun choose-option (id value)
  (let ((group (reveal (named-widget id))))
    (check-type group ui-radio-group)
    (click group :y (+ 9 (* 22 (position value (generix.ui::radio-options group) :test #'equal))))))

(defun keybinding-tests (app)
  (let* ((tabs (widget (lambda (n) (typep n 'ui-tab-view))))
         (field (named-widget :filter))
         (scroll (named-widget :bindings))
         (editor-map (widget (lambda (n) (eq (ui-object n) (find-keymap :editor-normal))))))
    (check "New Settings window focuses the real filter input"
           (and (typep field 'ui-text-input) (eq field (ui-focused-node *root*))))
    (click editor-map)
    (check "Keymap chooser presents the editor keymap and selects it"
           (and (typep editor-map 'ui-presentation-chip) (eq :editor-normal (settings-app-keymap-name app))))
    (let* ((map (find-keymap :editor-normal))
           (count (hash-table-count (keymap-bindings map))))
      (click (named-widget :unbind))
      (check "Unbind edits only the selected keymap" (= (1- count) (hash-table-count (keymap-bindings map)))))
    (setf (settings-app-keymap-name app) :global-wm)
    (click field)
    (loop for c across "float" do (key (char-code c)))
    (check "Typing filters the retained binding rows"
           (and (string= "float" (ui-value field)) (string= "float" (settings-app-filter app))
                (< (length (ui-children (first (ui-children scroll))))
                   (hash-table-count (keymap-bindings (find-keymap :global-wm))))))
    (let* ((desc (find-command 'toggle-floating))
           (chip (widget (lambda (w) (and (typep w 'ui-presentation-chip) (eq desc (ui-object w))))))
           (rebind (named-widget :rebind (ui-parent chip))))
      (click rebind)
      (check "Rebind receives global chords before WM dispatch"
             (and (app-capturing-chords-p app) (ui-visible-p (named-widget :capture-prompt))
                  (search "TOGGLE-FLOATING" (ui-label-text (named-widget :capture-prompt)))
                  (eq (fourth (settings-capture-target app)) (command-name desc))))
      (key #xffeb #x40)
      (check "Bare Super leaves capture armed" (settings-capturing-p app))
      (key #xff1b)
      (check "Escape cancels capture and keeps the binding"
             (and (null (settings-capture-target app)) (not (app-capturing-chords-p app))
                  (eq field (ui-focused-node *root*))))
      (click rebind)
      (key #x79 #x40)
      (check "Captured Super+y binds the presented command"
             (and (not (settings-capturing-p app)) (eq (lookup-key :global-wm #x40 #x79) 'toggle-floating)))
      (key #x79 #x40)
      (check "New chord floats the focused Settings window" (surface-entry-floating-p (window-entry *win*)))
      (key #x79 #x40)
      (check "New chord also retiles the window" (not (surface-entry-floating-p (window-entry *win*)))))
    (key #xff1b)
    (check "Escape clears the model and the same text input"
           (and (eq field (named-widget :filter)) (equal "" (settings-app-filter app)) (equal "" (ui-value field))))
    (motion scroll 32 12)
    (window-handle-scroll *win* (session-engine *session*) 0f0 15f0 120)
    (pump)
    (check "One wlroots value120 notch scrolls 20 pixels" (= 20 (ui-scroll-y scroll)))
    (click scroll :x (- (ui-w scroll) 7) :y (- (ui-h scroll) 21))
    (check "Clicking the scrollbar arrow advances the viewport" (> (ui-scroll-y scroll) 20))
    (click tabs :x (floor (* 3 (ui-w tabs)) 4))
    (check "Pointer tab selection updates the public model"
           (and (eq :settings (settings-app-tab app)) (= 1 (ui-selected-index tabs))
                (typep (named-widget :settings) 'ui-scroll-view)))))

(defun private-display-tests (app)
  ;; Keep other rows available to the input panel, replacing only the fixture.
  (let* ((original (list-settings))
         (generix.protocol::*settings* (make-hash-table :test #'eq))
         (*auto-save-config-p* nil)
         (name :lock-passphrase))
    (dolist (desc original)
      (unless (eq name (setting-name desc))
        (setf (gethash (setting-name desc) generix.protocol::*settings*) desc)))
    (generix.protocol::%register-setting name 'string "fixture-default" "" nil)
    (generix.settings::write-studio-setting app name "fixture-live")
    (generix.settings::refresh-settings app)
    (let* ((desc (find-setting name))
           (rows (generix.settings::studio-settings-rows app))
           (row (find desc (ui-children rows) :key #'generix.settings::row-descriptor))
           (body (make-instance 'generix.apps::item-list))
           (entry (find desc (generix.palette::%discovery-items) :key #'generix.palette::palette-item-object)))
      (flet ((masked (text)
               (and (search "[redacted]" text) (not (search "fixture-" text)))))
        (check "Display masking preserves trusted values and ordinary setting displays"
               (and (sensitive-setting-p desc) (sensitive-setting-p name)
                    (masked (setting-display-value name)) (masked (setting-display-value desc :default-p t))
                    (equal "fixture-live" (setting-value name)) (equal "fixture-default" (setting-default-value desc))
                    (not (sensitive-setting-p :window-gap))
                    (eql (setting-value :window-gap) (setting-display-value :window-gap))))
        (check "Setting type errors withhold the rejected value"
               (handler-case (progn (setf (setting-value name) '("fixture-invalid")) nil)
                 (error (e) (masked (princ-to-string e)))))
        (check "Settings masks the status and live summary"
               (and (masked (settings-app-status app))
                    (masked (ui-label-text (generix.settings::row-summary row)))))
        (check "Meta-Run and the Document Examiner mask the setting"
               (and (masked (generix.palette::palette-item-detail entry))
                    (masked (first (find desc (generix.apps::examiner-items :settings) :key #'second)))))
        (check "Presentation, pointer and hover fallback labels mask the setting"
               (and (masked (nth-value 1 (present-object desc)))
                    (masked (generix.theme:describe-pointer-actions desc))
                    (masked (generix.litho-overlays::%describe-peek-detail desc nil))))
        (generix.apps::render-inspection desc body)
        (check "Inspector hides both live and default values"
               (masked (second (generix.apps::list-model body))))))))

(defun private-export-tests (dir)
  (let* ((generix.protocol::*settings* (make-hash-table :test #'eq))
         (generix.protocol::*keymaps* (make-hash-table :test #'eq))
         (*auto-save-config-p* nil)
         (*active-session* nil)
         (path (merge-pathnames "private/settings.lisp" dir))
         (folder (uiop:pathname-directory-pathname path)))
    (generix.protocol::%register-setting :lock-passphrase 'string "" "" nil)
    (setf (setting-value :lock-passphrase) "fixture-live")
    (flet ((mode (file) (logand #o777 (sb-posix:stat-mode (sb-posix:stat file)))))
      (export-user-config path)
      (check "New generated settings are owner-only" (= #o600 (mode path)))
      (sb-posix:chmod path #o644)
      (let ((old (sb-posix:stat-ino (sb-posix:stat path))))
        (export-user-config path)
        (check "Replacement uses a new owner-only file"
               (and (= #o600 (mode path)) (/= old (sb-posix:stat-ino (sb-posix:stat path))))))
      (let ((saved (uiop:read-file-string path)) (private nil))
        (catch 'abandon
          (generix.settings::call-with-private-config path
            (lambda (stream)
              (let ((others (remove "settings.lisp" (uiop:directory-files folder) :key #'file-namestring :test #'string=)))
                (setf private (and (= 1 (length others)) (= #o600 (mode (first others))))))
              (write-line "partial" stream)
              (throw 'abandon nil))))
        (check "An interrupted save starts private and leaves only the prior export"
               (and private (= 1 (length (uiop:directory-files folder)))
                    (equal saved (uiop:read-file-string path)))))
      (setf (setting-value :lock-passphrase) "")
      (check "The trusted loader restores the original string"
             (and (load-user-config path) (equal "fixture-live" (setting-value :lock-passphrase)))))))

(defun setting-tests (app)
  (private-display-tests app)
  (generix.settings::refresh-settings app)
  (choose-option :active-theme :motif-broica)
  (check "Theme radio changes the live Motif theme"
         (eq :motif-broica (generix.theme:theme-name (generix.theme:active-theme))))
  (let ((toggle (reveal (named-widget :auto-float-dialogs))))
    (check-type toggle ui-toggle)
    (click toggle)
    (check "Boolean toggle writes NIL through the setting registry"
           (and (null (setting-value :auto-float-dialogs)) (null (ui-value toggle)))))
  (choose-option :xkb-options "Caps to Ctrl")
  (let ((field (reveal (named-widget :shadow-realm-apps))))
    (click field)
    (key #x61 #x04)
    (key #xff08)
    (check "An empty draft survives repaint until Enter"
           (and (equal "" (ui-value field)) (equal "silverbullet" (setting-value :shadow-realm-apps))))
    (key #xff0d)
    (check "Enter can opt out of automatic parking" (equal "" (setting-value :shadow-realm-apps)))
    (loop for ch across "silverbullet, chat" do (key (char-code ch)))
    (click (named-widget :apply-shadow-apps))
    (check "Apply accepts multiple exact app IDs" (equal "silverbullet, chat" (setting-value :shadow-realm-apps))))
  (choose-option :top-bar-outputs :panel)
  (check "Top strip scope is selectable in Settings" (eq :panel (setting-value :top-bar-outputs)))
  (choose-option :top-bar-outputs :all)
  (check "XKB preset writes the actual option string" (equal "ctrl:nocaps" (setting-value :xkb-options)))
  (check "XWayland scaling defaults to :scaled (HAL 0)"
         (and (eq :scaled (setting-value :xwayland-scaling))
              (= 0 (backend-get-xwayland-scale (session-backend *session*)))))
  (choose-option :xwayland-scaling :native)
  (check "Settings Studio radio toggles :xwayland-scaling live to :native (HAL 1)"
         (and (eq :native (setting-value :xwayland-scaling))
              (= 1 (backend-get-xwayland-scale (session-backend *session*)))))
  (let ((generix.palette:*xwayland-scale-env* "1.5"))
    (let ((env-native (generix.palette:build-desktop-env-args "wayland-0" ":0" '("nyxt"))))
      (check "Desktop env args export GENERIX_NYXT_SCALE when native HiDPI scale is active"
             (and (member "GENERIX_NYXT_SCALE=1.5" env-native :test #'string=)
                  (not (member "GENERIX_NYXT_SCALE" env-native :test #'string=))))))
  (let ((generix.palette:*xwayland-scale-env* nil))
    (let ((env-scaled (generix.palette:build-desktop-env-args "wayland-0" ":0" '("nyxt"))))
      (check "Desktop env args unset GENERIX_NYXT_SCALE when scaling is :scaled"
             (and (equal (subseq env-scaled 0 2) '("-u" "GENERIX_NYXT_SCALE"))
                  (not (find "GENERIX_NYXT_SCALE=" env-scaled
                             :test (lambda (pfx s) (and (>= (length s) (length pfx))
                                                        (string= pfx s :end2 (length pfx))))))))))
  (choose-option :xwayland-scaling :scaled)
  (check "Settings Studio radio restores :xwayland-scaling to :scaled (HAL 0)"
         (and (eq :scaled (setting-value :xwayland-scaling))
              (= 0 (backend-get-xwayland-scale (session-backend *session*)))))
  (choose-option :default-layout :tabbed)
  (choose-option :default-layout :bsp)
  (check "Selecting the layout reconfigures Tier 1" (eq :bsp (engine-layout-mode (session-engine *session*))))
  (let ((slider (reveal (named-widget :window-gap))))
    (check-type slider ui-slider)
    (motion slider 13 10) (button 1)
    (let ((pressed-value (ui-value slider)))
      (motion slider 50 10) (button 0)
      (check "Dragging the same slider changes the registry and engine gap"
             (and (eq slider (named-widget :window-gap))
                  (< pressed-value (ui-value slider))
                  (= (ui-value slider) (setting-value :window-gap)
                     (engine-window-gap (session-engine *session*))))))
    (let ((increment (widget (lambda (n) (equal "+4" (ui-label-text n))) (ui-parent slider)))
          (old (ui-value slider)))
      (click increment)
      (check "Increment button retains the original four-pixel step" (= (+ old 4) (ui-value slider)))))
  (choose-option :focus-policy :sloppy)
  (let ((inspector (window-entry (session-inspector-win *session*))))
    (hal-inject-pointer-motion (session-backend *session*)
      (float (+ 40 (surface-entry-x inspector)) 1f0) (float (+ 40 (surface-entry-y inspector)) 1f0))
    (pump)
    (check "Sloppy focus moves to the Inspector on hover"
           (= (surface-entry-id inspector) (engine-focused-surface-id (session-engine *session*)))))
  (invoke-command 'focus-window (window-entry *win*))
  (pump)
  (let ((tabs (widget (lambda (n) (typep n 'ui-tab-view)))))
    (setf (settings-app-tab app) :keybinds)
    (pump)
    (check "Listener tab accessor updates the retained tab and restores filter focus"
           (and (zerop (ui-selected-index tabs)) (eq (named-widget :filter) (ui-focused-node *root*))))))

(defun saved-key-edits (path)
  (let ((*package* (find-package :generix.session)))
    (remove-if-not (lambda (form) (and (consp form) (member (car form) '(bind-key unbind-key))))
                   (uiop:read-file-forms path))))

(defun persistence-tests (app initial-edits)
  (let* ((path (settings-default-config-path)) (gap (setting-value :window-gap))
         (edits (saved-key-edits path)))
    (check "UI autosave adds exactly the rebind and unbind to the existing global keymap delta"
           (and (= (+ 2 (length initial-edits)) (length edits))
                (subsetp initial-edits edits :test #'equal)
                (member '(bind-key :global-wm #x40 #x79 'toggle-floating nil) edits :test #'equal)
                (member '(unbind-key :global-wm #x41 #x20) edits :test #'equal)))
    (let ((*auto-save-config-p* nil))
      (setf (setting-value :window-gap) 0 (setting-value :xkb-options) "")
      (unbind-key :global-wm #x40 #x79)
      (bind-key :global-wm 0 #xffcf 'toggle-floating)
      (check "Loading restores changes while preserving a binding introduced after export"
             (and (load-user-config) (= gap (setting-value :window-gap))
                  (equal "ctrl:nocaps" (setting-value :xkb-options))
                  (eq 'toggle-floating (lookup-key :global-wm #x40 #x79))
                  (eq 'toggle-floating (lookup-key :global-wm 0 #xffcf))))
      (unbind-key :global-wm 0 #xffcf))
    (setf (settings-app-filter app) "float")
    (pump)
    (let ((field (named-widget :filter)) (layouts (ui-layout-count *root*)))
      (check "reload-generix succeeds with Settings open" (invoke-command 'reload-generix nil))
      (pump)
      (check "Reload preserves the Settings root, filter, and bindings and recomputes geometry"
             (and (eq *root* (ui-app-root app)) (eq field (named-widget :filter))
                  (string= "float" (ui-value field)) (> (ui-layout-count *root*) layouts)
                  (eq 'toggle-floating (lookup-key :global-wm #x40 #x79)))))))

(defun plugin-keybind-export-tests ()
  (let* ((pkg-name "GENERIX.PLUGIN.TEST-EPHEMERAL")
         (path (make-pathname :name "plugin-keybind" :defaults (settings-default-config-path)))
         (mods #x48)
         (ks #x7A))
    (unwind-protect
         (let* ((pkg (or (find-package pkg-name) (make-package pkg-name :use nil)))
                (cmd (intern "EPHEMERAL-CMD" pkg)))
           (bind-key :global-wm mods ks cmd nil)
           (let ((*auto-save-config-p* nil))
             (export-user-config path)
             (unbind-key :global-wm mods ks)
             (delete-package pkg)
             (check "Exported plugin keybind loads cleanly when plugin package is absent"
                    (and (load-user-config path)
                         (not (config-write-blocked-p path))
                         (null (lookup-key :global-wm mods ks))))
             (let* ((pkg2 (make-package pkg-name :use nil))
                    (cmd2 (intern "EPHEMERAL-CMD" pkg2)))
               (check "Exported plugin keybind restores once plugin package is present"
                      (and (load-user-config path)
                           (eq cmd2 (lookup-key :global-wm mods ks)))))))
      (unbind-key :global-wm mods ks)
      (when (find-package pkg-name)
        (delete-package pkg-name))
      (ignore-errors (delete-file path)))))

(defun incomplete-load-tests (app)
  (let* ((file (settings-default-config-path))
         (startup (settings-startup-path))
         (backup (make-pathname :name "recovery" :defaults file))
         (good (uiop:read-file-string file))
         (gap "(setf (setting-value :window-gap :by :config) 23)")
         (bad "(error \"partial load test\")")
         (original (format nil "~A~%~A~%" bad gap)))
    (flet ((put (path text)
             (with-open-file (out path :direction :output :if-exists :supersede)
               (write-string text out)))
           (refused (fn)
             (let ((*error-output* (make-broadcast-stream)))
               (handler-case (progn (funcall fn) nil) (error () t)))))
      (put startup bad)
      (put file gap)
      (check "A startup error still lets the complete generated file load"
             (and (refused #'load-user-config) (= (setting-value :window-gap) 23)
                  (config-write-blocked-p startup) (not (config-write-blocked-p file))
                  (auto-save-user-config) (equal bad (uiop:read-file-string startup))))
      (put startup ";; handwritten")
      (dolist (text (list "(" (format nil "~A~%~A~%(" gap bad) (format nil "~A~%(" gap) original))
        (put file text)
        (check "Reader and evaluation failures block replacement until this file reloads"
               (and (refused #'load-user-config) (config-write-blocked-p)
                    (load-user-config startup) (config-write-blocked-p)
                    (not (auto-save-user-config)) (refused #'export-user-config)
                    (equal text (uiop:read-file-string file)))))
      (let ((alias (merge-pathnames "./settings.lisp" (uiop:pathname-directory-pathname file))))
        (check "A second spelling of the same settings destination stays protected"
          (and (config-write-blocked-p alias)
               (refused (lambda () (export-user-config alias)))
               (equal original (uiop:read-file-string file)))))
      (generix.settings::write-studio-setting app :ui-font-mode
        (if (eq (setting-value :ui-font-mode) :mono) :sans :mono))
      (setf (settings-capture-target app) (list :global-wm #x40 #x79 'toggle-floating nil))
      (generix.settings::%complete-rebind-capture app #x40 #x79)
      (ui-invalidate *root* :layout t)
      (pump)
      (check "A font edit and rebind stay live and the Studio warns that saving is paused"
             (and (search "live only" (settings-app-status app))
                  (ui-visible-p (generix.settings::studio-save-warning app))
                  (equal original (uiop:read-file-string file))))
      (let ((btn (widget (lambda (w) (and (typep w 'ui-button) (eq (ui-object w) :export))))))
        (click btn)
        (check "Export reports refusal in the UI and leaves the unread bytes alone"
               (and (search "Export failed" (settings-app-status app))
                    (equal original (uiop:read-file-string file)))))
      (generix.notifications:dismiss-notification :all)
      (capture-png *session* "build/settings-paused.png")
      (check "An explicit recovery copy may use another destination"
             (and (export-user-config backup) (probe-file backup) (config-write-blocked-p)))
      (put file good)
      (check "Repair and reload resume saving without touching handwritten startup Lisp"
             (and (load-user-config) (not (config-write-blocked-p))
                  (auto-save-user-config) (equal ";; handwritten" (uiop:read-file-string startup))))
      (ui-invalidate *root* :layout t)
      (pump)
      (check "Successful recovery clears the warning"
             (not (ui-visible-p (generix.settings::studio-save-warning app)))))))

(defun idle-tests ()
  ;; A real host telemetry poll is work. Measure between polls, as in
  ;; Workbench, since GET-BYTES-CONSED counts its /proc scanner too.
  (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
  (generix.notifications:dismiss-notification :all)
  ;; Warm the session *after* collecting. GET-BYTES-CONSED is process-wide.
  ;; The finalizer thread can finish after RUN-PENDING-FINALIZERS returns,
  ;; charging its last allocation to the first step after a full collection.
  (sb-ext:gc :full t)
  (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
  (pump 80 0)
  (let ((engine (session-engine *session*)))
    (engine-tick engine)
    (check "60 steady-state Tier 1 frames with Settings open allocate zero bytes"
           (zerop (loop repeat 60 sum (engine-tick engine)))))
  (let ((paints (ui-paint-count *root*)) (uploads (ui-upload-count *root*))
        (layouts (ui-layout-count *root*)))
    (let ((before (settled-heap-bytes)))
      (pump 4096 0)
      (let ((bytes (- (settled-heap-bytes) before)))
        (check (format nil "4096 whole idle session steps with Settings open allocated ~D B" bytes)
               (and (zerop bytes) (= layouts (ui-layout-count *root*))
                    (= paints (ui-paint-count *root*)) (= uploads (ui-upload-count *root*))))))))

(defun run-settings-tests ()
  (check "Human-readable WM key chords"
         (and (equal (format-key-chord #x41 #x20) "Super+Shift+Space")
              (equal (format-key-chord #x08 #x78) "Alt+x")
              (equal (format-key-chord 0 #x1008ff02) "XF86MonBrightnessUp")
              (equal (format-key-chord 0 #x1008ff03) "XF86MonBrightnessDown")
              (equal (format-key-chord #x41 #xfe20) "Super+Shift+ISO_Left_Tab")
              (equal (format-key-chord #x04 #x63) "Ctrl+c")
              (equal (format-key-chord #x40 #x2C) "Super+,")
              (equal (format-key-chord 0 #xff0d) "Return")))
  (check "Settings Studio is registered and implements application-protocol"
         (and (find-application 'wm-settings)
              (protocol-compliance-report 'application-protocol 'wm-settings-app)))
  (let* ((*auto-save-config-p* t)
         (*session* (make-workspace-session :nested-p nil :headless-p t :width 1280 :height 720
                                            :launch-listener-p nil :launch-inspector-p t)))
    (unwind-protect
         (progn
           (key #x2c #x40)
           (let* ((*win* (session-settings-win *session*)) (app (native-window-app *win*))
                  (*root* (ui-app-root app)))
             (check "Super+, opens and focuses Settings as a native toolkit app"
                    (and (typep app 'wm-settings-app) (typep app 'ui-window-app)
                         (= (engine-focused-surface-id (session-engine *session*))
                            (surface-entry-id (window-entry *win*)))))
             (invoke-command 'promote-master (window-entry *win*))
             (pump)
             ;; Bundled apps can register shortcuts before Settings opens.
             (let ((initial-edits (saved-key-edits (export-user-config
                                  (make-pathname :name "before" :defaults (settings-default-config-path))))))
               (keybinding-tests app)
               (setting-tests app)
               (persistence-tests app initial-edits))
             (plugin-keybind-export-tests)
             (incomplete-load-tests app)
             (setf (settings-app-tab app) :settings)
             (pump)
             (let* ((descriptor (find-setting :window-gap))
                    (chip (widget (lambda (node) (and (typep node 'ui-presentation-chip)
                                                      (eq descriptor (ui-object node)))))))
               (click (reveal chip) :which 273 :mods #x40)
               (check "Setting chip inspects the live descriptor on Super+right click"
                      (eq descriptor (inspector-app-target
                                      (native-window-app (session-inspector-win *session*))))))
             (generix.notifications:dismiss-notification :all)
             (check "Captured Settings from the headless wlroots output"
                    (capture-png *session* "build/settings-ui-demo.png"))
             (idle-tests)))
      (destroy-desktop-session *session*))))

;; Exercise the actual default path, autosave and hot reload without reading
;; the desktop user's config. mkdtemp also isolates concurrent test processes.
(require :sb-posix)
(let* ((home (uiop:getenv "HOME"))
       (config (uiop:getenv "XDG_CONFIG_HOME"))
       (temporary (uiop:ensure-directory-pathname
                   (sb-posix:mkdtemp (namestring (merge-pathnames "build/settings-home-XXXXXX"
                                                                  (uiop:getcwd)))))))
  (unwind-protect
       (progn
         (sb-posix:unsetenv "XDG_CONFIG_HOME")
         (setf (uiop:getenv "HOME") (namestring temporary))
         (private-export-tests temporary)
         (run-settings-tests))
    (setf (uiop:getenv "HOME") home)
    (when config (setf (uiop:getenv "XDG_CONFIG_HOME") config))
    (uiop:delete-directory-tree temporary :validate t)))
(format t "~&Settings Studio: ~D passed, ~D failed.~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1))
