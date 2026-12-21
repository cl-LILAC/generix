;;;; No live desktop or SIDE2 daemon. Use the real session router, a recording
;;;; SIDE2 widget and an isolated raw PTY that prints every input byte.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/base)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.key-actions-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows
        #:generix.ui #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:s #:generix.session) (#:term #:generix.terminal)
                    (#:side #:generix.side2-ui)))
(in-package #:generix.key-actions-test)

(defclass recorder (side::ui-side2-terminal)
  ((events :initform nil :accessor events)
   (retarget :initform nil :accessor retarget)
   (accept :initform t :accessor accept-key)))
(defmethod ui-handle-key ((node recorder) kc ks mods state)
  (declare (ignore kc))
  (push (list ks mods state) (events node))
  (when (retarget node)
    (setf (slot-value node 'side::terminal) (make-instance 'generix.side2:side2-terminal)))
  (accept-key node))

(gx:define-keyboard-macro codex-history :when :side2-terminal
  :keys ("Ctrl+t" "PageUp" "PageUp"))
(gx:define-keyboard-macro terminal-history :when :terminal
  :keys ("Ctrl+t" "PageUp" "PageUp"))

(defun key (s kc ks mods state)
  (funcall (engine-input-callback (session-engine s)) :key kc ks mods state))
(defun tap (s kc ks mods)
  (key s kc ks mods 1)
  (key s kc ks 0 0))

(defun await-text (view pattern)
  (loop repeat 200 do (term:terminal-poll view)
        thereis (search pattern (term:terminal-screen-text view))
        do (sleep 0.01)))

(defun test-pty (s)
  (let* ((app (make-instance 'ui-window-app))
         (view (make-instance 'term:ui-terminal-view :focusable-p t))
         (win (make-native-lisp-window (session-engine s) app)))
    (unwind-protect
         (progn
           (ui-attach (ui-app-root app) view)
           (ui-focus (ui-app-root app) view)
           (setf (engine-focused-surface-id (session-engine s)) (surface-entry-id (window-entry win)))
           (run-check "Disposable raw terminal started"
             (and (term:terminal-spawn view
                    '("/usr/bin/python3" "-c" "import tty,os
tty.setraw(0)
print('READY',flush=True)
data=b''
while len(data)<23: data+=os.read(0,23-len(data))
print(data.hex(),flush=True)"))
                  (await-text view "READY")))
           (tap s 23 #x69 #x48) ; SIDE2-only macro must not reach the local PTY
           (tap s 103 #xff52 #x48)
           (tap s 108 #xff54 #x48)
           (tap s 105 #xff51 #x48)
           (tap s 106 #xff53 #x48)
           (gx:bind-key "Super+Alt+i" 'terminal-history)
           (tap s 23 #x69 #x48)
           (run-check "PTY received PgUp, PgDn, Home, End, Ctrl+t, PgUp, PgUp without trigger modifiers"
             (await-text view "1b5b357e1b5b367e1b5b481b5b46141b5b357e1b5b357e")))
      (term:terminal-destroy view)
      (destroy-native-lisp-window win (session-engine s)))))

(defun test-dispatch (s)
  (let* ((eng (session-engine s))
         (app (make-instance 'ui-window-app))
         (node (make-instance 'recorder :focusable-p t))
         (win (make-native-lisp-window eng app)))
    (ui-attach (ui-app-root app) node)
    (ui-focus (ui-app-root app) node)
    (setf (slot-value node 'side::terminal) (make-instance 'generix.side2:side2-terminal)
          (engine-focused-surface-id eng) (surface-entry-id (window-entry win)))
    (run-check "Snap shortcuts survive and example chord is free"
      (and (eq (lookup-key :global-wm #x40 #xff52) 's::snap-window)
           (not (nth-value 2 (lookup-key :global-wm #x48 #x69)))))
    (key s 103 #xff52 #x48 1)
    (setf (s::%session-repeat-next-ts s) 0)
    (s::%tick-key-repeat s)
    (gx:remap-key "Super+Alt+Up" "Home")
    (key s 103 #xff52 0 0)
    (run-check "Held arrow repeats PgUp and releases PgUp even after a rebind and modifier release"
      (and (not (s::%session-repeat-active-p s))
           (equal (reverse (events node)) '((#xff55 0 1) (#xff55 0 1) (#xff55 0 0)))))
    (gx:remap-key "Super+Alt+Up" "PageUp")
    (gx:remap-key "Super+Alt+i" "Shift+PageDown")
    (gx:remap-key "Shift+PageDown" "End")
    (setf (events node) nil)
    (tap s 23 #x69 #x48)
    (run-check "Remap emits exactly its own modifiers and bypasses recursive bindings"
      (equal (events node) '((#xff56 1 0) (#xff56 1 1))))
    (run-check "Bad destination cannot erase a valid mapping"
      (and (handler-case (progn (gx:remap-key "Super+Alt+i" "BadKey") nil) (error () t))
           (equal "Shift+PageDown" (nth-value 1 (lookup-key :global-wm #x48 #x69)))))
    (run-check "Invalid macro keys, length and scope fail before registration"
      (every (lambda (form) (handler-case (progn (macroexpand-1 form) nil) (error () t)))
             (list '(gx:define-keyboard-macro bad :keys ("NoSuchKey"))
                   '(gx:define-keyboard-macro bad :keys ())
                   '(gx:define-keyboard-macro bad :keys ("x") :when :wrong)
                   (list 'gx:define-keyboard-macro 'bad :keys (make-list 65 :initial-element "x")))))
    (gx:bind-key "Super+Alt+i" 'codex-history)
    (setf (events node) nil)
    (tap s 23 #x69 #x48)
    (run-check "Scoped macro sends three taps without arming repeat or leaking trigger release"
      (and (not (s::%session-repeat-active-p s))
           (equal (reverse (events node)) '((#x74 4 1) (#x74 4 0) (#xff55 0 1)
                                            (#xff55 0 0) (#xff55 0 1) (#xff55 0 0)))))
    (setf (events node) nil (accept-key node) nil)
    (tap s 23 #x69 #x48)
    (run-check "Unhandled first key ends playback" (= 2 (length (events node))))
    (setf (events node) nil (accept-key node) t (retarget node) t)
    (tap s 23 #x69 #x48)
    (run-check "Changing SIDE2 terminal mid-macro cancels the remaining events"
      (equal (events node) '((#x74 4 1))))
    (setf (retarget node) nil (events node) nil)
    (key s 103 #xff52 #x48 1)
    (setf (slot-value node 'side::terminal) (make-instance 'generix.side2:side2-terminal)
          (s::%session-repeat-next-ts s) 0)
    (s::%tick-key-repeat s)
    (key s 103 #xff52 0 0)
    (run-check "Held key does not repeat into another terminal in the same widget"
      (and (equal (events node) '((#xff55 0 1))) (not (s::%session-repeat-active-p s))))
    (setf (events node) nil)
    (key s 103 #xff52 #x48 1)
    (setf (engine-focused-surface-id eng) +hal-handle-null+
          (s::%session-repeat-next-ts s) 0)
    (s::%tick-key-repeat s)
    (key s 103 #xff52 0 0)
    (run-check "Lost focus cancels repeat and consumes the source release"
      (and (equal (events node) '((#xff55 0 1))) (not (s::%session-repeat-active-p s))
           (zerop (hash-table-count (s::session-mapped-keys s)))))
    (setf (engine-focused-surface-id eng) (surface-entry-id (window-entry win))
          (events node) nil (engine-locked-p eng) t)
    (tap s 23 #x69 #x48)
    (tap s 103 #xff52 #x48)
    (setf (engine-locked-p eng) nil)
    (run-check "Locked desktop blocks playback and remapping" (null (events node)))
    (setf (slot-value node 'side::terminal) nil)
    (destroy-native-lisp-window win eng)))

;; Collect requests at the mock HAL boundary. The C seat test exercises
;; delivery, including its second check on the display thread.
(defvar *taps*)
(defmethod backend-tap-navigation-key :around ((backend c-hal-backend) surface-id keysym)
  (if (boundp '*taps*) (push (list surface-id keysym) *taps*) (call-next-method)))

(defun test-foreign (s)
  (let* ((eng (session-engine s))
         (id (hal-mock-inject-surface-map (session-backend s) "paging" "Pager" 320 200))
         (*taps* nil))
    (engine-tick eng)
    (setf (engine-focused-surface-id eng) id)
    (key s 108 #xff54 #x48 1)
    (setf (s::%session-repeat-next-ts s) 0)
    (s::%tick-key-repeat s)
    (key s 108 #xff54 0 0)
    (run-check "Foreign Page Down repeats on the focused surface until release"
      (and (equal *taps* (list (list id #xff56) (list id #xff56)))
           (not (s::%session-repeat-active-p s))))
    (setf *taps* nil)
    (tap s 23 #x69 #x48)
    (gx:remap-key "Super+Alt+i" "Shift+PageDown")
    (tap s 23 #x69 #x48)
    (gx:remap-key "Ctrl+Up" "PageUp")
    (tap s 103 #xff52 #x04)
    (run-check "Macros, modified destinations and non-Super triggers do not send foreign taps"
      (null *taps*))
    (key s 103 #xff52 #x48 1)
    (setf (engine-focused-surface-id eng) +hal-handle-null+
          (s::%session-repeat-next-ts s) 0)
    (s::%tick-key-repeat s)
    (key s 103 #xff52 0 0)
    (run-check "A foreign key stops repeating on focus loss"
      (and (equal *taps* (list (list id #xff55))) (not (s::%session-repeat-active-p s))))))

(defun test-settings ()
  (let* ((generix.protocol::*keymaps* (make-hash-table :test #'eq))
         (s:*active-session* nil)
         (s:*global-keymap* (s::%install-global-keymap))
         (settings (make-instance 'generix.settings:wm-settings-app)))
    (setf (generix.settings:settings-app-filter settings) "pageup")
    (let ((rows (generix.settings::%filtered-keymap-entries
                 settings (generix.settings::%sorted-keymap-entries s:*global-keymap*))))
      (run-check "Settings can find a shortcut by its destination"
        (member '((#x48 . #xff52) s::send-mapped-key . "PageUp") rows :test #'equal)))
    (gx:remap-key "Super+Alt+Up" "Shift+PageUp")
    (unbind-key :global-wm #x48 #xff54)
    (s::%install-global-keymap)
    (run-check "Reload preserves changes and explicit unbinds"
      (and (equal "Shift+PageUp" (nth-value 1 (lookup-key :global-wm #x48 #xff52)))
           (not (nth-value 2 (lookup-key :global-wm #x48 #xff54)))))
    (with-temp-dir (dir "key-actions")
      (let ((file (merge-pathnames "settings.lisp" dir)))
        (generix.settings:export-user-config file)
        (clrhash generix.protocol::*keymaps*)
        (setf s:*global-keymap* (s::%install-global-keymap))
        (generix.settings:load-user-config file)
        (run-check "Fresh settings replay restores the destination string and the removal"
          (and (equal "Shift+PageUp" (nth-value 1 (lookup-key :global-wm #x48 #xff52)))
               (not (nth-value 2 (lookup-key :global-wm #x48 #xff54)))))))))

(with-checks ("Key actions")
  (test-settings)
  (let ((session (make-workspace-session :library "build/libhal_mock.so" :nested-p nil
                  :headless-p t :launch-listener-p nil :launch-inspector-p nil)))
    (unwind-protect
         (progn (test-dispatch session) (test-pty session) (test-foreign session))
      (destroy-desktop-session session))))
