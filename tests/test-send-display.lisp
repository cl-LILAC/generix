(require :asdf)
(require :sb-posix)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(defpackage #:generix.send-display-test
  (:use #:cl #:generix.hal #:generix.protocol #:generix.session #:generix.windows
        #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:p #:generix.palette)))
(in-package #:generix.send-display-test)

(defun pump (s)
  (dotimes (i 4) (session-step s :timeout-ms 5)))

(defun check-displays (s)
  (let* ((eng (session-engine s))
         (one (window-entry (session-listener-win s)))
         (two (window-entry (session-inspector-win s)))
         (heads (engine-list-outputs eng))
         (first (output-entry-id (first heads)))
         (second (output-entry-id (second heads)))
         (third (output-entry-id (third heads))))
    (invoke-command 'focus-window two)
    (engine-set-output-layout-mode eng third :tabbed)
    (let* ((win (invoke-command 'p:open-meta-run ">send window to display 3"))
           (app (native-window-app win)))
      (run-check "Meta-Run lists connected display commands and captures pre-dialog focus"
        (and (equal (p:palette-item-label (first (p:meta-run-results app))) "Send window to display 3")
             (= 3 (length (generix.session::display-command-items eng)))))
      (p:meta-run-execute-selected app win eng))
    (pump s)
    (run-check "Display 3 receives the Inspector in its own layout and retains keyboard focus"
      (and (= third (surface-entry-output-id two) (engine-focused-output-id eng))
           (= (surface-entry-id two) (engine-focused-surface-id eng))
           (engine-surface-presented-p eng two)
           (>= (surface-entry-x two) (output-entry-x (third heads)))
           (= first (surface-entry-output-id one))
           (> (surface-entry-width one) 600)))
    (dolist (state '(1 0)) (hal-inject-key (session-backend s) 0 #x32 #x44 state))
    (pump s)
    (run-check "Super+Ctrl+2 moves the focused tile and leaves its workspace unchanged"
      (and (= second (surface-entry-output-id two) (engine-focused-output-id eng))
           (eq (engine-active-activity eng) (surface-entry-activity two))))
    (run-check "Unconnected, zero and negative display numbers do nothing"
      (and (notany (lambda (n) (invoke-command 'send-window-to-display n)) '(0 4 -1))
           (= second (surface-entry-output-id two))))
    (engine-set-floating eng (surface-entry-id two) t :x 890 :y 100 :width 290 :height 200)
    (invoke-command 'send-window-to-display 1)
    (run-check "Floating transfer preserves output-local position, size and damage"
      (and (= first (surface-entry-output-id two)) (= 90 (surface-entry-x two))
           (= 100 (surface-entry-y two)) (= 290 (surface-entry-width two))
           (native-window-dirty-p (session-inspector-win s))))
    (let ((stale (third (generix.session::display-command-items eng)))
          (config (backend-probe-outputs (session-backend s))))
      (setf (getf (third config) :enabled) nil)
      (assert (backend-apply-output-config (session-backend s) config))
      (pump s)
      (run-check "An unplugged display cannot receive an old selection"
        (and (null (funcall (p:palette-item-action-fn stale)))
             (= first (surface-entry-output-id two))
             (= 2 (length (generix.session::display-command-items eng))))))
    (let ((stale (second (generix.session::display-command-items eng))))
      (invoke-command 'close-window two)
      (pump s)
      (run-check "Closing the target cannot redirect a delayed command to another window"
        (and (null (funcall (p:palette-item-action-fn stale)))
             (= first (surface-entry-output-id one)))))))

(with-checks ("Send window to display")
  (run-check "The display command has public documentation"
    (not (find 'send-window-to-display
               (generix.workbench:audit-exported-docstrings :generix.session) :key #'second)))
  (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "3" 1)
  (let ((s (make-workspace-session :library "build/libhal_mock.so" :nested-p nil :headless-p t
                                   :width 800 :height 600)))
    (unwind-protect (progn (pump s) (check-displays s))
      (destroy-desktop-session s))))
