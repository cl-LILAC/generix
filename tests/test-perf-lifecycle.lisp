;;;; Regression tests for Wave 1A: Generix Reload & Lifecycle Leak Fixes.
;;;;
;;;; Run from repo root:
;;;;   HOME=/tmp/generix-test-perf-lifecycle sbcl --noinform --non-interactive \
;;;;     --load tests/test-perf-lifecycle.lisp

(require :sb-posix)
(let* ((caller (or (sb-posix:getenv "HOME") ""))
       (home (if (eql 0 (search "/tmp/generix-test-" caller))
                 (concatenate 'string (string-right-trim "/" caller) "/")
                 "/tmp/generix-test-perf-lifecycle/")))
  (ensure-directories-exist home)
  (sb-posix:setenv "HOME" home 1)
  (sb-posix:setenv "XDG_CONFIG_HOME" (concatenate 'string home ".config") 1))

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-lifecycle-tests
  (:use #:cl #:generix.protocol #:generix.hal #:generix.tier1 #:generix.windows
        #:generix.apps #:generix.overlay #:generix.session #:generix.test-helpers)
  (:local-nicknames (#:fb #:generix.fb-backend)
                    (#:pi #:generix.process-inspector)
                    (#:gbc #:generix.gbc-studio)
                    (#:wb #:generix.workbench)
                    (#:s2ui #:generix.side2-ui)))
(in-package #:generix.perf-lifecycle-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

(defun pump (s &optional (n 4))
  (loop repeat n do (session-step s :timeout-ms 0)))

(defun call-with-session (fn)
  (let ((mock-so (probe-file "build/libhal_mock.so")))
    (if mock-so
        (let ((s (make-workspace-session :library "build/libhal_mock.so"
                                         :nested-p nil :headless-p t
                                         :width 1280 :height 800
                                         :launch-listener-p nil :launch-inspector-p nil)))
          (unwind-protect (funcall fn s) (destroy-desktop-session s)))
        (let* ((names '(load-hal-library make-c-hal-backend destroy-c-hal-backend))
               (old (mapcar #'symbol-function names))
               (factory (lambda (&key (width 1280) (height 800) (refresh-hz 60) &allow-other-keys)
                          (let ((b (fb:make-lisp-framebuffer-backend
                                    :width width :height height :refresh-hz refresh-hz)))
                            (backend-start b)
                            b))))
          (unwind-protect
               (progn
                 (setf (symbol-function 'load-hal-library) #'identity
                       (symbol-function 'make-c-hal-backend) factory
                       (symbol-function 'destroy-c-hal-backend) #'backend-stop)
                 (let ((s (make-workspace-session :headless-p t :nested-p nil
                                                  :width 1280 :height 800
                                                  :launch-listener-p nil :launch-inspector-p nil)))
                   (unwind-protect (funcall fn s) (destroy-desktop-session s))))
            (mapc (lambda (sym orig) (setf (symbol-function sym) orig)) names old))))))

;;; ---------------------------------------------------------------------------
;;; 1. Native Window Close Lifecycle & Singleton Cleanup
;;; ---------------------------------------------------------------------------

(defun native-window-lifecycle-tests (s)
  (let ((eng (session-engine s)))
    ;; Closing singleton & non-singleton windows directly via window-close-request
    ;; (the same path used by clicking the [CLOSE] titlebar gadget) must remove
    ;; them from session-native-windows and clear all singleton slots.
    (let* ((lw (invoke-command 'open-listener nil))
           (iw (invoke-command 'open-inspector nil))
           (sw (invoke-command 'open-settings nil))
           (ew (invoke-command 'open-editor nil))
           (dw (invoke-command 'launch-docs-window nil)))
      (pump s 2)
      (check "Opened native windows are tracked in session-native-windows and singleton slots"
        (and (member lw (session-native-windows s))
             (member iw (session-native-windows s))
             (member sw (session-native-windows s))
             (member ew (session-native-windows s))
             (member dw (session-native-windows s))
             (eq lw (session-listener-win s))
             (eq iw (session-inspector-win s))
             (eq sw (session-settings-win s))
             (eq ew (session-editor-win s))))

      (window-close-request lw eng)
      (window-close-request iw eng)
      (destroy-native-lisp-window sw eng)
      (window-close-request ew eng)
      (window-close-request dw eng)
      (pump s 2)

      (check "Direct window-close-request and destroy-native-lisp-window remove windows from session-native-windows"
        (and (not (member lw (session-native-windows s)))
             (not (member iw (session-native-windows s)))
             (not (member sw (session-native-windows s)))
             (not (member ew (session-native-windows s)))
             (not (member dw (session-native-windows s)))))

      (check "Direct close clears singleton window slots on session"
        (and (null (session-listener-win s))
             (null (session-inspector-win s))
             (null (session-settings-win s))
             (null (session-editor-win s))))

      ;; Re-destroying an already-closed native window must remain safe and idempotent.
      (check "Second destroy-native-lisp-window on a closed window is idempotent"
        (progn
          (destroy-native-lisp-window lw eng)
          (destroy-native-lisp-window sw eng)
          (and (null (session-listener-win s))
               (null (session-settings-win s))))))

    ;; Workbench stowing keeps session-workbench-win alive while real close clears it.
    (let* ((wb-win (invoke-command 'open-workbench nil))
           (wb-app (native-window-app wb-win)))
      (pump s 2)
      (wb:toggle-super-workbench nil)
      (pump s 2)
      (check "Stowing Super-Workbench preserves session-workbench-win for resurface"
        (and (not (native-window-live-p wb-win))
             (eq wb-win (session-workbench-win s))
             (member wb-win (session-native-windows s))))
      (let ((resurfaced (wb:toggle-super-workbench nil)))
        (pump s 2)
        (check "Resurfacing stowed Super-Workbench reuses the same workbench-app"
          (and (native-window-live-p resurfaced)
               (eq wb-app (native-window-app resurfaced))
               (eq resurfaced (session-workbench-win s))))
        (window-close-request resurfaced eng)
        (pump s 2)
        (check "Direct close on Super-Workbench clears session-workbench-win and session-native-windows"
          (and (null (session-workbench-win s))
               (not (member resurfaced (session-native-windows s)))))))

    ;; Side2 Mission Control close remains clean and idempotent.
    (let ((s2ui:*side2-auto-connect* nil))
      (let ((mc-win (invoke-command 'open-side2-mission-control nil)))
        (pump s 2)
        (window-close-request mc-win eng)
        (pump s 2)
        (check "Direct close on Side2 Mission Control clears session-side2-win and session-native-windows"
          (and (null (session-side2-win s))
               (not (member mc-win (session-native-windows s)))))))))

;;; ---------------------------------------------------------------------------
;;; 2. Bounded Splice Tables (Listener & HUD)
;;; ---------------------------------------------------------------------------

(defun splice-table-bound-tests ()
  (let* ((listener (make-instance 'presentation-listener-app))
         (ltable (listener-app-splice-table listener))
         (llimit generix.apps::*listener-splice-table-limit*)
         (nil-id nil))
    (loop for i from 1 to 250 do
      (let* ((val (if (= i 240) nil (list :item i)))
             (sid (listener-app-splice-object listener val (format nil "item-~D" i))))
        (when (= i 240) (setf nil-id sid))))
    (check "Listener splice-table stays bounded after 250 splices"
      (and (= (hash-table-count ltable) llimit)
           (<= (hash-table-count ltable) 128)))
    (check "Listener splice-table evicts oldest IDs while keeping recent IDs (including NIL) resolvable"
      (and (not (nth-value 1 (gethash 1 ltable)))
           (not (nth-value 1 (gethash 50 ltable)))
           (not (nth-value 1 (gethash (- 250 llimit) ltable)))
           (equal '(:item 250) (gethash 250 ltable))
           (equal (list :item (1+ (- 250 llimit))) (gethash (1+ (- 250 llimit)) ltable))
           (equal '(nil t) (multiple-value-list (gethash nil-id ltable))))))

  (let* ((hud (make-hud-state))
         (htable (hud-splice-table hud))
         (hlimit generix.overlay::*hud-splice-table-limit*)
         (nil-id nil))
    (loop for i from 1 to 250 do
      (let* ((val (if (= i 245) nil (list :hud-item i)))
             (sid (hud-splice-presentation hud val (format nil "hud-~D" i))))
        (when (= i 245) (setf nil-id sid))))
    (check "HUD splice-table stays bounded after 250 splices"
      (and (= (hash-table-count htable) hlimit)
           (<= (hash-table-count htable) 128)))
    (check "HUD splice-table evicts oldest IDs while keeping recent IDs (including NIL) resolvable"
      (and (not (nth-value 1 (gethash 1 htable)))
           (not (nth-value 1 (gethash 50 htable)))
           (not (nth-value 1 (gethash (- 250 hlimit) htable)))
           (equal '(:hud-item 250) (gethash 250 htable))
           (equal (list :hud-item (1+ (- 250 hlimit))) (gethash (1+ (- 250 hlimit)) htable))
           (equal '(nil t) (multiple-value-list (gethash nil-id htable)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Activity Monitor (*active-monitors* & :activity-monitor Poller Cleanup)
;;; ---------------------------------------------------------------------------

(defun process-inspector-lifecycle-tests (s)
  (let* ((eng (session-engine s))
         (w1 (invoke-command 'pi:open-process-inspector nil))
         (a1 (native-window-app w1))
         (w2 (invoke-command 'pi:open-process-inspector nil))
         (a2 (native-window-app w2)))
    (pump s 2)
    (check "Opening two Activity Monitors registers both in *active-monitors* and poller"
      (and (member a1 pi::*active-monitors*)
           (member a2 pi::*active-monitors*)
           (assoc :activity-monitor *session-step-pollers*)))

    (window-close-request w1 eng)
    (pump s 2)
    (check "Closing first Activity Monitor removes it while keeping second and poller active"
      (and (not (member a1 pi::*active-monitors*))
           (not (member w1 (session-native-windows s)))
           (member a2 pi::*active-monitors*)
           (assoc :activity-monitor *session-step-pollers*)))

    (window-close-request w2 eng)
    (pump s 2)
    (check "Closing last Activity Monitor empties *active-monitors* and unregisters poller"
      (and (null pi::*active-monitors*)
           (not (member w2 (session-native-windows s)))
           (null (assoc :activity-monitor *session-step-pollers*))))

    ;; Re-opening re-registers cleanly.
    (let* ((w3 (invoke-command 'pi:open-process-inspector nil))
           (a3 (native-window-app w3)))
      (pump s 2)
      (check "Re-opening Activity Monitor re-registers *active-monitors* and poller"
        (and (member a3 pi::*active-monitors*)
             (assoc :activity-monitor *session-step-pollers*)))
      (window-close-request w3 eng)
      (pump s 2)
      (check "Closing re-opened Activity Monitor cleans up again"
        (and (null pi::*active-monitors*)
             (null (assoc :activity-monitor *session-step-pollers*)))))))

;;; ---------------------------------------------------------------------------
;;; 4. CHROMA Studio Machine Close & MCP Retention Guard
;;; ---------------------------------------------------------------------------

(defun gbc-studio-lifecycle-tests (s)
  (let ((eng (session-engine s)))
    (multiple-value-bind (win app) (gbc:launch-gbc-studio-with-rom nil :backend :mock)
      (let ((m (gbc:studio-machine app)))
        (pump s 2)
        (check "CHROMA Studio launches with an open machine tracked in *gbc-studios*"
          (and (gbc:gbc-open-p m)
               (member app gbc:*gbc-studios*)
               (member win (session-native-windows s))))
        (window-close-request win eng)
        (pump s 2)
        (check "Closing CHROMA Studio closes its machine and detaches window and studio"
          (and (not (gbc:gbc-open-p m))
               (not (member app gbc:*gbc-studios*))
               (not (member win (session-native-windows s)))))
        (check "Double-closing CHROMA Studio window/app is safe and idempotent"
          (progn
            (app-window-closing app win)
            (destroy-native-lisp-window win eng)
            (not (gbc:gbc-open-p m))))))

    ;; If a running MCP server explicitly holds the machine, closing the UI window
    ;; must NOT close that shared machine out from under the server.
    (let* ((shared-m (gbc:make-mock-gbc-machine :title "MCP-SHARED"))
           (srv (make-instance 'gbc:gbc-mcp-server :machine shared-m))
           (app (make-instance 'gbc:gbc-studio-app :machine shared-m))
           (win (make-native-lisp-window eng app :title "CHROMA Studio" :app-id "gbc-studio")))
      (push win (session-native-windows s))
      (setf (gbc:mcp-server-running-p srv) t)
      (let ((gbc:*gbc-mcp-server* srv))
        (window-close-request win eng)
        (pump s 2)
        (check "Closing CHROMA Studio preserves machine while running *gbc-mcp-server* holds it"
          (and (gbc:gbc-open-p shared-m)
               (not (member app gbc:*gbc-studios*))
               (not (member win (session-native-windows s))))))
      (setf (gbc:mcp-server-running-p srv) nil)
      (gbc:gbc-close shared-m))))

;;; ---------------------------------------------------------------------------
;;; 5. Reload Settling & Non-Redundant Theme Generation
;;; ---------------------------------------------------------------------------

(defun reload-settling-tests (s)
  (pump s 4)
  (let ((gen-before (generix.theme:theme-generation)))
    (check "reload-generix succeeds and settles without spurious theme-generation bump"
      (and (invoke-command 'reload-generix nil)
           (= gen-before (generix.theme:theme-generation))
           (= (generix.theme:theme-generation) (generix.session::%session-last-theme-gen s)))))
  ;; Verify 0 B idle allocation gate still holds after reload.
  (generix.notifications:dismiss-notification :all)
  (setf (generix.session::next-widget-poll s) most-positive-fixnum)
  (let ((quota-pkg (find-package :generix.ai-quota)))
    (when quota-pkg
      (let ((sym (find-symbol "*NEXT-CHECK*" quota-pkg)))
        (when (and sym (boundp sym))
          (setf (symbol-value sym) most-positive-fixnum)))))
  (let ((sw-pkg (find-package :generix.switchyard-app)))
    (when sw-pkg
      (let ((sym (find-symbol "*NEXT-POLL*" sw-pkg)))
        (when (and sym (boundp sym))
          (setf (symbol-value sym) most-positive-fixnum)))))
  (pump s 16)
  (sb-ext:gc :full t)
  (sb-impl::run-pending-finalizers)
  (sb-ext:gc :full t)
  (pump s 64)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 1024) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "1024 idle session-step calls after reload allocated ~D B" bytes)
        (zerop bytes)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Wave 1A Perf & Lifecycle")
  (splice-table-bound-tests)
  (call-with-session
   (lambda (s)
     (native-window-lifecycle-tests s)
     (process-inspector-lifecycle-tests s)
     (gbc-studio-lifecycle-tests s)
     (reload-settling-tests s))))
(format t "~&Wave 1A Perf & Lifecycle checks passed.~%")
