;;;; Run from the repository root after building the wlroots, font and PTY libraries.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.c1-test
  (:use #:cl #:generix.ui #:generix.protocol #:generix.hal #:generix.windows
        #:generix.tier1 #:generix.front-panel #:generix.session #:generix.test-helpers))
(in-package #:generix.c1-test)

(defvar *library* (or (probe-file "build/libgenerix_hal.so") (truename "build/libhal_wlroots.so")))
(defmacro check (name form) `(run-check ,name ,form))

(defun pump (s)
  (dotimes (i 4) (session-step s :timeout-ms 10)))
(defun click (s x y &optional (button 272) (mods 0))
  (let ((be (session-backend s)))
    (hal-inject-pointer-motion be x y)
    (hal-inject-pointer-button be button 1 mods)
    (hal-inject-pointer-button be button 0 mods)
    (pump s)))
(defun key (s sym mods)
  (hal-inject-key (session-backend s) 0 sym mods 1)
  (hal-inject-key (session-backend s) 0 sym mods 0)
  (pump s))

(defun check-wake ()
  (load-hal-library *library*)
  (check "HAL exports hal_wake" (sb-sys:find-foreign-symbol-address "hal_wake"))
  (let ((be (make-c-hal-backend :width 32 :height 32)))
    (unwind-protect
         (progn
           (check "Unstarted backend has no ready events" (= 0 (backend-wait-events be 0)))
           (let ((thread (sb-thread:make-thread (lambda () (sleep .025) (hal-wake be)))))
             (unwind-protect (check "Producer interrupts a blocking HAL wait" (= 1 (backend-wait-events be 1500)))
               (sb-thread:join-thread thread)))
           (check "Wake consumed exactly once" (= 0 (backend-wait-events be 0))))
      (destroy-c-hal-backend be))))

(defun check-menu (s win)
  (let* ((eng (session-engine s)) (entry (window-entry win))
         (box (find "[MENU]" (native-window-hit-boxes win) :key #'generix.canvas:presentation-box-label :test #'equal))
         (rect (engine-overlay-rect eng)))
    (check "Native frame exposes its [-] menu gadget" box)
    (flet ((open-it () (click s (+ 3 (generix.canvas:presentation-box-x box))
                              (+ 3 (generix.canvas:presentation-box-y box))))
           (row (i) (click s (+ 10 (aref rect 0)) (+ 12 (* i 26) (aref rect 1)))))
      (open-it)
      (check "Gadget opens a rendered action menu for its owner"
             (and (eql (generix.session::menu-target s) (surface-entry-id entry))
                  (/= (engine-overlay-texture eng) +hal-handle-null+)))
      (key s #xff1b 0)
      (check "Escape dismisses the menu" (null (generix.session::menu-target s)))
      (open-it) (click s 2 120)
      (check "Outside click dismisses the menu" (null (generix.session::menu-target s)))
      (open-it) (row 0)
      (check "Shade menu action acts on the owner" (surface-shaded-p entry))
      (invoke-command 'toggle-shade-window entry) (pump s)
      (open-it) (row 3)
      (check "Inspect Window explicitly inspects the owner"
             (eq entry (generix.apps:inspector-app-target (native-window-app (session-inspector-win s)))))
      (invoke-command 'focus-window entry) (pump s)
      (open-it) (row 2)
      (check "Move to Activity opens the activity submenu" (generix.session::menu-activities-p s))
      (row (position :web (engine-activities eng)))
      (check "Activity selection moves the menu owner" (eq :web (surface-entry-activity entry))))))

(defun check-inspection (s)
  (let* ((eng (session-engine s)) (chip (make-instance 'ui-presentation-chip :object nil :label "NIL"))
         (root (make-instance 'ui-root :children (list chip)))
         (win (make-native-lisp-window eng (make-instance 'ui-window-app :root root :title "C1")))
         (entry (window-entry win)))
    (push win (session-native-windows s))
    (engine-set-floating eng (surface-entry-id entry) t :x 80 :y 75 :width 400 :height 230)
    (invoke-command 'focus-window entry) (pump s)
    (let ((x (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x chip) (floor (ui-w chip) 2)))
          (y (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y chip) (floor (ui-h chip) 2))))
      (check "Pointer hits the retained presentation chip" (eq chip (generix.ui::window-node-at win x y)))
      (click s x y) (click s x y 273) (click s 5 180 273)
      (check "Ordinary chip click, widget and backdrop right-click leave Inspector closed"
             (null (session-inspector-win s)))
      ;; Backdrop right-click now opens the Desktop Context Menu; dismiss it before testing Super+?
      (key s #xff1b 0)
      (key s #x3f #x41)
      (check "Super+? arms Inspection Mode" *inspection-mode-p*)
      (key s #xff1b 0)
      (check "Escape disarms Inspection Mode" (null *inspection-mode-p*))
      (key s #x2f #x41) (click s x y)
      (check "One-shot click inspects the NIL presentation and exits"
             (and (session-inspector-win s) (null *inspection-mode-p*)
                  (null (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))))))
      (invoke-command 'focus-window entry) (pump s)
      (setf (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))) :untouched)
      (click s x y 273 #x40)
      (check "Super+Right inspects the actual NIL object"
             (null (generix.apps:inspector-app-target (native-window-app (session-inspector-win s))))))
    (invoke-command 'focus-window entry) (pump s)
    (check-menu s win)))

(defun check-panel-inspection (s)
  (let* ((fp (session-front-panel s)) (app (native-window-app (session-inspector-win s)))
         (box (find :dev (front-panel-hit-boxes fp) :key #'generix.canvas:presentation-box-object))
         (x (+ 2 (generix.canvas:presentation-box-x box))) (y (+ 2 (generix.canvas:presentation-box-y box))))
    (setf (generix.apps:inspector-app-target app) :untouched)
    (click s x y 273)
    (check "Plain right-click on an activity leaves the inspection target alone"
           (eq :untouched (generix.apps:inspector-app-target app)))
    (click s x y 273 #x40)
    (check "Super+Right on an activity inspects its descriptor"
           (eq (engine-find-activity (session-engine s) :dev) (generix.apps:inspector-app-target app)))
    (define-bar-widget :c1-nil :width 65 :builder (lambda () (make-instance 'ui-presentation-chip :object nil :label "NIL")))
    (unwind-protect
         (progn
           (pump s)
           (let* ((mount (find :c1-nil (generix.front-panel::panel-mounts fp)
                               :key (lambda (m) (instrument-name (generix.front-panel::mounted-item m)))))
                  (x (+ 5 (generix.front-panel::mount-x mount))) (y (+ 5 (generix.front-panel::mount-y mount))))
             (setf (generix.apps:inspector-app-target app) :untouched)
             (click s x y 273)
             (check "Plain right-click leaves a bar presentation alone" (eq :untouched (generix.apps:inspector-app-target app)))
             (click s x y 273 #x40)
             (check "Super+Right inspects a NIL presentation on the bar" (null (generix.apps:inspector-app-target app)))))
      (remove-bar-widget :c1-nil))))


(defun check-launcher (s)
  (key s #x20 #x40)
  (check "Super+Space opened Meta-Run" (not (null (generix.session::meta-run-window))))
  (key s #xff1b 0)
  (invoke-command 'open-launcher nil) (pump s)
  (let* ((win (generix.session::session-launcher-win s)) (app (native-window-app win)))
    (check "open-launcher opened the Run Launcher" (typep app 'generix.palette:run-launcher-app))
    (let ((items (generix.palette::%launcher-all-items app)))
      (check "Launcher includes every registered native application"
             (every (lambda (ad) (find ad items :key #'generix.palette:palette-item-object)) (list-applications)))
      (check "Files, Processes, Docs and Theme Switcher coexist with PATH executables"
             (and (every (lambda (name) (find name items :test #'equal :key #'generix.palette:palette-item-label))
                         '("Files" "Processes" "Docs" "Theme Switcher"))
                  (find :bin items :key #'generix.palette:palette-item-kind)))
      (setf (generix.palette:launcher-query app) "theme switcher")
      (generix.palette::%refilter-launcher app)
      (check "Multiword native menu ranks first"
             (equal "Theme Switcher" (generix.palette:palette-item-label (first (generix.palette:launcher-results app)))))
      (setf (generix.palette:launcher-query app) "settings")
      (generix.palette::%refilter-launcher app)
      (generix.palette:launcher-execute-selected app win (session-engine s))
      (pump s)
      (check "Selecting Settings invokes the native opener and dismisses the launcher"
             (and (null (generix.session::session-launcher-win s)) (native-window-live-p (session-settings-win s))))
      (invoke-command 'close-window (window-entry (session-settings-win s))) (pump s))))

;; A separate X client exercises the same override_redirect path as WebKitGTK.
(defun check-popup (s)
  (let* ((be (session-backend s)) (eng (session-engine s))
         (display (backend-xwayland-display be)) (focus (engine-focused-surface-id eng))
         (windows (length (engine-list-all-active-surfaces eng))))
    (check "Headless compositor has an XWayland display" (plusp (length display)))
    (uiop:with-temporary-file (:pathname source :stream out :type "c")
      (write-string "#include <X11/Xlib.h>
#include <stdio.h>
int main(void) {
    Display *d = XOpenDisplay(NULL);
    if (!d) return 1;
    XSetWindowAttributes a = {.override_redirect=True, .background_pixel=0x12ab56};
    Window w = XCreateWindow(d, DefaultRootWindow(d), 140, 180, 60, 24, 0,
                             CopyFromParent, InputOutput, CopyFromParent,
                             CWOverrideRedirect | CWBackPixel, &a);
    XMapRaised(d, w);
    XSync(d, False);
    int c;
    while ((c = getchar()) != EOF) {
        if (c == 'm') XMoveWindow(d, w, 630, 195);
        if (c == 'u') XUnmapWindow(d, w);
        if (c == 'r') XMapRaised(d, w);
        if (c == 'q') break;
        XSync(d, False);
    }
    XDestroyWindow(d, w);
    XCloseDisplay(d);
    return 0;
}" out)
      (close out)
      (uiop:with-temporary-file (:pathname exe :stream file)
        (close file)
        (uiop:run-program (list "cc" (namestring source) "-o" (namestring exe) "-lX11"))
        (let ((proc (uiop:launch-program (list "env" (format nil "DISPLAY=~A" display) (namestring exe))
                                         :input :stream :error-output *error-output*)))
          (labels ((send (c) (write-char c (uiop:process-info-input proc)) (finish-output (uiop:process-info-input proc)))
                   (color-at (pixels w x y)
                     (let ((i (* 4 (+ x (* y w)))))
                       (and (= #x12 (aref pixels i)) (= #xab (aref pixels (+ i 1))) (= #x56 (aref pixels (+ i 2))))))
                   (visible (first second)
                     (loop repeat 30 do (pump s)
                           thereis (multiple-value-bind (pixels w h) (backend-capture-rgba be (engine-output-id eng))
                                     (declare (ignore h))
                                     (and pixels (eql first (color-at pixels w 144 184))
                                          (eql second (color-at pixels w 634 199))))))
                   (unmanaged () (and (= windows (length (engine-list-all-active-surfaces eng)))
                                      (= focus (engine-focused-surface-id eng)))))
            (unwind-protect
                 (progn
                   (check "Override-redirect popup appears at root coordinates without managing or focusing it"
                          (and (visible t nil) (unmanaged)))
                   (send #\m)
                   (check "X11 geometry changes move the popup independently of the WM" (and (visible nil t) (unmanaged)))
                   (send #\u) (check "Popup unmap clears its pixels" (visible nil nil))
                   (send #\r) (check "Popup remap preserves focus" (and (visible nil t) (unmanaged)))
                   (send #\q) (check "Destroy removes the popup" (and (visible nil nil) (unmanaged))))
              (close (uiop:process-info-input proc))
              (uiop:wait-process proc))))))))


(defun check-idle (s)
  (generix.notifications:dismiss-notification :all)
  (pump s)
  (dotimes (i 64) (session-step s :timeout-ms 0))
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 4096) (session-step s :timeout-ms 0))
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "4,096 idle session steps allocated ~D B" bytes) (zerop bytes)))))

(with-checks ("Wave C1")
  (check-wake)
  (dolist (width '(1920 2560))
    (let ((s (make-workspace-session :library *library* :headless-p t :nested-p nil :width width :height 600
                                     :launch-inspector-p nil :launch-listener-p nil)))
      (unwind-protect
           (progn
             (pump s)
             (let ((rect (engine-front-panel-rect (session-engine s))))
               (check (format nil "Panel spans the entire ~Dpx output" width)
                      (and (zerop (aref rect 0)) (= width (aref rect 2))
                           (= 600 (+ (aref rect 1) (aref rect 3))))))
             (when (= width 1920)
               (check-launcher s) (check-inspection s) (check-panel-inspection s) (check-popup s) (check-idle s)))
        (destroy-desktop-session s)))))
