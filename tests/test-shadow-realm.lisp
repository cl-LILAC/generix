;;;; Exercise the WM and chooser together without starting a user's actual clients.
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.shadow-realm-test
  (:use #:cl #:generix.session #:generix.tier1 #:generix.protocol #:generix.hal
        #:generix.windows #:generix.test-helpers)
  (:local-nicknames (#:palette #:generix.palette) (#:session #:generix.session)
                    (#:tier #:generix.tier1)))
(in-package #:generix.shadow-realm-test)

(defun pump (session)
  (dotimes (i 3) (session-step session :timeout-ms 0)))

(defun key (session keysym mods)
  (dolist (state (list +hal-key-pressed+ +hal-key-released+))
    (hal-inject-key (session-backend session) 0 keysym mods state))
  (pump session))

(defun mapped (session id title)
  (let ((sid (hal-mock-inject-surface-map (session-backend session) id title 480 320)))
    (pump session)
    (tier::%find-surface-entry (session-engine session) sid)))

(defun choose (session query &key shift)
  (let* ((win (palette:meta-run-open-with-prefix query session))
         (app (native-window-app win))
         (item (first (palette:meta-run-results app))))
    (when (string-equal query "#shadow realm")
      (run-check "Meta-Run explains how to recall or leave the selection parked"
        (search "Recall here" (palette::chooser-hint app))))
    (palette:meta-run-execute-selected app win (session-engine session) :force-raw-p shift)
    (pump session)
    item))

(defun check-background-client (s)
  (let* ((eng (session-engine s))
         (before (engine-list-active-surfaces eng))
         (focus (engine-focused-surface-id eng))
         (entry (mapped s "SilverBullet" "Daily notes"))
         (sid (surface-entry-id entry)))
    (run-check "A parked map retains a live handle without a tile, activity or focus"
      (and (surface-parked-p entry) (zerop (surface-entry-output-id entry))
           (= focus (engine-focused-surface-id eng))
           (equal before (engine-list-active-surfaces eng))
           (not (member entry (engine-list-all-active-surfaces eng)))
           (member entry (engine-list-all-active-surfaces eng :include-parked t))))
    (dolist (request (list +hal-req-activate+ +hal-req-maximize+ +hal-req-fullscreen+
                           +hal-req-move+ +hal-req-resize+))
      (funcall (engine-input-callback eng) :surface-request sid request 1 0))
    (run-check "Client requests cannot surface a parked window or start a drag"
      (and (surface-parked-p entry) (= focus (engine-focused-surface-id eng))
           (zerop (engine-fullscreen-surface-id eng)) (null (session::%session-drag-mode s))))
    (session::cycle-switcher s nil)
    (run-check "No Alt+Tab candidate" (not (member sid (session::switcher-ids s))))
    (session::finish-switcher s nil)
    (let* ((row (find entry (palette::%window-items eng) :key #'palette:palette-item-object))
           (launcher (palette::make-palette-item :kind :desk :label "SilverBullet")))
      (run-check "Exact app ID finds the live client ahead of its launcher"
        (eq row (first (palette::%rank-candidates (list launcher row) "silverbullet" :bonus :blend)))))
    (invoke-command 'switch-activity :docs)
    (let ((row (choose s "silverbullet")))
      (run-check "Enter restores the same window on this Activity and focuses it"
        (and (search "Shadow Realm" (palette:palette-item-detail row))
             (eq entry (palette:palette-item-object row)) (eq :docs (surface-entry-activity entry))
             (= sid (engine-focused-surface-id eng))
             (eq entry (engine-surface-at-point eng (+ 5 (surface-entry-x entry))
                                                     (+ 5 (surface-entry-y entry)))))))
    (setf (surface-entry-title entry) "Another document")
    (invoke-command 'switch-activity :dev)
    (invoke-command 'switch-activity :docs)
    (run-check "The reveal survives focus changes and title changes"
      (eq entry (first (engine-list-active-surfaces eng))))
    (engine-set-fullscreen eng sid t)
    (key s #x71 #x40)
    (run-check "Super+Q re-parks, exits fullscreen and clears the last occupied seat"
      (and (surface-parked-p entry) (zerop (engine-focused-surface-id eng))
           (zerop (engine-fullscreen-surface-id eng)) (null (engine-list-active-surfaces eng))
           (null (engine-surface-at-point eng 50 50))))
    (invoke-command 'switch-activity :web)
    (choose s "#shadow realm" :shift t)
    (run-check "Shift+Enter also restores a parked window here"
      (and (eq :web (surface-entry-activity entry)) (= sid (engine-focused-surface-id eng))))
    (invoke-command 'close-window nil)
    (let ((old-row (find entry (palette::%window-items eng) :key #'palette:palette-item-object)))
      (engine-unregister-window eng sid)
      (let ((browser (mapped s "web-browser" "SilverBullet")))
        (run-check "An unrelated title stays visible and a stale result cannot resurrect a recycled slot"
          (and (eq entry browser) (not (surface-parked-p browser))
               (not (surface-park-on-close-p browser)) (not (palette::activate-window-item old-row))))))
    (let ((dialog (tier::%register-surface eng 201 320 200 "silverbullet" "Save" :transient-p t)))
      (run-check "Transient dialogs keep their normal close semantics"
        (not (or (surface-parked-p dialog) (surface-park-on-close-p dialog)))))
    (setf (setting-value :shadow-realm-apps) " foo, bar ")
    (run-check "The list can opt out and matches complete app IDs only"
      (and (surface-parked-p (mapped s "Bar" "Background"))
           (not (surface-parked-p (mapped s "sidebar" "Foreground")))
           (not (surface-parked-p (mapped s "silverbullet" "Dashboard")))))
    (invoke-command 'switch-activity :dev)))

(defun check-native (s)
  (let* ((eng (session-engine s)) (win (session-inspector-win s)) (entry (window-entry win))
         (sid (surface-entry-id entry)))
    (invoke-command 'focus-window entry)
    (key s #x50 #x41)
    (run-check "Super+Shift+P parks an ordinary native window and transfers focus"
      (and (surface-parked-p entry) (native-window-live-p win)
           (eq (window-entry (session-listener-win s)) (session::focused-entry eng))))
    (engine-set-fullscreen eng (engine-focused-surface-id eng) t)
    (choose s "#object inspector")
    (run-check "Recall exposes the native peer even over a fullscreen window"
      (and (eq entry (session::focused-entry eng))
           (zerop (engine-fullscreen-surface-id eng))
           (eq entry (engine-surface-at-point eng (+ 5 (surface-entry-x entry))
                                              (+ 5 (surface-entry-y entry))))))
    (invoke-command 'session::open-window-menu entry)
    (let* ((menu (session::menu-items s entry)) (rect (engine-overlay-rect eng))
           (idx (position :park menu :key #'cdr)) (backend (session-backend s)))
      (hal-inject-pointer-motion backend (+ 18f0 (aref rect 0)) (+ 17f0 (* idx 26) (aref rect 1)))
      (hal-inject-pointer-button backend 272 1 0)
      (hal-inject-pointer-button backend 272 0 0)
      (pump s)
      (run-check "The window menu parks its original target"
        (and (surface-parked-p entry) (null (session::menu-target s)))))
    (reveal-window win)
    (choose s ">park-in-shadow-realm")
    (run-check "Meta-Run's park command targets the focused window from before dismissal"
      (and (surface-parked-p entry) (not (surface-parked-p (window-entry (session-listener-win s))))))
    (reveal-window win)
    (run-check "Ordinary Close still destroys an ordinary window"
      (progn (invoke-command 'close-window entry)
             (and (not (native-window-live-p win)) (not (reveal-window sid)))))))

(with-checks ("Shadow Realm")
  (with-temp-dir (dir "shadow-realm-")
    (let ((generix.side2-ui:*side2-auto-connect* nil)
          (generix.displays:*displays-config-path* (merge-pathnames "displays.sexp" dir))
          (session::*window-rules* nil)
          (*setting-change-hook* nil))
      (let ((s (make-workspace-session :library "build/libhal_mock.so" :nested-p nil :headless-p t
                                       :width 1280 :height 800)))
        (unwind-protect
             (progn (pump s) (check-background-client s) (check-native s))
          (destroy-desktop-session s))))))
