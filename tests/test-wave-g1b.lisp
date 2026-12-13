(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(unless (find-package :generix.brightness)
  (load (merge-pathnames "../lisp/brightness.lisp" *load-truename*)))

(defpackage #:generix.g1b-tests
  (:use #:cl #:generix.test-helpers #:generix.tier1)
  (:local-nicknames (#:s #:generix.session) (#:n #:generix.nyxt-bridge)
                    (#:b #:generix.brightness)))
(in-package #:generix.g1b-tests)

(defun position-of (entry)
  (list (surface-entry-x entry) (surface-entry-y entry)))

(defun test-desktop ()
  (let* ((session (s:make-workspace-session :library "build/libhal_mock.so" :nested-p nil :headless-p t
                                            :launch-listener-p nil :launch-inspector-p nil))
         (engine (s:session-engine session)))
    (unwind-protect
         (progn
           (run-check "BSP is the engine and Settings Studio default"
             (and (eq :bsp (engine-layout-mode engine))
                  (eq :bsp (generix.protocol:setting-value :default-layout))
                  (equal '(member :bsp :tabbed :floating)
                         (generix.protocol:setting-value-type (generix.protocol:find-setting :default-layout)))))
           (run-check "Legacy layouts normalize at the engine and settings boundaries"
             (loop for alias in '(:monocle :master-stack :tiled) for mode in '(:tabbed :bsp :bsp)
                   always (and (eq mode (engine-set-layout-mode engine alias))
                               (progn (setf (generix.protocol:setting-value :default-layout :by :config) alias)
                                      (eq mode (generix.protocol:setting-value :default-layout))))))
           (with-temp-dir (dir "legacy-layout")
             (let ((file (merge-pathnames "config.lisp" dir)))
               (with-open-file (out file :direction :output)
                 (write-line "(setf (generix.protocol:setting-value :default-layout :by :config) :master-stack)" out))
               (run-check "A legacy user config loads with a canonical value"
                 (and (generix.settings:load-user-config file)
                      (eq :bsp (generix.protocol:setting-value :default-layout))))))
           (let* ((entries (loop repeat 4 collect (engine-register-native-window engine "Tile")))
                  (positions (mapcar #'position-of entries))
                  (source (first entries)) (sid (surface-entry-id source)))
             (setf (engine-focused-surface-id engine) sid)
             (engine-bsp-move-window engine :right)
             (run-check "Right reaches the upper right tile" (equal (position-of source) (third positions)))
             (engine-bsp-move-window engine :down)
             (run-check "Down reaches the lower right tile and preserves focus"
               (and (equal (position-of source) (fourth positions)) (= sid (engine-focused-surface-id engine))))
             (engine-bsp-move-to-corner engine :top-left)
             (run-check "Jump to the opposite corner" (equal (position-of source) (first positions)))
             (engine-bsp-swap-windows engine sid (surface-entry-id (second entries)))
             (run-check "Swap by surface ID exchanges both leaves"
               (and (equal (position-of source) (second positions))
                    (equal (position-of (second entries)) (first positions))))
             (run-check "Rotation visits all slots and wraps backwards"
               (and (loop for coords in (list (third positions) (fourth positions)
                                              (first positions) (second positions))
                          always (progn (engine-bsp-rotate-position engine)
                                        (equal coords (position-of source))))
                    (progn (engine-bsp-rotate-position engine -1)
                           (equal (position-of source) (first positions)))))
             ;; Two offset leaves have no shared projection. The adjacent
             ;; full-size peers normally mask this fallback in balanced trees.
             (let ((other (second entries)))
               (dolist (entry (cddr entries)) (engine-set-floating engine (surface-entry-id entry) t))
               (setf (surface-entry-x source) 10 (surface-entry-y source) 10
                     (surface-entry-width source) 100 (surface-entry-height source) 100
                     (surface-entry-x other) 140 (surface-entry-y other) 140
                     (surface-entry-width other) 100 (surface-entry-height other) 100)
               (run-check "Diagonal move uses the remaining half-plane candidate"
                 (eq source (engine-bsp-move-window engine :right)))
               (engine-set-layout-mode engine :tabbed)
               (setf (engine-focused-surface-id engine) (surface-entry-id other))
               (let ((home (engine-find-activity engine (engine-active-activity engine))))
                 (run-check "Activity tracks focus before switching away"
                   (= (surface-entry-id other) (activity-last-focused-id home)))
                 (engine-set-activity engine :web)
                 (engine-set-activity engine home)
                 (run-check "Returning to a tabbed Activity restores Tab 2"
                   (= (surface-entry-id other) (engine-focused-surface-id engine)))
                 (engine-set-activity engine :web)
                 (engine-unregister-window engine (surface-entry-id other))
                 (engine-set-activity engine home)
                 (run-check "Closing an inactive tab clears remembered focus"
                   (let ((fallback (surface-entry-id (first (engine-list-active-surfaces engine)))))
                     (and (= fallback (engine-focused-surface-id engine))
                          (= fallback (activity-last-focused-id home)))))))))
      (s:destroy-desktop-session session))))

(defun put-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede) (write-string text out)))

(defun test-brightness ()
  (with-temp-dir (dir "backlight")
    (let* ((b:*brightness-sysfs-root* dir)
           (level (merge-pathnames "intel_backlight/brightness" dir))
           (log (merge-pathnames "args" dir))
           (b:*brightness-command* (namestring (merge-pathnames "fixture-ctl" dir))))
      (run-check "Empty backlight class" (not (b:brightness-available-p)))
      (put-text (merge-pathnames "intel_backlight/max_brightness" dir) "200")
      (put-text level "75")
      (run-check "Read named backlight and round to an integer percentage"
        (and (b:brightness-available-p) (equal "intel_backlight" (b:brightness-device-name))
             (= 38 (b:brightness-get-percent))))
      (run-check "Explicit set and step-down floor"
        (and (= 8 (b:brightness-set-percent 8)) (= 16 (parse-integer (uiop:read-file-string level)))
             (= 5 (b:brightness-down 20)) (= 10 (parse-integer (uiop:read-file-string level)))
             (= 0 (b:brightness-set-percent 0)) (= 0 (b:brightness-get-percent))
             (= 100 (b:brightness-up 150))))
      (put-text b:*brightness-command*
                (format nil "#!/bin/sh~%printf '%s\\n' \"$@\" > '~A'~%" (namestring log)))
      (sb-posix:chmod b:*brightness-command* #o700)
      (sb-posix:chmod (namestring level) #o444)
      (unwind-protect
           (run-check "Permission denial invokes only the selected backlight through the bounded helper"
             (and (= 12 (b:brightness-set-percent 12))
                  (equal '("--class" "backlight" "--device" "intel_backlight" "set" "12%")
                         (uiop:read-file-lines log))))
        (sb-posix:chmod (namestring level) #o600)))))

(defun test-bridge ()
  (with-temp-dir (dir "nyxt-bridge")
    (let* ((n:*nyxt-socket-path* (namestring (merge-pathnames "bridge.sock" dir)))
           (n:*nyxt-endpoint* nil)
           (old (uiop:getenv "GENERIX_NYXT_SOCKET"))
           (thread nil))
      (run-check "Default endpoint is the dedicated Generix socket"
        (let ((n:*nyxt-socket-path* nil))
          (unwind-protect
               (progn (sb-posix:unsetenv "GENERIX_NYXT_SOCKET")
                      (uiop:string-suffix-p (n::endpoint) "/generix/nyxt-bridge.sock"))
            (when old (sb-posix:setenv "GENERIX_NYXT_SOCKET" old 1)))))
      (run-check "Missing socket does not schedule a connection"
        (and (null (n:refresh-nyxt)) (not (n:nyxt-busy-p))
             (search "[G]" n::*message*)))
      (run-check "Palette enumeration never starts a transport"
        (let ((n:*nyxt-transport* (lambda (&rest args) (declare (ignore args)) (error "unexpected I/O"))))
          (n:nyxt-palette-candidates)
          (not (n:nyxt-busy-p))))
      ;; Load the actual generated listener with a synchronous renderer fixture.
      ;; Exercise the same accepted stream and the Unicode reply framing.
      (let* ((nyxt (or (find-package "NYXT") (make-package "NYXT" :use '("CL"))))
             (*package* (or (find-package "NYXT-USER") (make-package "NYXT-USER" :use '("CL"))))
             (dispatch (intern "FFI-WITHIN-RENDERER-THREAD" nyxt))
             (config (n:nyxt-generate-generix-config :no-theme)))
        (eval (list 'defgeneric dispatch '(thunk)))
        (eval (list 'defmethod dispatch '(thunk) '(funcall thunk)))
        (set (intern "*BROWSER*" nyxt) nil)
        (unwind-protect
             (progn
               (sb-posix:setenv "GENERIX_NYXT_SOCKET" n:*nyxt-socket-path* 1)
               (with-input-from-string (in config :start (search "(require :sb-bsd-sockets)" config))
                 (loop for form = (read in nil nil) while form do (eval form)))
               (setf thread (symbol-value (find-symbol "*GENERIX-LISTENER-THREAD*" *package*)))
               (loop repeat 100 until (probe-file n:*nyxt-socket-path*) do (sleep 0.01))
               (run-check "Generated Unix server evaluates on renderer dispatcher and replies on the same stream"
                 (and (equal '("λ") (n::parse-reply
                                     (sb-ext:with-timeout 3
                                       (n::unix-eval n:*nyxt-socket-path* "(list \"λ\")"))))
                      (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat n:*nyxt-socket-path*)))))))
          (when (and thread (sb-thread:thread-alive-p thread))
            (sb-thread:terminate-thread thread)
            (sb-thread:join-thread thread :default nil))
          (if old (sb-posix:setenv "GENERIX_NYXT_SOCKET" old 1)
              (sb-posix:unsetenv "GENERIX_NYXT_SOCKET")))))))

(with-checks ("Wave G1-B")
  (test-desktop)
  (test-brightness)
  (test-bridge))
