;;;; Standalone. Run under agent-heavy with a private HOME.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(unless (find-package :generix.nyxt-bridge)
  (load "apps/nyxt-bridge/nyxt-bridge.lisp"))

(defpackage #:generix.nyxt-tests
  (:use #:cl #:generix.protocol #:generix.session #:generix.ui #:generix.windows
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:n #:generix.nyxt-bridge) (#:p #:generix.palette)
                    (#:sock #:sb-bsd-sockets) (#:wb #:generix.workbench)))
(in-package #:generix.nyxt-tests)

(defun check (label ok) (record-check label ok))

;; Only names for the source reader. No browser dependency or client-side EVAL.
(dolist (spec '(("NYXT" "*BROWSER*" "CURRENT-WINDOW" "BROWSER" "THEME" "SEARCH-ENGINES" "SEARCH-ENGINE" "DEFINE-COMMAND-GLOBAL"
                 "DEFINE-INTERNAL-PAGE-COMMAND-GLOBAL" "DEFINE-MODE" "VISIBLE-IN-STATUS-P"
                 "KEYSCHEME-MAP" "INPUT-BUFFER" "WEB-BUFFER" "PROMPT-BUFFER" "STATUS-BUFFER"
                 "DEFAULT-MODES" "HEIGHT" "SHOW-TABS-P" "STYLE" "FORMAT-STATUS" "WINDOW" "BUFFER"
                 "BUFFER-LIST" "WINDOW-LIST" "KEY-STACK" "MODES" "URL" "TITLE" "RENDER-URL"
                 "KEYSCHEME" "COPY-TO-CLIPBOARD" "FORMAT-STATUS-TABS"
                 "FORMAT-STATUS-NEW-BUFFER" "FORMAT-STATUS-URL" "BUFFER-LOADED-HOOK"
                 "BUFFER-DELETE-HOOK" "CURRENT-KEYMAPS-HOOK" "WINDOW-SET-BUFFER-HOOK"
                 "BUFFER-AFTER-MAKE-HOOK" "WINDOW-MAKE-HOOK" "AFTER-STARTUP-HOOK"
                 "PROMPT-BUFFER-MAKE-HOOK" "PROMPT-BUFFER-READY-HOOK" "CURRENT-PROMPT-BUFFER"
                 "PS-EVAL" "ECHO" "ECHO-WARNING" "SET-URL" "SET-URL-NEW-BUFFER" "CLIPBOARD-TEXT"
                 "FFI-BUFFER-LOAD" "MAKE-BUFFER-FOCUS" "RELOAD-CURRENT-BUFFER"
                 "SWITCH-BUFFER" "SWITCH-BUFFER-NEXT" "SWITCH-BUFFER-PREVIOUS"
                 "DELETE-CURRENT-BUFFER" "REOPEN-BUFFER" "COPY-URL" "COPY-TITLE"
                 "EXECUTE-COMMAND" "BASE-MODE" "ENABLE-MODES*" "DISABLE-MODES*" "ENABLED-MODES"
                 "FORWARD-INPUT-EVENTS-P" "ENABLE-MODE-HOOK" "DISABLE-MODE-HOOK")
                ("NYXT/MODE/BOOKMARK" "SET-URL-FROM-BOOKMARK" "ADD-BOOKMARK" "BOOKMARK-MODE")
                ("NYXT/MODE/EMACS" "EMACS-MODE")
                ("NYXT/MODE/VI" "VI-NORMAL-MODE" "VI-NORMAL-MODE-P" "VI-INSERT-MODE" "VI-INSERT-MODE-P"
                 "UNFOCUS-CURRENT-ELEMENT")
                ("NYXT/MODE/PASSTHROUGH" "PASSTHROUGH-MODE" "PASSTHROUGH-MODE-P")
                ("NYXT/MODE/DOCUMENT" "SCROLL-DOWN" "SCROLL-UP" "SCROLL-LEFT" "SCROLL-RIGHT"
                 "SCROLL-PAGE-DOWN" "SCROLL-PAGE-UP" "SCROLL-TO-TOP" "SCROLL-TO-BOTTOM"
                 "DOCUMENT-MODE")
                ("NYXT/MODE/HISTORY" "HISTORY-BACKWARDS" "HISTORY-FORWARDS" "LIST-HISTORY"
                 "HISTORY-MODE")
                ("NYXT/MODE/HINT" "FOLLOW-HINT" "FOLLOW-HINT-NEW-BUFFER"
                 "FOLLOW-HINT-NEW-BUFFER-FOCUS" "HINT-MODE")
                ("NYXT/MODE/SEARCH-BUFFER" "SEARCH-BUFFER" "REMOVE-SEARCH-MARKS"
                 "SEARCH-BUFFER-MODE")
                ("NYXT/MODE/PROMPT-BUFFER" "QUIT-PROMPT-BUFFER" "NEXT-SUGGESTION"
                 "PREVIOUS-SUGGESTION" "NEXT-PAGE" "PREVIOUS-PAGE" "NEXT-SOURCE" "PREVIOUS-SOURCE"
                 "INSERT-CURRENT-SUGGESTION" "RUN-ACTION-ON-RETURN" "SET-ACTION-ON-RETURN"
                 "MOVE-START-OF-INPUT" "MOVE-END-OF-INPUT")
                ("NYXT/MODE/AUTOFILL" "AUTOFILL-MODE")
                ("NYXT/MODE/SPELL-CHECK" "SPELL-CHECK-MODE")
                ("NYXT/MODE/PASSWORD" "PASSWORD-MODE")
                ("NYXT/MODE/ANNOTATE" "ANNOTATE-MODE")
                ("NYXT/MODE/AUTHENTICATOR" "AUTHENTICATOR-MODE")
                ("NYXT/KEYSCHEME" "VI-NORMAL" "VI-INSERT" "DEFAULT")
                ("NKEYMAPS" "DEFINE-KEYSCHEME-MAP" "KEYS->KEYSPECS" "GET-KEYMAP")
                ("NHOOKS" "ADD-HOOK")
                ("SPINNERET" "WITH-HTML-STRING")
                ("QURI" "URI")
                ("CEF" "LAUNCH-OPTIONS")
                ("NFILES" "CONTENT")
                ("PS" "CHAIN" "@" "CREATE")
                ("THEME" "THEME" "THEMED-CSS" "BACKGROUND-COLOR" "BACKGROUND-COLOR-"
                 "ON-BACKGROUND-COLOR" "PRIMARY-COLOR" "ON-PRIMARY-COLOR" "SECONDARY-COLOR"
                 "ON-SECONDARY-COLOR" "ACTION-COLOR" "HIGHLIGHT-COLOR" "SUCCESS-COLOR"
                 "WARNING-COLOR" "MONOSPACE-FONT-FAMILY")
                ("IOLIB" "WITH-OPEN-SOCKET")))
  (let ((package (or (find-package (first spec))
                     (make-package (first spec) :use nil))))
    (dolist (name (rest spec))
      (export (intern name package) package))))

(defun read-source (text)
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (with-input-from-string (s text)
        (prog1 (read s) (assert (eq :end (read s nil :end))))))))

(defun wire (data)
  (with-standard-io-syntax (let ((*print-readably* nil)) (write-to-string data))))

(defparameter *rows*
  '(("12" "A tour of Nyxt" "https://nyxt.atlas.engineer/documentation" "web-mode, emacs-mode"
     "Follow links, inspect the current buffer and explore the commands behind a living Common Lisp browser.")
    ("8" "The Art of the Metaobject Protocol" "https://clos-mop.hexstreamsoft.com/" "web-mode" "")
    ("15" "LispWorks HyperSpec" "https://www.lispworks.com/documentation/HyperSpec/" "web-mode" "")
    ("2" "SBCL manual" "https://www.sbcl.org/manual/" "web-mode" "")
    ("16" "Wayland protocols" "https://wayland.app/protocols/" "web-mode" "")
    ("5" "The Common Lisp Cookbook" "https://lispcookbook.github.io/cl-cookbook/" "web-mode" "")
    ("7" "CLIM presentation types" "https://clim.common-lisp.dev/" "web-mode" "")
    ("9" "Quicklisp library index" "https://www.quicklisp.org/" "web-mode" "")))
(defvar *calls* nil)
(defvar *desktop-thread* sb-thread:*current-thread*)
(defvar *current* "12")
(defvar *revision* nil)
(defun snapshot ()
  (list "snapshot" *current*
        (if *revision*
            (cons (list* "12" "Nyxt λ manual" (cddar *rows*)) (rest *rows*)) *rows*)
        '(("12" "Lisp references" "https://lisp-lang.org/" "" "")
          ("21" "Nyxt source" "https://github.com/atlas-engineer/nyxt" "" ""))
        '(("12" "HyperSpec index" "https://clhs.lisp.se/" "" ""))))

(defun mock-transport (endpoint op source)
  (assert (not (eq *desktop-thread* sb-thread:*current-thread*)))
  (assert (equal endpoint "fixture"))
  (let ((form (read-source source)))
    (push (list op form source) *calls*)
    (wire
     (ecase op
       (:snapshot (snapshot))
       (:focus
        (let ((id (find-if (lambda (row) (search (wire (car row)) source)) *rows*)))
          (assert id) (setf *current* (first id)) '("ok")))
       (:splice (list "splice" (first *rows*)))
       ((:open :theme) '("ok"))))))

(defun pump (session &optional (n 3) (timeout-ms 0))
  (dotimes (i n) (session-step session :timeout-ms timeout-ms)))

(defun settle (&optional session)
  (loop repeat 3000 while (n:nyxt-busy-p)
        do (if session (pump session 1) (n:poll-nyxt)) (sleep 0.001))
  (assert (not (n:nyxt-busy-p))))

(defun wire-tests ()
  (let ((n:*nyxt-socket-path* (merge-pathnames "missing.sock" (user-homedir-pathname))))
    (n:refresh-nyxt) (settle)
    (check "Absent Nyxt stays offline" (not (n:nyxt-connected-p))))
  (let* ((gate (sb-thread:make-semaphore))
         (n:*nyxt-timeout* 0.15)
         (n:*nyxt-transport*
           (lambda (&rest args)
             (declare (ignore args))
             (sb-thread:wait-on-semaphore gate :timeout 3))))
    (n:refresh-nyxt)
    (dotimes (i 4096) (n:poll-nyxt))
    (check "A blocked transport cannot stall desktop polling" (n:nyxt-busy-p))
    (settle)
    (check "Worker deadline expires cleanly"
           (and (not (n:nyxt-connected-p)) (search "Timed out" n::*message*)))
    (n:on-generix-theme-switched :motif-crimson)
    (check "Offline theme observer does no I/O" (not (n:nyxt-busy-p))))
  (dolist (bad (list "#.(list)" "#1=(#1#)" "NIL NIL" "(\"ok\" . NIL)"
                     (make-string (1+ n::+reply-limit+) :initial-element #\a)))
    (check "Untrusted or oversized reply rejected"
           (handler-case (progn (n::parse-reply bad) nil) (error () t)))))

(defun read-config (option)
  ;; Read every top-level form as data. No Nyxt macro expansion or execution.
  (let ((text (invoke-command 'n:nyxt-generate-generix-config option)))
    (with-standard-io-syntax
      (let ((*read-eval* nil) (*package* (find-package :generix.nyxt-tests)))
        (with-input-from-string (stream text)
          (loop for form = (read stream nil :eof) until (eq form :eof) collect form))))))

(defun config-tests ()
  (let* ((text (n:nyxt-generate-generix-config :no-theme))
         (forms (read-config :no-theme))
         (package (first forms)))
    (check "Offline Evil preset starts dedicated server, uses Vi/Evil + SPC leader + Doom status"
           (and (eq (first package) 'in-package) (string= (second package) "NYXT-USER")
                (assoc 'require (rest forms))
                (search "generix-evil-mode" text)
                (search "generix-prompt-mode" text)
               (search "\"vi-insert-mode\"" text)
               (search "\"passthrough-mode\"" text)
               (search "\"vi-insert-mode-generix-prompt\"" text)
               (search "generix-mode-enabled-p" text)
               (not (search "vi-normal-mode-p buf" text))
               (not (search "vi-insert-mode-p buf" text))
               (not (search "\"generix-passthrough\"" text))
                (search "nyxt/mode/vi:vi-normal-mode" text)
                (search "nyxt/mode/vi:vi-insert-mode" text)
                (search "\"space g w\"" text)
                (search "\"space space\"" text)
                (search "generix-show-cheatsheet" text)
                (search "DuckDuckGo" text)
                (search "GENERIX_NYXT_SCALE" text)
                (search "nyxt:format-status" text)
                (not (search "remote-execution-p" (n:nyxt-generate-generix-config nil)))
                (not (n:nyxt-busy-p))))
    (check "Nyxt 5 snapshot source avoids direct nyxt::current-buffer reader symbol"
           (and (not (search "nyxt::current-buffer" (n::snapshot-source) :test #'char-equal))
                (not (search "nyxt:current-buffer" (n::snapshot-source) :test #'char-equal))))
    (check "Light preset uses Generix :motif-parchment light palette"
           (let* ((light-forms (read-config :light))
                  (theme-ctor (second (first (third (second light-forms))))))
             (equal "#F5F1E6" (getf (cddr theme-ctor) :background-color)))))
  (dolist (name '(:motif-crimson :genera-beos :amiga-wb3))
    (let* ((generix.theme:*active-theme* (generix.theme:find-theme name))
           (constructor (third (read-source (n:nyxt-theme-form name))))
           (theme-form (second (read-config nil))))
      (check (format nil "Startup config matches every live ~A color incl. Nyxt 5 surface slots" name)
             (and (equal theme-form `(define-configuration nyxt:browser ((nyxt:theme ,constructor))))
                  (getf (cddr constructor) :surface-color)
                  (getf (cddr constructor) :button-color)
                  (getf (cddr constructor) :background-color-))))))

(defun reverse-event-tests ()
  (check "Decode-event rejects un-allowlisted or malformed payloads"
         (and (handler-case (progn (n::decode-event "(\"eval\" \"(+ 1 2)\")") nil) (error () t))
              (handler-case (progn (n::decode-event "(\"open-desk\" \"extra\")") nil) (error () t))
              (handler-case (progn (n::decode-event "#.(+ 1 2)") nil) (error () t))
              (equal '("set-clipboard" "https://example.org/")
                     (n::decode-event "(\"set-clipboard\" \"https://example.org/\")"))))
  (with-temp-dir (dir "nyxt-events")
    (let ((ep (namestring (merge-pathnames "events.sock" dir)))
          (old-status n::*status*)
          (old-buffers n::*buffers*)
          (old-active n::*active*)
          (old-endpoint n:*nyxt-endpoint*))
      (unwind-protect
           (progn
             (setf n::*status* :initial n::*buffers* nil n::*active* nil
                   n:*nyxt-endpoint* "push-fixture")
             (let ((bound (n:nyxt-start-event-listener :path ep)))
               (check "Reverse event listener binds private Unix socket"
                      (and (equal bound ep) (n:nyxt-event-listener-running-p)))
               (let ((client (make-instance 'sock:local-socket :type :stream)))
                 (unwind-protect
                      (progn
                        (sock:socket-connect client ep)
                        (n::send-source client (format nil "~A~%" (wire (snapshot))))
                        (let ((ack (n::receive-line client)))
                          (check "Reverse event socket acknowledges valid snapshot push"
                                 (equal ack "(\"ok\")"))))
                   (sock:socket-close client)))
               (loop repeat 200 until n::*incoming-event-pending-p* do (sleep 0.005))
               (n:poll-nyxt)
               (check "Pushed snapshot populates live Meta-Run tabs passively"
                      (and (n:nyxt-connected-p)
                           (= 8 (length (n:nyxt-buffers)))
                           (equal "12" (n:nyxt-id (n:active-nyxt-buffer)))
                           (not (n:nyxt-busy-p))))))
        (n:nyxt-stop-event-listener)
        (setf n::*status* old-status n::*buffers* old-buffers n::*active* old-active
              n:*nyxt-endpoint* old-endpoint))
      (check "Stopping reverse event listener unlinks socket cleanly"
             (and (not (n:nyxt-event-listener-running-p)) (not (probe-file ep)))))))

(defun socket-test ()
  (with-temp-dir (dir "nyxt-peer")
    (let* ((n:*nyxt-socket-path* (namestring (merge-pathnames "bridge.sock" dir)))
           (server (make-instance 'sock:local-socket :type :stream)))
      (unwind-protect
           (progn
             (sock:socket-bind server n:*nyxt-socket-path*)
             (sock:socket-listen server 1)
             (n:refresh-nyxt)
             (assert (sb-sys:wait-until-fd-usable (sock:socket-file-descriptor server) :input 1))
             (let ((peer (sock:socket-accept server)))
               (unwind-protect
                    (progn
                      (assert (member (car (read-source (n::receive-line peer))) '(let let*)))
                      (n::send-source peer (format nil "~A~%" (wire (snapshot)))))
                 (sock:socket-close peer)))
             (settle)
             (check "Unix snapshot reply arrives on the accepted connection" (n:nyxt-connected-p)))
        (sock:socket-close server)))))

(defun model-tests ()
  (n:refresh-nyxt) (settle)
  (let ((items (list (first (n:nyxt-buffers)) (first (n:nyxt-bookmarks)) (first (n:nyxt-history)))))
    (setf *revision* t)
    (n:refresh-nyxt) (settle)
    (check "Interned rows survive refresh, IDs are separate by type"
           (and (every #'eq items (list (first (n:nyxt-buffers)) (first (n:nyxt-bookmarks))
                                        (first (n:nyxt-history))))
                (equal "Nyxt λ manual" (n:nyxt-title (first items)))))
    (loop for obj in items for class in '(n:nyxt-buffer n:nyxt-bookmark n:nyxt-history-entry)
          do (let ((body (make-instance 'generix.apps::item-list)))
               (inspect-object obj body)
               (check "Typed presentation has inspector rows"
                      (and (eq class (present-object obj)) (ui-children body)))))
    (dolist (text (list (make-string (1+ n::+reply-limit+) :initial-element #\a)
                        (make-string (1+ (floor n::+reply-limit+ 2)) :initial-element #\λ)))
      (let ((n:*nyxt-transport* (constantly text)))
        (n:refresh-nyxt) (settle)
        (check "Over 512 KiB of UTF-8 keeps the connection and last good snapshot"
               (and (n:nyxt-connected-p) (search "512 KiB" n::*message*)
                    (eq (first items) (first (n:nyxt-buffers)))))))
    (let ((n:*nyxt-transport* (constantly "(\"snapshot\" \"12\" ((\"broken\")) NIL NIL)")))
      (n:refresh-nyxt) (settle)
      (check "Malformed refresh cannot replace good state"
             (and (not (n:nyxt-connected-p)) (eq (first items) (first (n:nyxt-buffers)))))))
  (setf *revision* nil)
  (n:refresh-nyxt) (settle)
  (let* ((candidates (n:nyxt-palette-candidates))
         (bookmark (nth 8 candidates)))
    (check "Super+p candidates expose both labels and URLs"
           (and (= 10 (length candidates)) (eq (first (n:nyxt-bookmarks)) (p:palette-item-object bookmark))
                (p::%fuzzy-score "lrfncs" (p:palette-item-label bookmark))
                (p::%fuzzy-score "lisp-lang" (p:palette-item-detail bookmark))))
    (funcall (p:palette-item-action-fn bookmark)) (settle)
    (check "Bookmark opens via typed URL command" (and (assoc :open *calls*)
                                                       (search "lisp-lang.org" (third (assoc :open *calls*)))))
    (funcall (p:palette-item-action-fn (second candidates))) (settle)
    (check "Palette action focuses a buffer by ID" (eq (second (n:nyxt-buffers)) (n:active-nyxt-buffer))))
  (let ((url "https://example.org/a?value=\"\\#.(test)"))
    (invoke-command 'n:nyxt-open-url url) (settle)
    (let* ((form (second (assoc :open *calls*))) (call (second form)))
      (check "URL is one literal even with reader syntax" (equal url (getf (rest call) :url)))))
  (check "Script URLs stay out of remote evaluation" (not (n:nyxt-open-url "javascript:alert(1)")))
  (n:nyxt-focus-buffer 12) (settle)
  (dolist (pair '((:motif-crimson "#B24D58") (:genera-beos "#F2BC51") (:amiga-wb3 "#27599F")))
    (n:on-generix-theme-switched (first pair)) (settle)
    (let* ((form (second (car *calls*))) (assignment (second form))
           (constructor (third assignment)) (colors (cddr constructor)))
      (check (format nil "Nyxt theme form for ~A" (first pair))
             (and (eq (caar *calls*) :theme) (eq (first assignment) 'setf)
                  (equal (second assignment) '(nyxt::theme nyxt::*browser*))
                  (equal (subseq constructor 0 2) '(make-instance 'theme:theme))
                  (equal (second pair) (getf colors :primary-color))
                  (loop for (key hex) on colors by #'cddr
                        always (and (keywordp key) (= (length hex) 7) (char= #\# (char hex 0))
                                    (parse-integer hex :start 1 :radix 16))))))))

(defun capture (session)
  (session-sync-workspace session :force t)
  (dotimes (i 6) (engine-tick (session-engine session)) (sleep .02))
  (multiple-value-bind (pixels w h)
      (backend-capture-rgba (session-backend session) (engine-output-id (session-engine session)))
    (assert (and pixels (= (length pixels) (* w h 4))))
    (write-rgba-png "build/nyxt-bridge-demo.png" pixels w h)))

(defun idle-test (s root)
  (generix.notifications:dismiss-notification :all)
  (sb-ext:gc :full t)
  (pump s 96)
  (let* ((paints (ui-paint-count root)) (layouts (ui-layout-count root))
         (before (sb-ext:get-bytes-consed)))
    (pump s 4096)
    (let ((bytes (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "4096 idle session frames allocated ~D B" bytes)
             (and (zerop bytes) (= paints (ui-paint-count root)) (= layouts (ui-layout-count root)))))))

(defun click (s window node)
  (pump s)
  (let* ((root (ui-app-root (native-window-app window))) (entry (window-entry window))
         (x (+ (surface-entry-x entry) (generix.ui::root-origin-x root) (ui-x node) 6))
         (y (+ (surface-entry-y entry) (generix.ui::root-origin-y root) (ui-y node) 7))
         (backend (session-backend s)))
    (hal-inject-pointer-motion backend (float x 1f0) (float y 1f0))
    ;; wlroots consumes the injection queue asynchronously.
    (pump s 3 8)
    (dolist (state '(1 0)) (hal-inject-pointer-button backend 272 state 0) (pump s 3 8))))

(defun find-widget (node id)
  (if (eq (ui-id node) id) node
      (when (typep node 'ui-container)
        (loop for child in (ui-children node) thereis (find-widget child id)))))

(defun recycle-during-switch (engine entry)
  ;; Simulate a switch hook replacing the browser. Intercept only this
  ;; thread's dispatch and run the real Activity switch before recycling.
  (let* ((id (surface-entry-id entry))
         (commands (list-commands))
         (generix.protocol::*commands* (make-hash-table :test 'eq))
         (replacement nil) (z nil) (focus nil))
    (dolist (cmd commands)
      (setf (gethash (command-name cmd) generix.protocol::*commands*) cmd))
    (setf (gethash 'switch-activity generix.protocol::*commands*)
          (make-instance 'command-descriptor
            :name (gensym) :arg-specs (command-arg-specs (find-command 'switch-activity))
            :function (lambda (activity)
                        (switch-activity activity)
                        (engine-unregister-window engine id)
                        (setf replacement (engine-register-native-window engine "Unrelated")
                              z (surface-entry-z-order replacement)
                              focus (engine-focused-surface-id engine))
                        activity)))
    (unwind-protect
         (let ((result (n::focus-nyxt-window)))
           (check "Nyxt leaves a recycled slot alone if its surface disappears during reveal"
                  (and (eq replacement entry) (/= id (surface-entry-id replacement))
                       (null result)
                       (= z (surface-entry-z-order replacement))
                       (= focus (engine-focused-surface-id engine)))))
      (when replacement (engine-unregister-window engine (surface-entry-id replacement))))))

(defun mapped-window-test (s)
  ;; Insert a fixture into the desktop surface registry on :WEB activity. No external browser.
  (let* ((engine (session-engine s)) (id #x70000042)
         (entry (generix.tier1::%register-surface engine id 640 480 "Nyxt" "Browser")))
    (unwind-protect
         (progn
           (setf (surface-entry-activity entry) :web)
           (invoke-command 'switch-activity :dev)
           (let ((z (surface-entry-z-order entry)))
             (n:nyxt-focus-buffer (first (n:nyxt-buffers)))
             (settle)
             (check "Acknowledged buffer focus jumps Activity and raises mapped Nyxt surface"
                    (and (eq :web (engine-active-activity engine))
                         (= id (engine-focused-surface-id engine))
                         (> (surface-entry-z-order entry) z))))
           (invoke-command 'switch-activity :dev)
           (n:nyxt-open-url (first (n:nyxt-bookmarks)))
           (settle)
           (check "Opening a Nyxt bookmark from Meta-Run also jumps to Nyxt"
                  (and (eq :web (engine-active-activity engine))
                       (= id (engine-focused-surface-id engine))))
           (invoke-command 'switch-activity :dev)
           (recycle-during-switch engine entry))
      (engine-unregister-window engine id)
      (invoke-command 'switch-activity :dev))))

(defun desk-tests (s)
  (let* ((window (invoke-command 'n:open-nyxt-bridge nil))
         (app (native-window-app window)) (root (ui-app-root app))
         (tabs (n::desk-tabs app)) (filter (n::desk-filter app))
         (buffers (first (n::desk-tables app))))
    (settle s) (pump s)
    (check "Browser Desk renders in a native window"
           (and (typep app 'n:nyxt-bridge-app) (plusp (ui-paint-count root))
                (= 8 (length (ui-rows buffers))) (eq (n:active-nyxt-buffer) (ui-value buffers))))
    (capture s)
    (let ((calls *calls*))
      (click s window (find-widget root :copy-config))
      (check "Copy config publishes the snippet locally without a Nyxt request"
             (and (equal (backend-clipboard-get (session-backend s))
                         (n:nyxt-generate-generix-config nil))
                  (search "Config copied" (ui-label-text (n::desk-message app)))
                  (eq calls *calls*) (not (n:nyxt-busy-p)))))
    (idle-test s root)
    (click s window (find-widget root :sync)) (settle s)
    (check "Desk sync uses the active palette"
           (and (eq :theme (caar *calls*)) (search (n:nyxt-theme-form) (third (first *calls*)))))
    (click s window (second (ui-children buffers)))
    (check "Pointer selects a presented buffer and updates preview"
           (eq (second (n:nyxt-buffers)) (n::preview-item (n::desk-preview app))))
    (click s window (n::desk-focus app)) (settle s)
    (check "Focus reaches Nyxt and refreshes" (equal "8" *current*))
    (setf (ui-selected-index tabs) 1)
    (click s window (n::desk-open app)) (settle s)
    (check "Open button dispatches selected bookmark"
           (search "lisp-lang.org" (third (assoc :open *calls*))))
    (setf (ui-selected-index tabs) 2)
    (check "History tab changes selection" (typep (n::selected-item app) 'n:nyxt-history-entry))
    (setf (ui-selected-index tabs) 0)
    (click s window filter)
    (loop for c across "tour" do (ui-handle-key filter 0 (char-code c) 0 1))
    (check "Filter keeps a single matching object" (and (= 1 (length (ui-rows buffers)))
                                                        (eq (ui-value buffers) (first (n:nyxt-buffers)))))
    (click s window (n::desk-splice app))
    (settle s) (pump s)
    (let* ((workbench (native-window-app (session-workbench-win s)))
           (text (generix.editor:buffer-text (wb:code-buffer (wb:workbench-code workbench))))
           (form (read-source text)))
      (check "Splice opens an inert Workbench note with title, URL and excerpt"
             (and (eq 'quote (first form))
                  (equal (second form) (list :title (second (first *rows*))
                                             :url (third (first *rows*))
                                             :excerpt (fifth (first *rows*)))))))
    (invoke-command 'close-window (window-entry window))
    (check "Closing detaches the desk" (null n::*desks*))
    (mapped-window-test s)))

(ensure-directories-exist "build/")
(with-checks ("Nyxt bridge")
  (wire-tests)
  (config-tests)
  (reverse-event-tests)
  (socket-test)
  (let ((n:*nyxt-endpoint* "fixture") (n:*nyxt-transport* #'mock-transport))
    (model-tests)
    (unless (and (probe-file "build/libhal_wlroots.so") (probe-file "build/libgenerix_font.so"))
      (uiop:run-program '("make" "-j1" "wlroots" "font") :output t :error-output t))
    (let ((s (make-workspace-session :nested-p nil :headless-p t :width 1280 :height 800
                                     :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect (desk-tests s) (destroy-desktop-session s)))))
(format t "~&Nyxt bridge tests passed.~%")
