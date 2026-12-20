;;;; Standalone test suite for generix/firefox-bridge.
;;;; Run with a private HOME:
;;;;   HOME="$PWD/build/test-home" XDG_CONFIG_HOME="$PWD/build/test-home/.config" \
;;;;     sbcl --noinform --non-interactive --load tests/test-firefox-bridge.lisp
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.firefox-tests
  (:use #:cl #:generix.protocol #:generix.session #:generix.ui #:generix.windows
        #:generix.tier1 #:generix.hal #:generix.test-helpers)
  (:local-nicknames (#:f #:generix.firefox-bridge) (#:p #:generix.palette)
                    (#:sock #:sb-bsd-sockets) (#:wb #:generix.workbench)))
(in-package #:generix.firefox-tests)

(defun check (label ok) (record-check label ok))

(defun wire (data)
  (with-standard-io-syntax
    (let ((*print-readably* nil)
          (*package* (find-package :generix.firefox-bridge)))
      (write-to-string data))))

(defparameter *tab-rows*
  '(("101" "7" "Common Lisp HyperSpec" "https://clhs.lisp.se/" "active" "ANSI Common Lisp standard.")
    ("102" "7" "Wayland Protocols" "https://wayland.app/protocols/" "" "")
    ("205" "9" "Generix Architecture Notes" "https://github.com/cl-LILAC/generix" "pinned" "Compositor notes.")))

(defparameter *bookmark-rows*
  '(("b1" "SBCL Manual" "https://www.sbcl.org/manual/" "" "")
    ("b2" "Firefox Extension Docs" "https://developer.mozilla.org/en-US/docs/Mozilla/Add-ons/WebExtensions" "" "")))

(defparameter *history-rows*
  '(("h1" "Cliki" "https://www.cliki.net/" "" "")))

(defvar *calls* nil)
(defvar *desktop-thread* sb-thread:*current-thread*)
(defvar *active-id* "101")

(defun make-snapshot ()
  (list "snapshot" *active-id* *tab-rows* *bookmark-rows* *history-rows*))

(defun mock-transport (endpoint op payload)
  (assert (not (eq *desktop-thread* sb-thread:*current-thread*)))
  (assert (equal endpoint "fixture-ff"))
  (let ((parsed (f::parse-reply payload)))
    (push (list op parsed payload) *calls*)
    (wire
     (ecase op
       (:snapshot (make-snapshot))
       (:focus
        (let* ((id (second parsed))
               (row (find id *tab-rows* :key #'first :test #'equal)))
          (assert row)
          (setf *active-id* id)
          (list "ok" (third row) (second row))))
       (:close (list "ok"))
       (:open (list "ok" "300" (second parsed)))
       (:navigate (list "ok" *active-id* (second parsed)))
       (:tab-step (list "ok" "Wayland Protocols" "7"))
       (:reopen (list "ok" "301" "Reopened Tab"))
       (:detach (list "ok" "Generix Architecture Notes" "12"))
       ((:history-step :reload :toggle-pin :toggle-mute :duplicate :theme) (list "ok"))
       (:splice (list "splice" (first *tab-rows*)))))))

(defun wait-idle (&optional (limit 200))
  (loop repeat limit
        do (f:poll-firefox)
        while (or (f:firefox-busy-p) f::*incoming-event-pending-p*)
        do (sleep 0.005))
  (f:poll-firefox))

(defun send-unix-event (path line)
  (let ((s (make-instance 'sock:local-socket :type :stream)))
    (unwind-protect
         (progn
           (sock:socket-connect s path)
           (f::send-line s (format nil "~A~%" line))
           (f::receive-line s :timeout 2))
      (ignore-errors (sock:socket-close s)))))

(defun run-tests ()
  (let ((missing (wb:audit-exported-docstrings '(:generix.firefox-bridge))))
    (check (format nil "Every exported symbol in generix.firefox-bridge has a docstring (missing: ~S)" missing)
           (null missing)))

  ;; 2. Strict zero-eval reader & URL validation.
  (check "Reader rejects #. read-time evaluation"
         (handler-case (progn (f::parse-reply "#.(error \"boom\")") nil)
           (error () t)))
  (check "Reader rejects unsupported event tags"
         (handler-case (progn (f::decode-event "(\"eval\" \"(+ 1 2)\")") nil)
           (error () t)))
  (check "Reader accepts valid snapshot event"
         (equal "snapshot" (first (f::decode-event (wire (make-snapshot))))))
  (check "safe-http-url-p accepts http(s) and rejects javascript/file/control chars"
         (and (f::safe-http-url-p "https://example.com/a?b=1")
              (f::safe-http-url-p "http://127.0.0.1:8712/")
              (not (f::safe-http-url-p "javascript:alert(1)"))
              (not (f::safe-http-url-p "file:///etc/passwd"))
              (not (f::safe-http-url-p (format nil "https://example.com/bad~Cline" #\Newline)))))

  ;; 2b. URL and search engine resolution for Meta-Run Web omnibox.
  (check "firefox-resolve-url-or-search handles URLs, bare domains, local hosts, prefixes, and searches"
         (and (equal "https://example.com/path" (f:firefox-resolve-url-or-search "https://example.com/path"))
              (equal "https://github.com/cl-LILAC/generix"
                     (f:firefox-resolve-url-or-search "github.com/cl-LILAC/generix"))
              (equal "http://localhost:8712/#artifacts"
                     (f:firefox-resolve-url-or-search "localhost:8712/#artifacts"))
              (equal "http://switchyard.watson.lan:8712/"
                     (f:firefox-resolve-url-or-search "switchyard.watson.lan:8712/"))
              (equal "https://github.com/search?q=wlroots+sbcl"
                     (f:firefox-resolve-url-or-search "gh wlroots sbcl"))
              (equal "https://duckduckgo.com/?q=common+lisp+loop"
                     (f:firefox-resolve-url-or-search "common lisp loop"))))

  ;; 3. Theme palette generation across all Litho and Motif themes.
  (let ((stone (f:firefox-theme-colors :litho-stone))
        (charcoal (f:firefox-theme-colors :litho-charcoal)))
    (check "firefox-theme-colors emits valid key/hex pairs for :litho-stone"
           (and (listp stone) (evenp (length stone)) (>= (length stone) 20)
                (equal "#D44D28" (second (member "tab_line" stone :test #'equal)))
                (equal "#FDFBF5" (second (member "toolbar_field" stone :test #'equal)))))
    (check "firefox-theme-colors emits dark palette for :litho-charcoal"
           (and (listp charcoal)
                (equal "#131411" (second (member "toolbar_field" charcoal :test #'equal)))
                (equal "#F0673E" (second (member "tab_line" charcoal :test #'equal))))))

  ;; 4. Headless session + passive Unix event listener + live Meta-Run surfacing + multi-window raise.
  (let* ((tmp-dir (format nil "/tmp/gx-ff-test-~D" (sb-posix:getpid)))
         (events-sock (format nil "~A/firefox-events.sock" tmp-dir))
         (f:*firefox-endpoint* "fixture-ff")
         (f:*firefox-transport* #'mock-transport)
         (f:*firefox-events-socket-path* events-sock))
    (ensure-directories-exist (format nil "~A/" tmp-dir))
    (let ((session (make-workspace-session :nested-p nil :headless-p t :width 1280 :height 800
                                           :launch-listener-p nil :launch-inspector-p nil)))
      (unwind-protect
           (let* ((engine (session-engine session))
                  ;; Register two separate Firefox windows on two different Activities!
                  (win-a-id #x71000011)
                  (win-b-id #x71000022)
                  (entry-a (generix.tier1::%register-surface
                            engine win-a-id 1000 700 "firefox"
                            "Common Lisp HyperSpec — Mozilla Firefox"))
                  (entry-b (generix.tier1::%register-surface
                            engine win-b-id 1000 700 "firefox"
                            "Generix Architecture Notes — Mozilla Firefox")))
             (unwind-protect
                  (progn
                    (setf (surface-entry-activity entry-a) :dev
                          (surface-entry-activity entry-b) :web)
                    (invoke-command 'switch-activity :dev)

                    ;; Start passive Unix event listener and push a live snapshot over the real socket.
                    (check "Event listener binds private Unix socket"
                           (equal events-sock (f:firefox-start-event-listener :path events-sock)))
                    (check "Event listener reports running"
                           (f:firefox-event-listener-running-p))
                    (let ((ack (send-unix-event events-sock (wire (make-snapshot)))))
                      (check "Event listener acknowledges pushed snapshot"
                             (equal "(\"ok\")" ack)))
                    (wait-idle)
                    (check "Snapshot push transitions bridge to connected with 3 tabs & 2 bookmarks"
                           (and (f:firefox-connected-p)
                                (= 3 (length (f:firefox-tabs)))
                                (= 2 (length (f:firefox-bookmarks)))
                                (= 1 (length (f:firefox-history)))
                                (equal "101" (f:firefox-id (f:active-firefox-tab)))))

                    ;; Meta-Run surfacing (tabs, bookmarks, history + Shift/Ctrl actions).
                    (let* ((cands (f:firefox-palette-candidates))
                           (tab-cand (find "Generix Architecture Notes" cands
                                           :key #'p:palette-item-label :test #'search))
                           (bm-cand (find "SBCL Manual" cands
                                          :key #'p:palette-item-label :test #'search))
                           (hist-cand (find "Cliki" cands
                                            :key #'p:palette-item-label :test #'search)))
                      (check "Meta-Run candidates surface Firefox tabs, bookmarks, and history with [FF] badge"
                             (and tab-cand bm-cand hist-cand
                                  (eq :firefox-tab (p:palette-item-kind tab-cand))
                                  (eq :firefox-bookmark (p:palette-item-kind bm-cand))
                                  (eq :firefox-history (p:palette-item-kind hist-cand))
                                  (equal "[FF]" (p::candidate-badge (p:palette-item-kind tab-cand)))
                                  (functionp (p:palette-item-shift-action-fn tab-cand))
                                  (functionp (p:palette-item-ctrl-action-fn tab-cand))))

                      ;; Check Meta-Run query filtering both unprefixed and % Web prefix.
                      (let ((mr (make-instance 'p:meta-run-app)))
                        (p:meta-run-refresh-candidates mr engine)
                        (p::edit-query mr "Architecture")
                        (check "Unprefixed Meta-Run query surfaces Firefox tab"
                               (find "Generix Architecture Notes" (p:meta-run-results mr)
                                     :key #'p:palette-item-label :test #'search))
                        (p::edit-query mr "%HyperSpec")
                        (check "% Web prefix in Meta-Run filters to Firefox tabs"
                               (and (plusp (length (p:meta-run-results mr)))
                                    (every (lambda (it)
                                             (member (p:palette-item-kind it)
                                                     '(:firefox-tab :firefox-bookmark :firefox-history
                                                       :nyxt-tab :nyxt-bookmark)))
                                           (p:meta-run-results mr)))))

                      ;; Shift+Enter on a tab candidate detaches it; Ctrl+Enter closes it.
                      (setf *calls* nil)
                      (funcall (p:palette-item-shift-action-fn tab-cand))
                      (wait-idle)
                      (check "Shift+Enter on Firefox tab detaches tab to a new window"
                             (find-if (lambda (c)
                                        (and (eq (first c) :detach)
                                             (equal '("detach-tab" "205") (second c))))
                                      *calls*))

                      ;; Inbound open-meta-run sets :CURRENT-TAB for 'o' and navigates active tab on query.
                      (setf *calls* nil)
                      (send-unix-event events-sock (wire '("open-meta-run" "open-current" "")))
                      (wait-idle)
                      (check "Inbound open-meta-run open-current arms :CURRENT-TAB target"
                             (eq :current-tab f:*firefox-meta-run-target*))
                      (f:firefox-execute-web-query "gh sbcl")
                      (wait-idle)
                      (check "Executing omnibox query in :CURRENT-TAB mode calls navigate-tab and resets target"
                             (and (eq :new-tab f:*firefox-meta-run-target*)
                                  (find-if (lambda (c)
                                             (and (eq (first c) :navigate)
                                                  (equal "https://github.com/search?q=sbcl"
                                                         (second (second c)))))
                                           *calls*)))

                      ;; Execute Meta-Run candidate for tab 205 on :web activity!
                      (setf *calls* nil)
                      (funcall (p:palette-item-action-fn tab-cand))
                      (wait-idle)
                      (check "Selecting Meta-Run Firefox tab sends focus-tab with tabId and windowId"
                             (find-if (lambda (c)
                                        (and (eq (first c) :focus)
                                             (equal '("focus-tab" "205" "9") (second c))))
                                      *calls*))
                      (check "Focusing tab 205 reveals and raises the matching Firefox window across Activities"
                             (and (eq :web (engine-active-activity engine))
                                  (= win-b-id (engine-focused-surface-id engine)))))

                    ;; Outbound tab-step, reopen-tab, toggle-pin, toggle-mute.
                    (setf *calls* nil)
                    (f:firefox-tab-next nil)
                    (f:firefox-reopen-tab nil)
                    (f:firefox-toggle-pin nil)
                    (f:firefox-toggle-mute nil)
                    (wait-idle)
                    (check "Vimium+ browser commands dispatch tab-step, reopen, toggle-pin, toggle-mute"
                           (and (find :tab-step *calls* :key #'first)
                                (find :reopen *calls* :key #'first)
                                (find :toggle-pin *calls* :key #'first)
                                (find :toggle-mute *calls* :key #'first)))

                    ;; Live theme sync triggered on hello event.
                    (setf *calls* nil)
                    (send-unix-event events-sock (wire '("hello" "1.0.0")))
                    (wait-idle)
                    (check "Incoming hello event triggers automatic Firefox theme sync"
                           (find :theme *calls* :key #'first))

                    ;; Outbound open-url, close-tab, and splice-workbench.
                    (setf *calls* nil)
                    (f:firefox-open-url "https://common-lisp.net/")
                    (wait-idle)
                    (check "firefox-open-url sends validated open-url command"
                           (find-if (lambda (c)
                                      (and (eq (first c) :open)
                                           (equal '("open-url" "https://common-lisp.net/") (second c))))
                                    *calls*))

                    (setf *calls* nil)
                    (f:firefox-close-tab (first (f:firefox-tabs)))
                    (wait-idle)
                    (check "firefox-close-tab sends close-tab command"
                           (find-if (lambda (c)
                                      (and (eq (first c) :close)
                                           (equal '("close-tab" "101") (second c))))
                                    *calls*))

                    ;; Browser Desk opens cleanly.
                    (let ((desk-win (invoke-command 'f:open-firefox-bridge nil)))
                      (check "Firefox Browser Desk opens cleanly"
                             (and desk-win (typep (native-window-app desk-win) 'f:firefox-bridge-app)))
                      (invoke-command 'close-window (window-entry desk-win)))

                    ;; 5. Strict 0 B steady-state idle allocation gate (4,096 cycles).
                    (wait-idle)
                    (dotimes (i 64)
                      (f::poll-firefox-session session)
                      (f:poll-firefox))
                    (sb-ext:gc :full t)
                    (let ((before (sb-ext:get-bytes-consed)))
                      (dotimes (i 4096)
                        (f::poll-firefox-session session)
                        (f:poll-firefox))
                      (let ((delta (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "Steady-state idle poll allocates 0 bytes (~D B across 4096 cycles)" delta)
                               (zerop delta)))))
               (engine-unregister-window engine win-a-id)
               (engine-unregister-window engine win-b-id)
               (invoke-command 'switch-activity :dev)))
        (f:firefox-stop-event-listener)
        (ignore-errors (destroy-desktop-session session))
        (ignore-errors (sb-posix:unlink events-sock))
        (ignore-errors (sb-posix:rmdir tmp-dir))))))

(with-checks ("Firefox bridge")
  (run-tests))
(format t "~&Firefox bridge tests passed.~%")
