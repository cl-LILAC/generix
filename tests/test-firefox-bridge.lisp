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
    ("102" "7" "Wayland Protocols" "https://wayland.app/protocols/" "audible" "")
    ("103" "7" "SBCL Compiler Internals" "https://www.sbcl.org/" "muted loading" "")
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
       (:focus-index (list "ok" "Wayland Protocols" "7"))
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
  (check "New tier1 and session foreign-strip exports carry docstrings"
         (and (stringp (documentation 'surface-entry-extra-bottom-inset 'function))
              (stringp (documentation 'register-foreign-strip-provider 'function))
              (stringp (documentation 'unregister-foreign-strip-provider 'function))
              (stringp (documentation 'ensure-overlay-surface 'function))
              (stringp (documentation 'upload-overlay-surface 'function))))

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
                    (check "Snapshot push transitions bridge to connected with 4 tabs & 2 bookmarks"
                           (and (f:firefox-connected-p)
                                (= 4 (length (f:firefox-tabs)))
                                (= 2 (length (f:firefox-bookmarks)))
                                (= 1 (length (f:firefox-history)))
                                (equal "101" (f:firefox-id (f:active-firefox-tab)))))
                    (let ((t1 (first (f:firefox-tabs)))
                          (t2 (second (f:firefox-tabs)))
                          (t3 (third (f:firefox-tabs)))
                          (t4 (fourth (f:firefox-tabs))))
                      (check "Tab status predicates decode active, pinned, audible, muted, and loading flags"
                             (and (f:firefox-tab-active-p t1)
                                  (not (f:firefox-tab-pinned-p t1))
                                  (f:firefox-tab-audible-p t2)
                                  (f:firefox-tab-muted-p t3)
                                  (f:firefox-tab-loading-p t3)
                                  (f:firefox-tab-pinned-p t4))))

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

                    ;; Outbound tab-step, focus-tab-index, reopen-tab, toggle-pin, toggle-mute.
                    (setf *calls* nil)
                    (f:firefox-tab-next nil)
                    (f:firefox-focus-tab-index 2)
                    (f:firefox-reopen-tab nil)
                    (f:firefox-toggle-pin nil)
                    (f:firefox-toggle-mute nil)
                    (wait-idle)
                    (check "Vimium+ browser commands dispatch tab-step, focus-tab-index, reopen, toggle-pin, toggle-mute"
                           (and (find :tab-step *calls* :key #'first)
                                (find-if (lambda (c)
                                           (and (eq (first c) :focus-index)
                                                (equal '("focus-tab-index" 2) (second c))))
                                         *calls*)
                                (find :reopen *calls* :key #'first)
                                (find :toggle-pin *calls* :key #'first)
                                (find :toggle-mute *calls* :key #'first)))

                    ;; 4b. Minimal Vim-modeline compositor tab strip on Firefox windows (SSD + CSD).
                    (invoke-command 'switch-activity :dev)
                    (setf (setting-value :firefox-tab-bar-mode :by :test) :modeline)
                    (check "Default :firefox-tab-bar-mode is :modeline (20px) and cycles :full (26px) -> :hidden (0px)"
                           (and (eq :modeline (f:firefox-tab-bar-mode))
                                (= 20 (f:firefox-modeline-height :modeline))
                                (= 26 (f:firefox-modeline-height :full))
                                (= 0 (f:firefox-modeline-height :hidden))))
                    (session-sync-workspace session :force t)
                    (let ((quad (find :firefox-modeline (surface-entry-gpu-quads entry-a)
                                      :key #'gpu-sub-quad-owner)))
                      (check "Firefox window receives compositor bottom inset and flush 20px :firefox-modeline GPU quad"
                             (and (plusp (surface-entry-extra-bottom-inset entry-a))
                                  quad
                                  (gpu-sub-quad-visible-p quad)
                                  (= 20.0f0 (gpu-sub-quad-h quad)))))

                    ;; Multi-window tab matching: entry-a ("Common Lisp HyperSpec") sees window 7's 3 tabs,
                    ;; while entry-b ("Generix Architecture Notes") sees window 9's 1 tab.
                    (multiple-value-bind (tabs-a act-a idx-a) (f::%tabs-for-surface entry-a)
                      (declare (ignore act-a))
                      (multiple-value-bind (tabs-b act-b idx-b) (f::%tabs-for-surface entry-b)
                        (declare (ignore act-b))
                        (check "Multi-window modeline matches each Firefox window to its own tabs"
                               (and (= 3 (length tabs-a)) (= 0 idx-a)
                                    (= 1 (length tabs-b)) (= 0 idx-b)
                                    (equal "205" (f:firefox-id (first tabs-b)))))))

                    ;; CSD Firefox window also receives the 20px modeline strip cleanly.
                    (setf (getf (surface-entry-ext entry-a) :csd) t)
                    (session-sync-workspace session :force t)
                    (let ((quad (find :firefox-modeline (surface-entry-gpu-quads entry-a)
                                      :key #'gpu-sub-quad-owner)))
                      (check "CSD Firefox window also mounts full-width 20px modeline quad flush at bottom"
                             (and (= 20 (surface-entry-extra-bottom-inset entry-a))
                                  quad
                                  (= 0.0f0 (gpu-sub-quad-x quad))
                                  (= (float (surface-entry-width entry-a) 1.0f0) (gpu-sub-quad-w quad)))))
                    (setf (getf (surface-entry-ext entry-a) :csd) nil)
                    (session-sync-workspace session :force t)

                    ;; Interactive modeline clicks & scroll wheel on entry-a!
                    (let* ((strip (f::%find-strip win-a-id))
                           (boxes (and strip (f::strip-boxes strip)))
                           (tab2-box (find (second (f:firefox-tabs)) boxes
                                           :key #'generix.canvas:presentation-box-object))
                           (detach-box (find-if (lambda (b)
                                                  (let ((o (generix.canvas:presentation-box-object b)))
                                                    (and (consp o) (eq (car o) :detach-tab))))
                                                boxes))
                           (close1-box (find-if (lambda (b)
                                                  (let ((o (generix.canvas:presentation-box-object b)))
                                                    (and (consp o) (eq (car o) :close-tab))))
                                                boxes)))
                      (check "Modeline exposes hit boxes for sibling tabs, split-window button, and active tab close button"
                             (and strip tab2-box detach-box close1-box))
                      (when detach-box
                        (let ((lx (+ (f::strip-x strip) (generix.canvas:presentation-box-x detach-box) 6))
                              (ly (+ (f::strip-y strip) (generix.canvas:presentation-box-y detach-box) 6)))
                          (setf *calls* nil)
                          (check "Left-clicking split-window control in modeline detaches active tab to a new window"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 272 0)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :detach)
                                                             (equal '("detach-tab" "101") (second c))))
                                                      *calls*))))))
                      (when tab2-box
                        (let ((lx (+ (f::strip-x strip) (generix.canvas:presentation-box-x tab2-box) 6))
                              (ly (+ (f::strip-y strip) (generix.canvas:presentation-box-y tab2-box) 6)))
                          (setf *calls* nil)
                          (check "Left-clicking sibling tab in modeline focuses that tab"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 272 0)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :focus)
                                                             (equal '("focus-tab" "102" "7") (second c))))
                                                      *calls*))))
                          (setf *calls* nil)
                          (check "Shift+Left-clicking sibling tab in modeline detaches that tab to a new window"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 272 1)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :detach)
                                                             (equal '("detach-tab" "102") (second c))))
                                                      *calls*))))
                          (setf *calls* nil)
                          (check "Middle-clicking tab in modeline closes that tab"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 274 0)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :close)
                                                             (equal '("close-tab" "102") (second c))))
                                                      *calls*))))
                          (setf *calls* nil)
                          (check "Right-clicking tab in modeline toggles pin on that tab"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 273 0)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :toggle-pin)
                                                             (equal '("toggle-pin" "102") (second c))))
                                                      *calls*))))
                          (setf *calls* nil)
                          (check "Scrolling mouse wheel on modeline steps next/prev tab"
                                 (and (generix.session::%foreign-strip-scroll session entry-a lx ly 1)
                                      (generix.session::%foreign-strip-scroll session entry-a lx ly -1)
                                      (progn (wait-idle)
                                             (and (find-if (lambda (c) (equal '("tab-step" "next") (second c))) *calls*)
                                                  (find-if (lambda (c) (equal '("tab-step" "prev") (second c))) *calls*)))))))
                      (when close1-box
                        (let ((lx (+ (f::strip-x strip) (generix.canvas:presentation-box-x close1-box) 4))
                              (ly (+ (f::strip-y strip) (generix.canvas:presentation-box-y close1-box) 6)))
                          (setf *calls* nil)
                          (check "Left-clicking active tab close cross closes that tab"
                                 (and (generix.session::%foreign-strip-click session entry-a lx ly 272 0)
                                      (progn (wait-idle)
                                             (find-if (lambda (c)
                                                        (and (eq (first c) :close)
                                                             (equal '("close-tab" "101") (second c))))
                                                      *calls*)))))))

                    ;; Inbound cycle-tab-bar event cycles :modeline -> :full -> :hidden -> :modeline.
                    (send-unix-event events-sock (wire '("cycle-tab-bar")))
                    (wait-idle)
                    (session-sync-workspace session :force t)
                    (let ((quad (find :firefox-modeline (surface-entry-gpu-quads entry-a)
                                      :key #'gpu-sub-quad-owner)))
                      (check "cycle-tab-bar switches to :full (26px)"
                             (and (eq :full (f:firefox-tab-bar-mode))
                                  quad
                                  (= 26.0f0 (gpu-sub-quad-h quad)))))
                    (f:firefox-cycle-tab-bar-mode nil)
                    (session-sync-workspace session :force t)
                    (check "cycle-tab-bar switches to :hidden (0px, removes quad)"
                           (and (eq :hidden (f:firefox-tab-bar-mode))
                                (= 0 (surface-entry-extra-bottom-inset entry-a))
                                (null (find :firefox-modeline (surface-entry-gpu-quads entry-a)
                                            :key #'gpu-sub-quad-owner))))
                    (f:firefox-cycle-tab-bar-mode nil)
                    (session-sync-workspace session :force t)
                    (let ((quad (find :firefox-modeline (surface-entry-gpu-quads entry-a)
                                      :key #'gpu-sub-quad-owner)))
                      (check "cycle-tab-bar returns to :modeline (20px)"
                             (and (eq :modeline (f:firefox-tab-bar-mode))
                                  quad
                                  (= 20.0f0 (gpu-sub-quad-h quad)))))

                    ;; Render multi-theme PNG showcase + live desktop verification capture.
                    (let* ((themes '(:litho-stone :litho-botanical :litho-charcoal
                                     :motif-crimson :motif-parchment :genera-beos :amiga-wb3))
                           (demo-tabs
                             (list
                              (make-instance 'f:firefox-tab :id "1" :window-id "7"
                                             :title "GitHub" :url "https://github.com/cl-LILAC/generix"
                                             :mode "pinned")
                              (make-instance 'f:firefox-tab :id "2" :window-id "7"
                                             :title "Common Lisp HyperSpec" :url "https://clhs.lisp.se/"
                                             :mode "")
                              (make-instance 'f:firefox-tab :id "3" :window-id "7"
                                             :title "Generix Compositor Architecture" :url "https://lilac.local/docs"
                                             :mode "active")
                              (make-instance 'f:firefox-tab :id "4" :window-id "7"
                                             :title "Lofi Synth Stream" :url "https://radio.example/"
                                             :mode "audible")
                              (make-instance 'f:firefox-tab :id "5" :window-id "7"
                                             :title "SBCL Build Log" :url "https://ci.example/"
                                             :mode "muted loading")
                              (make-instance 'f:firefox-tab :id "6" :window-id "7"
                                             :title "Wayland Protocols" :url "https://wayland.app/"
                                             :mode "")))
                           (w 920)
                           (row-h 54)
                           (sheet-h (+ 24 (* (+ (length themes) 3) row-h) 12))
                           (sheet (generix.canvas:make-rgba-canvas w sheet-h))
                           (saved-theme (generix.theme:theme-name (generix.theme:active-theme))))
                      (flet ((blit-strip (dst src dx dy)
                               (let ((dsap (generix.canvas:canvas-sap dst))
                                     (ssap (generix.canvas:canvas-sap src))
                                     (dstr (generix.canvas:canvas-stride dst))
                                     (sstr (generix.canvas:canvas-stride src))
                                     (sw (generix.canvas:canvas-width src))
                                     (sh (generix.canvas:canvas-height src)))
                                 (dotimes (row sh)
                                   (dotimes (col sw)
                                     (setf (sb-sys:sap-ref-32 dsap (+ (* (+ dy row) dstr) (* (+ dx col) 4)))
                                           (sb-sys:sap-ref-32 ssap (+ (* row sstr) (* col 4)))))))))
                        (unwind-protect
                             (progn
                               (generix.canvas:canvas-fill-rect sheet 0 0 w sheet-h #x1A1B19FF)
                               (generix.canvas:canvas-draw-text
                                sheet "GENERIX FIREFOX VIM-MODELINE TAB BAR  /  THEMES + :FULL + OVERFLOW + UNFOCUSED"
                                12 5 #xF0ECE0FF :font :mono-small)
                               (loop for th-name in themes for row from 0
                                     for th = (generix.theme:find-theme th-name)
                                     for y = (+ 22 (* row row-h))
                                     do (generix.theme:set-active-theme th)
                                        (generix.canvas:canvas-draw-text
                                         sheet (format nil "~A  (:modeline 20px)" th-name)
                                         12 (+ y 2) #xC8C4B8FF :font :mono-small)
                                        (let ((strip-c (generix.canvas:make-rgba-canvas (- w 24) 20)))
                                          (unwind-protect
                                               (progn
                                                 (f:firefox-modeline-render strip-c (- w 24) 20 th
                                                                            :tabs demo-tabs
                                                                            :active-tab (third demo-tabs)
                                                                            :active-idx 2
                                                                            :mode :modeline
                                                                            :focused-p t
                                                                            :connected-p t)
                                                 (blit-strip sheet strip-c 12 (+ y 18)))
                                            (generix.canvas:destroy-rgba-canvas strip-c))))
                               ;; Extra row 1: :full (26px) mode on :litho-stone
                               (let* ((th (generix.theme:find-theme :litho-stone))
                                      (y (+ 22 (* (length themes) row-h)))
                                      (strip-c (generix.canvas:make-rgba-canvas (- w 24) 26)))
                                 (generix.theme:set-active-theme th)
                                 (generix.canvas:canvas-draw-text
                                  sheet ":LITHO-STONE  (:full 26px)" 12 (+ y 2) #xC8C4B8FF :font :mono-small)
                                 (unwind-protect
                                      (progn
                                        (f:firefox-modeline-render strip-c (- w 24) 26 th
                                                                   :tabs demo-tabs
                                                                   :active-tab (third demo-tabs)
                                                                   :active-idx 2
                                                                   :mode :full
                                                                   :focused-p t
                                                                   :connected-p t)
                                        (blit-strip sheet strip-c 12 (+ y 18)))
                                   (generix.canvas:destroy-rgba-canvas strip-c)))
                               ;; Extra row 2: 12-tab overflow with < / > steppers on :litho-charcoal
                               (let* ((th (generix.theme:find-theme :litho-charcoal))
                                      (y (+ 22 (* (+ (length themes) 1) row-h)))
                                      (many-tabs (append demo-tabs
                                                         (loop for k from 7 to 12
                                                               collect (make-instance 'f:firefox-tab
                                                                                      :id (format nil "~D" k)
                                                                                      :window-id "7"
                                                                                      :title (format nil "Reference Doc ~D" k)
                                                                                      :url "https://example.org/"))))
                                      (strip-c (generix.canvas:make-rgba-canvas (- w 24) 20)))
                                 (generix.theme:set-active-theme th)
                                 (generix.canvas:canvas-draw-text
                                  sheet ":LITHO-CHARCOAL  (:modeline 20px — 12 tabs overflow)"
                                  12 (+ y 2) #xC8C4B8FF :font :mono-small)
                                 (unwind-protect
                                      (progn
                                        (f:firefox-modeline-render strip-c (- w 24) 20 th
                                                                   :tabs many-tabs
                                                                   :active-tab (nth 5 many-tabs)
                                                                   :active-idx 5
                                                                   :mode :modeline
                                                                   :focused-p t
                                                                   :connected-p t)
                                        (blit-strip sheet strip-c 12 (+ y 18)))
                                   (generix.canvas:destroy-rgba-canvas strip-c)))
                               ;; Extra row 3: unfocused Firefox window on :litho-stone
                               (let* ((th (generix.theme:find-theme :litho-stone))
                                      (y (+ 22 (* (+ (length themes) 2) row-h)))
                                      (strip-c (generix.canvas:make-rgba-canvas (- w 24) 20)))
                                 (generix.theme:set-active-theme th)
                                 (generix.canvas:canvas-draw-text
                                  sheet ":LITHO-STONE  (:modeline 20px — unfocused)"
                                  12 (+ y 2) #xC8C4B8FF :font :mono-small)
                                 (unwind-protect
                                      (progn
                                        (f:firefox-modeline-render strip-c (- w 24) 20 th
                                                                   :tabs demo-tabs
                                                                   :active-tab (third demo-tabs)
                                                                   :active-idx 2
                                                                   :mode :modeline
                                                                   :focused-p nil
                                                                   :connected-p t)
                                        (blit-strip sheet strip-c 12 (+ y 18)))
                                   (generix.canvas:destroy-rgba-canvas strip-c)))
                               (let* ((octets (make-array (* 4 w sheet-h) :element-type '(unsigned-byte 8)))
                                      (sap (generix.canvas:canvas-sap sheet))
                                      (stride (generix.canvas:canvas-stride sheet)))
                                 (dotimes (row sheet-h)
                                   (dotimes (col w)
                                     (let ((src (+ (* row stride) (* col 4)))
                                           (dst (* 4 (+ (* row w) col))))
                                       (setf (aref octets dst)       (sb-sys:sap-ref-8 sap (+ src 2))
                                             (aref octets (+ dst 1)) (sb-sys:sap-ref-8 sap (+ src 1))
                                             (aref octets (+ dst 2)) (sb-sys:sap-ref-8 sap src)
                                             (aref octets (+ dst 3)) (sb-sys:sap-ref-8 sap (+ src 3))))))
                                 (write-rgba-png "build/firefox-modeline-themes.png" octets w sheet-h))
                               (check "Multi-theme Firefox modeline PNG sheet captured"
                                      (probe-file "build/firefox-modeline-themes.png")))
                          (generix.theme:set-active-theme saved-theme)
                          (generix.canvas:destroy-rgba-canvas sheet))))
                    ;; Also capture a live headless desktop session frame with Firefox + modeline attached!
                    (let ((saved-theme (generix.theme:theme-name (generix.theme:active-theme))))
                      (unwind-protect
                           (progn
                             (generix.theme:set-active-theme :litho-stone)
                             (session-sync-workspace session :force t)
                             (engine-tick engine)
                             (ignore-errors
                               (capture-session-png session "build/firefox-modeline-desktop.png")))
                        (generix.theme:set-active-theme saved-theme)
                        (session-sync-workspace session :force t)))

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

                    ;; YouTube Music Like query and toggle helpers.
                    (let* ((liked nil)
                           (f:*firefox-transport*
                             (lambda (ep op payload)
                               (declare (ignore ep))
                               (assert (eq op :ytm-like))
                               (let ((cmd (f::parse-reply payload)))
                                 (cond
                                   ((equal cmd '("ytm-like-state"))
                                    (wire (list "ytm-like" (if liked "liked" "unliked"))))
                                   ((equal cmd '("ytm-toggle-like"))
                                    (setf liked (not liked))
                                    (wire (list "ytm-like" (if liked "liked" "unliked"))))
                                   (t (wire '("error" "unknown"))))))))
                      (check "firefox-ytm-like-state reports :unliked before toggle"
                             (eq :unliked (f:firefox-ytm-like-state)))
                      (check "firefox-ytm-toggle-like toggles to :liked and persists"
                             (and (eq :liked (f:firefox-ytm-toggle-like))
                                  (eq :liked (f:firefox-ytm-like-state)))))
                    (let ((f:*firefox-transport*
                            (lambda (ep op payload)
                              (declare (ignore ep op payload))
                              (wire '("ytm-like" "unavailable")))))
                      (check "firefox-ytm-like-state returns NIL when no YTM tab is open"
                             (null (f:firefox-ytm-like-state))))
                    (let ((f:*firefox-transport*
                            (lambda (ep op payload)
                              (declare (ignore ep op payload))
                              (wire '("error" "unknown-op:ytm-like-state")))))
                      (check "firefox-ytm-like-state degrades cleanly on pre-1.3.0 extension"
                             (null (f:firefox-ytm-like-state))))

                    ;; Single-tab window disables split-window hit box cleanly.
                    (let ((solo-c (generix.canvas:make-rgba-canvas 640 20)))
                      (unwind-protect
                           (let* ((solo-boxes (f:firefox-modeline-render
                                               solo-c 640 20 (generix.theme:active-theme)
                                               :tabs (list (fourth (f:firefox-tabs)))
                                               :active-tab (fourth (f:firefox-tabs))
                                               :active-idx 0 :mode :modeline :focused-p t :connected-p t)))
                             (check "Single-tab Firefox window omits active split-window hit box"
                                    (null (find-if (lambda (b)
                                                     (let ((o (generix.canvas:presentation-box-object b)))
                                                       (and (consp o) (eq (car o) :detach-tab))))
                                                   solo-boxes))))
                        (generix.canvas:destroy-rgba-canvas solo-c)))

                    ;; Default browser setting + SIDE2 default URL routing to Firefox.
                    (check ":default-browser setting defaults to \"firefox\" and resolves firefox ahead of nyxt"
                           (and (equal "firefox" (setting-value :default-browser))
                                (equal "firefox" (default-browser-preference :browser-env nil))))
                    (setf *calls* nil)
                    (generix.side2-ui::default-side2-open-url "https://example.org/from-side2")
                    (wait-idle)
                    (check "default-side2-open-url routes HTTP(S) links through live Firefox bridge by default"
                           (find-if (lambda (c)
                                      (and (eq (first c) :open)
                                           (equal '("open-url" "https://example.org/from-side2") (second c))))
                                    *calls*))
                    ;; Offline / file:// fallback launches firefox executable ahead of nyxt and xdg-open.
                    (let* ((bin-dir (format nil "~A/fake-bin" tmp-dir))
                           (prev-path (sb-posix:getenv "PATH"))
                           (prev-browser (sb-posix:getenv "BROWSER")))
                      (ensure-directories-exist (format nil "~A/" bin-dir))
                      (dolist (name '("firefox" "nyxt" "xdg-open"))
                        (let ((file (format nil "~A/~A" bin-dir name)))
                          (with-open-file (out file :direction :output :if-exists :supersede)
                            (write-line "#!/bin/sh" out)
                            (write-line "printf '%s\\n' \"$@\" > \"$0.args\"" out))
                          (sb-posix:chmod file #o700)))
                      (unwind-protect
                           (progn
                             (sb-posix:setenv "PATH" bin-dir 1)
                             (sb-posix:unsetenv "BROWSER")
                             (let ((proc (generix.side2-ui::default-side2-open-url "file:///tmp/side2-preview.html")))
                               (when proc (sb-ext:process-wait proc)))
                             (check "default-side2-open-url launches firefox executable for file:// HTML links"
                                    (equal '("file:///tmp/side2-preview.html")
                                           (uiop:read-file-lines (format nil "~A/firefox.args" bin-dir))))
                             (let ((f:*firefox-endpoint* nil)
                                   (f:*firefox-socket-path* (format nil "~A/missing-ff.sock" tmp-dir))
                                   (f:*firefox-transport* 'f::socket-transport))
                               (let ((proc (generix.side2-ui::default-side2-open-url "https://example.org/offline-fallback")))
                                 (when proc (sb-ext:process-wait proc)))
                               (check "default-side2-open-url falls back to firefox executable when Firefox bridge is offline"
                                      (equal '("https://example.org/offline-fallback")
                                             (uiop:read-file-lines (format nil "~A/firefox.args" bin-dir))))))
                        (sb-posix:setenv "PATH" prev-path 1)
                        (if prev-browser
                            (sb-posix:setenv "BROWSER" prev-browser 1)
                            (sb-posix:unsetenv "BROWSER"))
                        (dolist (name '("firefox" "firefox.args" "nyxt" "nyxt.args" "xdg-open" "xdg-open.args"))
                          (ignore-errors (sb-posix:unlink (format nil "~A/~A" bin-dir name))))
                        (ignore-errors (sb-posix:rmdir bin-dir))))

                    ;; Browser Desk opens cleanly and exposes Split Window control.
                    (let ((desk-win (invoke-command 'f:open-firefox-bridge nil)))
                      (check "Firefox Browser Desk opens cleanly with Split Window button"
                             (and desk-win
                                  (typep (native-window-app desk-win) 'f:firefox-bridge-app)
                                  (ui-find-node (ui-app-root (native-window-app desk-win)) :detach-tab)))
                      (invoke-command 'close-window (window-entry desk-win)))

                    ;; 5. Strict 0 B steady-state idle allocation gate (4,096 cycles: poller + modeline sync).
                    (wait-idle)
                    (generix.notifications:dismiss-notification :all)
                    (session-sync-workspace session :force t)
                    (dotimes (i 64)
                      (f::poll-firefox-session session)
                      (f:poll-firefox)
                      (f:firefox-modeline-sync session nil))
                    (sb-ext:gc :full t)
                    (sb-impl::run-pending-finalizers)
                    (sb-ext:gc :full t)
                    (let ((before (sb-ext:get-bytes-consed)))
                      (dotimes (i 4096)
                        (f::poll-firefox-session session)
                        (f:poll-firefox)
                        (f:firefox-modeline-sync session nil))
                      (let ((delta (- (sb-ext:get-bytes-consed) before)))
                        (check (format nil "Steady-state idle poll + modeline sync allocates 0 bytes (~D B across 4096 cycles)" delta)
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
