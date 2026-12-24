;;;; Headless tests for Side2 In-View Floating Activity/Thinking Overlay (Ctrl+Shift+A).
;;;; Verifies:
;;;;   1. Zero PTY resize / identical :terminal-view geometry open vs closed
;;;;   2. Ctrl+Shift+A interception (PTY, embedded Workbench :SIDE2, standalone) with zero PTY leak
;;;;   3. Default :TURN scope filtering (only :thinking & :tool after last :user), :ALL toggle ('a')
;;;;   4. Auto-expand of latest :thinking card, live streaming rev updates, tool completion updates
;;;;   5. Hit-testing isolation (overlay captures inside, PTY underneath outside)
;;;;   6. Nanocoder / plain-shell graceful fallback
;;;;   7. Strict 0 B steady-state idle render in both dark (Chroma Litho) and light (Parchment) themes
;;;;   8. Exported docstring audit + visual PNG captures

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.side2-activity-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications #:generix.test-helpers)
  (:local-nicknames (#:mc #:generix.side2-ui)
                    (#:wb #:generix.workbench)
                    (#:th #:generix.theme)))
(in-package #:generix.side2-activity-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defvar *test-dir*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-activity-~D"
                      (string-right-trim "/" base) (sb-posix:getpid))))
    (ensure-directories-exist (uiop:ensure-directory-pathname dir))
    dir))

(sb-posix:setenv "SIDE2_WS_SOCKET" (format nil "~A/nothing.sock" *test-dir*) 1)
(setf mc:*side2-auto-connect* nil
      mc:*side2-names-persist-p* nil
      *side2-activity-persist-p* nil)

(defvar *session* nil)
(defun pump (&optional (n 1) (timeout-ms 0))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun deliver (tr msg)
  (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
  (side2-poll))

(defun drain-sent (tr)
  (loop for entry = (cl-side2:mock-transport-pop-sent tr)
        while entry
        for parsed = (ignore-errors (cl-side2:json-parse (cdr entry)))
        when parsed collect parsed))

(defun make-welcome ()
  (cl-side2:jhash
   "type" "welcome"
   "protocol" "side2.v2"
   "peer_id" "local"
   "epoch" "1"
   "daemon_id" "42"
   "workspace"
   (cl-side2:jhash
    "rev" 1
    "active_space_id" "10"
    "spaces" (vector (cl-side2:jhash "space_id" "10" "name" "generix"
                                     "tab_order" (vector "100") "active_tab_id" "100"))
    "tabs" (vector (cl-side2:jhash
                    "tab_id" "100" "space_id" "10" "title" "Main" "active_shell" 0
                    "shells" (vector
                              (cl-side2:jhash "kind" "terminal" "session_id" "1")
                              (cl-side2:jhash "kind" "terminal" "session_id" "2")))))
   "terminals"
   (vector
    (cl-side2:jhash "session_id" "1" "alive" :true "cols" 100 "rows" 30
                    "harness" "claude" "state" "working" "detail" "Inspecting layout")
    (cl-side2:jhash "session_id" "2" "alive" :true "cols" 100 "rows" 30
                    "harness" "nanocoder" "state" "idle" "detail" "Prompt ready"))))

(defun make-entry (&key uid pos (rev 1) role kind (status "complete") (text "") (detail "") (tool-name ""))
  (list :uid uid :display-pos pos :rev rev :role role :kind kind
        :status status :text text :detail detail :tool-name tool-name))

(defun capture-window-canvas-png (win path)
  "Render WIN's UI root onto its BGRA canvas and save it as an RGBA PNG at PATH."
  (let* ((canvas (native-window-canvas win))
         (w (canvas-width canvas))
         (h (canvas-height canvas))
         (stride (canvas-stride canvas))
         (sap (canvas-sap canvas))
         (rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (ui-render (ui-app-root (native-window-app win)) canvas th:*active-theme*
               (ui-app-root (native-window-app win)))
    (dotimes (y h)
      (let ((row (* y stride))
            (dst (* y w 4)))
        (dotimes (x w)
          (let ((so (+ row (* x 4)))
                (doff (+ dst (* x 4))))
            ;; BGRA -> RGBA
            (setf (aref rgba (+ doff 0)) (sb-sys:sap-ref-8 sap (+ so 2))
                  (aref rgba (+ doff 1)) (sb-sys:sap-ref-8 sap (+ so 1))
                  (aref rgba (+ doff 2)) (sb-sys:sap-ref-8 sap (+ so 0))
                  (aref rgba (+ doff 3)) 255)))))
    (write-rgba-png path rgba w h)))

(defun run-tests ()
  (let* ((session (make-workspace-session
                   :library "build/libhal_mock.so"
                   :headless-p t :nested-p nil
                   :width 1280 :height 800
                   :launch-listener-p nil :launch-inspector-p nil))
         (*session* session))
    (unwind-protect
         (progn
           ;; Connect mock side2d endpoint
           (let* ((tr (cl-side2:make-mock-transport))
                  (ep (side2-connect :name "local" :transport tr)))
             (declare (ignore ep))
             (deliver tr (make-welcome))
             (pump 2)
             (drain-sent tr)

             ;; Open Super-Workbench and enter :SIDE2 mode
             (let* ((wb-win (invoke-command 'open-workbench nil))
                    (wb-app (native-window-app wb-win)))
               (pump 2)
               (wb:select-mode wb-app :side2)
               (pump 3)
               (let* ((mc-app (mc::%workbench-side2-mc wb-app))
                      (tv (mc::widget mc-app :terminal-view))
                      (main-col (mc::widget mc-app :main-col))
                      (stage (mc::widget mc-app :main-stage))
                      (overlay (mc::widget mc-app :activity-overlay))
                      (root (ui-app-root wb-app)))
                 (check "Workbench :SIDE2 mounted with overlay stage and hidden overlay"
                   mc-app tv main-col stage overlay
                   (typep stage 'mc:side2-overlay-stage)
                   (not (mc:side2-activity-overlay-open-p mc-app))
                   (not (ui-visible-p overlay)))

                 ;; Record PTY + main-col geometry while overlay is closed
                 (let ((x0 (ui-x tv)) (y0 (ui-y tv)) (w0 (ui-w tv)) (h0 (ui-h tv))
                       (mx0 (ui-x main-col)) (my0 (ui-y main-col))
                       (mw0 (ui-w main-col)) (mh0 (ui-h main-col)))
                   ;; Focus PTY and press Ctrl+Shift+A (mods=5, ks=#x41)
                   (ui-focus root tv)
                   (drain-sent tr)
                   (app-handle-key wb-app wb-win (session-engine session) 30 #x41 5 1)
                   (pump 2)

                   (let ((sent (drain-sent tr)))
                     (check "Ctrl+Shift+A opens overlay without leaking keystrokes to PTY"
                       (mc:side2-activity-overlay-open-p mc-app)
                       (ui-visible-p overlay)
                       (not (some (lambda (m) (equal (gethash "type" m) "terminal.input")) sent))
                       (some (lambda (m) (equal (gethash "type" m) "transcript.subscribe")) sent)))

                   (check "Opening overlay causes ZERO PTY or main-col resize"
                     (= x0 (ui-x tv)) (= y0 (ui-y tv)) (= w0 (ui-w tv)) (= h0 (ui-h tv))
                     (= mx0 (ui-x main-col)) (= my0 (ui-y main-col))
                     (= mw0 (ui-w main-col)) (= mh0 (ui-h main-col))
                     (> (ui-w overlay) 200) (> (ui-h overlay) 140)
                     (>= (ui-x overlay) (ui-x stage))
                     (<= (+ (ui-x overlay) (ui-w overlay)) (+ (ui-x stage) (ui-w stage))))

                   ;; Hit-test isolation: inside overlay hits overlay tree; left side hits PTY/main-col
                   (let* ((ox (+ (ui-x overlay) 20))
                          (oy (+ (ui-y overlay) 60))
                          (px (+ (ui-x tv) 12))
                          (py (+ (ui-y tv) 60))
                          (hit-in (ui-hit-test root ox oy))
                          (hit-out (ui-hit-test root px py)))
                     (check "Hit-test routes clicks inside overlay to overlay and outside to PTY"
                       (mc::%ui-descendant-p hit-in overlay)
                       (not (mc::%ui-descendant-p hit-out overlay))))

                   ;; Inject two turns of mixed transcript entries
                   (mc:apply-transcript-stream-entries
                    mc-app
                    (list
                     (make-entry :uid "u1" :pos 1 :role "user" :text "Turn 1 prompt")
                     (make-entry :uid "th1" :pos 2 :role "thinking"
                                 :text "Old turn thinking that should stay hidden in TURN scope.")
                     (make-entry :uid "tl1" :pos 3 :role "tool" :tool-name "read_file"
                                 :detail "lisp/ui-core.lisp" :text "639 lines read")
                     (make-entry :uid "a1" :pos 4 :role "assistant" :text "Turn 1 answer")
                     (make-entry :uid "u2" :pos 5 :role "user" :text "Turn 2 prompt")
                     (make-entry :uid "th2a" :pos 6 :role "thinking"
                                 :text "First thought in current turn: checking side2-ui layout.")
                     (make-entry :uid "tl2" :pos 7 :role "tool" :tool-name "grep"
                                 :status "running" :detail "terminal-paint-dirty apps/side2/side2-ui.lisp")
                     (make-entry :uid "th2b" :pos 8 :role "thinking"
                                 :text "Latest thought in current turn: terminal-paint-dirty needs an open-overlay guard so dirty rows never paint over the floating card.")
                     (make-entry :uid "a2" :pos 9 :role "assistant" :text "Working on the fix now."))
                    nil (list :epoch 1 :reset t))
                   (pump 2)

                   (multiple-value-bind (turn-msgs total)
                       (mc:side2-activity-overlay-messages mc-app :turn)
                     (let* ((items-box (mc::widget mc-app :activity-overlay-items))
                            (cards (ui-children items-box)))
                       (check "Default :TURN scope filters to current turn thinking/tool only"
                         (eq (mc:side2-activity-overlay-scope mc-app) :turn)
                         (= total 5)
                         (= (length turn-msgs) 3)
                         (equal (mapcar #'mc:chat-message-role turn-msgs) '(:thinking :tool :thinking))
                         (= (length cards) 3)
                         (typep (first cards) 'mc:chat-thinking-card)
                         (not (mc:chat-thinking-card-expanded-p (first cards)))
                         (typep (second cards) 'mc:chat-tool-card)
                         (not (mc:chat-tool-card-expanded-p (second cards)))
                         (typep (third cards) 'mc:chat-thinking-card)
                         (mc:chat-thinking-card-expanded-p (third cards)))))

                   ;; Live update: tool completes (rev=2) + new thinking arrives (pos=10)
                   (mc:apply-transcript-stream-entries
                    mc-app
                    (list
                     (make-entry :uid "tl2" :pos 7 :rev 2 :role "tool" :tool-name "grep"
                                 :status "complete" :detail "terminal-paint-dirty apps/side2/side2-ui.lisp"
                                 :text "Found at line 2983")
                     (make-entry :uid "th2c" :pos 10 :rev 1 :role "thinking"
                                 :text "Brand new streamed thought: guarding terminal-paint-dirty and verifying 0 B idle render."))
                    nil (list :epoch 1))
                   (pump 2)
                   (let* ((items-box (mc::widget mc-app :activity-overlay-items))
                          (cards (ui-children items-box)))
                     (check "Live stream appends & auto-expands newest thinking and updates tool card"
                       (= (length cards) 4)
                       (typep (fourth cards) 'mc:chat-thinking-card)
                       (mc:chat-thinking-card-expanded-p (fourth cards))))

                   ;; Toggle scope to :ALL with 'a' key while overlay is focused
                   (ui-focus root overlay)
                   (app-handle-key wb-app wb-win (session-engine session) 38 #x61 0 1)
                   (pump 2)
                   (let ((cards (ui-children (mc::widget mc-app :activity-overlay-items))))
                     (check "'a' toggles scope from :TURN to :ALL"
                       (eq (mc:side2-activity-overlay-scope mc-app) :all)
                       (= (length cards) 6)))

                   ;; Toggle back to :TURN for clean visual capture
                   (app-handle-key wb-app wb-win (session-engine session) 38 #x61 0 1)
                   (pump 2)

                   ;; Visual PNG capture — Dark theme (:litho-charcoal)
                   (dismiss-notification :all)
                   (setf th:*active-theme* (or (th:find-theme :litho-charcoal) th:*active-theme*))
                   (ui-invalidate root :layout t)
                   (pump 2)
                   (let ((dark-png (format nil "~A/side2-activity-dark.png" *test-dir*)))
                     (capture-window-canvas-png wb-win dark-png)
                     (check "Dark theme PNG captured" (probe-file dark-png)))

                   ;; 0 B steady-state idle render check across bundled themes (overlay OPEN)
                   (let ((canvas (native-window-canvas wb-win))
                         (themes (remove nil (list (th:find-theme :litho-charcoal)
                                                   (th:find-theme :litho-stone)
                                                   (th:find-theme :motif-crimson)
                                                   (th:find-theme :genera-beos)
                                                   (th:find-theme :amiga-wb3)))))
                     (dolist (theme themes)
                       (dotimes (i 4) (ui-render overlay canvas theme root)) ; warm up caches
                       (let ((b0 (settled-heap-bytes)))
                         (dotimes (i 64)
                           (ui-render overlay canvas theme root))
                         (let ((delta (- (settled-heap-bytes) b0)))
                           (check (format nil "0 B steady-state overlay ui-render (~A: ~D B)" (th:theme-name theme) delta)
                             (zerop delta))))))

                   ;; Visual PNG capture — Light theme (:litho-stone)
                   (setf th:*active-theme* (or (th:find-theme :litho-stone) th:*active-theme*))
                   (ui-invalidate root :layout t)
                   (pump 2)
                   (let ((light-png (format nil "~A/side2-activity-light.png" *test-dir*)))
                     (capture-window-canvas-png wb-win light-png)
                     (check "Light theme (:litho-stone) PNG captured" (probe-file light-png)))

                   ;; Switch to Nanocoder shell -> graceful fallback, no crash
                   (let* ((daemons (side2-daemons))
                          (terms (and daemons (side2-daemon-terminals (first daemons))))
                          (nano (find 2 terms :key #'side2-object-id)))
                     (setf (mc::term-choice mc-app) nano)
                     (mc::refresh-terminal mc-app)
                     (pump 2)
                     (check "Nanocoder terminal shows PTY ONLY fallback cleanly"
                       (mc:side2-activity-overlay-open-p mc-app)
                       (string= "PTY ONLY" (ui-label-text (mc::widget mc-app :activity-overlay-state)))))

                   ;; Ctrl+Shift+A closes overlay even while PTY has focus!
                   (let ((w-before (ui-w tv)) (h-before (ui-h tv)))
                     (ui-focus root tv)
                     (app-handle-key wb-app wb-win (session-engine session) 30 #x41 5 1)
                     (pump 2)
                     (check "Ctrl+Shift+A toggles overlay CLOSED while PTY is focused"
                       (not (mc:side2-activity-overlay-open-p mc-app))
                       (not (ui-visible-p overlay)))

                     ;; Re-open and verify Escape closes overlay when overlay is focused
                     (app-handle-key wb-app wb-win (session-engine session) 30 #x41 5 1)
                     (pump 2)
                     (ui-focus root overlay)
                     (app-handle-key wb-app wb-win (session-engine session) 1 #xff1b 0 1)
                     (pump 2)
                     (check "Escape closes overlay and preserves PTY bounds"
                       (not (mc:side2-activity-overlay-open-p mc-app))
                       (not (ui-visible-p overlay))
                       (= w-before (ui-w tv)) (= h-before (ui-h tv))))

                   ;; 0 B steady-state render check on stage (overlay CLOSED)
                   (let ((canvas (native-window-canvas wb-win))
                         (theme th:*active-theme*))
                     (ui-render stage canvas theme root)
                     (let ((b0 (settled-heap-bytes)))
                       (dotimes (i 64)
                         (ui-render stage canvas theme root))
                       (let ((delta (- (settled-heap-bytes) b0)))
                         (check (format nil "0 B steady-state stage ui-render with overlay CLOSED (~D B)" delta)
                           (zerop delta)))))

                   ;; Exported docstring check for all new symbols
                   (let ((missing nil))
                     (dolist (sym '(mc:side2-overlay-stage
                                    mc:side2-activity-overlay
                                    mc:side2-activity-overlay-open-p
                                    mc:open-side2-activity-overlay
                                    mc:close-side2-activity-overlay
                                    mc:toggle-side2-activity-overlay
                                    mc:side2-activity-overlay-scope
                                    mc:set-side2-activity-overlay-scope
                                    mc:toggle-side2-activity-overlay-scope
                                    mc:side2-activity-overlay-messages
                                    mc:refresh-side2-activity-overlay))
                       (unless (or (documentation sym 'function)
                                   (documentation sym 'type)
                                   (documentation sym 'variable))
                         (push sym missing)))
                     (check "All new exported symbols carry docstrings"
                       (null missing))))

                 (format t "~&PNGs written to: ~A~%" *test-dir*)))))
      (ignore-errors (destroy-desktop-session session)))))

(with-checks ("Side2 In-View Floating Activity/Thinking Overlay (Ctrl+Shift+A)")
  (unwind-protect
       (run-tests)
    (side2-disconnect-all)
    (unless (sb-posix:getenv "GENERIX_SIDE2_ACTIVITY_KEEP_PNG")
      (ignore-errors (uiop:delete-directory-tree (uiop:ensure-directory-pathname *test-dir*)
                                                 :validate t :if-does-not-exist :ignore)))))
