(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.workbench-dogfood-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:ed #:generix.editor)
                    (#:term #:generix.terminal)))
(in-package #:generix.workbench-dogfood-tests)

(defvar *session*)
(defvar *app*)
(defvar *win*)
(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defvar *real-output* nil)
(defun pump (&optional (n 1) (timeout-ms (if *real-output* 16 0)))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun key (ks &optional (mods 0))
  (let ((backend (session-backend *session*)))
    (hal-inject-key backend 0 ks mods 1)
    (hal-inject-key backend 0 ks mods 0)
    (pump 2)))

(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))

(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))

(defun click-xy (x y &optional (button 272))
  (at x y) (press button 1) (press button 0))

(defun click (node &optional (button 272))
  (click-xy (+ (ui-x node) (max 5 (floor (ui-w node) 2)))
            (+ (ui-y node) (max 6 (floor (ui-h node) 2)))
            button))

(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))

(defun await-pred (pred &key (timeout-sec 4.0) (pump-p t))
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (when pump-p (pump 2))
      (when (funcall pred) (return t))
      (when (> (get-internal-real-time) deadline) (return nil))
      (sleep 0.01))))

(defun allocation-gate (label)
  (generix.notifications:dismiss-notification :all)
  (sleep 0.05)
  (pump 60 0)
  ;; Keep the desktop's 1 Hz /proc bar-widget poller from firing mid-gate.
  (setf (generix.session::next-widget-poll *session*)
        (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
  (let* ((root (ui-app-root *app*))
         (paints (ui-paint-count root))
         (uploads (ui-upload-count root)))
    (sb-ext:gc :full t)
    (when (fboundp 'sb-impl::run-pending-finalizers)
      (funcall 'sb-impl::run-pending-finalizers))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (pump 4096 0)
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "~A, 4096 idle steps: ~D B" label bytes)
          (and (zerop bytes) (= paints (ui-paint-count root)) (= uploads (ui-upload-count root))))))))

;;; ---------------------------------------------------------------------------
;;; In-process Mock lilac-logd v0 Unix Domain Socket Server
;;; ---------------------------------------------------------------------------

(defstruct mock-logd
  socket-path
  listener
  thread
  stop-p
  lock
  entries
  (next-seq 1))

(defun %level-rank (kw)
  (case kw (:debug 0) (:info 1) (:warn 2) (:error 3) (otherwise 0)))

(defun %mock-logd-handle-req (srv req)
  (let ((id (getf req :id))
        (op (getf req :op))
        (args (getf req :args)))
    (sb-thread:with-mutex ((mock-logd-lock srv))
      (case op
        (:ping
         (list :id id :ok t
               :result (list :pong t :protocol-version 0 :pid 9999
                             :total-entries (length (mock-logd-entries srv))
                             :segments 1 :disk-bytes 4096)))
        (:stats
         (list :id id :ok t
               :result (list :store-dir "/tmp/mock-logd"
                             :total-entries (length (mock-logd-entries srv))
                             :in-memory (length (mock-logd-entries srv))
                             :next-seq (mock-logd-next-seq srv)
                             :segments 1 :disk-bytes 4096)))
        (:append
         (let* ((seq (prog1 (mock-logd-next-seq srv) (incf (mock-logd-next-seq srv))))
                (rec (list :seq seq
                           :timestamp (get-universal-time)
                           :source (or (getf args :source) :app)
                           :level (or (getf args :level) :info)
                           :subsystem (or (getf args :subsystem) :generix)
                           :message (or (getf args :message) "")
                           :data (getf args :data))))
           (setf (mock-logd-entries srv) (append (mock-logd-entries srv) (list rec)))
           (list :id id :ok t :result rec)))
        (:query
         (let* ((limit (or (getf args :limit) 200))
                (source (getf args :source))
                (min-level (getf args :min-level))
                (subsystem (getf args :subsystem))
                (contains (getf args :contains))
                (after-seq (getf args :after-seq))
                (matched
                  (loop for e in (mock-logd-entries srv)
                        when (and (or (null source) (eq source (getf e :source)))
                                  (or (null min-level)
                                      (>= (%level-rank (getf e :level)) (%level-rank min-level)))
                                  (or (null subsystem) (eq subsystem (getf e :subsystem)))
                                  (or (null contains) (zerop (length contains))
                                      (search contains (getf e :message) :test #'char-equal))
                                  (or (null after-seq) (> (getf e :seq) after-seq)))
                          collect e))
                (n (length matched))
                (result (if (> n limit) (nthcdr (- n limit) matched) matched)))
           (list :id id :ok t :result result)))
        (otherwise
         (list :id id :ok nil :error (list :type :unknown-op :message "Unknown op")))))))

(defun start-mock-logd (sock-path)
  (ignore-errors (delete-file sock-path))
  (let* ((listener (make-instance 'sb-bsd-sockets:local-socket :type :stream))
         (srv (make-mock-logd
               :socket-path sock-path
               :listener listener
               :lock (sb-thread:make-mutex :name "mock-logd")
               :entries (list
                         (list :seq 1 :timestamp (get-universal-time) :source :cl-init
                               :level :info :subsystem :supervisor
                               :message "lilac-init started services" :data '(:pid 1 :count 4))
                         (list :seq 2 :timestamp (get-universal-time) :source :kernel
                               :level :warn :subsystem :drm
                               :message "connector hotplug retry" :data '(:connector "DP-1"))
                         (list :seq 3 :timestamp (get-universal-time) :source :app
                               :level :error :subsystem :generix
                               :message "shader cache miss fallback" :data '(:frame 42 :ms 3))
                         (list :seq 4 :timestamp (get-universal-time) :source :service-event
                               :level :debug :subsystem :heartbeat
                               :message "lilac-heartbeat tick=1" :data '(:pid 205)))
               :next-seq 5)))
    (sb-bsd-sockets:socket-bind listener sock-path)
    (sb-bsd-sockets:socket-listen listener 16)
    (setf (sb-bsd-sockets:non-blocking-mode listener) t)
    (setf (mock-logd-thread srv)
          (sb-thread:make-thread
           (lambda ()
             (loop until (mock-logd-stop-p srv) do
               (let ((client (ignore-errors (sb-bsd-sockets:socket-accept listener))))
                 (if client
                     (unwind-protect
                          (ignore-errors
                            (let* ((stream (sb-bsd-sockets:socket-make-stream
                                            client :input t :output t
                                            :element-type 'character :external-format :utf-8))
                                   (line (read-line stream nil nil)))
                              (when line
                                (let* ((*read-eval* nil)
                                       (*package* (find-package :keyword))
                                       (req (read-from-string line))
                                       (rep (%mock-logd-handle-req srv req)))
                                  (let ((*print-pretty* nil) (*print-circle* nil) (*print-readably* nil))
                                    (format stream "~S~%" rep)
                                    (finish-output stream))))))
                       (ignore-errors (sb-bsd-sockets:socket-close client)))
                     (sleep 0.005)))))
           :name "Mock lilac-logd"))
    srv))

(defun stop-mock-logd (srv)
  (when srv
    (setf (mock-logd-stop-p srv) t)
    (ignore-errors (sb-bsd-sockets:socket-close (mock-logd-listener srv)))
    (when (and (mock-logd-thread srv) (sb-thread:thread-alive-p (mock-logd-thread srv)))
      (ignore-errors (sb-thread:join-thread (mock-logd-thread srv) :timeout 1.0)))
    (ignore-errors (delete-file (mock-logd-socket-path srv)))))

;;; ---------------------------------------------------------------------------
;;; 1. Font Zoom Tests (Editor, Notes, Standalone Lisp Editor)
;;; ---------------------------------------------------------------------------

(defun font-zoom-tests ()
  (let* ((code (wb:workbench-code *app*))
         (rh13 (wb::code-row-height code)))
    (check "Canvas font-metrics scales up with larger pixel sizes"
      (multiple-value-bind (w10 h10) (font-metrics :font '(:mono . 10))
        (multiple-value-bind (w20 h20) (font-metrics :font '(:mono . 20))
          (and (> h20 h10) (>= w20 w10)))))
    (check "Workbench Code starts at 13px with row height 21"
      (and (= 13 (ed:editor-effective-font-size code))
           (= 21 rh13)
           (equal "13px" (ui-label-text (find-id :code-zoom-reset)))))
    ;; Keyboard Ctrl+= zooms in, Ctrl+- zooms out, Ctrl+0 resets
    (ui-focus (ui-app-root *app*) code)
    (pump)
    (key #x3D #x04)
    (key #x3D #x04)
    (check "Ctrl+= twice zooms Editor to 15px and updates row height & badge"
      (and (= 15 (ed:editor-effective-font-size code))
           (> (wb::code-row-height code) rh13)
           (equal "15px" (ui-label-text (find-id :code-zoom-reset)))))
    (key #x2D #x04)
    (check "Ctrl+- zooms Editor down to 14px"
      (and (= 14 (ed:editor-effective-font-size code))
           (equal "14px" (ui-label-text (find-id :code-zoom-reset)))))
    (key #x30 #x04)
    (check "Ctrl+0 resets Editor zoom back to 13px"
      (and (= 13 (ed:editor-effective-font-size code))
           (= 21 (wb::code-row-height code))
           (equal "13px" (ui-label-text (find-id :code-zoom-reset)))))
    ;; Toolbar zoom buttons
    (click (find-id :code-zoom-in)) (pump)
    (check "Clicking + button zooms Editor in to 14px"
      (= 14 (ed:editor-effective-font-size code)))
    (click (find-id :code-zoom-out)) (pump)
    (check "Clicking - button zooms Editor out to 13px"
      (= 13 (ed:editor-effective-font-size code)))
    ;; Ex command :zoom 20 and clamp bounds
    (ed:editor-set-font-size code 99)
    (check "Editor font size clamps at max 28px"
      (= 28 (ed:editor-effective-font-size code)))
    (ed:editor-set-font-size code 2)
    (check "Editor font size clamps at min 9px"
      (= 9 (ed:editor-effective-font-size code)))
    (ed:editor-zoom-reset code)
    (wb::refresh-zoom-label code)
    ;; Notes view shares ui-code-view zoom independently
    (wb:select-mode *app* :notes)
    (pump 5)
    (let ((nview (find-id :note-view)))
      (setf (ui-visible-p nview) t)
      (ui-focus (ui-app-root *app*) nview)
      (pump)
      (key #x3D #x04)
      (key #x3D #x04)
      (key #x3D #x04)
      (check "Notes view zooms independently to 16px while Code stays at 13px"
        (and (= 16 (ed:editor-effective-font-size nview))
             (= 13 (ed:editor-effective-font-size code))
             (equal "16px" (ui-label-text (find-id :note-zoom-reset)))))
      (click (find-id :note-zoom-reset)) (pump)
      (check "Notes zoom reset button restores 13px"
        (= 13 (ed:editor-effective-font-size nview))))
    ;; Standalone Lisp Editor app zoom
    (let ((standalone (make-instance 'ed:lisp-editor-app)))
      (ed:editor-handle-key standalone nil nil #x3D #x04)
      (ed:editor-handle-key standalone nil nil #x3D #x04)
      (check "Standalone lisp-editor-app supports Ctrl+= zoom"
        (= 15 (ed:editor-effective-font-size standalone)))
      (ed:editor-handle-key standalone nil nil #x30 #x04)
      (check "Standalone lisp-editor-app supports Ctrl+0 reset"
        (= 13 (ed:editor-effective-font-size standalone))))
    (wb:select-mode *app* :code)
    (pump 4)))

;;; ---------------------------------------------------------------------------
;;; 2. Mode Rail Hide/Show Toggle Tests
;;; ---------------------------------------------------------------------------

(defun rail-toggle-tests ()
  (let* ((rail (find-id :rail))
         (root (ui-app-root *app*))
         (full-width (ui-measure rail (ui-w root) (ui-h root)))
         (inner (find-id :inner))
         (center (find-id :center))
         (w-with-rail (ui-w inner)))
    (check "Mode rail starts visible at its measured width with a 112px minimum"
      (and (wb:rail-open-p *app*) (ui-visible-p rail) (= 112 (ui-min-w rail))
           (<= 112 full-width) (= full-width (ui-w rail))))
    ;; Ctrl+Shift+\ hides rail
    (key #x5C #x05)
    (check "Ctrl+Shift+\\ hides the mode rail and expands workspace"
      (and (not (wb:rail-open-p *app*))
           (not (ui-visible-p rail))
           (> (ui-w inner) (+ w-with-rail 90))))
    ;; Ctrl+3 still switches mode while rail is hidden
    (key #x33 #x04)
    (check "Ctrl+3 still switches to Notes while mode rail is hidden"
      (and (eq :notes (wb:workbench-mode *app*)) (not (wb:rail-open-p *app*))))
    ;; Hiding BOTH rail and drawer gives center almost the full window width
    (setf (wb:drawer-open-p *app*) nil)
    (pump 3)
    (check "Hiding both mode rail and drawer gives workspace full width"
      (>= (ui-w center) (- (ui-w (ui-app-root *app*)) 24)))
    ;; Clicking [RAIL] button brings rail back
    (click (find-id :rail-toggle)) (pump 3)
    (check "Clicking RAIL header button restores the mode rail"
      (and (wb:rail-open-p *app*) (ui-visible-p rail) (= 112 (ui-min-w rail)) (= full-width (ui-w rail))))
    ;; Ctrl+Shift+B also toggles rail
    (key #x62 #x05)
    (check "Ctrl+Shift+B toggles mode rail off" (not (wb:rail-open-p *app*)))
    (key #x62 #x05)
    (check "Ctrl+Shift+B toggles mode rail back on" (wb:rail-open-p *app*))
    (setf (wb:drawer-open-p *app*) t)
    (wb:select-mode *app* :code)
    (pump 3)))

;;; ---------------------------------------------------------------------------
;;; 3. Native VT100/xterm/Kitty Terminal Emulator Unit & Live PTY Tests
;;; ---------------------------------------------------------------------------

(defun terminal-emulator-tests ()
  (check "libgenerix_term.so loaded successfully"
    (term:terminal-library-available-p))
  ;; Headless VT parser checks
  (let ((v (make-instance 'term:ui-terminal-view :cols 40 :rows 10)))
    (unwind-protect
         (progn
           (term:terminal-feed v (format nil "Hello ~C[32mλ-world~C[0m~C~%Line 2" #\Escape #\Escape #\Return))
           (let ((txt (term:terminal-screen-text v)))
             (check "VT parser renders UTF-8 λ and SGR colors cleanly"
               (and (search "Hello λ-world" txt) (search "Line 2" txt))))
           ;; Alternate screen preserves main screen
           (term:terminal-feed v (format nil "~C[?1049hALT_SCREEN_TEXT" #\Escape))
           (check "DEC ?1049h enters alternate screen"
             (and (logtest (term:terminal-modes v) 4)
                  (search "ALT_SCREEN_TEXT" (term:terminal-screen-text v))))
           (term:terminal-feed v (format nil "~C[?1049l" #\Escape))
           (check "DEC ?1049l restores main screen"
             (and (not (logtest (term:terminal-modes v) 4))
                  (search "Hello λ-world" (term:terminal-screen-text v))))
           ;; Scrollback accumulation
           (dotimes (i 18)
             (term:terminal-feed v (format nil "~C~%SB-LINE-~2,'0D" #\Return i)))
           (check "Scrollback ring records lines scrolled off top"
             (> (term:terminal-scrollback-count v) 5))
           ;; OSC 0/2 title, OSC 7 cwd, OSC 133 exit, OSC 7502 presentation
           (term:terminal-feed v (format nil "~C]2;glish-session~C" #\Escape (code-char 7)))
           (term:terminal-feed v (format nil "~C]7;file://host/tmp/my%20dir~C" #\Escape (code-char 7)))
           (term:terminal-feed v (format nil "~C]133;D;42~C" #\Escape (code-char 7)))
           (term:terminal-feed v (format nil "~C]7502;id=7;type=path~C" #\Escape (code-char 7)))
           (check "OSC 2/7/133/7502 metadata decoded accurately"
             (and (equal "glish-session" (term:terminal-title v))
                  (equal "/tmp/my dir" (term:terminal-cwd v))
                  (= 42 (term:terminal-osc133-exit-code v))
                  (equal "id=7;type=path" (term:terminal-osc7502 v))))
           ;; Kitty keyboard protocol stack
           (term:terminal-feed v (format nil "~C[>1u" #\Escape))
           (check "Kitty keyboard protocol push/query/encode (Alt+L -> CSI 108;3u)"
             (and (= 1 (term:terminal-kitty-flags v))
                  (equal (format nil "~C[108;3u" #\Escape)
                         (term:terminal-encode-key #x6C #x08 :kitty-flags 1))
                  (equal (format nil "~Cl" #\Escape)
                         (term:terminal-encode-key #x6C #x08 :kitty-flags 0))))
           (term:terminal-feed v (format nil "~C[<1u" #\Escape))
           (check "Kitty keyboard protocol pop restores flags to 0"
             (= 0 (term:terminal-kitty-flags v))))
      (term:terminal-destroy v)))
  ;; Real PTY subprocess test
  (let ((v (make-instance 'term:ui-terminal-view :cols 60 :rows 12)))
    (unwind-protect
         (let ((pid (term:terminal-spawn v '("/bin/sh" "-c" "printf 'PTY_OK_99\\n'; exit 0"))))
           (check "Real PTY subprocess spawned with valid PID" (and (integerp pid) (> pid 0)))
           (let ((done (await-pred (lambda ()
                                     (term:terminal-poll v)
                                     (and (not (term:terminal-alive-p v))
                                          (search "PTY_OK_99" (term:terminal-screen-text v))))
                                   :timeout-sec 3.0 :pump-p nil)))
             (check "Real PTY output captured and clean exit code 0 reaped"
               (and done (= 0 (term:terminal-exit-code v))))))
      (term:terminal-destroy v))))

;;; ---------------------------------------------------------------------------
;;; 4. Super-Workbench Lisp Shell (glish) & Terminal Modes Tests
;;; ---------------------------------------------------------------------------

(defun workbench-shell-terminal-tests ()
  ;; Check mode registration
  (check "Rail includes :lisp-shell (glish, Ctrl+5) and :logs (Ctrl+6), without separate :terminal"
    (and (wb:find-workbench-mode :lisp-shell)
         (null (wb:find-workbench-mode :terminal))
         (wb:find-workbench-mode :logs)))
  ;; Switch to Lisp Shell via Ctrl+5
  (key #x35 #x04)
  (pump 5)
  (let* ((view (wb::active-terminal-view *app* :lisp-shell))
         (glish (term:find-glish-executable)))
    (check "Ctrl+5 opens Lisp Shell mode with active terminal tab focused"
      (and (eq :lisp-shell (wb:workbench-mode *app*))
           (typep view 'term:ui-terminal-view)
           (eq view (ui-focused-node (ui-app-root *app*)))))
    (when glish
      (let ((ready (await-pred (lambda ()
                                 (let ((s (term:terminal-screen-text view)))
                                   (or (search ">" s) (search "glish" s) (plusp (length (string-trim '(#\Space #\Newline) s))))))
                               :timeout-sec 4.0)))
        (term:terminal-write-string view (format nil ",(+ 20 22)~C" #\Return))
        (let ((got42 (await-pred (lambda () (search "42" (term:terminal-screen-text view)))
                                 :timeout-sec 4.0)))
          (check "Live glish inside Lisp Shell evaluates ,(+ 20 22) => 42"
            (and ready got42)))))
    ;; Zoom terminal in Lisp Shell
    (let ((cols-before (term:terminal-cols view)))
      (key #x3D #x04) (key #x3D #x04) (key #x3D #x04) (key #x3D #x04)
      (pump 3)
      (check "Ctrl+= zooms Lisp Shell terminal font and recalculates PTY grid"
        (and (= 17 (term:terminal-font-size view))
             (< (term:terminal-cols view) cols-before)))
      (key #x30 #x04) (pump 3)
      (check "Ctrl+0 resets Lisp Shell terminal font to 13px"
        (= 13 (term:terminal-font-size view))))
    ;; Multi-tab create & close
    (let ((host (wb::%get-term-host *app* :lisp-shell)))
      (wb::add-terminal-tab host :argv '("/bin/sh" "-c" "echo TAB2_READY; sleep 30") :label "tab2")
      (pump 4)
      (check "Multi-tab Lisp Shell adds second tab"
        (= 2 (length (wb::term-host-tabs host))))
      (wb::close-active-terminal-tab host)
      (pump 4)
      (check "Closing active tab returns cleanly to first tab"
        (= 1 (length (wb::term-host-tabs host))))))
  ;; Verify :lisp-shell is relabeled "glish", :terminal is removed from rail, and :terminal aliases to :lisp-shell
  (check "glish replaces Lisp Shell in the rail and separate :terminal mode is removed"
    (and (find-id :rail-lisp-shell)
         (string= "glish" (ui-label-text (find-id :rail-lisp-shell)))
         (null (find-id :rail-terminal))))
  (wb:select-mode *app* :terminal)
  (pump 3)
  (check "Legacy :terminal mode call aliases cleanly to :lisp-shell (glish)"
    (and (eq :lisp-shell (wb:workbench-mode *app*))
         (typep (wb::active-terminal-view *app* :terminal) 'term:ui-terminal-view))))

;;; ---------------------------------------------------------------------------
;;; 5. lilac-logd Structured Log Viewer Mode Tests
;;; ---------------------------------------------------------------------------

(defun add-reader-fixture (sock)
  (flet ((emit (level subsystem text &optional data)
           (wb::logd-append level subsystem text :socket-path sock :data data)))
    (emit :info :display "Scanning outputs after hotplug")
    (emit :debug :display "Read EDID for DP-1 and HDMI-A-1")
    (emit :info :display "Selected 2560 x 1440 at 60 Hz on DP-1")
    (emit :debug :renderer "Building the output color transform")
    (emit :info :renderer "Loading the cached display profile")
    (emit :warn :renderer
          "The cached color profile for DP-1 was created for a different display. Using the standard sRGB transform for this frame while the renderer rebuilds the profile. The output will stay connected and the new profile will take effect at the next frame boundary."
          '(:output "DP-1" :mode "2560x1440" :fallback :srgb :frame 4231))
    (emit :debug :renderer "Rebuilt color transform in 11 ms")
    (emit :info :display "Applied the new profile to DP-1")))

(defun logs-render-gate (label)
  (let* ((root (ui-app-root *app*))
         (deck (find-id :logs-deck))
         (canvas (make-rgba-canvas 1280 800))
         (theme (generix.theme:active-theme)))
    (unwind-protect
         (progn
           (dotimes (i 8) (ui-render deck canvas theme root))
           (sb-ext:gc :full t)
           (let ((before (sb-ext:get-bytes-consed)))
             (dotimes (i 256) (ui-render deck canvas theme root))
             (let ((bytes (- (sb-ext:get-bytes-consed) before)))
               (check (format nil "~A, 256 steady renders: ~D B" label bytes) (zerop bytes)))))
      (destroy-rgba-canvas canvas))))

(defun logs-large-window-tests (st)
  (let* ((table (find-id :logs-table))
         (context (find-id :logs-context))
         (scroll (find-id :logs-reader-scroll))
         (long (format nil "Trace~%~A~%End of trace" (make-string 5000 :initial-element #\x)))
         (records (loop for seq from 1 to 200 collect
                    (wb::plist->logd-record
                     (list :seq seq :level :info :message (if (= seq 1) long "Ready"))))))
    (wb::%apply-logs-result st (list :ok records nil nil))
    (pump 2)
    (ui-focus (ui-app-root *app*) (find-id :logs-contains))
    (key #xff54)
    (check "Down from Search selects the newest record without opening the reader"
      (and (eq (ui-value table) (car (last records))) (zerop (ui-selected-index (find-id :logs-deck)))))
    (key #xff57)
    (key #xff0d)
    (check "End and Enter open the oldest record in a virtualized table, with bounded context"
      (and (< (length (ui-children table)) 200)
           (plusp (ui-scroll-y (ui-parent table)))
           (eq (ui-value context) (first records))
           (equal (mapcar #'second (ui-rows context)) '("3" "2" "1"))
           (not (ui-enabled-p (find-id :logs-next)))))
    (key #xff56)
    (check "Large messages scroll vertically and retain every character"
      (let ((lines (wb::log-paragraph-lines (find-id :logs-message))))
        (and (plusp (ui-scroll-y scroll)) (zerop (ui-scroll-x scroll))
             (equal long (ui-label-text (find-id :logs-message)))
             (equal "End of trace" (aref lines (1- (length lines))))
             (= 5000 (loop for line across lines sum (count #\x line))))))
    (click (find-id :logs-copy))
    (check "Copy uses the full original message, including hard line breaks"
      (equal long (backend-clipboard-get (session-backend *session*))))
    (key #xff51)
    (check "Stepping resets the reader scroll and selects the adjacent record"
      (and (eq (ui-value context) (second records)) (zerop (ui-scroll-y scroll))))
    (key #xff1b)
    (check "Escape returns to the scrolled viewport with the stepped record selected"
      (and (plusp (ui-scroll-y (ui-parent table))) (eq (ui-value table) (second records))))))

(defun logs-reader-tests (st sock)
  (let* ((table (find-id :logs-table))
         (deck (find-id :logs-deck))
         (context (find-id :logs-context))
         (root (ui-app-root *app*)))
    (when (wb:drawer-open-p *app*) (wb:toggle-drawer *app*))
    (pump 3)
    (let ((ids '(:logs-col-seq :logs-col-time :logs-col-level :logs-col-source :logs-col-subsystem)))
      (dolist (id ids) (click (find-id id)))
      (check "Hiding every optional field leaves Message at full width"
        (and (equal (table-headers table) '("Message"))
             (equal (cdar (ui-rows table)) '("dogfood live tail event"))
             (= 1 (length (table-column-weights table)))))
      (dolist (id ids) (click (find-id id))))
    (click (find-id :logs-col-source))
    (click (find-id :logs-col-data))
    (check "Field toggles project matching headers and cells, including optional Data"
      (and (equal (table-headers table) '("#" "Time" "Level" "Subsystem" "Data" "Message"))
           (search ":OK" (sixth (first (ui-rows table))))
           (equal "dogfood live tail event" (car (last (first (ui-rows table)))))))
    (click (find-id :logs-col-source))
    (check "Source can be restored in its original position"
      (and (equal "Source" (fourth (table-headers table)))
           (equal "app" (fifth (first (ui-rows table))))))
    (click (find-id :logs-col-source))
    (let ((old (table-column-weights table)))
      (click (find-id :logs-width))
      (check "Wide message increases the message share and retains viewport fit"
        (and (> (car (last (table-column-weights table))) (car (last old)))
             (<= (ui-w table) (ui-w (ui-parent table))))))
    (let ((headers (table-headers table)) (weights (table-column-weights table)))
      (add-reader-fixture sock)
      (wb::refresh-logs-sync *app*)
      (pump 3)
      (check "Full refresh retains column choices"
        (and (equal headers (table-headers table)) (equal weights (table-column-weights table))
             (= 13 (length (ui-rows table)))))
      (allocation-gate "Logs table")
      (logs-render-gate "Logs table")
      (let ((rec (first (third (ui-rows table)))))
        (click (third (ui-children table)))
        (pump 3)
        (check "Click opens a full-area reader with the complete wrapped message and structured data"
          (and (eq (find-id :logs-reader) (first (ui-active-children deck)))
               (= (ui-w deck) (ui-w (find-id :logs-reader)))
               (= (ui-h deck) (ui-h (find-id :logs-reader)))
               (equal (wb::logd-record-message rec) (ui-label-text (find-id :logs-message)))
               (> (length (wb::log-paragraph-lines (find-id :logs-message))) 1)
               (search "renderer" (ui-label-text (find-id :logs-meta)))
               (search ":FRAME" (ui-label-text (find-id :logs-data)))
               (search "4231" (ui-label-text (find-id :logs-data)))))
        (check "Context highlights the selected record between its newer and older neighbors"
          (and (eq rec (ui-value context))
               (equal (mapcar #'second (ui-rows context)) '("13" "12" "11" "10" "9"))))
        (allocation-gate "Logs reader")
        (logs-render-gate "Logs reader")
        (click (find-id :logs-prev))
        (check "Prev goes to the row above" (= 12 (wb::logd-record-seq (ui-value context))))
        (click (find-id :logs-next))
        (check "Next returns to the focal row" (eq rec (ui-value context)))
        (click (fourth (ui-children context)))
        (check "Selecting a neighbor moves the highlight and updates the message"
          (and (= 10 (wb::logd-record-seq (ui-value context)))
               (equal "Loading the cached display profile" (ui-label-text (find-id :logs-message)))))
        (wb::logd-append :info :display "Another frame" :socket-path sock)
        (wb::refresh-logs-sync *app* :kind :tail)
        (pump 2)
        (check "Live inserts update the table without shifting the reader snapshot"
          (and (= 14 (length (ui-rows table))) (equal headers (table-headers table))
               (equal weights (table-column-weights table))
               (equal "12" (second (first (ui-rows context))))))
        (key #xff1b)
        (check "Escape returns to the table with focus and selection on the viewed record"
          (and (zerop (ui-selected-index deck)) (eq table (ui-focused-node root))
               (= 10 (wb::logd-record-seq (ui-value table)))))
        (key #xff52)
        (check "Up selects a record without opening it"
          (and (zerop (ui-selected-index deck)) (eq rec (ui-value table))))
        (key #xff0d)
        (check "Enter opens the selected record" (and (= 1 (ui-selected-index deck)) (eq rec (ui-value context))))
        (click (find-id :logs-back))
        (check "Back dismisses the reader" (zerop (ui-selected-index deck)))))
    (logs-large-window-tests st)))

(defun capture-logs (sock)
  (add-reader-fixture sock)
  (wb:select-mode *app* :logs)
  (when (wb:drawer-open-p *app*) (wb:toggle-drawer *app*))
  (check "Loaded the capture fixture"
    (await-pred (lambda () (= 12 (length (ui-rows (find-id :logs-table)))))))
  (dolist (id '(:logs-col-source :logs-width))
    (ui-handle-key (find-id id) 0 #xff0d 0 1))
  (pump 6)
  (capture-session-png *session* "build/workbench-dogfood-logs.png")
  (check "Captured Logs with hidden Source and a wider Message"
    (and (not (ui-value (find-id :logs-col-source)))
         (eq :message (ui-value (find-id :logs-width)))
         (probe-file "build/workbench-dogfood-logs.png")))
  (ui-handle-key (third (ui-children (find-id :logs-table))) 0 #xff0d 0 1)
  (pump 6)
  (capture-session-png *session* "build/workbench-logs-reader.png")
  (check "Captured Logs reader with context"
    (and (= 1 (ui-selected-index (find-id :logs-deck)))
         (= 5 (length (ui-rows (find-id :logs-context))))
         (probe-file "build/workbench-logs-reader.png"))))

(defun logd-viewer-tests ()
  (with-temp-dir (dir "logd-test-" :in "build/")
    (let* ((sock-path (namestring (merge-pathnames "logd.sock" dir)))
           (srv (start-mock-logd sock-path))
           (wb:*logd-socket-path* sock-path))
      (unwind-protect
           (progn
             ;; Switch to Logs via Ctrl+6
             (key #x36 #x04)
             (check "Ctrl+6 opens Logs mode and loads entries from lilac-logd"
               (and (eq :logs (wb:workbench-mode *app*))
                    (await-pred (lambda ()
                                  (let ((st (wb::%get-logs-state *app*)))
                                    (and st (wb::logs-state-connected-p st)
                                         (= 4 (length (wb::logs-state-records st))))))
                                :timeout-sec 3.0)))
             ;; Filter by min-level (:error)
             (let ((st (wb::%get-logs-state *app*)))
               (setf (wb::logs-state-level-filter st) :error)
               (wb::refresh-logs-sync *app*)
               (check "Min-level :error filter narrows lilac-logd query to 1 error record"
                 (and (= 1 (length (wb::logs-state-records st)))
                      (eq :error (wb::logd-record-level (first (wb::logs-state-records st))))))
               (pump 2)
               (click (first (ui-children (find-id :logs-table))))
               (check "Context respects a one-row filter and disables both directions"
                 (and (equal (mapcar #'second (ui-rows (find-id :logs-context))) '("3"))
                      (not (ui-enabled-p (find-id :logs-prev)))
                      (not (ui-enabled-p (find-id :logs-next)))))
               (key #xff1b)
               ;; Clear filters
               (wb::clear-logs-filters *app*)
               (check "Clear filters restores all 4 lilac-logd entries"
                 (await-pred (lambda () (= 4 (length (wb::logs-state-records st))))
                             :timeout-sec 3.0))
               ;; Append a new log entry and test incremental :after-seq tail
               (wb::logd-append :warn :workbench "dogfood live tail event"
                                :socket-path sock-path :data '(:ok t))
               (wb::refresh-logs-sync *app* :kind :tail)
               (check "Incremental :after-seq tail appends newly logged record"
                 (and (= 5 (length (wb::logs-state-records st)))
                      (equal "dogfood live tail event"
                             (wb::logd-record-message (car (last (wb::logs-state-records st)))))))
               (logs-reader-tests st sock-path)
               ;; The structured Inspector remains available alongside the reader.
               (let ((rec (ui-value (find-id :logs-table))))
                 (key #xff0d)
                 (click (find-id :logs-inspect))
                 (pump 3)
                 (check "Inspect opens the selected logd-record in the Inspector drawer"
                   (and (wb:drawer-open-p *app*)
                        (eq rec (generix.workbench-tour:inspector-object (wb::inspector *app*)))))
                 (click (find-id :logs-back))))
             ;; Offline fallback check
             (let ((wb:*logd-socket-path* (namestring (merge-pathnames "missing.sock" dir))))
               (wb::refresh-logs-sync *app*)
               (let ((st (wb::%get-logs-state *app*)))
                 (check "Missing lilac-logd socket degrades gracefully to Offline status"
                   (and (not (wb::logs-state-connected-p st))
                        (search "Offline" (ui-label-text (wb::logs-state-status-badge st))))))))
        (stop-mock-logd srv)))))

;;; ---------------------------------------------------------------------------
;;; Run Suite
;;; ---------------------------------------------------------------------------

(with-checks ("Workbench dogfood suite (zoom, rail toggle, terminal, glish, lilac-logd)")
  (with-temp-dir (home "workbench-dogfood-home-" :in "build/")
    (let* ((capture-p (equal "1" (sb-ext:posix-getenv "GENERIX_DOGFOOD_CAPTURE")))
           (*real-output* capture-p)
           (wb:*notes-dir* (merge-pathnames "notes/" home))
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" home))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" home))
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* nil))
      (ensure-directories-exist wb:*notes-dir*)
      (ensure-directories-exist wb:*notes-outbox-dir*)
      (ensure-fonts-loaded)
      (term:load-terminal-library)
      (let ((*session* (make-workspace-session
                         :library (if capture-p "build/libhal_wlroots.so" "build/libhal_mock.so")
                         :headless-p t :nested-p nil :width 1280 :height 800
                         :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (pump 4)
               (setf *win* (invoke-command 'open-workbench nil)
                     *app* (native-window-app *win*))
               (pump 10)
               (if capture-p
                   (progn
                     ;; Headless wlroots visual proofs: zoomed Editor, live glish Lisp Shell, and lilac-logd Logs!
                     (wb:select-mode *app* :code)
                     (ed:editor-set-font-size (wb:workbench-code *app*) 17)
                     (wb::refresh-zoom-label (wb:workbench-code *app*))
                     (pump 6)
                     (capture-session-png *session* "build/workbench-dogfood-zoom.png")
                     (check "Captured zoomed Editor PNG" (probe-file "build/workbench-dogfood-zoom.png"))
                     (ed:editor-zoom-reset (wb:workbench-code *app*))
                     (wb::refresh-zoom-label (wb:workbench-code *app*))
                     ;; Live glish Lisp Shell capture
                     (wb:select-mode *app* :lisp-shell)
                     (pump 6)
                     (let ((view (wb::active-terminal-view *app* :lisp-shell)))
                       (when (and view (term:find-glish-executable))
                         (await-pred (lambda () (plusp (length (string-trim '(#\Space #\Newline)
                                                                            (term:terminal-screen-text view)))))
                                     :timeout-sec 4.0)
                         (term:terminal-write-string view (format nil ",(+ 20 22)~C" #\Return))
                         (await-pred (lambda () (search "42" (term:terminal-screen-text view)))
                                     :timeout-sec 4.0)))
                     (pump 6)
                     (capture-session-png *session* "build/workbench-dogfood-lisp-shell.png")
                     (check "Captured live glish Lisp Shell PNG" (probe-file "build/workbench-dogfood-lisp-shell.png"))
                     ;; lilac-logd Logs capture against live mock daemon
                     (let* ((sock (namestring (merge-pathnames "cap-logd.sock" home)))
                            (srv (start-mock-logd sock))
                            (wb:*logd-socket-path* sock))
                       (unwind-protect
                            (capture-logs sock)
                         (stop-mock-logd srv))))
                   (progn
                     (font-zoom-tests)
                     (rail-toggle-tests)
                     (terminal-emulator-tests)
                     (workbench-shell-terminal-tests)
                     (logd-viewer-tests)
                     ;; 0 B idle GC allocation gate across modes!
                     (wb:select-mode *app* :code)
                     (allocation-gate "Workbench Code (with zoom + rail + terminal + logs loaded)")
                     (wb:select-mode *app* :lisp-shell)
                     (allocation-gate "Workbench Lisp Shell idle")
                     (wb:select-mode *app* :terminal)
                     (allocation-gate "Workbench Terminal idle")
                     (wb:select-mode *app* :logs)
                     (allocation-gate "Workbench Logs idle"))))
          (ignore-errors (destroy-desktop-session *session*)))))))
