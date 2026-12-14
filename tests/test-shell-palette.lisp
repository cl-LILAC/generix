(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.shell-palette-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.overlay #:generix.windows
        #:generix.ui #:generix.apps #:generix.editor #:generix.shell
        #:generix.palette #:generix.session))

(in-package #:generix.shell-palette-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defmacro check (label form)
  `(handler-case
       (if ,form
           (progn
             (incf *passed*)
             (format t "  [PASS] ~A~%" ,label))
           (progn
             (incf *failed*)
             (format t "  [FAIL] ~A (returned NIL)~%" ,label)))
     (error (c)
       (incf *failed*)
       (format t "  [FAIL] ~A (error: ~A)~%" ,label c))))

(defun save-rgba-as-png (rgba width height png-path)
  (let ((raw-path (concatenate 'string png-path ".rgba")))
    (with-open-file (out raw-path :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
      (write-sequence rgba out))
    (let ((proc (sb-ext:run-program
                 "/usr/bin/python3"
                 (list "-c"
                       (format nil
                               "import struct, zlib, sys
w, h = ~D, ~D
raw = open(sys.argv[1], 'rb').read()
def chunk(tag, data):
    return struct.pack('>I', len(data)) + tag + data + struct.pack('>I', zlib.crc32(tag + data) & 0xffffffff)
rows = b''.join(b'\\x00' + raw[y*w*4:(y+1)*w*4] for y in range(h))
png = b'\\x89PNG\\r\\n\\x1a\\n' + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 6, 0, 0, 0)) + chunk(b'IDAT', zlib.compress(rows, 6)) + chunk(b'IEND', b'')
open(sys.argv[2], 'wb').write(png)"
                               width height)
                       raw-path png-path)
                 :wait t)))
      (ignore-errors (delete-file raw-path))
      (zerop (sb-ext:process-exit-code proc)))))

(defun pump (session n &optional (dt 0.015))
  (dotimes (i n)
    (engine-tick (session-engine session))
    (session-sync-workspace session)
    (sleep dt)))

(defun capture-png (session path)
  (session-sync-workspace session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defun send-key (session keysym &optional (mods 0))
  (let ((b (session-backend session)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 3 0.01)))

(defun send-string (session str)
  (loop for ch across str do
    (send-key session (char-code ch) 0)))

(defun wait-shell-idle (session sapp &optional (timeout-sec 4.0))
  (let ((deadline (+ (get-internal-real-time)
                     (truncate (* timeout-sec internal-time-units-per-second)))))
    (loop while (< (get-internal-real-time) deadline) do
      (pump session 1 0.015)
      (unless (shell-app-active-job sapp)
        (return t)))))

(defun find-widget (root predicate)
  (or (when (funcall predicate root) root)
      (loop for child in (ui-active-children root) thereis (find-widget child predicate))))

(defun widget-of-type (app type)
  (find-widget (ui-app-root app) (lambda (widget) (typep widget type))))

(defun retained-tree-p (app)
  (and (typep app 'ui-window-app)
       (every (lambda (type) (widget-of-type app type))
              '(ui-vstack ui-hstack ui-scroll-view ui-text-input ui-button ui-label))))

(defun point-at-widget (session win node)
  (let* ((entry (window-entry win)) (root (ui-app-root (native-window-app win)))
         (x (+ (surface-entry-x entry) (ui-draw-x node root) 5))
         (y (+ (surface-entry-y entry) (ui-draw-y node root) 7)))
    (hal-inject-pointer-motion (session-backend session) (float x 1f0) (float y 1f0))
    (pump session 2 .01)
    (assert (eq node (generix.ui::window-node-at win x y)))))

(defun click-widget (session win node &optional (button 272) (mods 0))
  (point-at-widget session win node)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend session) button state mods)
    (pump session 2 .01)))

(defun wheel (session steps)
  (generix.session::%handle-workspace-input session :pointer-axis 0f0 (float steps 1f0) steps 0)
  (pump session 2 .01))

(defun test-idle (session apps)
  (generix.notifications:dismiss-notification :all)
  (dotimes (i 64) (session-step session :timeout-ms 0))
  (let* ((roots (mapcar #'ui-app-root apps))
         (uploads (mapcar #'ui-upload-count roots)))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096) (session-step session :timeout-ms 0))
      (let ((bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "4096 idle session steps with ~{~A~^ + ~}: ~D B"
                       (mapcar #'type-of apps) bytes)
               (and (zerop bytes) (equal uploads (mapcar #'ui-upload-count roots))))))))

(defun test-shell-widgets (session win app)
  (let ((model (make-instance 'lisp-shell-app)))
    (unwind-protect
         (let ((sap (sb-alien:alien-sap (generix.shell::%shell-read-buf model))))
           (dolist (byte '(#xce #xbb 13 10))
             (setf (sb-sys:sap-ref-8 sap 0) byte)
             (generix.shell::ingest-pty-octets model sap 1))
           (let ((line (elt (shell-app-lines model) (1- (length (shell-app-lines model))))))
             (check "Split UTF-8 character survives decoding and SGR parsing"
                    (equal "λ" (generix.shell::shell-line-raw line))))
           (shell-run-command model "sleep 10"))
      (shell-dispose model)
      (shell-dispose model)
      (check "Repeated Shell disposal releases PTY ownership and alien storage"
             (and (null (shell-app-active-job model)) (null (generix.shell::%shell-read-buf model))))))
  (check "Shell transcript, prompt and actions are retained widgets" (retained-tree-p app))
  (let ((view (widget-of-type app 'ui-scroll-view)))
    (let ((bottom (ui-scroll-y view)))
      ;; Move onto a visible output chip before delivering a wheel event.
      (let ((job (first (shell-app-jobs app))))
        (point-at-widget session win
          (find-widget view (lambda (w) (and (typep w 'ui-presentation-chip) (eq (ui-object w) job))))))
      (wheel session -1)
      (check "Shell wheel moves the visible transcript" (< (ui-scroll-y view) bottom))
      (wheel session 1)
      (check "Shell wheel returns to the live bottom" (= bottom (ui-scroll-y view)))
      (send-key session #xff55)
      (check "Page Up reaches older shell entries" (< (ui-scroll-y view) bottom))
      (send-key session #xff56)
      (check "Page Down returns to the live bottom" (= (ui-scroll-y view) bottom))))
  (shell-run-command app "(identity nil)")
  (pump session 2 .01)
  (let* ((root (ui-app-root app))
         (chip (find-widget root (lambda (w) (and (typep w 'ui-presentation-chip)
                                                  (ui-object-bound-p w) (null (ui-object w))))))
         (inspector (native-window-app (session-inspector-win session)))
         (listener (native-window-app (session-listener-win session)))
         (table (listener-app-splice-table listener)))
    (check "NIL result has an object-bound presentation chip" chip)
    (setf (inspector-app-target inspector) :before-click)
    (click-widget session win chip 273 #x40)
    (check "Super+right click inspects the actual NIL" (null (inspector-app-target inspector)))
    (click-widget session win chip 274)
    (check "Middle click splices the actual NIL into the Listener"
           (and (equal '(nil t) (multiple-value-list (gethash 1 table)))
                (search "(%obj 1)" (listener-app-input-buffer listener))))
    (invoke-command 'open-shell nil)
    (let ((field (widget-of-type app 'ui-text-input)))
      (setf (shell-app-input-buffer app) "(+ 4 5)")
      (pump session 2 .01)
      (click-widget session win (generix.shell::shell-submit app))
      (check "Retained Run button submits the prompt and restores keyboard focus"
        (and (eq field (ui-focused-node root)) (string= "" (ui-value field))
             (string= "=> 9" (generix.shell::shell-line-raw (elt (shell-app-lines app)
                                                                  (1- (length (shell-app-lines app)))))))))))

(defun test-launcher-widgets (session shell)
  (invoke-command 'open-launcher nil)
  (pump session 2 .01)
  (let* ((win (session-launcher-win session)) (app (native-window-app win))
         (field (widget-of-type app 'ui-text-input)))
    (check "Launcher has a retained result list and focused query"
           (and (retained-tree-p app) (eq field (ui-focused-node (ui-app-root app)))))
    (send-key session #xff09)
    (check "Launcher Tab selects the next candidate" (= 1 (launcher-selected-index app)))
    ;; OPEN-PALETTE normally dismisses OPEN-LAUNCHER. Applications can also be
    ;; launched independently through the public application registry.
    (let* ((eng (session-engine session)) (other (launch-application 'command-palette eng))
           (palette (native-window-app other)))
      (push other (session-native-windows session))
      (unwind-protect
           (progn (palette-refresh-candidates palette eng)
                  (test-idle session (list shell app palette)))
        (invoke-command 'close-window (window-entry other)))
      (invoke-command 'focus-window (window-entry win))
      (pump session 2 .01))
    (send-string session "sbcl")
    (let* ((item (first (launcher-results app)))
           (row (find-widget (ui-app-root app) (lambda (node) (eq item (ui-object node)))))
           (ran 0))
      (check "Launcher keeps the public query and visible field in sync"
             (and (string= (launcher-query app) "sbcl") (string= (launcher-query app) (ui-value field))))
      (test-idle session (list shell app))
      (setf (palette-item-action-fn item) (lambda () (incf ran)))
      (click-widget session win row)
      (check "Click launches the pointed candidate exactly once and closes the launcher"
             (and (= ran 1) (null (session-launcher-win session)))))))

(defun run-shell-palette-tests ()
  (format t "~%=== Genera Presentation Shell & Floating Command Palette Suite ===~%")

  ;; 1) Protocol compliance & registration
  (check "C11 PTY helper library loaded cleanly" (load-pty-library))
  (check "lisp-shell-app is 100% APPLICATION-PROTOCOL compliant"
         (protocol-compliance-report 'application-protocol 'lisp-shell-app))
  (check "command-palette-app is 100% APPLICATION-PROTOCOL compliant"
         (protocol-compliance-report 'application-protocol 'command-palette-app))
  (check "lisp-shell & command-palette registered via DEFINE-APPLICATION"
         (and (find-application 'lisp-shell) (find-application 'command-palette)))

  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (engine (session-engine session)))
    (unwind-protect
         (progn
           ;; 2) Open Genera Presentation Shell via Super+t and promote to Master slot
           (send-key session #x74 #x40) ;; Super+t
           (let* ((swin (session-shell-win session))
                  (sapp (and swin (native-window-app swin))))
             (check "Super+t launched and focused Genera Presentation Shell"
                    (and swin (typep sapp 'lisp-shell-app)
                         (= (engine-focused-surface-id engine)
                            (surface-entry-id (window-entry swin)))))
             (invoke-command 'promote-master (window-entry swin))
             (pump session 4 0.01)

             ;; 3) Run real POSIX PTY command emitting ANSI SGR colors + real file:line hits!
             (shell-run-command
              sapp
              "printf '\\033[1;32m[OK]\\033[0m \\033[36mgenerix PTY\\033[0m: check c/hal_wlroots.c:455\\n'; grep -Hn 'defun master-stack-layout' lisp/tier1.lisp")
             (check "PTY command completed non-blockingly with exit code 0"
                    (and (wait-shell-idle session sapp 4.0)
                         (shell-app-jobs sapp)
                         (eql (shell-job-exit-code (first (shell-app-jobs sapp))) 0)))

             ;; 3b) glish default shell resolution + quasiquote λ( / ,( execution + Alt+L shortcut
             (let ((resolved (resolve-shell-program)))
               (check "resolve-shell-program returns an executable shell"
                      (and (stringp resolved) (> (length resolved) 0)))
               (let ((*shell-program* "/bin/sh"))
                 (check "*shell-program* override is respected"
                        (string= (resolve-shell-program) "/bin/sh")))
               (when (search "glish" resolved)
                 (shell-run-command sapp "echo glish=,(lisp-implementation-type); λ(+ 20 22)")
                 (check "glish PTY ran ,(lisp-implementation-type) and λ(+ 20 22) cleanly"
                        (and (wait-shell-idle session sapp 4.0)
                             (eql (shell-job-exit-code (first (shell-app-jobs sapp))) 0)
                             (some (lambda (l) (search "glish=SBCL" (generix.shell::shell-line-raw l)))
                                   (coerce (shell-app-lines sapp) 'list))
                             (some (lambda (l) (string= "42" (string-trim '(#\Space #\Return)
                                                                          (generix.shell::shell-line-raw l))))
                                   (coerce (shell-app-lines sapp) 'list)))))
               ;; Alt+L inserts λ( into the Lisp Shell prompt
               (setf (shell-app-input-buffer sapp) "")
               (send-key session #x6C #x08) ;; Alt+L
               (check "Alt+L inserts λ( into Lisp Shell input field"
                      (string= (shell-app-input-buffer sapp) (format nil "~C(" (code-char #x03BB))))
               (setf (shell-app-input-buffer sapp) ""))

             ;; 4) Inline Common Lisp S-expression evaluation inside the shell!
             (shell-run-command sapp "(+ 100 23)")
             (pump session 3 0.01)
             (check "inline Lisp S-expr (+ 100 23) evaluated inside Presentation Shell"
                    (some (lambda (l) (search "=> 123" (generix.shell::shell-line-raw l)))
                          (coerce (shell-app-lines sapp) 'list)))

             ;; 5) Built-in cd + return to repo root
             (let ((orig-cwd (shell-app-cwd sapp)))
               (shell-run-command sapp "cd lisp")
               (check "built-in 'cd lisp' updated shell CWD"
                      (search "/lisp/" (shell-app-cwd sapp)))
               (shell-run-command sapp "cd ..")
               (check "built-in 'cd ..' returned to repo root"
                      (string= (shell-app-cwd sapp) orig-cwd)))

             ;; 6) Ctrl+C interrupts a running PTY job cleanly without blocking
             (shell-run-command sapp "sleep 20")
             (pump session 4 0.02)
             (check "long-running PTY job active without blocking compositor"
                    (not (null (shell-app-active-job sapp))))
             (send-key session #x63 #x04) ;; Ctrl+C
             (check "Ctrl+C interrupted PTY job cleanly"
                    (wait-shell-idle session sapp 3.0))

             ;; Re-run grep so clickable file:line pill is right in view for screenshot + click!
             (shell-run-command
              sapp
              "printf '\\033[1;32mBUILD PASS\\033[0m -> \\033[33mc/hal_wlroots.c:455\\033[0m\\n'; grep -Hn 'defun master-stack-layout' lisp/tier1.lisp")
             (wait-shell-idle session sapp 4.0)
             (session-sync-workspace session :force t)

             (check "captured Frame 1 (Genera Presentation Shell with SGR colors & clickable pills)"
                    (capture-png session "build/shell-1-ansi-presentations.png"))

             (check "Captured headless wlroots Shell" (capture-png session "build/shell-ui-demo.png"))
             (test-shell-widgets session swin sapp)

             ;; 7) Click the extracted lisp/tier1.lisp:<line> presentation pill -> jumps into Editor!
             (let* ((ref (loop for i downfrom (1- (length (shell-app-lines sapp))) to 0
                               thereis (loop for (obj) in (generix.shell::shell-line-presentations
                                                            (aref (shell-app-lines sapp) i))
                                             when (and (typep obj 'source-reference)
                                                       (search "tier1.lisp:" (source-reference-label obj)))
                                               return obj)))
                    (chip (and ref (find-widget (ui-app-root sapp) (lambda (w) (eq (ui-object w) ref))))))
               (check "Shell extracted a retained chip for lisp/tier1.lisp:<line>"
                      (typep chip 'ui-presentation-chip))
               (when chip
                 (click-widget session swin chip 273 #x40)
                 (let* ((win (session-inspector-win session)) (inspector (native-window-app win)))
                   (check "Source inspection retains its Open in editor action"
                          (and (eq ref (inspector-app-target inspector))
                               (find-if (lambda (box) (and (eq ref (presentation-box-object box))
                                                          (presentation-box-action-fn box)))
                                        (native-window-hit-boxes win)))))
                 (click-widget session swin chip)
                 (let* ((ewin (session-editor-win session))
                        (eapp (and ewin (native-window-app ewin)))
                        (cb (and eapp (editor-current-buffer eapp))))
                   (check "clicking shell file:line pill opened Lisp Editor right at master-stack-layout"
                          (and cb
                               (string= (buffer-name cb) "tier1.lisp")
                               (search "master-stack-layout"
                                       (aref (buffer-lines cb) (buffer-cursor-line cb))))))))
             (check "captured Frame 2 (Shell -> click file:line -> Lisp Editor side-by-side)"
                    (capture-png session "build/shell-2-click-to-editor.png"))

             ;; 8) The legacy palette command still opens the standalone chooser.
             (invoke-command 'open-palette nil) (pump session 4 0.01)
             (let* ((pwin (session-palette-win session))
                    (papp (and pwin (native-window-app pwin))))
               (check "Open-palette launched centered FLOATING Command & File Palette above tiled windows"
                      (and pwin (typep papp 'command-palette-app)
                           (surface-entry-floating-p (window-entry pwin))
                           (> (length (palette-results papp)) 15)))
               (check "Palette has a retained result list and focused query"
                      (and (retained-tree-p papp)
                           (eq (widget-of-type papp 'ui-text-input) (ui-focused-node (ui-app-root papp)))))
               (point-at-widget session pwin (widget-of-type papp 'ui-presentation-chip))
               (wheel session 2)
               (check "Wheel advances the palette selection" (= 2 (palette-selected-index papp)))
               (send-key session #xff52)
               (check "Up arrow moves the highlight back" (= 1 (palette-selected-index papp)))
               (send-string session "@ui")
               (let ((root (ui-app-root papp)) (history (shell-app-history sapp)))
                 (check "Reload keeps the open Shell and Palette, their history and query"
                        (and (invoke-command 'reload-generix nil)
                             (eq root (ui-app-root papp)) (eq history (shell-app-history sapp))
                             (string= (palette-query papp) "@ui"))))
               (test-idle session (list sapp papp))
               (check "Captured headless wlroots Palette" (capture-png session "build/palette-ui-demo.png"))
               (send-key session #x61 #x04)
               ;; Type "@hal-abi" to fuzzy-filter project files
               (send-string session "@hal-abi")
               (check "typing '@hal-abi' fuzzy-filtered to lisp/hal-abi.lisp"
                      (and (palette-results papp)
                           (search "hal-abi.lisp"
                                   (palette-item-label (first (palette-results papp))))))
               (check "captured Frame 3 (Floating Command & File Palette over Editor & Shell)"
                      (capture-png session "build/palette-1-floating-fuzzy.png"))
               ;; Press Return -> closes floating palette and opens hal-abi.lisp in Editor!
               (send-key session #xFF0D 0)
               (pump session 4 0.01)
               (check "pressing Return closed floating palette and opened lisp/hal-abi.lisp in Editor"
                      (and (not (surface-entry-active-p (window-entry pwin)))
                           (string= (buffer-name (editor-current-buffer (native-window-app (session-editor-win session))))
                                    "hal-abi.lisp"))))

             ;; 9) Reopen the legacy palette and invoke a live command.
             (invoke-command 'open-palette nil) (pump session 4 0.01)
             (let ((pwin2 (session-palette-win session)))
               (check "Reopened floating Command Palette"
                      (and pwin2 (surface-entry-active-p (window-entry pwin2))))
               (send-string session ">toggle-probe")
               (send-key session #xFF0D 0)
               (pump session 3 0.01)
               (check "M-x '>toggle-probe' executed live TOGGLE-PROBE-MODE command"
                      (hud-probe-mode-p (session-hud session)))
               ;; Turn probe back off cleanly
               (invoke-command 'toggle-probe-mode nil))

             (let* ((win (invoke-command 'open-palette nil)) (app (native-window-app win))
                    (ran 0))
               (pump session 2 .01)
               (let* ((item (second (palette-results app)))
                      (row (find-widget (ui-app-root app) (lambda (w) (eq item (ui-object w))))))
                 (setf (palette-item-action-fn item) (lambda () (incf ran)))
                 (click-widget session win row)
                 (check "Palette pointer activates a candidate other than the keyboard selection"
                        (and (= ran 1) (null (session-palette-win session))))))
             (test-launcher-widgets session sapp)

             ;; 10) Zero-GC steady-state proof with Shell + Editor + Listener + Inspector open!
             (engine-tick engine)
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick engine)))
               (format t "  [INFO] 60 frames with Shell+Editor+Listener+Inspector: total GC bytes=~D~%" gc-total)
               (check "ZERO GC-heap bytes across 60 steady-state frames"
                      (= gc-total 0)))))
      (destroy-desktop-session session)))

  (format t "~%=== Shell & Palette Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-shell-palette-tests)
