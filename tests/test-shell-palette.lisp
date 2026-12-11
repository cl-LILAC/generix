(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.shell-palette-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.overlay #:generix.windows
        #:generix.apps #:generix.editor #:generix.shell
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
         (backend (session-backend session))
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

             ;; 7) Click the extracted lisp/tier1.lisp:<line> presentation pill -> jumps into Editor!
             (let ((src-box (find-if (lambda (b)
                                       (and (typep (presentation-box-object b) 'source-reference)
                                            (search "tier1.lisp:" (presentation-box-label b))))
                                     (native-window-hit-boxes swin))))
               (check "shell extracted clickable source-reference pill for lisp/tier1.lisp:<line>"
                      (not (null src-box)))
               (when src-box
                 (let ((cx (+ (presentation-box-x src-box) (truncate (presentation-box-w src-box) 2)))
                       (cy (+ (presentation-box-y src-box) (truncate (presentation-box-h src-box) 2))))
                   (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
                   (pump session 2 0.01)
                   (hal-inject-pointer-button backend 272 1 0)
                   (pump session 2 0.01)
                   (hal-inject-pointer-button backend 272 0 0)
                   (pump session 6 0.02))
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

             ;; 8) Floating Command & File Palette via Super+p!
             (send-key session #x70 #x40) ;; Super+p
             (let* ((pwin (session-palette-win session))
                    (papp (and pwin (native-window-app pwin))))
               (check "Super+p launched centered FLOATING Command & File Palette above tiled windows"
                      (and pwin (typep papp 'command-palette-app)
                           (surface-entry-floating-p (window-entry pwin))
                           (> (length (palette-results papp)) 15)))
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

             ;; 9) Alt+x (M-x) also opens floating palette & invokes live desktop command!
             (send-key session #x78 #x08) ;; Alt+x
             (let ((pwin2 (session-palette-win session)))
               (check "Alt+x (M-x) opened floating Command Palette"
                      (and pwin2 (surface-entry-active-p (window-entry pwin2))))
               (send-string session ">toggle-probe")
               (send-key session #xFF0D 0)
               (pump session 3 0.01)
               (check "M-x '>toggle-probe' executed live TOGGLE-PROBE-MODE command"
                      (hud-probe-mode-p (session-hud session)))
               ;; Turn probe back off cleanly
               (invoke-command 'toggle-probe-mode nil))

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
