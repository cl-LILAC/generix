(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.editor-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.canvas
        #:generix.windows #:generix.apps #:generix.editor #:generix.session))

(in-package #:generix.editor-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun editor-live-patch-target ()
  :original)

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

(defun wait-sandbox (session app &optional (timeout-sec 10.0))
  (let ((deadline (+ (get-internal-real-time)
                     (truncate (* timeout-sec internal-time-units-per-second)))))
    (loop while (< (get-internal-real-time) deadline) do
      (pump session 1 0.02)
      (when (editor-last-eval-result app)
        (let ((wk (editor-sandbox-worker app)))
          (when (or (null wk) (not (eq (worker-status wk) :busy)))
            (return (editor-last-eval-result app))))))))

(defun run-editor-tests ()
  (format t "~%=== Milestone 2 Slice 3: Evil+Chord Native Lisp Code Editor Suite ===~%")

  (uiop:with-temporary-file (:pathname path :type "lisp")
    (dolist (text (list "" "λ日本語" (format nil "café~%") (format nil "λ~%~%")))
      (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string text out))
      (dotimes (i 2)
        (let ((app (make-instance 'lisp-editor-app)))
          (editor-open-file app path)
          (let ((buffer (editor-current-buffer app)))
            (check "UTF-8 input is exact without NUL padding" (string= text (buffer-text buffer)))
            (buffer-save buffer)
            (check "Repeated save/reload preserves exact final newlines"
                   (string= text (uiop:read-file-string path :external-format :utf-8))))))))

  ;; 1) Protocol compliance & live keymap registration
  (check "lisp-editor-app is 100% APPLICATION-PROTOCOL compliant"
         (protocol-compliance-report 'application-protocol 'lisp-editor-app))
  (check "all 6 Evil+chord editor prefix keymaps are registered & introspectable"
         (every #'find-keymap '(:editor-normal :editor-insert :editor-ctrl-c
                                :editor-ctrl-x :editor-g :editor-d)))
  (check "lisp-editor is registered via DEFINE-APPLICATION"
         (not (null (find-application 'lisp-editor))))

  (let* ((tmp-path "/tmp/generix-editor-slice3-test.lisp")
         (session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (engine (session-engine session))
         (iwin (session-inspector-win session)))
    (ignore-errors (delete-file tmp-path))
    (unwind-protect
         (progn
           ;; 2) Launch native Lisp Editor & promote to Master slot!
           (pump session 3 0.015)
           (invoke-command 'open-editor nil)
           (pump session 3 0.015)
           (let* ((ewin (session-editor-win session))
                  (eapp (and ewin (native-window-app ewin))))
             (check "open-editor launched and focused native Lisp Editor window"
                    (and ewin
                         (typep eapp 'lisp-editor-app)
                         (= (engine-focused-surface-id engine)
                            (surface-entry-id (window-entry ewin)))))
             (invoke-command 'promote-master (window-entry ewin))
             (pump session 4 0.01)

             ;; 3) Evil Normal/Insert editing, Lisp auto-indent, dd/u undo, and :w save
             (editor-open-file eapp tmp-path)
             (pump session 2 0.01)
             (check "editor starts in Evil :NORMAL mode" (eq (editor-mode eapp) :normal))
             (send-key session (char-code #\i) 0) ;; i -> Insert
             (check "pressing 'i' enters Evil :INSERT mode" (eq (editor-mode eapp) :insert))
             (send-string session "(defun test-add (a b)")
             (send-key session #xFF0D 0) ;; Return -> Lisp auto-indent!
             (let ((indented-col (buffer-cursor-col (editor-current-buffer eapp))))
               (check "Return in Insert mode applied Lisp auto-indent (col == 2)"
                      (= indented-col 2)))
             (send-string session "(+ a b))")
             (send-key session #xFF1B 0) ;; Esc -> Normal
             (check "pressing Esc returns to Evil :NORMAL mode" (eq (editor-mode eapp) :normal))

             ;; Test dd (delete line) + u (undo restores line!)
             (let ((before-dd (buffer-text (editor-current-buffer eapp))))
               (send-key session (char-code #\d) 0)
               (send-key session (char-code #\d) 0)
               (check "Evil 'dd' deleted current line"
                      (< (length (buffer-lines (editor-current-buffer eapp))) 2))
               (send-key session (char-code #\u) 0)
               (check "Evil 'u' undid line deletion cleanly"
                      (string= (buffer-text (editor-current-buffer eapp)) before-dd)))

             ;; Save via ex-minibuffer :w
             (send-key session (char-code #\:) #x01)
             (send-string session "w")
             (send-key session #xFF0D 0)
             (check "ex command ':w' saved file to disk and cleared modified flag"
                    (and (probe-file tmp-path)
                         (not (buffer-modified-p (editor-current-buffer eapp)))))

             ;; 4) Layer 2 Sandbox-First Eval (:bare mode on *scratch*) + Promote
             (send-key session #x78 #x04) ;; C-x
             (send-key session #x62 0)    ;; b -> switch to *scratch*
             (check "C-x b switched buffer to *scratch* (:bare sandbox mode)"
                    (and (string= (buffer-name (editor-current-buffer eapp)) "*scratch*")
                         (eq (buffer-sandbox-mode (editor-current-buffer eapp)) :bare)))
             (editor-jump-to-line eapp 4) ;; (+ 20 22)
             (setf (editor-last-eval-result eapp) nil)
             (send-key session #x63 #x04) ;; C-c
             (send-key session #x63 #x04) ;; C-c -> sandbox eval in :bare Layer 2 worker!
             (let ((res (wait-sandbox session eapp 8.0)))
               (check "C-c C-c evaluated (+ 20 22) in :BARE Layer 2 worker => 42"
                      (and res (worker-eval-result-ok-p res)
                           (string= (worker-eval-result-value-str res) "42"))))
             ;; Promote to live desktop image via C-c C-p!
             (send-key session #x63 #x04) ;; C-c
             (send-key session #x70 #x04) ;; C-p -> promote live!
             (check "C-c C-p promoted validated form to live desktop image (val == 42)"
                    (eql (editor-last-promoted-object eapp) 42))

             ;; 5) Layer 2 :GENERIX Preloaded Sandbox Eval — Error Rejection + Live Hot-Patch!
             (let ((live-buf (make-editor-buffer
                              :name "hotpatch.lisp"
                              :sandbox-mode :generix
                              :text (format nil "(in-package #:generix.session)~%~%(progn (/ 1 0))~%~%(define-command editor-hotpatch-demo ((x presentation-object))~%    (:keybinding nil)~%  \"Hot-patched live from the Evil+chord Lisp Editor!\"~%  (declare (ignore x))~%  :patched-from-editor)~%"))))
               (push live-buf (editor-buffers eapp))
               (setf (editor-current-buffer eapp) live-buf))

             ;; First: deliberate runtime error in Layer 2 :generix worker -> blocked from promoting!
             (editor-jump-to-line eapp 3)
             (setf (editor-last-eval-result eapp) nil)
             (editor-sandbox-eval-form eapp)
             (let ((err-res (wait-sandbox session eapp 15.0)))
               (check "Layer 2 :GENERIX worker caught (/ 1 0) error without harming core desktop"
                      (and err-res (not (worker-eval-result-ok-p err-res))))
               (check "promote refuses failed sandbox form"
                      (null (editor-promote-pending eapp))))

             ;; Second: valid live hot-patch form -> verify core untouched BEFORE promote, patched AFTER!
             (editor-jump-to-line eapp 5)
             (setf (editor-last-eval-result eapp) nil)
             (editor-sandbox-eval-form eapp)
             (let* ((id (generix.editor::%editor-pending-job-id eapp))
                    (source (editor-pending-form eapp))
                    (stale (make-worker-eval-result :job-id (1- id) :expr source :ok-p t)))
               (check "A running job cannot be promoted"
                      (null (editor-promote-pending eapp)))
               (check "Busy submission preserves the original ticket and source"
                      (and (null (editor-sandbox-eval-buffer eapp))
                           (eql id (generix.editor::%editor-pending-job-id eapp))
                           (equal source (editor-pending-form eapp))))
               (check "A stale success for identical source cannot authorize promotion"
                      (and (null (generix.editor::%apply-sandbox-result eapp stale))
                           (null (editor-promote-pending eapp)))))
             (let ((ok-res (wait-sandbox session eapp 10.0))
                   (cmd-sym (intern "EDITOR-HOTPATCH-DEMO" :generix.session)))
               (check "Layer 2 :GENERIX worker validated hot-patch DEFINE-COMMAND cleanly"
                      (and ok-res (worker-eval-result-ok-p ok-res)))
               (check "live desktop does NOT have hot-patched command BEFORE explicit promote"
                      (null (find-command cmd-sym)))
               (editor-promote-pending eapp)
               (check "explicit C-c C-p promote registered & hot-patched command live -> :PATCHED-FROM-EDITOR"
                      (and (find-command cmd-sym)
                           (eq (invoke-command cmd-sym nil) :patched-from-editor))))
             (check "captured Frame 1 (Editor + Sandbox OK / Live Promoted workspace) PNG"
                    (capture-png session "build/editor-1-sandbox-promote.png"))

             ;; 6) Document Examiner / Inspector -> [EDIT SOURCE] jump-to-source
             (invoke-command 'edit-source (find-protocol 'display-backend))
             (pump session 4 0.01)
             (let ((cb (editor-current-buffer eapp)))
               (check "edit-source on DISPLAY-BACKEND opened hal-abi.lisp at definition with :GENERIX sandbox"
                      (and (string= (buffer-name cb) "hal-abi.lisp")
                           (eq (buffer-sandbox-mode cb) :generix)
                           (search "display-backend"
                                   (aref (buffer-lines cb) (buffer-cursor-line cb))))))
             (check "captured Frame 2 (Jump-to-Source from Document Examiner -> hal-abi.lisp) PNG"
                    (capture-png session "build/editor-2-jump-source.png"))

             ;; 7) In-editor gd (jump-to-definition via sb-introspect)
             (editor-jump-to-symbol eapp 'default-tiled-layout)
             (pump session 3 0.01)
             (let ((cb (editor-current-buffer eapp)))
               (check "sb-introspect jump-to-definition landed on default-tiled-layout in tier1.lisp"
                      (and (string= (buffer-name cb) "tier1.lisp")
                           (search "default-tiled-layout"
                                   (aref (buffer-lines cb) (buffer-cursor-line cb))))))

             ;; 8) Fault Recovery Inspector -> [EDIT SOURCE] jump-to-source
             (update-guarded-hook (engine-layout-hook engine)
                                  (lambda (eng fbuf)
                                    (declare (ignore eng fbuf))
                                    (error "Simulated layout bug for Fault->Editor jump")))
             (pump session 4 0.01)
             (native-window-sync iwin engine :force t)
             (let ((edit-box (find "[EDIT SOURCE]" (native-window-hit-boxes iwin)
                                   :key #'presentation-box-label :test #'string=)))
               (check "Fault Recovery Inspector exposed clickable [EDIT SOURCE] pill"
                      (not (null edit-box)))
               (when edit-box
                 (funcall (presentation-box-action-fn edit-box) nil engine)
                 (pump session 4 0.01)
                 (check "clicking [EDIT SOURCE] on Fault Recovery jumped straight to layout source"
                        (string= (buffer-name (editor-current-buffer eapp)) "tier1.lisp")))
               (check "captured Frame 3 (Fault Recovery Inspector + Editor jumped to layout source) PNG"
                      (capture-png session "build/editor-3-fault-jump.png"))
               (invoke-command 'reset-layout-hook (engine-layout-hook engine)))

             ;; 8b) Wheel scrolling past cursor does NOT snap back on render!
             (let ((cb (editor-current-buffer eapp)))
               (setf (buffer-cursor-line cb) 0
                     (buffer-cursor-col cb) 0
                     (buffer-scroll-line cb) 0)
               (setf (native-window-dirty-p ewin) t)
               (pump session 3 0.01)
               ;; Simulate 5 consecutive mouse-wheel ticks down without clicking in
               (dotimes (i 5)
                 (window-handle-scroll ewin engine 0.0f0 15.0f0 1)
                 (pump session 2 0.01))
               (check "Standalone Lisp Editor wheel scroll advances smoothly past cursor without snapping back on render"
                      (>= (buffer-scroll-line cb) 12))
               ;; Typing/key press re-enables cursor reveal cleanly
               (window-handle-key ewin engine 0 #x6a 0 +hal-key-pressed+)
               (pump session 2 0.01)
               (check "Key press after wheel scroll brings cursor back into viewport"
                      (<= (buffer-scroll-line cb) (buffer-cursor-line cb))))

             ;; 9) 0-GC steady-state frames with native Editor open!
             (engine-tick engine)
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick engine)))
               (format t "  [INFO] 60 frames with Lisp Editor open: total GC bytes=~D~%" gc-total)
               (check "ZERO GC-heap bytes across 60 steady-state frames with Lisp Editor open"
                      (= gc-total 0)))))
      (ignore-errors (delete-file tmp-path))
      (destroy-desktop-session session)))

  (format t "~%=== Slice 3 Editor Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-editor-tests)
