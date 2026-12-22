(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.clipboard-editor-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.windows
        #:generix.apps #:generix.editor #:generix.shell #:generix.session)
  (:local-nicknames (#:notes #:generix.notifications) (#:term #:generix.terminal)))

(in-package #:generix.clipboard-editor-test)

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

(defun click-point (session x y)
  (let ((b (session-backend session)))
    (hal-inject-pointer-motion b (float x 1.0f0) (float y 1.0f0))
    (pump session 2 0.01)
    (hal-inject-pointer-button b 272 1 0)
    (pump session 2 0.01)
    (hal-inject-pointer-button b 272 0 0)
    (pump session 4 0.01)))

(defun check-external-text (session)
  ;; Use only the display that this test created. Both utilities map a
  ;; temporary surface to acquire keyboard focus without data-control.
  (let* ((backend (session-backend session))
         (display (backend-display-name backend))
         (engine (session-engine session))
         (runtime (uiop:getenvp "XDG_RUNTIME_DIR")))
    (unless (and display runtime (probe-file "/usr/bin/wl-paste") (probe-file "/usr/bin/wl-copy"))
      (format t "  [SKIP] External clipboard test needs wl-clipboard and an XDG runtime.~%")
      (return-from check-external-text))
    (labels ((start (program args)
               (sb-ext:run-program
                program args :wait nil :error *error-output* :output :stream
                :environment (list (format nil "WAYLAND_DISPLAY=~A" display)
                                   (format nil "XDG_RUNTIME_DIR=~A" runtime)
                                   "LANG=C.UTF-8")))
             (give-focus (child &optional wait-for)
               (loop with focused = nil
                     repeat 320 while (sb-ext:process-alive-p child)
                     do (session-step session :timeout-ms 10)
                        (let ((entry (find :foreign (engine-list-active-surfaces engine)
                                           :key #'surface-entry-kind)))
                          (when (and entry (not focused))
                            (setf focused (invoke-command 'focus-window entry))))
                     when (and wait-for (equal wait-for (backend-clipboard-get backend))) return t))
             (stop (child)
               (when (sb-ext:process-alive-p child)
                 (ignore-errors (sb-ext:process-kill child 9)))
               (sb-ext:process-wait child)
               (sb-ext:process-close child)
               (pump session 3)))
      (let* ((text (format nil "Line 1: café~%Line 2: λ"))
             (before (backend-clipboard-get backend)))
        (unwind-protect
             (progn
               (check "Publish two UTF-8 lines" (copy-clipboard-text backend text))
               (pump session 2)
               (let ((child (start "/usr/bin/wl-paste" '("-n"))))
                 (unwind-protect
                      (progn
                        (give-focus child)
                        (check "A foreign client pastes both exact UTF-8 lines"
                          (and (not (sb-ext:process-alive-p child))
                               (zerop (sb-ext:process-exit-code child))
                               (equal text (uiop:slurp-stream-string (sb-ext:process-output child))))))
                   (stop child)))
               (let* ((answer (format nil "From Wayland~%λ"))
                      (child (start "/usr/bin/wl-copy"
                                    (list "--foreground" "--type" "text/plain;charset=utf-8" answer))))
                 (unwind-protect
                      (check "Native input sees both lines copied by the foreground Wayland client"
                        (give-focus child answer))
                   (stop child)))
               (check "Disconnecting the foreign source withdraws its text"
                 (null (backend-clipboard-get backend)))
               (let* ((shelf (generix.shelf:session-shelf session))
                      (answer (format nil "Opted in~%λ")))
                 (check "Foreign clipboard reads do not populate Recent by default"
                   (equal text (generix.shelf:resolve-item
                                (first (generix.shelf:shelf-items shelf :recent)))))
                 (generix.shelf:set-external-history session t)
                 (let ((child (start "/usr/bin/wl-copy"
                                     (list "--foreground" "--type" "text/plain;charset=utf-8" answer))))
                   (unwind-protect
                        (progn
                          (give-focus child answer)
                          (pump session 2)
                          (check "An opted-in external copy reaches Recent exactly once"
                            (let ((entries (generix.shelf:shelf-items shelf :recent)))
                              (and (equal answer (generix.shelf:resolve-item (first entries)))
                                   (= 1 (count answer entries :key #'generix.shelf:resolve-item :test #'equal))))))
                     (stop child)
                     (generix.shelf:set-external-history session nil)))))
          (backend-clipboard-set backend before)
          (pump session 2))))))

(defun check-rejected-copies (session)
  (let* ((engine (session-engine session))
         (backend (session-backend session))
         (long (make-string 32768 :initial-element #\λ))
         (old "previous clipboard text")
         (app (make-instance 'lisp-editor-app))
         (buf (make-editor-buffer :name "long" :text long :syntax :plain)))
    (assert (copy-clipboard-text backend old))
    (setf (editor-current-buffer app) buf (editor-mode app) :insert
          (editor-yank-register app) "previous register")
    (editor-pointer-press app 0 0)
    (editor-pointer-drag app 0 (length long))
    (editor-pointer-release app)
    (assert (equal long (buffer-selection-text buf)))
    (editor-handle-key app nil engine #x78 4)
    (check "Rejected Ctrl+X keeps the selection, document and previous register"
           (and (equal old (backend-clipboard-get backend))
                (equal long (buffer-text buf)) (equal long (buffer-selection-text buf))
                (not (buffer-modified-p buf)) (equal "previous register" (editor-yank-register app))
                (search "Cut canceled" (editor-status-message app))))
    (setf (editor-current-buffer app) (make-editor-buffer :name "line" :text long :syntax :plain)
          (editor-mode app) :visual-line)
    (check "Rejected linewise Cut leaves Visual Line active"
           (and (not (editor-cut app engine)) (eq :visual-line (editor-mode app))
                (equal long (buffer-text (editor-current-buffer app)))))
    (setf (editor-current-buffer app) buf (editor-mode app) :insert)
    (editor-copy app engine)
    (check "Copy retains the text locally and explains when only the register changed"
           (and (equal long (editor-yank-register app))
                (search "register only" (editor-status-message app))
                (equal old (backend-clipboard-get backend))))
    (setf (editor-current-buffer app) (make-editor-buffer :name "destination" :text "" :syntax :plain))
    (editor-handle-key app nil engine #x79 4)
    (check "Insert Ctrl+Y uses the register even while older text remains on the clipboard"
           (equal long (buffer-text (editor-current-buffer app))))
    (term:load-terminal-library)
    (let ((term (make-instance 'term:ui-terminal-view :cols 300 :rows 250))
          (generix.ui::*input-engine* engine)
          (notes::*notifications* nil))
      (flet ((warned ()
               (let ((n (first (notes:list-notifications))))
                 (and n (equal "Copy failed" (notes:notification-summary n))
                      (search "older text" (notes:notification-body n))
                      (equal old (backend-clipboard-get backend))))))
        (unwind-protect
             (progn
               (term:terminal-feed term (make-string 72000 :initial-element #\a))
               (setf (term::%term-sel-active term) t (term::%term-sel-r1 term) 249
                     (term::%term-sel-c1 term) 299)
               (assert (> (length (term:terminal-screen-text term)) 65535))
               (generix.ui:ui-handle-key term 0 #x63 5 1)
               (check "Terminal Ctrl+Shift+C reports a rejected copy" (warned))
               (notes:dismiss-notification :all)
               (generix.side2-ui::%side2-copy-text long engine)
               (check "SIDE2 warns the clipboard may contain older text" (warned))
               (notes:dismiss-notification :all)
               (check "A short copy succeeds without a warning"
                      (and (equal "okay" (generix.side2-ui::%side2-copy-text "okay" engine))
                           (equal "okay" (backend-clipboard-get backend))
                           (not (notes:list-notifications)))))
          (term:terminal-destroy term))))))

(defun run-clipboard-editor-tests ()
  (format t "~%=== Wayland Clipboard + Editor QoL Suite ===~%")

  (check "c-hal-backend is 100% DISPLAY-BACKEND compliant (incl. clipboard ops)"
         (protocol-compliance-report 'display-backend 'c-hal-backend))

  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (backend (session-backend session))
         (engine (session-engine session)))
    (unwind-protect
         (progn
           ;; 1) Direct Wayland wlr_data_device clipboard round-trip
           (backend-clipboard-set backend "hello from generix wlr_data_device!")
           (pump session 4 0.015)
           (check "backend-clipboard-set / get round-trip in wlroots 0.20"
                  (string= (backend-clipboard-get backend)
                           "hello from generix wlr_data_device!"))

           (check-external-text session)
           (check-rejected-copies session)

           ;; 2) Launch Lisp Editor and open a structured multi-line Lisp buffer
           (invoke-command 'open-editor nil)
           (let* ((ewin (find-if (lambda (w) (typep (native-window-app w) 'lisp-editor-app))
                                 (session-native-windows session)))
                  (eapp (and ewin (native-window-app ewin))))
             (check "open-editor opens Lisp Editor" (not (null eapp)))
             ;; Promote editor to Master so it has crisp generous width
             (invoke-command 'promote-master (window-entry ewin))
             (pump session 4 0.015)

             ;; Populate a clean sample Lisp file buffer for deterministic click/search/visual testing
             (let ((buf (make-editor-buffer
                         :name "demo-layout.lisp"
                         :sandbox-mode :generix
                         :text (format nil "(in-package #:generix.tier1)~%~%(defun demo-layout-one (gap)~%  (list :layout :master :gap gap))~%~%(defun demo-layout-two (gap)~%  (list :layout :monocle :gap gap))~%~%(defun demo-helper (x)~%  (* x 2))"))))
               (push buf (editor-buffers eapp))
               (setf (editor-current-buffer eapp) buf)
               (setf (native-window-dirty-p ewin) t)
               (pump session 4 0.015)

               ;; 3) Click-to-position cursor on line 2 (index 2: "(defun demo-layout-one (gap)")
               (let* ((entry (window-entry ewin))
                      (vp-box (find :code-viewport (native-window-hit-boxes ewin)
                                    :key #'presentation-box-object))
                      (target-line-str (aref (buffer-lines buf) 2))
                      (code-x (+ (surface-entry-x entry) 50))
                      (target-col-px (measure-text (subseq target-line-str 0 12) :scale 1))
                      (click-x (+ code-x target-col-px 2))
                      (click-y (+ (presentation-box-y vp-box) (* 2 17) 8)))
                 (check "Editor registers :code-viewport hit-box" (not (null vp-box)))
                 (click-point session click-x click-y)
                 (check "Click-to-position cursor places cursor on exact clicked line & column"
                        (and (= (buffer-cursor-line buf) 2)
                             (<= (abs (- (buffer-cursor-col buf) 12)) 1))))

               ;; 4) /search + n + N with highlights
               (setf (buffer-cursor-line buf) 0 (buffer-cursor-col buf) 0)
               (send-key session #x2F 0) ;; /
               (send-string session "layout")
               (send-key session #xFF0D 0) ;; Return
               (let ((l1 (buffer-cursor-line buf))
                     (c1 (buffer-cursor-col buf)))
                 (check "/layout jumps to first match (line 3 / index 2)"
                        (and (string= (editor-search-pattern eapp) "layout")
                             (= l1 2) (= c1 12)))
                 (send-key session #x6E 0) ;; n -> next match on line 4 (index 3)
                 (let ((l2 (buffer-cursor-line buf)))
                   (check "n jumps to next match" (= l2 3))
                   (send-key session #x4E #x01) ;; N -> back to line 3 (index 2)
                   (check "N jumps back to previous match"
                          (and (= (buffer-cursor-line buf) l1)
                               (= (buffer-cursor-col buf) c1)))))

               ;; 5) Evil Visual mode `v` + motion -> screenshot -> `y` yank -> Wayland clipboard -> `p` paste
               (send-key session #x76 0) ;; v -> :visual at "layout"
               (dotimes (i 5) (send-key session #x6C 0)) ;; l x5 -> selects "layout" (6 chars)
               (check "Visual mode active with highlight" (eq (editor-mode eapp) :visual))
               (check "Capture build/editor-qol-1-search-visual.png"
                      (capture-png session "build/editor-qol-1-search-visual.png"))

               (send-key session #x79 0) ;; y -> yank selection
               (check "Visual y yanks exact 6-char selection into register & Wayland clipboard"
                      (and (eq (editor-mode eapp) :normal)
                           (string= (editor-yank-register eapp) "layout")
                           (string= (backend-clipboard-get backend) "layout")))

               ;; Paste into line 9 ("  (* x 2))") with `p`
               (setf (buffer-cursor-line buf) 9 (buffer-cursor-col buf) 8)
               (send-key session #x70 0) ;; p
               (check "Normal p pastes yanked clipboard text after cursor"
                      (not (null (search "layout" (aref (buffer-lines buf) 9)))))

               ;; Undo restores line 9
               (send-key session #x75 0) ;; u
               (check "u undoes paste cleanly"
                      (string= (aref (buffer-lines buf) 9) "  (* x 2))"))

               ;; 6) Visual Line `V` + `j` + `d` delete -> clipboard + `u` undo
               (let ((orig-count (length (buffer-lines buf))))
                 (setf (buffer-cursor-line buf) 8 (buffer-cursor-col buf) 0)
                 (send-key session #x56 #x01) ;; V
                 (send-key session #x6A 0)    ;; j (selects lines 8 & 9)
                 (check "V enters :visual-line mode" (eq (editor-mode eapp) :visual-line))
                 (send-key session #x64 0)    ;; d
                 (check "Visual-line d deletes 2 lines and copies them to Wayland clipboard"
                        (and (eq (editor-mode eapp) :normal)
                             (= (length (buffer-lines buf)) (- orig-count 2))
                             (search "demo-helper" (backend-clipboard-get backend))))
                 (send-key session #x75 0)    ;; u
                 (check "u restores deleted visual-line block"
                        (= (length (buffer-lines buf)) orig-count)))

               ;; 7) yy line yank + p paste below
               (let ((orig-count (length (buffer-lines buf))))
                 (setf (buffer-cursor-line buf) 8 (buffer-cursor-col buf) 0)
                 (send-key session #x79 0) ;; y
                 (send-key session #x79 0) ;; y
                 (check "yy yanks full line with trailing newline to Wayland clipboard"
                        (string= (backend-clipboard-get backend)
                                 (format nil "(defun demo-helper (x)~%")))
                 (send-key session #x70 0) ;; p -> inserts duplicated line below
                 (check "p after yy inserts duplicated line below cursor"
                        (and (= (length (buffer-lines buf)) (1+ orig-count))
                             (string= (aref (buffer-lines buf) 9) "(defun demo-helper (x)"))))

               ;; 8) Insert-mode Ctrl+V paste from external clipboard
               (backend-clipboard-set backend "CLIP_INS")
               (pump session 3 0.01)
               (setf (buffer-cursor-line buf) 1 (buffer-cursor-col buf) 0)
               (send-key session #x69 0)    ;; i -> Insert
               (send-key session #x76 #x04) ;; Ctrl+V
               (send-key session #xFF1B 0)  ;; Esc
               (check "Insert-mode Ctrl+V pastes from Wayland clipboard"
                      (string= (aref (buffer-lines buf) 1) "CLIP_INS"))))

           ;; 9) Cross-app Ctrl+V paste into Presentation Shell (Super+t)
           (backend-clipboard-set backend "(+ 100 23)")
           (pump session 3 0.01)
           (send-key session #x74 #x40) ;; Super+t
           (let* ((swin (find-if (lambda (w) (typep (native-window-app w) 'lisp-shell-app))
                                 (session-native-windows session)))
                  (sapp (and swin (native-window-app swin))))
             (send-key session #x76 #x04) ;; Ctrl+V in focused Shell
             (check "Presentation Shell Ctrl+V pastes from Wayland clipboard"
                    (and sapp (string= (shell-app-input-buffer sapp) "(+ 100 23)"))))

           ;; 10) Cross-app Ctrl+V paste into Presentation Listener
           (let* ((lwin (session-listener-win session))
                  (lapp (native-window-app lwin)))
             (setf (engine-focused-surface-id engine) (surface-entry-id (window-entry lwin))
                   (listener-app-focused-p lapp) t
                   (listener-app-input-buffer lapp) "")
             (backend-set-input-grab backend +hal-grab-keyboard+)
             (pump session 2 0.01)
             (send-key session #x76 #x04) ;; Ctrl+V in focused Listener
             (check "Presentation Listener Ctrl+V pastes from Wayland clipboard"
                    (string= (listener-app-input-buffer lapp) "(+ 100 23)"))
             (send-key session #xFF1B 0))

           ;; 11) Zero-GC steady-state frames
           (sb-ext:gc :full t)
           (let ((max-gc 0))
             (dotimes (i 60)
               (engine-tick engine)
               (when (> (engine-last-gc-bytes engine) max-gc)
                 (setf max-gc (engine-last-gc-bytes engine))))
             (check (format nil "Steady-state 60 frames with 0 B GC consing (max=~D)" max-gc)
                    (= max-gc 0))))
      (destroy-desktop-session session)))

  (format t "~%Clipboard + Editor QoL Summary: ~D passed, ~D failed~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-clipboard-editor-tests)
