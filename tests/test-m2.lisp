(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.m2-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.worker #:generix.overlay
        #:generix.ui #:generix.windows #:generix.apps #:generix.session))

(in-package #:generix.m2-test)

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

(defun pump (session n &optional (dt 0.02))
  ;; One real desktop cycle per step. SESSION-STEP also advances window motion, which
  ;; a bare ENGINE-TICK does not, so windows reach the geometry the layout gave them.
  (dotimes (i n)
    (session-step session :timeout-ms 0)
    (session-sync-workspace session)
    (sleep dt)))

(defun settle-motion (session)
  "Run real desktop cycles until window motion has come to rest, so a capture shows
windows where the layout put them. Bounded at about two seconds."
  (loop repeat 120
        do (session-step session :timeout-ms 0)
           (sleep 0.016)
        while (or (generix.motion:motion-any-active-p)
                  (engine-window-springs-active-p (session-engine session)))))

(defun capture-png (session path)
  (settle-motion session)
  (session-sync-workspace session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defun send-super (session keysym &key shift-p)
  (let ((b (session-backend session))
        (mods (if shift-p #x41 #x40)))
    (hal-inject-key b 0 keysym mods +hal-key-pressed+)
    (hal-inject-key b 0 keysym mods +hal-key-released+)
    (pump session 8 0.02)))

(defun find-widget (node predicate)
  (or (when (funcall predicate node) node)
      (loop for child in (ui-active-children node) thereis (find-widget child predicate))))

(defun move-to-widget (session window node)
  (let* ((root (ui-app-root (native-window-app window))) (entry (window-entry window))
         (x (+ (surface-entry-x entry) (ui-draw-x node root) 5))
         (y (+ (surface-entry-y entry) (ui-draw-y node root) 7)))
    (assert (eq node (generix.ui::window-node-at window x y)))
    (hal-inject-pointer-motion (session-backend session) (float x 1f0) (float y 1f0))
    (pump session 2 .01)))

(defun click-widget (session window node button &optional (mods 0))
  (move-to-widget session window node)
  (dolist (state '(1 0))
    (hal-inject-pointer-button (session-backend session) button state mods)
    (pump session 2 .01)))

(defun native-app-tests (session)
  (let* ((dw (invoke-command 'launch-docs-window nil))
         (lw (session-listener-win session)) (iw (session-inspector-win session))
         (listener (native-window-app lw)) (inspector (native-window-app iw))
         (examiner (native-window-app dw)) (roots (mapcar #'ui-app-root (list listener inspector examiner))))
    (unwind-protect
         (progn
           (session-eval-listener-input session "(identity nil)")
           (pump session 4)
           (let ((chip (find-widget (first roots)
                         (lambda (n) (and (typep n 'ui-presentation-chip) (ui-object-bound-p n) (null (ui-object n)))))))
             (click-widget session lw chip 274)
             (check "Middle click splices the actual NIL result"
                    (equal '(nil t) (multiple-value-list (gethash 1 (listener-app-splice-table listener)))))
             (click-widget session lw chip 273 #x40)
             (check "Super+right click inspects NIL as a value"
                    (and (null (inspector-app-target inspector))
                         (find-widget (second roots) (lambda (n) (equal "Value   NIL" (ui-label-text n)))))))
           (setf (examiner-app-section examiner) :apps)
           (pump session 2)
           (let* ((app (find-application 'presentation-listener))
                  (chip (find-widget (third roots) (lambda (n) (eq app (ui-object n))))))
             (click-widget session dw chip 272)
             (check "Examiner's application tab inspects the selected descriptor"
                    (eq app (inspector-app-target inspector))))
           (check "Reload preserves live roots, selection and splices"
                  (and (invoke-command 'reload-generix nil)
                       (eq (third roots) (ui-app-root examiner))
                       (eq (examiner-app-section examiner) :apps)
                       (nth-value 1 (gethash 1 (listener-app-splice-table listener)))))
           (generix.notifications:dismiss-notification :all)
           (session-eval-listener-input session "(list-windows)")
           (session-eval-listener-input session "(length (list-windows))")
           (pump session 4)
           (check "Captured Listener, Object Inspector and Document Examiner on headless wlroots"
                  (capture-png session "build/apps-ui-demo.png"))
           (dotimes (i 64) (session-step session :timeout-ms 0))
           (let ((uploads (mapcar #'ui-upload-count roots)))
             (sb-ext:gc :full t)
             (let ((before (sb-ext:get-bytes-consed)))
               (dotimes (i 4096) (session-step session :timeout-ms 0))
               (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                 (check (format nil "4096 idle session steps with all three apps open: ~D B" bytes)
                        (and (zerop bytes) (equal uploads (mapcar #'ui-upload-count roots))))))))
      (invoke-command 'close-window (window-entry dw))
      (setf (listener-app-history listener) nil))))

(defun spawn-wayland-client (wayland-display title)
  "Start the in-tree wl_shm client as a real foreign Wayland window titled TITLE.
It asks for server-side decorations (--ssd) the way a terminal emulator does, so the
compositor frames it. It needs no installed program and no GPU, and runs until killed."
  (let ((client "build/wl-bridge-client"))
    (assert (probe-file client) () "~A is missing. Its make target builds it." client)
    (sb-ext:run-program
     "/usr/bin/env"
     (list "-u" "DISPLAY"
           (format nil "WAYLAND_DISPLAY=~A" wayland-display)
           client "--ssd" title)
     :wait nil :output nil :error nil)))

(defun run-m2-tests ()
  (format t "~%=== Milestone 2 (Slices 1 & 2): Unified Windows, Native App Toolkit, SSD, Activities & WM Chords ===~%")

  ;; 1. Protocol compliance for new unified window & application protocols
  (multiple-value-bind (ok1 m1) (protocol-compliance-report 'window-protocol 'native-lisp-window)
    (multiple-value-bind (ok2 m2) (protocol-compliance-report 'window-protocol 'foreign-wayland-window)
      (check "window-protocol 100% satisfied by native & foreign window classes"
             (and ok1 (null m1) ok2 (null m2)))))
  (multiple-value-bind (ok1 m1) (protocol-compliance-report 'application-protocol 'presentation-listener-app)
    (multiple-value-bind (ok2 m2) (protocol-compliance-report 'application-protocol 'object-inspector-app)
      (multiple-value-bind (ok3 m3) (protocol-compliance-report 'application-protocol 'document-examiner-app)
        (check "application-protocol 100% satisfied by all 3 graduated native apps"
               (and ok1 (null m1) ok2 (null m2) ok3 (null m3))))))
  (check "3 native applications self-registered via DEFINE-APPLICATION"
         (>= (length (list-applications)) 3))

  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t
                                          :launch-docs-p nil))
         (backend (session-backend session))
         (engine (session-engine session))
         (disp (backend-display-name backend))
         (children '()))
    (unwind-protect
         (progn
           (check "workspace session started with 2 native windows in :DEV"
                  (and (eq (engine-active-activity engine) :dev)
                       (= (length (engine-list-active-surfaces engine)) 2)))

           (native-app-tests session)

           ;; Launch a real foreign client into :DEV (the compositor draws its server-side frame)
           (push (spawn-wayland-client disp "Dev-Terminal")
                 children)

           (let ((deadline (+ (get-internal-real-time)
                              (* 4 internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   until (>= (length (engine-list-active-surfaces engine)) 3)
                   do (pump session 1 0.02)))
           (pump session 15 0.02)
           (check "Foreign client mapped as 3rd peer window alongside 2 native Lisp windows"
                  (= (length (engine-list-active-surfaces engine)) 3))

           ;; Find the foreign client, focus it, and promote it to Master via Super+Shift+Return!
           (let ((alac (find :foreign (engine-list-active-surfaces engine) :key #'surface-entry-kind)))
             (invoke-command 'focus-window alac)
             (send-super session #xFF0D :shift-p t) ;; Super+Shift+Return -> promote master
             (pump session 20 0.02)
             (check "Super+Shift+Return promoted the foreign client into left Master slot"
                    (eq (first (engine-list-active-surfaces engine)) alac))

             ;; Evaluate (list-windows) inside the tileable Native Presentation Listener!
             (session-eval-listener-input session "(list-windows)")
             (pump session 6 0.02)

             ;; Hover the foreign client's presentation pill inside the Native Listener window!
             (let* ((lwin (session-listener-win session))
                    (pill (find-widget (ui-app-root (native-window-app lwin))
                            (lambda (node) (and (typep node 'ui-presentation-chip) (eq alac (ui-object node)))))))
               (check "Listener presents the foreign client as a retained chip" pill)
               (move-to-widget session lwin pill)
               (pump session 4 0.02)
               (check "hovering pill inside Native Listener highlights peer Wayland window"
                      (= (engine-highlighted-surface-id engine) (surface-entry-id alac))))

             ;; Verify 0 GC-heap bytes across 60 steady-state unified workspace frames!
             (engine-tick engine)
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick engine)))
               (format t "  [INFO] 60 unified workspace frames (foreign + 2 native + top bar): total GC bytes=~D~%" gc-total)
               (check "ZERO GC-heap bytes across 60 unified workspace frames" (= gc-total 0)))

             (check "captured Frame 1 (Unified Master-Stack: SSD foreign client + Native Listener & Inspector)"
                    (capture-png session "build/m2-1-unified-workspace.png")))

           ;; --- SLICE 2: Activities (Super+2 -> :WEB), Super+d (Docs), Super+j/k, Super+m (Monocle), Super+q ---
           (send-super session #x32) ;; Super+2 -> :WEB
           (check "Super+2 switched active Activity to :WEB (0 windows initially)"
                  (and (eq (engine-active-activity engine) :web)
                       (= (length (engine-list-active-surfaces engine)) 0)))

           ;; Launch Document Examiner native window via Super+d AND a second foreign client in :WEB
           (send-super session #x64) ;; Super+d -> Document Examiner
           (push (spawn-wayland-client disp "Web-Activity-Shell")
                 children)
           (let ((deadline (+ (get-internal-real-time)
                              (* 4 internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   until (>= (length (engine-list-active-surfaces engine)) 2)
                   do (pump session 1 0.02)))
           (pump session 20 0.02)
           (check ":WEB Activity hosts Document Examiner + foreign client (2 windows; :DEV still has 3)"
                  (and (= (length (engine-list-active-surfaces engine)) 2)
                       (= (length (engine-list-all-active-surfaces engine)) 5)))

           ;; Test Super+j / Super+k focus navigation
           (let ((before-id (engine-focused-surface-id engine)))
             (send-super session #x6A) ;; Super+j
             (check "Super+j cycled keyboard focus to next peer window"
                    (/= (engine-focused-surface-id engine) before-id)))

           (check "captured Frame 2 (:WEB Activity with Document Examiner + SSD foreign client)"
                  (capture-png session "build/m2-2-activities-docs.png"))

           ;; Test Super+m Monocle toggle!
           (send-super session #x6D) ;; Super+m -> :MONOCLE
           (pump session 15 0.02)
           (check "Super+m toggled layout to :TABBED"
                  (eq (engine-layout-mode engine) :tabbed))
           (check "captured Frame 3 (Monocle full-workspace focus mode)"
                  (capture-png session "build/m2-3-monocle.png"))

           ;; Toggle monocle off and close focused native window via Super+q
           (send-super session #x6D) ;; back to :master-stack
           (let ((doc-entry (find :native (engine-list-active-surfaces engine) :key #'surface-entry-kind)))
             (invoke-command 'focus-window doc-entry)
             (send-super session #x71) ;; Super+q -> close focused window
             (check "Super+q cleanly closed focused native Document Examiner window"
                    (= (length (engine-list-active-surfaces engine)) 1))))
      (dolist (p children)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-close p)))
      (destroy-desktop-session session)))

  (format t "~%=== Milestone 2 Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-m2-tests)
