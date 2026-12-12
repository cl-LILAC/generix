(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.settings-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.windows
        #:generix.apps #:generix.settings #:generix.session))

(in-package #:generix.settings-test)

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

(defun click-box (session box)
  (let ((b (session-backend session))
        (cx (+ (presentation-box-x box) (truncate (presentation-box-w box) 2)))
        (cy (+ (presentation-box-y box) (truncate (presentation-box-h box) 2))))
    (hal-inject-pointer-motion b (float cx 1.0f0) (float cy 1.0f0))
    (pump session 2 0.01)
    (hal-inject-pointer-button b 272 1 0)
    (pump session 2 0.01)
    (hal-inject-pointer-button b 272 0 0)
    (pump session 4 0.01)))

(defun run-settings-tests ()
  (format t "~%=== WM Settings & Keybinding Studio Suite ===~%")

  ;; 1) Chord formatter & protocol checks
  (check "format-key-chord renders human-readable Super+Shift+Space / Alt+x / Ctrl+c / Super+,"
         (and (string= (format-key-chord #x41 #x20) "Super+Shift+Space")
              (string= (format-key-chord #x08 #x78) "Alt+x")
              (string= (format-key-chord #x04 #x63) "Ctrl+c")
              (string= (format-key-chord #x40 #x2C) "Super+,")
              (string= (format-key-chord 0 #xFF0D) "Return")))
  (check "wm-settings-app is 100% APPLICATION-PROTOCOL compliant"
         (protocol-compliance-report 'application-protocol 'wm-settings-app))
  (check "wm-settings registered via DEFINE-APPLICATION"
         (not (null (find-application 'wm-settings))))

  (let* ((tmp-cfg "/tmp/generix-test-config.lisp")
         (session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (backend (session-backend session))
         (engine (session-engine session))
         (iwin (session-inspector-win session)))
    (ignore-errors (delete-file tmp-cfg))
    (unwind-protect
         (progn
           ;; 2) Open WM Settings & Keybinding Studio via Super+, and promote to Master
           (send-key session #x2C #x40) ;; Super+,
           (let* ((swin (session-settings-win session))
                  (sapp (and swin (native-window-app swin))))
             (check "Super+, launched and focused WM Settings & Keybinding Studio"
                    (and swin (typep sapp 'wm-settings-app)
                         (= (engine-focused-surface-id engine)
                            (surface-entry-id (window-entry swin)))))
             (invoke-command 'promote-master (window-entry swin))
             (pump session 4 0.01)

             (check "captured Frame 1 (WM Settings Studio - [KEYBINDS] tab)"
                    (capture-png session "build/settings-1-keybinds.png"))

             ;; 3) Live filter for "float" & click [REBIND] -> interactive capture mode!
             (send-string session "float")
             (session-sync-workspace session :force t)
             (let ((rebind-box (find "[REBIND:TOGGLE-FLOATING]" (native-window-hit-boxes swin)
                                     :key #'presentation-box-label :test #'string=)))
               (check "filtering 'float' exposed clickable [REBIND:TOGGLE-FLOATING] pill"
                      (not (null rebind-box)))
               (when rebind-box
                 (click-box session rebind-box)
                 (check "clicking [REBIND] entered press-to-rebind CAPTURE mode"
                        (settings-capturing-p sapp))
                 (check "captured Frame 2 (Live Press-to-Rebind Capture Banner)"
                        (capture-png session "build/settings-2-rebind-capture.png"))

                 ;; Bare modifier Super_L (#xFFEB) must be ignored while capturing!
                 (send-key session #xFFEB #x40)
                 (check "bare modifier press (Super_L) ignored during chord capture"
                        (settings-capturing-p sapp))

                 ;; Real chord Super+y (#x79, #x40) completes rebind immediately!
                 (send-key session #x79 #x40)
                 (check "pressing Super+y rebound TOGGLE-FLOATING live and exited capture"
                        (and (not (settings-capturing-p sapp))
                             (eq (lookup-key :global-wm #x40 #x79) 'toggle-floating)))

                 ;; Test the newly rebound Super+y live on the focused Settings window!
                 (send-key session #x79 #x40)
                 (check "newly rebound Super+y immediately floated focused window live!"
                        (surface-entry-floating-p (window-entry swin)))
                 ;; Re-tile via Super+y again
                 (send-key session #x79 #x40)
                 (check "Super+y re-tiled window cleanly"
                        (not (surface-entry-floating-p (window-entry swin))))))

             ;; 3b) Interactive Motif scrollbar & wlroots value120 mousewheel scroll verification!
             (setf (settings-app-filter sapp) ""
                   (native-window-scroll-offset swin) 0
                   (native-window-dirty-p swin) t)
             (session-sync-workspace session :force t)
             ;; Simulate wlroots 0.20 value120 wheel notch (+120) -> must scroll by 1 row, NOT +120!
             (window-handle-scroll swin engine 0.0f0 15.0f0 120)
             (session-sync-workspace session :force t)
             (check "wlroots value120 wheel notch (+120) scrolled smoothly by 1 row (not +120)"
                    (= (native-window-scroll-offset swin) 1))
             ;; Click interactive scrollbar [SCROLL-DOWN] arrow button
             (let ((sb-dn (find "[SCROLL-DOWN]" (native-window-hit-boxes swin)
                                :key #'presentation-box-label :test #'string=)))
               (check "Keybinds tab exposed clickable Motif scrollbar [SCROLL-DOWN] button"
                      (not (null sb-dn)))
               (when sb-dn (click-box session sb-dn))
               (check "clicking scrollbar [SCROLL-DOWN] advanced scroll offset cleanly"
                      (= (native-window-scroll-offset swin) 3)))
             ;; Click interactive scrollbar [SCROLL-UP] arrow button
             (let ((sb-up (find "[SCROLL-UP]" (native-window-hit-boxes swin)
                                :key #'presentation-box-label :test #'string=)))
               (when sb-up (click-box session sb-up))
               (check "clicking scrollbar [SCROLL-UP] scrolled back cleanly"
                      (= (native-window-scroll-offset swin) 1)))
             (setf (native-window-scroll-offset swin) 0
                   (native-window-dirty-p swin) t)
             (session-sync-workspace session :force t)

             ;; 4) Switch to [SETTINGS] tab & test live inline controls!
             (let ((stab (find "[SETTINGS]" (native-window-hit-boxes swin)
                               :key #'presentation-box-label :test #'string=)))
               (check "exposed clickable [SETTINGS] tab pill" (not (null stab)))
               (when stab (click-box session stab)))
             (session-sync-workspace session :force t)
             (check "captured Frame 3 (WM Settings Studio - [SETTINGS] live controls tab)"
                    (capture-png session "build/settings-3-live-settings.png"))

             ;; Scroll down until :window-gap's [+4] button is in view, then click it!
             (let ((gap-inc nil))
               (loop for off from 0 to 16
                     until gap-inc do
                       (setf (native-window-scroll-offset swin) off
                             (native-window-dirty-p swin) t)
                       (session-sync-workspace session :force t)
                       (setf gap-inc (find "[+4]" (native-window-hit-boxes swin)
                                           :key #'presentation-box-label :test #'string=)))
               (when gap-inc (click-box session gap-inc))
               (check "clicking [+4] updated :window-gap setting & live engine gap to 16px"
                      (and (= (setting-value :window-gap) 16)
                           (= (truncate (engine-window-gap engine)) 16))))
             ;; Scroll back up so :focus-policy and :default-layout are in view
             (setf (native-window-scroll-offset swin) 0
                   (native-window-dirty-p swin) t)
             (session-sync-workspace session :force t)

             ;; Click [:SLOPPY] on :focus-policy -> verify pointer hover focuses Object Inspector!
             (let ((sloppy-btn (find "[:SLOPPY]" (native-window-hit-boxes swin)
                                     :key #'presentation-box-label :test #'string=)))
               (when sloppy-btn (click-box session sloppy-btn))
               (check "clicking [:SLOPPY] activated focus-follows-mouse policy"
                      (eq (setting-value :focus-policy) :sloppy))
               ;; Move mouse over Object Inspector without clicking
               (let* ((ie (window-entry iwin))
                      (ix (+ (surface-entry-x ie) 40))
                      (iy (+ (surface-entry-y ie) 40)))
                 (hal-inject-pointer-motion backend (float ix 1.0f0) (float iy 1.0f0))
                 (pump session 4 0.01)
                 (check "sloppy focus automatically focused Object Inspector on pointer hover"
                        (= (engine-focused-surface-id engine) (surface-entry-id ie)))))

             ;; Click [:TILED] on :default-layout -> verify layout hot-swaps live!
             (let ((tiled-btn (find "[:TILED]" (native-window-hit-boxes swin)
                                    :key #'presentation-box-label :test #'string=)))
               (when tiled-btn (click-box session tiled-btn))
               (check "clicking [:TILED] hot-swapped live Tier 1 layout to :TILED"
                      (eq (engine-layout-mode engine) :tiled)))

             ;; 5) Lisp-Native Config Export & Round-Trip Load!
             (export-user-config tmp-cfg)
             (check "export-user-config wrote clean Common Lisp config file"
                    (probe-file tmp-cfg))
             ;; Reset settings & unbind Super+y, then reload exported config!
             (setf (setting-value :window-gap :by :default) 12
                   (setting-value :focus-policy :by :default) :click-to-focus
                   (setting-value :default-layout :by :default) :master-stack)
             (unbind-key :global-wm #x40 #x79)
             (check "load-user-config restored saved :window-gap=16, :sloppy, and Super+y rebind"
                    (and (load-user-config tmp-cfg)
                         (= (setting-value :window-gap) 16)
                         (eq (setting-value :focus-policy) :sloppy)
                         (eq (lookup-key :global-wm #x40 #x79) 'toggle-floating)))

             ;; 6) 0-GC steady-state frames with Settings Studio open!
             (engine-tick engine)
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick engine)))
               (format t "  [INFO] 60 frames with Settings Studio open: total GC bytes=~D~%" gc-total)
               (check "ZERO GC-heap bytes across 60 steady-state frames with Settings Studio open"
                      (= gc-total 0)))))
      (ignore-errors (delete-file tmp-cfg))
      (destroy-desktop-session session)))

  (format t "~%=== Settings & Keybinding Studio Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-settings-tests)
