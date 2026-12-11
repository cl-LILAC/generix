(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.motif-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.theme #:generix.windows
        #:generix.apps #:generix.editor #:generix.shell #:generix.settings
        #:generix.front-panel #:generix.session))

(in-package #:generix.motif-test)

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

(defun spawn-alacritty (disp title cmd)
  (sb-ext:run-program
   "/usr/bin/env"
   (list "-u" "DISPLAY"
         (format nil "WAYLAND_DISPLAY=~A" disp)
         "WINIT_UNIX_BACKEND=wayland"
         "alacritty" "--title" title
         "-e" "/bin/sh" "-c" cmd)
   :wait nil :output nil :error nil))

(defun run-motif-theme-tests ()
  (format t "~%=== Motif / CDE x Lisp-Machine Theme & Front Panel Suite ===~%")

  ;; 1) Protocols & parametric bevel ramp math
  (check "motif-theme is 100% THEME-PROTOCOL compliant"
         (protocol-compliance-report 'theme-protocol 'motif-theme))
  (check "panel-instrument is 100% PANEL-INSTRUMENT-PROTOCOL compliant"
         (protocol-compliance-report 'panel-instrument-protocol 'panel-instrument))
  (check "All 5 curated Motif presets registered with :motif-crimson default"
         (and (eq (theme-name (active-theme)) :motif-crimson)
              (= (length (list-themes)) 5)
              (find-theme :motif-crimson)
              (find-theme :motif-indigo)
              (find-theme :motif-obsidian)
              (find-theme :motif-broica)
              (find-theme :motif-parchment)))
  (let ((r-dark (compute-bevel-ramp #x3B4554FF))
        (r-light (compute-bevel-ramp #xB8B1A5FF)))
    (check "Parametric compute-bevel-ramp derives lighter hi, darker lo, and WCAG auto-fg"
           (and (> (rgba-relative-luminance (bevel-ramp-hi r-dark))
                   (rgba-relative-luminance (bevel-ramp-base r-dark)))
                (< (rgba-relative-luminance (bevel-ramp-lo r-dark))
                   (rgba-relative-luminance (bevel-ramp-base r-dark)))
                (= (bevel-ramp-fg r-dark) #xF2F6FAFF)
                (= (bevel-ramp-fg r-light) #x12171DFF))))

  ;; 2) Live headless wlroots 0.20 Motif workspace session
  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (backend (session-backend session))
         (engine (session-engine session))
         (fp (session-front-panel session))
         (term-proc nil))
    (unwind-protect
         (progn
           (check "Default :chrome-mode is pure :front-panel (no top bar, active bottom Front Panel)"
                  (and (eq (setting-value :chrome-mode) :front-panel)
                       (= (engine-top-bar-texture engine) +hal-handle-null+)
                       (/= (engine-front-panel-texture engine) +hal-handle-null+)
                       (/= (engine-backdrop-texture engine) +hal-handle-null+)))
           (check "Core built-in Front Panel hardware instruments registered"
                  (and (>= (length (list-panel-instruments)) 4)
                       (every #'find-panel-instrument
                              '(:gc-scope :worker-leds :hook-breaker :clock-display))))

           ;; Open Lisp Editor (Master) + Lisp Shell (Right stack)
           (send-key session #x65 #x40) ;; Super+e
           (let* ((ewin (find-if (lambda (w) (typep (native-window-app w) 'lisp-editor-app))
                                 (session-native-windows session)))
                  (eapp (native-window-app ewin))
                  (buf (make-editor-buffer
                        :name "theme-motif.lisp"
                        :sandbox-mode :generix
                        :text (format nil "(in-package #:generix.theme)~%~%;; Parametric CDE bevel ramp (1 base color -> 5 tones)~%(defun compute-bevel-ramp (base-rgba)~%  (let* ((hi  (adjust-rgba-luma base-rgba +0.38f0))~%         (lo  (adjust-rgba-luma base-rgba -0.42f0))~%         (sel (adjust-rgba-luma base-rgba -0.15f0))~%         (fg  (auto-contrast-fg base-rgba)))~%    (make-bevel-ramp :base base-rgba :hi hi :lo lo :sel sel :fg fg)))~%~%;; C-c C-p promotes live -> entire desktop repaints!~%(setf (setting-value :active-theme) :motif-crimson)"))))
             (push buf (editor-buffers eapp))
             (setf (editor-current-buffer eapp) buf
                   (editor-search-pattern eapp) "bevel-ramp"
                   (buffer-cursor-line buf) 3
                   (buffer-cursor-col buf) 15)
             (invoke-command 'promote-master (window-entry ewin))
             (send-key session #x76 0) ;; v -> Visual selection on "bevel-ramp"
             (dotimes (i 9) (send-key session #x6C 0))
             (pump session 4 0.015))

           ;; Open Lisp Shell
           (send-key session #x74 #x40) ;; Super+t
           (let* ((swin (find-if (lambda (w) (typep (native-window-app w) 'lisp-shell-app))
                                 (session-native-windows session)))
                  (sapp (and swin (native-window-app swin))))
             (when sapp
               (shell-run-command sapp "(list-themes)")
               (pump session 4 0.015)))

           ;; Spawn a real floating foreign Wayland client (Alacritty) wearing unified 5px Motif SSD chrome!
           (setf term-proc
                 (spawn-alacritty (backend-display-name backend)
                                  "Alacritty-Motif-SSD"
                                  "printf '\\033[1;33mUnified 5px Motif SSD Frame\\033[0m\\nForeign Wayland client wrapped by\\nthe exact same CLOS draw-window-frame!\\n'; sleep 25"))
           (let ((foreign nil))
             (dotimes (i 80)
               (pump session 1 0.025)
               (setf foreign (find :foreign (engine-list-active-surfaces engine)
                                   :key #'surface-entry-kind))
               (when foreign (return)))
             (check "Real foreign Wayland client mapped with unified 5px Motif SSD chrome texture"
                    (and foreign (/= (surface-entry-chrome-texture-id foreign) +hal-handle-null+)))
             (when foreign
               (engine-set-floating engine (surface-entry-id foreign) t
                                    :x 760 :y 330 :width 470 :height 225)
               (pump session 5 0.015)))

           ;; Focus Master Lisp Editor so its active Motif frame glows!
           (let ((ewin (find-if (lambda (w) (typep (native-window-app w) 'lisp-editor-app))
                                (session-native-windows session))))
             (when ewin
               (invoke-command 'focus-window (window-entry ewin))
               (pump session 3 0.015)))

           ;; Hover over the :GC-SCOPE Front Panel instrument -> verify live Genera Mouse-Doc strip!
           (let ((gc-box (find "[INSTRUMENT:GC-SCOPE]" (front-panel-hit-boxes fp)
                               :key #'presentation-box-label :test #'string=)))
             (check "Front Panel exposes clickable :GC-SCOPE instrument hit-box"
                    (not (null gc-box)))
             (when gc-box
               (hal-inject-pointer-motion backend
                                          (float (+ (presentation-box-x gc-box) 20) 1.0f0)
                                          (float (+ (presentation-box-y gc-box) 20) 1.0f0))
               (pump session 4 0.015)
               (check "Genera Mouse-Doc strip updates live on instrument hover"
                      (not (null (search "GC-SCOPE" (front-panel-mouse-doc-obj fp)))))))

           ;; Capture 1: Flagship Crimson & Slate + Pure Front Panel + Floating Foreign Motif SSD!
           (check "Capture build/motif-1-crimson-pure-fp.png"
                  (capture-png session "build/motif-1-crimson-pure-fp.png"))

           ;; 3) Click Editor pop-up drawer arrow (^) + switch live to SGI Indigo Magic!
           (setf (setting-value :active-theme :by :test) :motif-indigo)
           (pump session 4 0.015)
           (let ((arr-box (find "[DRAWER:EDITOR]" (front-panel-hit-boxes fp)
                                :key #'presentation-box-label :test #'string=)))
             (check "Front Panel exposes [DRAWER:EDITOR] pop-up arrow" (not (null arr-box)))
             (when arr-box (click-box session arr-box))
             (check "Clicking ^ opens floating Motif Editor subpanel above Front Panel"
                    (and (eq (front-panel-open-drawer fp) :editor)
                         (/= (engine-subpanel-texture engine) +hal-handle-null+)
                         (> (length (front-panel-subpanel-hit-boxes fp)) 0))))
           (check "Capture build/motif-2-indigo-drawer.png"
                  (capture-png session "build/motif-2-indigo-drawer.png"))

           ;; 4) Switch to Symbolics Parchment (light paper code well!) + enable optional Top Strip!
           (front-panel-close-drawers fp)
           (setf (setting-value :active-theme :by :test) :motif-parchment
                 (setting-value :chrome-mode :by :test) :front-panel+top-strip)
           (pump session 5 0.015)
           (check ":chrome-mode :front-panel+top-strip activates slim Motif Top Strip alongside Front Panel"
                  (and (/= (engine-top-bar-texture engine) +hal-handle-null+)
                       (/= (engine-front-panel-texture engine) +hal-handle-null+)))
           (check "Symbolics Parchment automatically flips code well to light-paper syntax mode"
                  (theme-well-light-p (active-theme)))
           (check "Capture build/motif-3-parchment-topstrip.png"
                  (capture-png session "build/motif-3-parchment-topstrip.png"))

           ;; 5) Switch to Obsidian Night + Lisp Lattice backdrop + pure Front Panel + Settings Studio
           (setf (setting-value :chrome-mode :by :test) :front-panel
                 (setting-value :active-theme :by :test) :motif-obsidian)
           (send-key session #x2C #x40) ;; Super+, Settings Studio
           (let* ((set-win (find-if (lambda (w) (typep (native-window-app w) 'wm-settings-app))
                                    (session-native-windows session)))
                  (set-app (and set-win (native-window-app set-win))))
             (when set-app
               (setf (settings-app-tab set-app) :settings
                     (native-window-dirty-p set-win) t)
               (invoke-command 'promote-master (window-entry set-win))
               (pump session 5 0.015)))
           (check "Capture build/motif-4-obsidian-settings.png"
                  (capture-png session "build/motif-4-obsidian-settings.png"))

           ;; 6) Front Panel Activity Switcher (:WEB) click works!
           (let ((web-box (find :web (front-panel-hit-boxes fp) :key #'presentation-box-object)))
             (check "Front Panel 2x2 bay exposes :WEB rocker switch" (not (null web-box)))
             (when web-box (click-box session web-box))
             (check "Clicking Front Panel :WEB switch changes active Activity to :WEB"
                    (eq (engine-active-activity engine) :web)))

           ;; 7) Switch back to :DEV & verify 0 B GC consing across 60 steady-state Motif frames!
           (invoke-command 'switch-activity :dev)
           (pump session 4 0.015)
           (sb-ext:gc :full t)
           (let ((max-gc 0))
             (dotimes (i 60)
               (engine-tick engine)
               (when (> (engine-last-gc-bytes engine) max-gc)
                 (setf max-gc (engine-last-gc-bytes engine))))
             (check (format nil "60 steady-state Motif frames (backdrop+SSD+FrontPanel) = 0 B GC (max=~D)" max-gc)
                    (= max-gc 0))))
      ;; Always restore defaults & clean up
      (setf (setting-value :chrome-mode :by :default) :front-panel
            (setting-value :active-theme :by :default) :motif-crimson
            (setting-value :backdrop-pattern :by :default) :weave)
      (when (and term-proc (sb-ext:process-alive-p term-proc))
        (ignore-errors (sb-ext:process-kill term-proc 15)))
      (destroy-desktop-session session)))

  (format t "~%=== Motif / CDE Theme & Front Panel Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-motif-theme-tests)
