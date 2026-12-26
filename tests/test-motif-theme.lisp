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

(defun family-frame-tests (theme)
  (let* ((amiga (eq :amiga-wb3 (theme-name theme)))
         (canvas (make-rgba-canvas 360 96)))
    (unwind-protect
         (labels ((frame (focused &key foreign)
                    (multiple-value-list
                     (if foreign
                         (draw-window-frame theme canvas 360 96 "Studio" :focused-p focused :floating-p t)
                         (draw-window-frame theme canvas 360 96 "Studio" :focused-p focused :badge nil))))
                  (pixel (x y) (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* y 360))))))
           (let* ((regions (frame t)) (menu (fifth regions)) (title (sixth regions))
                  (zoom (seventh regions)) (close (eighth regions))
                  (tx (+ (first title) 2)) (ty (+ (second title) 2))
                  (active (pixel tx ty)))
             (check "Frame returns the same content geometry used for input and partial uploads"
                    (equal (subseq regions 0 4) (multiple-value-list (frame-content-geometry theme 360 96))))
             (check "Native close, zoom and menu/depth have separate on-screen targets"
                    (and (< (first close) (first zoom) (first menu))
                         (every (lambda (r) (destructuring-bind (x y w h) r
                                              (and (<= 0 x) (<= 0 y) (plusp w) (plusp h)
                                                   (<= (+ x w) 360) (<= (+ y h) (second regions)))))
                                (list close zoom menu))))
             (check "Active bar uses the theme accent"
                    (= active (generix.theme::%pack-premul-bgra32 (theme-active-base theme))))
             (if amiga
                 (check "Workbench pinstripes alternate with exposed cobalt in the drag area"
                        (/= (pixel 220 (+ ty 2)) (pixel 220 (+ ty 3))))
                 (check "Gold is confined to a compact tab near the left edge"
                        (and (< (first zoom) 180) (/= active (pixel 220 ty)))))
             (frame nil)
             (check "Inactive title has a distinct face" (/= active (pixel tx ty))))
           (let ((regions (frame t :foreign t)))
             (check "Foreign decoration keeps the compositor's inspect, float, close order and insets"
                    (and (equal (subseq regions 0 4) '(6 31 348 59))
                         (= 6 (first (fifth regions))) (= 306 (first (seventh regions)))
                         (= 330 (first (eighth regions)))))))
      (destroy-rgba-canvas canvas))))

(defun family-tile-tests (theme)
  (let ((canvas (make-rgba-canvas 41 31)))
    (unwind-protect
         (multiple-value-bind (tile size) (generix.theme::theme-backdrop-tile theme)
           (render-backdrop-canvas theme canvas)
           (check "Procedural backdrop tiles repeat across odd-sized canvas edges"
                  (and (> (length (remove-duplicates tile)) 1)
                       (loop for y below 31 always
                         (loop for x below 41 always
                           (= (aref tile (+ (mod x size) (* size (mod y size))))
                              (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 (+ x (* 41 y))))))))))
      (destroy-rgba-canvas canvas))))

(defun select-theme-in-studio (session window name)
  (let* ((app (native-window-app window)) (root (generix.ui:ui-app-root app))
         (entry (window-entry window)) (backend (session-backend session)))
    (labels ((find-control (node)
               (if (and (typep node 'generix.ui:ui-radio-group) (eq :active-theme (generix.ui:ui-id node)))
                   node
                   (some #'find-control (generix.ui:ui-active-children node)))))
      (let* ((group (or (find-control root) (error "Missing theme selector in Settings")))
             (scroll (generix.settings::studio-settings-scroll app))
             (index (position name (generix.ui::radio-options group))))
        ;; Input & Power sits above the theme selector. Reveal its rows before
        ;; sending real pointer input so the click cannot hit the Front Panel.
        (incf (generix.ui:ui-scroll-y scroll)
              (- (generix.ui:ui-y group) (generix.ui:ui-y scroll) 32))
        (pump session 2)
        (assert (eq group (generix.ui:ui-hit-test root (+ (generix.ui:ui-x group) 10)
                                                   (+ (generix.ui:ui-y group) (* 22 index) 10))))
        (hal-inject-pointer-motion backend
          (float (+ (surface-entry-x entry) (generix.ui:ui-draw-x group root) 10) 1f0)
          (float (+ (surface-entry-y entry) (generix.ui:ui-draw-y group root) (* 22 index) 10) 1f0))
        (pump session 2)
        (hal-inject-pointer-button backend 272 1 0) (pump session 2)
        (hal-inject-pointer-button backend 272 0 0) (pump session 2)
        (and (eq name (generix.ui:ui-value group))
             (eq :settings-ui (setting-modified-by (find-setting :active-theme))))))))

(defun family-workspace-tests (session)
  (let* ((engine (session-engine session))
         (settings (launch-application 'wm-settings engine :activity :web))
         (shell (launch-application 'lisp-shell engine :activity :web))
         (app (native-window-app settings)) (root (generix.ui:ui-app-root app)))
    (push shell (session-native-windows session))
    (push settings (session-native-windows session))
    (invoke-command 'switch-activity :web)
    (setf (settings-app-tab app) :settings)
    (engine-set-floating engine (surface-entry-id (window-entry shell)) t :x 646 :y 138 :width 584 :height 372)
    (engine-set-floating engine (surface-entry-id (window-entry settings)) t :x 48 :y 44 :width 576 :height 504)
    (invoke-command 'focus-window (window-entry settings))
    (shell-run-command (native-window-app shell) "cd /")
    (pump session 4)
    (dolist (spec '((:genera-beos "build/theme-beos-demo.png") (:amiga-wb3 "build/theme-amiga-demo.png")))
      (destructuring-bind (name path) spec
        (let* ((*auto-save-config-p* t) (family (find-theme name))
               (other (if (eq name :genera-beos) :amiga-wb3 :genera-beos)))
          (check "switch-theme activates a named family through the setting registry"
                 (and (eq (invoke-command 'switch-theme other) (find-theme other))
                      (eq other (setting-value :active-theme))))
          (pump session 3)
          (check "Settings Studio radio selects the theme using wlroots pointer input"
                 (select-theme-in-studio session settings name))
          (check "Settings selects the family's registered instance and procedural backdrop"
                 (and (eq family (active-theme)) (eq (setting-value :backdrop-pattern)
                                                      (theme-backdrop-pattern family))))
          (family-frame-tests family)
          (family-tile-tests family)
          ;; Exercise actual source redefinition as well as the session reload command.
          (let ((*suppress-config-autosave* t))
            (setf (setting-value :backdrop-pattern) :solid)
            (load (asdf:system-relative-pathname :generix "lisp/theme.lisp") :verbose nil :print nil)
            (check "Source reload preserves theme identity and the live backdrop override"
                   (and (eq family (active-theme)) (eq family (find-theme name))
                        (eq :solid (theme-backdrop-pattern family)))))
          (let ((*suppress-config-autosave* t))
            (setf (setting-value :active-theme) other))
          (check "Reload restores the persisted family while Settings stays open"
                 (and (probe-file (settings-default-config-path)) (invoke-command 'reload-generix nil)
                      (eq family (active-theme)) (eq name (setting-value :active-theme))
                      (eq root (generix.ui:ui-app-root (native-window-app settings)))))
          (generix.notifications:dismiss-notification :all)
          (let ((sh (native-window-app shell)))
            (shell-run-command sh "clear")
            (shell-run-command sh "(theme-name (active-theme))")
            (shell-run-command sh "(theme-backdrop-pattern (active-theme))")
            (shell-run-command sh "(active-theme)"))
          ;; Refresh the mouse documentation after the configuration reload.
          (hal-inject-pointer-motion (session-backend session) 36f0 34f0)
          (pump session 5)
          (check "Native hit testing routes the left close gadget to the window"
                 (let* ((entry (window-entry settings))
                        (box (native-window-hit-test settings (+ 16 (surface-entry-x entry))
                                                            (+ 16 (surface-entry-y entry)))))
                   (and box (equal "[CLOSE]" (presentation-box-label box))
                        (eq settings (presentation-box-object box)))))
          (check "Demo shows two live retained applications with an active Front Panel"
                 (and (plusp (generix.ui:ui-upload-count root))
                      (plusp (generix.ui:ui-upload-count (generix.ui:ui-app-root (native-window-app shell))))
                      (/= +hal-handle-null+ (engine-front-panel-texture engine))
                      (front-panel-hit-boxes (session-front-panel session))))
          (check (format nil "Headless wlroots captured ~A" path) (capture-png session path))
          (generix.notifications:dismiss-notification :all)
          (sb-ext:gc :full t)
          ;; Drain queued input and warm CLOS caches after the explicit GC.
          (dotimes (i 64) (engine-tick engine) (session-step session :timeout-ms 0))
          (let ((paint (generix.ui:ui-paint-count root)) (before (sb-ext:get-bytes-consed)))
            (dotimes (i 60) (engine-tick engine))
            (let ((frames (- (sb-ext:get-bytes-consed) before)))
              (setf before (sb-ext:get-bytes-consed))
              (dotimes (i 60) (session-step session :timeout-ms 0))
              (let ((idle (- (sb-ext:get-bytes-consed) before)))
                (check (format nil "~S: 60 committed frames (~D B), 60 idle session steps (~D B)" name frames idle)
                       (and (zerop frames) (zerop idle) (= paint (generix.ui:ui-paint-count root))))))))))))

(require :sb-posix)
(defun test-families-in-private-home (session)
  ;; Config save/load and reload-generix must exercise the default config path.
  (let ((previous (uiop:getenv "HOME"))
        (config (uiop:getenv "XDG_CONFIG_HOME"))
        (generix.switchyard-app::*next-poll* most-positive-fixnum)
        (prev-widget-poll (generix.session::next-widget-poll session))
        (directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (namestring (merge-pathnames "build/theme-home-XXXXXX" (uiop:getcwd)))))))
    (unwind-protect
         (progn
           (sb-posix:unsetenv "XDG_CONFIG_HOME")
           (setf (generix.session::next-widget-poll session) most-positive-fixnum
                 (uiop:getenv "HOME") (namestring directory))
           (family-workspace-tests session))
      (setf (generix.session::next-widget-poll session) prev-widget-poll
            (uiop:getenv "HOME") previous)
      (when config (setf (uiop:getenv "XDG_CONFIG_HOME") config))
      (uiop:delete-directory-tree directory :validate t))))

(defun run-motif-theme-tests ()
  (format t "~%=== Motif / CDE x Lisp-Machine Theme & Front Panel Suite ===~%")

  ;; 1) Protocols & parametric bevel ramp math
  (check "motif-theme is 100% THEME-PROTOCOL compliant"
         (protocol-compliance-report 'theme-protocol 'motif-theme))
  (check "panel-instrument is 100% PANEL-INSTRUMENT-PROTOCOL compliant"
         (protocol-compliance-report 'panel-instrument-protocol 'panel-instrument))
  (check "All 5 curated Motif presets registered with :motif-crimson default"
         (and (eq (theme-name (active-theme)) :motif-crimson)
              (find-theme :motif-crimson)
              (find-theme :motif-indigo)
              (find-theme :motif-obsidian)
              (find-theme :motif-broica)
              (find-theme :motif-parchment)))
  (dolist (name '(:genera-beos :amiga-wb3))
    (let ((theme (find-theme name)))
      (check (format nil "~S registered as a compliant theme subclass and selectable setting" name)
             (and theme (typep theme 'motif-theme) (not (eq (class-of theme) (find-class 'motif-theme)))
                  (protocol-compliance-report 'theme-protocol (class-name (class-of theme)))
                  (typep name (setting-value-type (find-setting :active-theme)))))))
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
           (invoke-command 'open-editor nil)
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

           ;; Spawn a real floating foreign Wayland client wearing unified 5px Motif SSD chrome!
           (setf term-proc
                 (spawn-wayland-client (backend-display-name backend) "Foreign-Motif-SSD"))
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
                    (= max-gc 0)))
           (test-families-in-private-home session))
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
