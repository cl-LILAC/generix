(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.floating-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.canvas #:generix.windows
        #:generix.apps #:generix.session))

(in-package #:generix.floating-test)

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

(defun capture-rgba-and-png (session path)
  (settle-motion session)
  (session-sync-workspace session :force t)
  (dotimes (i 5)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (when rgba
      (save-rgba-as-png rgba w h path))
    (values rgba w h)))

(defun region-luma-sum (rgba w x0 y0 rw rh)
  (let ((sum 0))
    (loop for y from y0 below (+ y0 rh) do
      (loop for x from x0 below (+ x0 rw) do
        (let ((off (* (+ (* y w) x) 4)))
          (incf sum (+ (aref rgba off) (aref rgba (+ off 1)) (aref rgba (+ off 2)))))))
    sum))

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

(defun run-floating-tests ()
  (format t "~%=== Floating Windows & Unified Painter's-Order Z-Stacking Suite ===~%")
  (let* ((session (make-workspace-session :library "build/libhal_wlroots.so"
                                          :nested-p nil :headless-p t
                                          :width 1280 :height 720 :refresh-hz 60
                                          :initial-layout :master-stack
                                          :launch-inspector-p t))
         (backend (session-backend session))
         (engine (session-engine session))
         (lwin (session-listener-win session))
         (iwin (session-inspector-win session))
         (ientry (window-entry iwin))
         (disp (backend-display-name backend))
         (children '()))
    (unwind-protect
         (progn
           (push (spawn-wayland-client disp "Floating-Wayland-Client") children)
           (let ((deadline (+ (get-internal-real-time) (* 4 internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   until (some (lambda (e) (eq (surface-entry-kind e) :foreign))
                               (engine-list-active-surfaces engine))
                   do (pump session 1 0.02)))
           (pump session 20 0.02)

           (let ((term (find :foreign (engine-list-active-surfaces engine) :key #'surface-entry-kind)))
             (check "real foreign Wayland client mapped alongside native windows" (not (null term)))

             ;; 1) Toggle Object Inspector into floating mode via Super+Shift+Space
             (invoke-command 'focus-window ientry)
             (hal-inject-key backend 0 #x20 #x41 +hal-key-pressed+)
             (hal-inject-key backend 0 #x20 #x41 +hal-key-released+)
             (pump session 6 0.02)
             (check "Super+Shift+Space toggled Object Inspector into floating mode"
                    (surface-entry-floating-p ientry))

             ;; 2) Float BOTH the foreign client & native Object Inspector with clear overlap
             ;;    Foreign client: (180, 90) 560x380
             ;;    Inspector: (420, 190) 520x320 [dark native Lisp pane]
             ;;    Overlap:   (420..740, 190..470)
             (engine-set-floating engine (surface-entry-id term) t :x 180 :y 90 :width 560 :height 380)
             (engine-set-floating engine (surface-entry-id ientry) t :x 420 :y 190 :width 520 :height 320)
             ;; Inspect the terminal inside the Inspector so Inspector has rich content
             (invoke-command 'inspect-anything term)
             ;; Raise the FOREIGN client ON TOP OF NATIVE Inspector!
             (engine-raise-window engine (surface-entry-id term))
             (pump session 20 0.02)

             (check "top-down hit-test returns the FOREIGN client in overlap region when raised"
                    (eq (engine-surface-at-point engine 560 300) term))
             (multiple-value-bind (rgba1 w1 h1)
                 (capture-rgba-and-png session "build/float-1-foreign-over-native.png")
               (declare (ignore h1))
               (check "captured Frame 1 (floating foreign Wayland ABOVE floating native Lisp)"
                      (not (null rgba1)))

               ;; 3) Click-to-raise NATIVE Object Inspector on its exposed right edge (820, 300)
               (hal-inject-pointer-motion backend 820.0f0 300.0f0)
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 1 0)
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 0 0)
               (pump session 8 0.02)

               (check "click-to-raise raised NATIVE Object Inspector above the FOREIGN client"
                      (and (> (surface-entry-z-order ientry) (surface-entry-z-order term))
                           (eq (engine-surface-at-point engine 560 300) ientry)))

               (multiple-value-bind (rgba2 w2 h2)
                   (capture-rgba-and-png session "build/float-2-native-over-foreign.png")
                 (declare (ignore h2))
                 (check "captured Frame 2 (floating native Lisp ABOVE floating foreign Wayland)"
                        (not (null rgba2)))
                 ;; Verify actual rendered GPU pixels in the overlap region (450..680, 260..420) changed!
                 (let ((l1 (region-luma-sum rgba1 w1 450 260 220 140))
                       (l2 (region-luma-sum rgba2 w2 450 260 220 140)))
                   (format t "  [INFO] Overlap region luma: foreign-on-top=~D vs native-on-top=~D~%" l1 l2)
                   (check "composited GPU pixels in overlap region prove true mixed foreign/native Z-order"
                          (/= l1 l2)))))

             ;; 4) Interactive Super+Left-drag MOVE on floating Object Inspector
             (let ((ox (surface-entry-x ientry))
                   (oy (surface-entry-y ientry)))
               (hal-inject-pointer-motion backend (float (+ ox 100) 1.0f0) (float (+ oy 80) 1.0f0))
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 272 1 #x40)
               (pump session 2 0.01)
               (hal-inject-pointer-motion backend (float (+ ox 190) 1.0f0) (float (+ oy 125) 1.0f0))
               (pump session 3 0.01)
               (hal-inject-pointer-button backend 272 0 #x40)
               (pump session 4 0.02)
               (check "Super+Left-drag moved floating window by exact (+90, +45) delta"
                      (and (= (surface-entry-x ientry) (+ ox 90))
                           (= (surface-entry-y ientry) (+ oy 45)))))

             ;; 5) Interactive Super+Right-drag RESIZE on floating Object Inspector
             (let ((ow (surface-entry-width ientry))
                   (oh (surface-entry-height ientry))
                   (cx (+ (surface-entry-x ientry) 100))
                   (cy (+ (surface-entry-y ientry) 80)))
               (hal-inject-pointer-motion backend (float cx 1.0f0) (float cy 1.0f0))
               (pump session 2 0.01)
               (hal-inject-pointer-button backend 273 1 #x40)
               (pump session 2 0.01)
               (hal-inject-pointer-motion backend (float (+ cx 80) 1.0f0) (float (+ cy 60) 1.0f0))
               (pump session 3 0.01)
               (hal-inject-pointer-button backend 273 0 #x40)
               (pump session 6 0.02)
               (check "Super+Right-drag resized floating window by exact (+80, +60) delta"
                      (and (= (surface-entry-width ientry) (+ ow 80))
                           (= (surface-entry-height ientry) (+ oh 60))
                           (= (canvas-width (native-window-canvas iwin)) (+ ow 80))
                           (= (canvas-height (native-window-canvas iwin)) (+ oh 60)))))

             ;; 6) 0-GC-byte steady-state proof with mixed tiled (Listener) + 2 floating (foreign + native)
             (check "Listener remains tiled behind the two floating windows"
                    (not (surface-entry-floating-p (window-entry lwin))))
             (engine-tick engine)
             (let ((gc-total 0))
               (dotimes (i 60) (incf gc-total (engine-tick engine)))
               (format t "  [INFO] 60 mixed tiled+floating frames: total GC bytes=~D~%" gc-total)
               (check "ZERO GC-heap bytes across 60 steady-state mixed tiled+floating frames"
                      (= gc-total 0)))

             ;; 7) Toggle floating back to tiled via Super+Shift+Space
             (invoke-command 'focus-window ientry)
             (hal-inject-key backend 0 #x20 #x41 +hal-key-pressed+)
             (hal-inject-key backend 0 #x20 #x41 +hal-key-released+)
             (pump session 6 0.02)
             (check "Super+Shift+Space cleanly re-tiled floating window back into layout"
                    (not (surface-entry-floating-p ientry)))))
      (dolist (p children)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-close p)))
      (destroy-desktop-session session)))

  (format t "~%=== Floating & Z-Order Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-floating-tests)
