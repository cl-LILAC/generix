(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.wlroots-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.overlay))

(in-package #:generix.wlroots-test)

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

;; Register typed commands for the live Context Discovery bar
(define-command focus-window ((win desktop-window))
    (:keybinding "Super-f")
  "Focus the selected desktop window."
  win)

(define-command close-window ((win desktop-window))
    (:keybinding "Super-q")
  "Request the selected desktop window to close."
  win)

(define-command inspect-anything ((obj presentation-object))
    (:keybinding "Super-?")
  "Inspect any live object on screen."
  obj)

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

(defun spawn-alacritty (wayland-display title cmd-str)
  (sb-ext:run-program
   "/usr/bin/env"
   (list "-u" "DISPLAY"
         (format nil "WAYLAND_DISPLAY=~A" wayland-display)
         "WINIT_UNIX_BACKEND=wayland"
         "alacritty"
         "--title" title
         "-e" "/bin/sh" "-c" cmd-str)
   :wait nil
   :output nil
   :error nil))

(defun run-wlroots-test ()
  (format t "~%=== wlroots 0.20 Live Headless Compositor + SBCL Integration ===~%")
  (load-hal-library "build/libhal_wlroots.so")
  (verify-hal-abi)

  (let* ((w 1280)
         (h 720)
         (ov-w (- w 24))
         (ov-h 216)
         (ov-x 12)
         (ov-y (- h ov-h 12))
         (backend (make-c-hal-backend :headless-p t :width w :height h :refresh-hz 60))
         (engine (make-tier1-engine backend))
         (canvas (make-rgba-canvas ov-w ov-h))
         (ov-tex +hal-handle-null+)
         (children '()))
    (unwind-protect
         (progn
           (backend-start backend)
           (let ((disp (backend-display-name backend)))
             (format t "  [INFO] wlroots Wayland socket active: WAYLAND_DISPLAY=~A~%" disp)
             (check "wlroots created live Wayland display socket"
                    (and (stringp disp) (> (length disp) 0)))

             ;; Wait for initial EV-OUTPUT-ADDED
             (backend-wait-events backend 500)
             (engine-tick engine)
             (check "wlroots emitted EV-OUTPUT-ADDED (1280x720)"
                    (and (= (engine-output-width engine) w)
                         (= (engine-output-height engine) h)))

             ;; Attach native Lisp overlay texture
             (setf ov-tex (backend-create-texture backend ov-w ov-h))
             (setf (engine-overlay-texture engine) ov-tex)
             (let ((r (engine-overlay-rect engine)))
               (setf (aref r 0) (float ov-x 1.0f0)
                     (aref r 1) (float ov-y 1.0f0)
                     (aref r 2) (float ov-w 1.0f0)
                     (aref r 3) (float ov-h 1.0f0)))

             ;; Launch two real Linux Wayland clients (Alacritty) into our compositor!
             (push (spawn-alacritty disp "SBCL-REPL"
                                    "printf '\\033[1;36m=== generix hosted Wayland client #1 ===\\033[0m\\n\\n'; sbcl --version; echo ''; echo 'Running live inside wlroots 0.20 + SBCL Tier-1 compositor!'; sleep 30")
                   children)
             (push (spawn-alacritty disp "System-Info"
                                    "printf '\\033[1;35m=== generix hosted Wayland client #2 ===\\033[0m\\n\\n'; uname -srm; echo \"WAYLAND_DISPLAY=$WAYLAND_DISPLAY\"; echo ''; ls -la c/ lisp/; sleep 30")
                   children)

             ;; Pump compositor ticks until both real Wayland apps map (up to 4s wall-clock)
             (let ((deadline (+ (get-internal-real-time)
                                (* 4 internal-time-units-per-second))))
               (loop while (< (get-internal-real-time) deadline)
                     until (>= (length (engine-list-active-surfaces engine)) 2)
                     do (engine-tick engine)
                        (sleep 0.02)))

             (let ((active (engine-list-active-surfaces engine)))
               (format t "  [INFO] Mapped real Wayland surfaces: ~D~%" (length active))
               (dolist (s active)
                 (format t "    -> id=0x~X app=~S title=~S ~Dx~D~%"
                         (surface-entry-id s) (surface-entry-app-id s)
                         (surface-entry-title s) (surface-entry-width s) (surface-entry-height s)))
               (check "two real Alacritty Wayland clients mapped via wlroots 0.20"
                      (= (length active) 2)))

             ;; Let clients finish tiled configure & render their terminal contents (~0.8s)
             (dotimes (i 40)
               (engine-tick engine)
               (sleep 0.02))

             ;; Prove ZERO GC-heap consing across 60 steady-state frames on real wlroots!
             (let ((total-gc 0))
               (dotimes (i 60)
                 (incf total-gc (engine-tick engine)))
               (format t "  [INFO] 60 real wlroots frames: total GC bytes=~D, arena=~DB~%"
                       total-gc (engine-last-arena-bytes engine))
               (check "ZERO GC-heap bytes across 60 steady-state wlroots frames"
                      (= total-gc 0)))

             ;; Render the live Genera Presentation Listener HUD & upload off-heap RGBA canvas
             (render-genera-hud canvas engine :display-name disp)
             (backend-upload-texture backend ov-tex 0 0 ov-w ov-h
                                     (canvas-sap canvas) (* ov-w 4))
             (dotimes (i 5)
               (backend-wait-events backend 20)
               (engine-tick engine))

             ;; Capture composited screenshot from wlroots output buffer!
             (multiple-value-bind (rgba cw ch)
                 (backend-capture-rgba backend (engine-output-id engine))
               (check "wlroots output RGBA capture succeeded (1280x720)"
                      (and rgba (= cw w) (= ch h)))
               (when rgba
                 (let* ((non-black (loop for i from 0 below (length rgba) by 4
                                         count (or (> (aref rgba i) 30)
                                                   (> (aref rgba (+ i 1)) 30)
                                                   (> (aref rgba (+ i 2)) 30))))
                        (png-path "build/wlroots-slice2.png"))
                   (format t "  [INFO] Captured ~Dx~D frame (~D lit pixels)~%" cw ch non-black)
                   (check "captured frame has real rendered content" (> non-black 50000))
                   (check "saved PNG screenshot to build/wlroots-slice2.png"
                          (save-rgba-as-png rgba cw ch png-path)))))))
      (dolist (p children)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-close p)))
      (when (/= ov-tex +hal-handle-null+)
        (backend-destroy-texture backend ov-tex))
      (destroy-rgba-canvas canvas)
      (destroy-tier1-engine engine)
      (destroy-c-hal-backend backend)))

  (format t "~%=== wlroots Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-wlroots-test)
