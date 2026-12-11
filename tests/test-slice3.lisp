(require :asdf)
(require :sb-bsd-sockets)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(defpackage #:generix.slice3-test
  (:use #:cl #:generix.protocol #:generix.isolation #:generix.hal
        #:generix.tier1 #:generix.overlay #:generix.session))

(in-package #:generix.slice3-test)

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

(defun capture-png (session path)
  (session-sync-hud session :force t)
  (dotimes (i 4)
    (engine-tick (session-engine session))
    (sleep 0.02))
  (multiple-value-bind (rgba w h)
      (backend-capture-rgba (session-backend session)
                            (engine-output-id (session-engine session)))
    (and rgba (save-rgba-as-png rgba w h path))))

(defun spawn-alacritty (wayland-display title cmd-str)
  (sb-ext:run-program
   "/usr/bin/env"
   (list "-u" "DISPLAY"
         (format nil "WAYLAND_DISPLAY=~A" wayland-display)
         "WINIT_UNIX_BACKEND=wayland"
         "alacritty"
         "--title" title
         "-e" "/bin/sh" "-c" cmd-str)
   :wait nil :output nil :error nil))

(defun repl-eval-over-tcp (port expr-str)
  (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect sock #(127 0 0 1) port)
           (let ((s (sb-bsd-sockets:socket-make-stream sock :input t :output t :buffering :line)))
             ;; Read banner
             (read-line s nil)
             (write-line expr-str s)
             (finish-output s)
             (let ((line (read-line s nil "")))
               ;; Strip leading prompt(s) if echoed inline
               (let ((pos (search "GENERIX> " line :from-end t)))
                 (if pos (subseq line (+ pos 9)) line)))))
      (ignore-errors (sb-bsd-sockets:socket-close sock)))))

(defun pump-session (session n &optional (dt 0.02))
  (dotimes (i n)
    (engine-tick (session-engine session))
    (session-sync-hud session)
    (sleep dt)))

(defun run-slice3-tests ()
  (format t "~%=== Slice 3: Interactive Presentations, Live Layout Hot-Swap, REPL & Fault Recovery ===~%")
  (let* ((session (make-desktop-session :library "build/libhal_wlroots.so"
                                        :nested-p nil :headless-p t
                                        :width 1280 :height 720 :refresh-hz 60
                                        :draw-cursor-p t))
         (backend (session-backend session))
         (engine (session-engine session))
         (hud (session-hud session))
         (disp (backend-display-name backend))
         (children '()))
    (unwind-protect
         (progn
           ;; Start live TCP REPL on port 4095
           (let ((repl-kind (session-start-repl-server session :port 4095)))
             (check "live TCP REPL server started" (member repl-kind '(:tcp-repl :swank))))

           ;; Spawn two real Alacritty Wayland clients
           (push (spawn-alacritty disp "SBCL-REPL"
                                  "printf '\\033[1;36m=== generix interactive host #1 ===\\033[0m\\n\\n'; sbcl --version; echo ''; echo 'Slice 3: hover pill -> amber window highlight!'; echo 'Click pill -> live Object Inspector + layout swap!'; sleep 30")
                 children)
           (push (spawn-alacritty disp "System-Info"
                                  "printf '\\033[1;35m=== generix interactive host #2 ===\\033[0m\\n\\n'; uname -srm; echo ''; echo 'Live master-stack resize & fault recovery test'; sleep 30")
                 children)

           ;; Wait up to 4s wall-clock for both surfaces to map
           (let ((deadline (+ (get-internal-real-time)
                              (* 4 internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   until (>= (length (engine-list-active-surfaces engine)) 2)
                   do (pump-session session 1 0.02)))
           (pump-session session 25 0.02)

           (let ((active (engine-list-active-surfaces engine)))
             (check "two real Alacritty surfaces mapped" (= (length active) 2))

             ;; Verify live TCP REPL dispatches race-free onto the main thread via mailbox!
             (let* ((reply nil)
                    (done nil)
                    (client-th
                      (sb-thread:make-thread
                       (lambda ()
                         (setf reply (repl-eval-over-tcp
                                      4095
                                      "(length (generix.tier1:engine-list-active-surfaces (generix.session:session-engine generix.session:*active-session*)))")
                               done t)))))
               (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                 (loop while (and (not done) (< (get-internal-real-time) deadline)) do
                   (session-step session :timeout-ms 10)))
               (ignore-errors (sb-thread:join-thread client-th))
               (format t "  [INFO] Live TCP REPL eval -> ~S~%" reply)
               (check "live TCP REPL evaluated live window count == 2"
                      (and reply (string= (string-trim '(#\Space #\Tab #\Return) reply) "2"))))

             ;; --- STATE 1: Hover second presentation pill -> highlights actual Wayland window ---
             (session-sync-hud session :force t)
             (let* ((target-win (second active))
                    (box (hud-find-box-for-object hud target-win)))
               (check "presentation hit-box recorded for second DESKTOP-WINDOW" (not (null box)))
               (let ((cx (+ (presentation-box-x box) (truncate (presentation-box-w box) 2)))
                     (cy (+ (presentation-box-y box) (truncate (presentation-box-h box) 2))))
                 (hal-inject-pointer-motion backend cx cy)
                 (pump-session session 8 0.02)
                 (check "hovering presentation pill highlights matching real Wayland surface"
                        (and (hud-hovered-box hud)
                             (eq (presentation-box-object (hud-hovered-box hud)) target-win)
                             (= (engine-highlighted-surface-id engine)
                                (surface-entry-id target-win))))
                 (check "captured Frame 1 (hover highlight) PNG"
                        (capture-png session "build/slice3-1-hover.png"))

                 ;; --- STATE 2: Click pill -> open Object Inspector + click [LAYOUT -> MASTER-STACK] ---
                 (hal-inject-pointer-button backend 272 1)
                 (pump-session session 4 0.02)
                 (hal-inject-pointer-button backend 272 0)
                 (pump-session session 6 0.02)
                 (check "clicking presentation pill focused window & opened Object Inspector"
                        (and (eq (hud-inspected-object hud) target-win)
                             (= (engine-focused-surface-id engine)
                                (surface-entry-id target-win))))

                 ;; Click the [LAYOUT -> MASTER-STACK] button inside the Object Inspector!
                 (let ((layout-box (hud-find-box-for-object hud :master-stack)))
                   (check "Object Inspector exposed clickable [LAYOUT -> MASTER-STACK] pill"
                          (not (null layout-box)))
                   (let ((lx (+ (presentation-box-x layout-box) (truncate (presentation-box-w layout-box) 2)))
                         (ly (+ (presentation-box-y layout-box) (truncate (presentation-box-h layout-box) 2))))
                     (hal-inject-pointer-motion backend lx ly)
                     (pump-session session 3 0.02)
                     (hal-inject-pointer-button backend 272 1)
                     (pump-session session 3 0.02)
                     (hal-inject-pointer-button backend 272 0)
                     ;; Give Alacritty time to re-render at new Master-Stack geometry
                     (pump-session session 25 0.02)))

                 (check "live layout hot-swapped to :MASTER-STACK"
                        (eq (engine-layout-mode engine) :master-stack))
                 ;; Flush any prior Tier 2 TLAB residual from HUD render, then verify 0 GC bytes on 60 frames!
                 (engine-tick engine)
                 (let ((gc-total 0))
                   (dotimes (i 60) (incf gc-total (engine-tick engine)))
                   (format t "  [INFO] 60 Master-Stack wlroots frames: total GC bytes=~D~%" gc-total)
                   (check "ZERO GC-heap bytes across 60 steady-state Master-Stack frames"
                          (= gc-total 0)))
                 (check "captured Frame 2 (Object Inspector + Master-Stack) PNG"
                        (capture-png session "build/slice3-2-inspect-master.png"))

                 ;; --- STATE 3: Inject broken live layout -> Circuit Breaker + Fault Recovery Inspector ---
                 (update-guarded-hook (engine-layout-hook engine)
                                      (lambda (eng fbuf)
                                        (declare (ignore eng fbuf))
                                        (error "Live-edit bug: division by zero in custom layout")))
                 (pump-session session 8 0.02)
                 (let ((hook (engine-layout-hook engine)))
                   (check "circuit breaker tripped & rolled back to master-stack without crashing"
                          (and (guarded-hook-tripped-p hook)
                               (= (guarded-hook-fault-count hook) 1)
                               (eq (guarded-hook-active-fn hook) 'master-stack-layout)))
                   (check "zero arena leaks after live wlroots mid-arena hook crash"
                          (null (sb-vm:c-find-heap->arena (engine-arena engine))))
                   (check "captured Frame 3 (Fault Recovery Inspector) PNG"
                          (capture-png session "build/slice3-3-fault-recovery.png"))

                   ;; Click [RESET-HOOK] button inside the Fault Recovery Inspector!
                   (let ((reset-box (hud-find-box-for-object hud hook)))
                     (check "Fault Recovery Inspector exposed clickable [RESET-HOOK] pill"
                            (not (null reset-box)))
                     (let ((rx (+ (presentation-box-x reset-box) (truncate (presentation-box-w reset-box) 2)))
                           (ry (+ (presentation-box-y reset-box) (truncate (presentation-box-h reset-box) 2))))
                       (hal-inject-pointer-motion backend rx ry)
                       (pump-session session 2 0.02)
                       (hal-inject-pointer-button backend 272 1)
                       (pump-session session 4 0.02)
                       (hal-inject-pointer-button backend 272 0)
                       (pump-session session 2 0.02))
                     (check "clicking [RESET-HOOK] cleared tripped state cleanly"
                            (not (guarded-hook-tripped-p hook)))))))))
      (dolist (p children)
        (ignore-errors (sb-ext:process-kill p 15))
        (ignore-errors (sb-ext:process-close p)))
      (destroy-desktop-session session)))

  (format t "~%=== Slice 3 Summary: ~D passed, ~D failed ===~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1)))

(run-slice3-tests)
