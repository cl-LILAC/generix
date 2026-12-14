;;;; Standalone regression test for Wave 3B C HAL & FFI perf, concurrency & lifetime fixes.
;;;; Run after building build/libhal_wlroots.so:
;;;;   sbcl --noinform --non-interactive --load tests/test-perf-c-hal.lisp

(require :asdf)
(require :sb-posix)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-c-hal-test
  (:use #:cl #:generix.protocol #:generix.hal #:generix.test-helpers))

(in-package #:generix.perf-c-hal-test)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

;;; ---------------------------------------------------------------------------
;;; 1. Keymap fast lookup (0 B allocation + exact parity with keymap-bindings)
;;; ---------------------------------------------------------------------------

(defun test-keymap-fast-lookup ()
  (let* ((km (define-keymap :perf-c-hal-test-km
                 "Temporary keymap for Wave 3B lookup-key verification."
               (#x40 #x20 open-launcher)
               (#x44 #\a open-editor :scratch)
               (:any #xFF1B quit-session :esc)))
         (sub (define-keymap :perf-c-hal-test-sub
                  "Sub-keymap for prefix chord parity."
                (#x00 #\x close-window))))
    (bind-prefix km #x04 #\c :perf-c-hal-test-sub)
    (check "lookup-key matches exact, char, :any fallback, and prefix bindings"
      (and (equal (multiple-value-list (lookup-key km #x40 #x20)) '(open-launcher nil t))
           (equal (multiple-value-list (lookup-key :perf-c-hal-test-km #x44 (char-code #\a)))
                  '(open-editor :scratch t))
           (equal (multiple-value-list (lookup-key km #x08 #xFF1B)) '(quit-session :esc t))
           (equal (multiple-value-list (lookup-key km :any #xFF1B)) '(quit-session :esc t))
           (equal (multiple-value-list (lookup-key km #x04 (char-code #\c)))
                  '(:prefix :perf-c-hal-test-sub t))
           (equal (multiple-value-list (lookup-key km #x40 #x9999)) '(nil nil nil))
           (equal (multiple-value-list (lookup-key sub 0 (char-code #\x))) '(close-window nil t))))
    (check "keymap-bindings hash table retains (cons mods keysym) keys for direct callers"
      (and (equal (gethash (cons #x40 #x20) (keymap-bindings km)) '(open-launcher . nil))
           (equal (gethash (cons #x44 (char-code #\a)) (keymap-bindings km)) '(open-editor . :scratch))
           (equal (gethash (cons :any #xFF1B) (keymap-bindings km)) '(quit-session . :esc))))
    (bind-key km #x40 #x20 'open-workbench :rebound)
    (check "rebind updates both lookup-key and keymap-bindings"
      (and (equal (multiple-value-list (lookup-key km #x40 #x20)) '(open-workbench :rebound t))
           (equal (gethash (cons #x40 #x20) (keymap-bindings km)) '(open-workbench . :rebound))))
    (unbind-key km #x40 #x20)
    (check "unbind removes from both lookup-key and keymap-bindings"
      (and (equal (multiple-value-list (lookup-key km #x40 #x20)) '(nil nil nil))
           (null (nth-value 1 (gethash (cons #x40 #x20) (keymap-bindings km))))))
    ;; Zero-allocation gate on hot-path lookup-key (hits, :any fallbacks, and misses)
    (bind-key km #x40 #x20 'open-launcher)
    (dotimes (i 128)
      (lookup-key km #x40 #x20)
      (lookup-key km #x08 #xFF1B)
      (lookup-key km #x40 #x9999))
    (sb-ext:gc :full t)
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 4096)
        (lookup-key km #x40 #x20)
        (lookup-key :perf-c-hal-test-km #x08 #xFF1B)
        (lookup-key km #x40 #x9999))
      (let ((delta (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "lookup-key allocates 0 B across 12,288 lookups (~D B)" delta)
          (zerop delta))))))

;;; ---------------------------------------------------------------------------
;;; 2. Setting observer deduplication
;;; ---------------------------------------------------------------------------

(defvar *obs-hits* 0)
(defvar *obs-last* nil)
(defun named-test-observer (name val)
  (declare (ignore name))
  (incf *obs-hits*)
  (setf *obs-last* val))

(defun test-setting-observer-dedup ()
  (define-setting :perf-c-hal-test-setting (integer 0 100) 10
    "Temporary setting for observer deduplication tests.")
  (setf *obs-hits* 0 *obs-last* nil)
  ;; Symbol observer registered twice -> fires once
  (register-setting-observer :perf-c-hal-test-setting 'named-test-observer)
  (register-setting-observer :perf-c-hal-test-setting 'named-test-observer)
  ;; Named function object registered twice (and matching symbol key) -> still fires once
  (register-setting-observer :perf-c-hal-test-setting #'named-test-observer)
  (setf (setting-value :perf-c-hal-test-setting :by :config) 25)
  (check "symbol & named-function observers deduplicate cleanly"
    (and (= *obs-hits* 1) (= *obs-last* 25)))
  ;; Keyed closure replacement
  (let ((log '()))
    (register-setting-observer :perf-c-hal-test-setting
                               (lambda (n v) (declare (ignore n)) (push (list :v1 v) log))
                               :key :perf-closure)
    (register-setting-observer :perf-c-hal-test-setting
                               (lambda (n v) (declare (ignore n)) (push (list :v2 v) log))
                               :key :perf-closure)
    (setf (setting-value :perf-c-hal-test-setting :by :config) 42)
    (check "keyed closure observer replaces previous closure without leaking"
      (equal log '((:v2 42))))))

;;; ---------------------------------------------------------------------------
;;; 3. ring-decode-utf8 fast copy parity
;;; ---------------------------------------------------------------------------

(defun test-ring-decode-utf8 ()
  (let* ((s1 "Alacritty")
         (s2 "Generix λ café ─│✓")
         (b1 (sb-ext:string-to-octets s1 :external-format :utf-8))
         (b2 (sb-ext:string-to-octets s2 :external-format :utf-8))
         (arena (sb-alien:make-alien (sb-alien:unsigned 8) 1024)))
    (unwind-protect
         (let ((sap (sb-alien:alien-sap arena))
               (off2 64))
           (dotimes (i (length b1))
             (setf (sb-sys:sap-ref-8 sap i) (aref b1 i)))
           (dotimes (i (length b2))
             (setf (sb-sys:sap-ref-8 sap (+ off2 i)) (aref b2 i)))
           (check "ring-decode-utf8 decodes ASCII, non-zero offset UTF-8, empty, and OOB safely"
             (and (string= (ring-decode-utf8 sap 0 (length b1)) s1)
                  (string= (ring-decode-utf8 sap off2 (length b2)) s2)
                  (string= (ring-decode-utf8 sap 0 0) "")
                  (string= (ring-decode-utf8 sap 65500 100) ""))))
      (sb-alien:free-alien arena))))

;;; ---------------------------------------------------------------------------
;;; 4. Live libhal_wlroots.so headless tests (512 textures, sub-rect damage,
;;;    clipboard fast path, frame-swap race stress, multi-output capture, idle sleep)
;;; ---------------------------------------------------------------------------

(defun make-solid-bgra (w h b g r a)
  (let ((buf (make-array (* w h 4) :element-type '(unsigned-byte 8))))
    (loop for i from 0 below (length buf) by 4 do
      (setf (aref buf (+ i 0)) b
            (aref buf (+ i 1)) g
            (aref buf (+ i 2)) r
            (aref buf (+ i 3)) a))
    buf))

(defun pixel-rgb-near-p (rgba w x y r g b &optional (tol 2))
  (let ((i (* 4 (+ x (* y w)))))
    (and (<= (abs (- (aref rgba (+ i 0)) r)) tol)
         (<= (abs (- (aref rgba (+ i 1)) g)) tol)
         (<= (abs (- (aref rgba (+ i 2)) b)) tol))))

(defun fill-ref-rgba-rect (ref tex-w rx ry rw rh r g b)
  (loop for row from ry below (+ ry rh) do
    (loop for col from rx below (+ rx rw)
          for idx = (* 4 (+ col (* row tex-w))) do
            (setf (aref ref (+ idx 0)) r
                  (aref ref (+ idx 1)) g
                  (aref ref (+ idx 2)) b
                  (aref ref (+ idx 3)) 255))))

(defun compare-captured-rect-exact (captured cap-w ox oy ref tex-w tex-h)
  (let ((mismatches 0)
        (first-diff nil))
    (loop for row from 0 below tex-h do
      (loop for col from 0 below tex-w
            for ci = (* 4 (+ (+ ox col) (* (+ oy row) cap-w)))
            for ri = (* 4 (+ col (* row tex-w))) do
              (unless (and (= (aref captured (+ ci 0)) (aref ref (+ ri 0)))
                           (= (aref captured (+ ci 1)) (aref ref (+ ri 1)))
                           (= (aref captured (+ ci 2)) (aref ref (+ ri 2))))
                (incf mismatches)
                (unless first-diff
                  (setf first-diff
                        (list col row
                              (list (aref captured (+ ci 0))
                                    (aref captured (+ ci 1))
                                    (aref captured (+ ci 2)))
                              (list (aref ref (+ ri 0))
                                    (aref ref (+ ri 1))
                                    (aref ref (+ ri 2)))))))))
    (values mismatches first-diff)))

(defun test-pingpong-subrect-uploads (be off-ops out1 out-w out-h)
  "Verify 50 consecutive partial region uploads on a 256x256 texture alternating
with frame commits produce bit-exact pixels across both ping-pong buffers."
  (let* ((tex-w 256)
         (tex-h 256)
         (ox 16)
         (oy 12)
         (tex (backend-create-texture be tex-w tex-h))
         (ref (make-array (* tex-w tex-h 4) :element-type '(unsigned-byte 8)))
         (init-bgra (make-solid-bgra tex-w tex-h 52 34 18 255)))
    (unwind-protect
         (progn
           (fill-ref-rgba-rect ref tex-w 0 0 tex-w tex-h 18 34 52)
           (sb-sys:with-pinned-objects (init-bgra)
             (backend-upload-texture be tex 0 0 tex-w tex-h
                                     (sb-sys:vector-sap init-bgra) (* tex-w 4)))
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x080A0CFF)
             (frame-buffer-emit-textured-quad fb off-ops tex
                                              (float ox 1.0f0) (float oy 1.0f0)
                                              (float tex-w 1.0f0) (float tex-h 1.0f0))
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (multiple-value-bind (mismatches first-diff)
                 (if (and rgba (= w out-w) (= h out-h))
                     (compare-captured-rect-exact rgba w ox oy ref tex-w tex-h)
                     (values -1 :capture-failed))
               (check (format nil "ping-pong 256x256 initial frame bit-exact (~D diffs, ~S)"
                              mismatches first-diff)
                 (and rgba (= w out-w) (= h out-h) (zerop mismatches)))))

           (let ((checkpoint-failures 0)
                 (last-diff nil))
             (dotimes (step 50)
               (let* ((band-p (zerop (mod step 5)))
                      (rx (if band-p 0 (* (mod (* step 13) 14) 16)))
                      (ry (if band-p
                              (* (mod (* step 7) 30) 8)
                              (* (mod (* step 11) 14) 16)))
                      (rw (if band-p tex-w 24))
                      (rh (if band-p 8 20))
                      (r (mod (+ 37 (* step 19)) 251))
                      (g (mod (+ 73 (* step 29)) 251))
                      (b (mod (+ 113 (* step 41)) 251))
                      (patch (make-solid-bgra rw rh b g r 255)))
                 (fill-ref-rgba-rect ref tex-w rx ry rw rh r g b)
                 (sb-sys:with-pinned-objects (patch)
                   (backend-upload-texture be tex rx ry rw rh
                                           (sb-sys:vector-sap patch) (* rw 4)))
                 ;; Alternate: even steps commit a frame, odd steps rely on pure in-place refresh
                 (when (evenp step)
                   (let ((fb (backend-begin-frame be out1)))
                     (frame-buffer-emit-clear fb off-ops #x080A0CFF)
                     (frame-buffer-emit-textured-quad fb off-ops tex
                                                      (float ox 1.0f0) (float oy 1.0f0)
                                                      (float tex-w 1.0f0) (float tex-h 1.0f0))
                     (backend-commit-frame be fb)))
                 ;; Capture on both odd & even steps (including 1, 2, 25, 48, 49) to prove
                 ;; BOTH ping-pong buffers retain all accumulated sub-rect edits bit-exactly.
                 (when (member step '(1 2 10 25 48 49))
                   (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
                     (if (and rgba (= w out-w) (= h out-h))
                         (multiple-value-bind (mismatches first-diff)
                             (compare-captured-rect-exact rgba w ox oy ref tex-w tex-h)
                           (unless (zerop mismatches)
                             (incf checkpoint-failures)
                             (setf last-diff (list :step step :mismatches mismatches :first first-diff))))
                         (progn
                           (incf checkpoint-failures)
                           (setf last-diff (list :step step :capture-failed t))))))))
             (check (format nil "50 consecutive partial region uploads bit-exact across both ping-pong buffers (~D checkpoint failures, ~S)"
                            checkpoint-failures last-diff)
               (zerop checkpoint-failures))))
      (backend-destroy-texture be tex))))

(defun test-retained-scene-zorder-and-lifecycle (be off-ops out1 out-w out-h)
  "Verify retained scene nodes preserve exact painter's-order Z-stacking across
reordering, hide/re-show, resize/move, multi-quad shared textures, mid-stream
texture destroy, and pool soft-cap trimming."
  (let* ((tex-a (backend-create-texture be 64 64))
         (tex-b (backend-create-texture be 64 64))
         (tex-c (backend-create-texture be 64 64))
         (tex-a-alive t)
         (red (make-solid-bgra 64 64 30 30 220 255))
         (green (make-solid-bgra 64 64 30 220 30 255))
         (blue (make-solid-bgra 64 64 220 30 30 255))
         (cyan (make-solid-bgra 16 16 230 230 20 255)))
    (unwind-protect
         (progn
           (sb-sys:with-pinned-objects (red green blue)
             (backend-upload-texture be tex-a 0 0 64 64 (sb-sys:vector-sap red) (* 64 4))
             (backend-upload-texture be tex-b 0 0 64 64 (sb-sys:vector-sap green) (* 64 4))
             (backend-upload-texture be tex-c 0 0 64 64 (sb-sys:vector-sap blue) (* 64 4)))

           ;; Commit 1: rect-1(Yellow) < tex-a(Red) < rect-2(Magenta) < tex-b(Green) < tex-c(Blue)
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x101418FF)
             (frame-buffer-emit-rect fb off-ops 20.0f0 20.0f0 100.0f0 100.0f0
                                     :fill-rgba #xE6D220FF :border-rgba #xFFFFFFFF :border-w 2.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-a 40.0f0 40.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-rect fb off-ops 50.0f0 50.0f0 60.0f0 60.0f0
                                     :fill-rgba #xD228DCFF :border-rgba 0 :border-w 0.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-b 55.0f0 55.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-c 80.0f0 40.0f0 64.0f0 64.0f0)
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "retained scene Commit 1 renders exact interleaved rect/quad Z-order"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 25 25 #xE6 #xD2 #x20)
                    (pixel-rgb-near-p rgba w 45 45 220 30 30)
                    (pixel-rgb-near-p rgba w 52 52 #xD2 #x28 #xDC)
                    (pixel-rgb-near-p rgba w 65 65 30 220 30)
                    (pixel-rgb-near-p rgba w 114 70 30 30 220)
                    (pixel-rgb-near-p rgba w 280 200 #x10 #x14 #x18))))

           ;; Commit 2: reverse Z-order (tex-c < tex-b < rect-2 < tex-a) and hide rect-1
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x101418FF)
             (frame-buffer-emit-textured-quad fb off-ops tex-c 80.0f0 40.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-b 55.0f0 55.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-rect fb off-ops 50.0f0 50.0f0 60.0f0 60.0f0
                                     :fill-rgba #xD228DCFF :border-rgba 0 :border-w 0.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-a 40.0f0 40.0f0 64.0f0 64.0f0)
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "retained scene Commit 2 reverses Z-order & disables hidden rect cleanly"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 25 25 #x10 #x14 #x18)
                    (pixel-rgb-near-p rgba w 65 65 220 30 30)
                    (pixel-rgb-near-p rgba w 106 106 #xD2 #x28 #xDC)
                    (pixel-rgb-near-p rgba w 114 70 30 220 30)
                    (pixel-rgb-near-p rgba w 130 50 30 30 220))))

           ;; Commit 3: hide tex-a & rect-2 (only tex-c < tex-b visible)
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x101418FF)
             (frame-buffer-emit-textured-quad fb off-ops tex-c 80.0f0 40.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-b 55.0f0 55.0f0 64.0f0 64.0f0)
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "retained scene Commit 3 hides removed quads cleanly"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 45 45 #x10 #x14 #x18)
                    (pixel-rgb-near-p rgba w 65 65 30 220 30)
                    (pixel-rgb-near-p rgba w 130 50 30 30 220))))

           ;; Commit 4: re-show tex-a moved & scaled on top
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x101418FF)
             (frame-buffer-emit-textured-quad fb off-ops tex-c 80.0f0 40.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-b 55.0f0 55.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-a 30.0f0 30.0f0 80.0f0 80.0f0)
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "retained scene Commit 4 re-shows moved & scaled quad on top"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 35 35 220 30 30)
                    (pixel-rgb-near-p rgba w 65 65 220 30 30)
                    (pixel-rgb-near-p rgba w 130 50 30 30 220))))

           ;; Commit 5: two quads sharing tex-a + partial upload updates BOTH in-place
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x101418FF)
             (frame-buffer-emit-textured-quad fb off-ops tex-a 10.0f0 10.0f0 64.0f0 64.0f0)
             (frame-buffer-emit-textured-quad fb off-ops tex-a 150.0f0 10.0f0 64.0f0 64.0f0)
             (backend-commit-frame be fb))
           (backend-capture-rgba be out1)
           (sb-sys:with-pinned-objects (cyan)
             (backend-upload-texture be tex-a 16 16 16 16 (sb-sys:vector-sap cyan) (* 16 4)))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "in-place partial upload updates multiple retained quads sharing one texture"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 14 14 220 30 30)
                    (pixel-rgb-near-p rgba w 34 34 20 230 230)
                    (pixel-rgb-near-p rgba w 154 14 220 30 30)
                    (pixel-rgb-near-p rgba w 174 34 20 230 230))))

           ;; Mid-stream texture destroy WITHOUT committing a new frame
           (backend-destroy-texture be tex-a)
           (setf tex-a-alive nil)
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "mid-stream texture destroy disables & detaches retained quads cleanly"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 34 34 #x10 #x14 #x18)
                    (pixel-rgb-near-p rgba w 174 34 #x10 #x14 #x18))))

           ;; Pool growth above soft cap (300 rects > 256) followed by shrink to 1 rect
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x224466FF)
             (dotimes (i 300)
               (frame-buffer-emit-rect fb off-ops
                                       (float (* (mod i 20) 14) 1.0f0)
                                       (float (* (floor i 20) 14) 1.0f0)
                                       10.0f0 10.0f0
                                       :fill-rgba #x40A060FF :border-rgba 0 :border-w 0.0f0))
             (backend-commit-frame be fb))
           (backend-capture-rgba be out1)
           (let ((fb (backend-begin-frame be out1)))
             (frame-buffer-emit-clear fb off-ops #x224466FF)
             (frame-buffer-emit-rect fb off-ops 10.0f0 10.0f0 40.0f0 40.0f0
                                     :fill-rgba #xCC3311FF :border-rgba 0 :border-w 0.0f0)
             (backend-commit-frame be fb))
           (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
             (check "retained rect pool grows past soft cap (300) and trims cleanly back to 1 rect"
               (and rgba (= w out-w) (= h out-h)
                    (pixel-rgb-near-p rgba w 20 20 #xCC #x33 #x11)
                    (pixel-rgb-near-p rgba w 200 200 #x22 #x44 #x66)))))
      (when tex-a-alive (backend-destroy-texture be tex-a))
      (backend-destroy-texture be tex-b)
      (backend-destroy-texture be tex-c))))

(defun test-wlroots-hal ()
  (load-hal-library "build/libhal_wlroots.so")
  (let ((layout (verify-hal-abi)))
    (check "libhal_wlroots.so ABI version & sizes unchanged"
      (and (= (generix.hal::hal-layout-abi-version layout) 1)
           (= (generix.hal::hal-layout-event-size layout) 64)
           (= (generix.hal::hal-layout-op-size layout) 64))))

  (let ((old-out-env (uiop:getenv "GENERIX_HEADLESS_OUTPUTS")))
    (unwind-protect
         (progn
           (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" "2" 1)
           (let* ((out-w 320)
                  (out-h 280)
                  (be (make-c-hal-backend :nested-p nil :headless-p t :width out-w :height out-h :refresh-hz 60))
                  (off-ops 0))
             (unwind-protect
                  (progn
                    (setf off-ops (backend-fbuf-off-ops be))
                    (backend-start be)
                    ;; Drain initial output-added events
                    (let ((outputs '())
                          (deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                      (loop while (and (< (length outputs) 2)
                                       (< (get-internal-real-time) deadline))
                            do (backend-wait-events be 20)
                               (backend-drain-events
                                be
                                (lambda (ev strings)
                                  (declare (ignore strings))
                                  (when (= (event-kind ev) +hal-ev-output-added+)
                                    (push (event-target ev) outputs)))))
                      (setf outputs (nreverse outputs))
                      (check "two headless outputs added" (= (length outputs) 2))

                      ;; Idle sleep verification: no 60 Hz HAL_EV_FRAME_TICK wakeups
                      (backend-drain-events be (lambda (ev s) (declare (ignore ev s))))
                      (let* ((t0 (get-internal-real-time))
                             (rc (backend-wait-events be 80))
                             (elapsed-ms (round (* 1000 (- (get-internal-real-time) t0))
                                                internal-time-units-per-second)))
                        (check (format nil "idle backend-wait-events(80ms) sleeps cleanly without frame-tick wakeups (rc=~D, ~Dms)"
                                       rc elapsed-ms)
                          (and (= rc 0) (>= elapsed-ms 55))))

                      ;; Clipboard fast-path round-trip (UTF-8 & binary MIME)
                      (let ((utf8 "Generix λ clipboard — 12345")
                            (bin (make-array 512 :element-type '(unsigned-byte 8))))
                        (dotimes (i 512) (setf (aref bin i) (mod (* i 73) 256)))
                        (backend-clipboard-set be utf8)
                        (check "backend-clipboard-set/get fast-path UTF-8 parity"
                          (string= (backend-clipboard-get be) utf8))
                        (backend-clipboard-set be "")
                        (check "backend-clipboard-set empty clears text"
                          (null (backend-clipboard-get be)))
                        (backend-clipboard-set-data be "application/octet-stream" bin)
                        (check "backend-clipboard-set/get-data fast-path binary parity"
                          (equalp (backend-clipboard-get-data be "application/octet-stream") bin)))

                      ;; MAX_TEXTURES = 512: allocate 200 live textures simultaneously (> old 128 cap)
                      (let ((handles (loop repeat 200 collect (backend-create-texture be 16 16))))
                        (unwind-protect
                             (check "200 simultaneous textures allocated (MAX_TEXTURES >= 512)"
                               (and (= (length handles) 200)
                                    (every (lambda (h) (/= h +hal-handle-null+)) handles)
                                    (= (length (remove-duplicates handles)) 200)))
                          (dolist (h handles)
                            (when (/= h +hal-handle-null+)
                              (backend-destroy-texture be h)))))

                      ;; Partial hal_texture_upload_region in-place update (WITHOUT committing a new frame!)
                      (let* ((tex (backend-create-texture be 64 64))
                             (blue (make-solid-bgra 64 64 200 40 20 255))
                             (green (make-solid-bgra 16 16 30 220 50 255))
                             (out1 (first outputs))
                             (out2 (second outputs)))
                        (unwind-protect
                             (progn
                               (sb-sys:with-pinned-objects (blue)
                                 (backend-upload-texture be tex 0 0 64 64 (sb-sys:vector-sap blue) (* 64 4)))
                               (let ((fb (backend-begin-frame be out1)))
                                 (frame-buffer-emit-clear fb off-ops #x101418FF)
                                 (frame-buffer-emit-textured-quad fb off-ops tex 16.0f0 16.0f0 64.0f0 64.0f0)
                                 (backend-commit-frame be fb))
                               (sleep 0.04)
                               (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
                                 (check "initial full texture upload rendered cleanly"
                                   (and rgba (= w out-w) (= h out-h)
                                        (pixel-rgb-near-p rgba w 20 20 20 40 200)
                                        (pixel-rgb-near-p rgba w 48 48 20 40 200))))
                               ;; Upload ONLY 16x16 sub-rect at (24,24) -> screen (40..55, 40..55), NO commit!
                               (let ((commits-before (backend-commit-count be)))
                                 (sb-sys:with-pinned-objects (green)
                                   (backend-upload-texture be tex 24 24 16 16 (sb-sys:vector-sap green) (* 16 4)))
                                 (sleep 0.04)
                                 (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
                                   (check "partial upload updates scene buffer in-place with sub-rect damage (no frame commit)"
                                     (and rgba (= w out-w) (= h out-h)
                                          (= (backend-commit-count be) commits-before)
                                          (pixel-rgb-near-p rgba w 48 48 50 220 30)
                                          (pixel-rgb-near-p rgba w 20 20 20 40 200)))))
                               ;; Multi-output capture on secondary output (Item 6)
                               (let ((t0 (get-internal-real-time)))
                                 (multiple-value-bind (rgba2 w2 h2) (backend-capture-rgba be out2)
                                   (let ((ms (round (* 1000 (- (get-internal-real-time) t0))
                                                    internal-time-units-per-second)))
                                     (check (format nil "secondary output capture succeeds promptly (~Dms, ~Dx~D)"
                                                    ms w2 h2)
                                       (and rgba2 (= w2 out-w) (= h2 out-h) (< ms 1000)))))))
                          (backend-destroy-texture be tex)))

                      ;; Wave 5B: 50 consecutive partial region uploads on 256x256 ping-pong buffers
                      (test-pingpong-subrect-uploads be off-ops (first outputs) out-w out-h)

                      ;; Wave 5B: Retained scene nodes Z-order, hide/show, shared-tex & destroy
                      (test-retained-scene-zorder-and-lifecycle be off-ops (first outputs) out-w out-h)

                      ;; Back-to-back frame-swap concurrency stress test (Item 1)
                      (let ((out1 (first outputs)))
                        (dotimes (iter 200)
                          (let ((fb (backend-begin-frame be out1)))
                            (frame-buffer-emit-clear fb off-ops (if (evenp iter) #x102030FF #x302010FF))
                            (dotimes (r 20)
                              (frame-buffer-emit-rect fb off-ops
                                                      (float (* r 12) 1.0f0) (float (* r 8) 1.0f0)
                                                      24.0f0 24.0f0
                                                      :fill-rgba #x406080FF :border-rgba #x90A0B0FF :border-w 1.0f0))
                            (backend-commit-frame be fb)))
                        ;; Final sentinel clear
                        (let ((fb (backend-begin-frame be out1)))
                          (frame-buffer-emit-clear fb off-ops #x285078FF)
                          (backend-commit-frame be fb))
                        (sleep 0.05)
                        (multiple-value-bind (rgba w h) (backend-capture-rgba be out1)
                          (check "200 back-to-back frame commits complete race-free and render final sentinel"
                            (and rgba (= w out-w) (= h out-h)
                                 (pixel-rgb-near-p rgba w 160 120 #x28 #x50 #x78)))))))
               (destroy-c-hal-backend be))))
      (if old-out-env
          (sb-posix:setenv "GENERIX_HEADLESS_OUTPUTS" old-out-env 1)
          (sb-posix:unsetenv "GENERIX_HEADLESS_OUTPUTS")))))

(with-checks ("Wave 3B: Perf C HAL & FFI")
  (test-keymap-fast-lookup)
  (test-setting-observer-dedup)
  (test-ring-decode-utf8)
  (test-wlroots-hal))
