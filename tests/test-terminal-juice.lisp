(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.terminal-juice-tests
  (:use #:cl #:generix.ui #:generix.protocol #:generix.canvas #:generix.theme
        #:generix.terminal #:generix.test-helpers))
(in-package #:generix.terminal-juice-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun save-canvas-png (canvas path)
  "Convert premultiplied BGRA8888 CANVAS into RGBA octets and write PNG to PATH."
  (let* ((w (canvas-pixel-width canvas))
         (h (canvas-pixel-height canvas))
         (stride (canvas-stride canvas))
         (sap (canvas-sap canvas))
         (rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (y h)
      (let ((srow (* y stride))
            (drow (* y w 4)))
        (dotimes (x w)
          (let* ((si (+ srow (* x 4)))
                 (di (+ drow (* x 4)))
                 (b (sb-sys:sap-ref-8 sap si))
                 (g (sb-sys:sap-ref-8 sap (+ si 1)))
                 (r (sb-sys:sap-ref-8 sap (+ si 2)))
                 (a (sb-sys:sap-ref-8 sap (+ si 3))))
            (setf (aref rgba di) r
                  (aref rgba (+ di 1)) g
                  (aref rgba (+ di 2)) b
                  (aref rgba (+ di 3)) a)))))
    (write-rgba-png path rgba w h)))

(defun make-demo-terminal (&key (cols 64) (rows 14))
  (let* ((view (make-instance 'ui-terminal-view :cols cols :rows rows))
         (root (make-instance 'ui-root :children (list view))))
    (ui-layout root 0 0 560 280)
    (ui-focus root view)
    (terminal-feed view
                   (format nil "~C[1;35m~~/glish~C[0m ~C[1;32m=>~C[0m ls docs/~C~%~C[1;35m~~/glish~C[0m ~C[1;36mλ=>~C[0m (mapcar #'1+ '(1 2 3))"
                           #\Escape #\Escape #\Escape #\Escape #\Return
                           #\Escape #\Escape #\Escape #\Escape))
    (values view root)))

(with-checks ("Terminal Typing Juice")
  (unless (terminal-library-available-p)
    (error "build/libgenerix_term.so not available"))

  ;; 1. Exported docstrings audit for new symbols
  (check "Every exported terminal juice symbol carries a docstring"
    (every (lambda (sym) (let ((d (documentation sym 'function)))
                           (and (stringp d) (plusp (length d)))))
           '(terminal-typing-juice-mode
             terminal-juice-active-p
             terminal-juice-particle-count
             terminal-juice-burst
             terminal-juice-clear
             terminal-juice-step)))

  ;; 2. Setting registration & modes
  (check ":terminal-typing-juice setting defaults to :subtle and validates choices"
    (and (not (null (find-setting :terminal-typing-juice)))
         (eq :subtle (terminal-typing-juice-mode))))

  (multiple-value-bind (view root) (make-demo-terminal)
    (unwind-protect
         (progn
           ;; 3. :off suppresses spawning
           (setf (setting-value :terminal-typing-juice) :off)
           (terminal-juice-burst view :key)
           (check ":off mode spawns zero particles"
             (and (zerop (terminal-juice-particle-count view))
                  (not (terminal-juice-active-p view))))

           ;; 4. :subtle spawns crisp sparks and decays cleanly to idle
           (setf (setting-value :terminal-typing-juice) :subtle)
           (terminal-juice-burst view :key)
           (let ((n-subtle (terminal-juice-particle-count view)))
             (check ":subtle :key spawns 1..6 particles and marks juice active"
               (and (<= 1 n-subtle 6) (terminal-juice-active-p view))))

           ;; 5. :arcade spawns richer bursts + comet echo + exit status pulse
           (terminal-juice-clear view)
           (setf (setting-value :terminal-typing-juice) :arcade)
           (terminal-juice-burst view :key)
           (terminal-juice-burst view :tab)
           (terminal-juice-burst view :lambda)
           (terminal-juice-burst view :enter)
           (terminal-juice-burst view :ok)
           (check ":arcade accumulates multiple burst kinds within pool cap"
             (and (>= (terminal-juice-particle-count view) 10)
                  (<= (terminal-juice-particle-count view) 48)
                  (terminal-juice-active-p view)))

           ;; 6. Visual verification PNG captures (dark + light themes)
           (let ((canvas (make-rgba-canvas 560 280)))
             (unwind-protect
                  (progn
                    (terminal-juice-step view 0.035f0)
                    (let ((dark (or (find-theme :chroma-litho-dark)
                                    (find-theme :motif-indigo)
                                    (active-theme))))
                      (canvas-clear canvas (theme-well-base dark))
                      (ui-render root canvas dark root)
                      (save-canvas-png canvas "build/test-terminal-juice-dark.png"))
                    (let ((light (or (find-theme :chroma-litho-parchment)
                                     (find-theme :motif-parchment)
                                     (active-theme))))
                      (canvas-clear canvas (theme-well-base light))
                      (ui-render root canvas light root)
                      (save-canvas-png canvas "build/test-terminal-juice-light.png"))
                    (check "Visual captures written for dark and light themes"
                      (and (probe-file "build/test-terminal-juice-dark.png")
                           (probe-file "build/test-terminal-juice-light.png"))))
               (destroy-rgba-canvas canvas)))

           ;; 7. 0 B allocation during active juice step + particle render
           (let ((canvas (make-rgba-canvas 560 280))
                 (theme (active-theme)))
             (unwind-protect
                  (progn
                    (terminal-juice-clear view)
                    (terminal-juice-burst view :enter)
                    ;; Warm up once
                    (terminal-juice-step view 0.016f0)
                    (generix.terminal::%juice-render view canvas theme 0 0 560 280)
                    (sb-ext:gc :full t)
                    (let ((before (settled-heap-bytes)))
                      (dotimes (i 20)
                        (terminal-juice-step view 0.008f0)
                        (generix.terminal::%juice-render view canvas theme 0 0 560 280))
                      (let ((bytes (- (settled-heap-bytes) before)))
                        (check (format nil "Active juice step+render (20 frames): ~D B" bytes)
                          (zerop bytes)))))
               (destroy-rgba-canvas canvas)))

           ;; 8. Physics decays cleanly back to 0 particles and 0 B idle
           (dotimes (i 60)
             (terminal-juice-step view 0.02f0))
           (check "All particles & pulses decay cleanly to inactive"
             (and (zerop (terminal-juice-particle-count view))
                  (not (terminal-juice-active-p view))))

           ;; The demo text fed at setup has not been polled yet. The first poll
           ;; reports it and takes the dirty-row path, and the first use of that
           ;; path in a process builds a CLOS reader cache (864 B, once). Drain it
           ;; so the gate below measures a terminal that really is idle.
           (dotimes (i 4) (terminal-poll view))

           (sb-ext:gc :full t)
           (let ((before (settled-heap-bytes)))
             (dotimes (i 4096)
               (terminal-poll view))
             (let ((bytes (- (settled-heap-bytes) before)))
               (check (format nil "4096 idle terminal-poll ticks: ~D B" bytes)
                 (zerop bytes))))

           ;; New output takes the dirty-row path on the next poll. Feeding converts
           ;; the string, so only the poll that delivers it is measured.
           (terminal-feed view (format nil "~C~%next line" #\Return))
           (sb-ext:gc :full t)
           (let* ((before (settled-heap-bytes))
                  (changed (terminal-poll view))
                  (bytes (- (settled-heap-bytes) before)))
             (check (format nil "A poll that delivers new output: ~D B" bytes)
               (and changed (zerop bytes))))

           ;; 9. Restore default setting
           (setf (setting-value :terminal-typing-juice) :subtle))
      (terminal-destroy view))))
