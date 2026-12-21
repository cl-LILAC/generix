(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.terminal-viewport-tests
  (:use #:cl #:generix.ui #:generix.protocol #:generix.canvas #:generix.theme
        #:generix.terminal #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench)
                    (#:term #:generix.terminal)))
(in-package #:generix.terminal-viewport-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun bgra-pixel-at (canvas px py)
  (let* ((stride (canvas-stride canvas))
         (sap (canvas-sap canvas))
         (off (+ (* py stride) (* px 4))))
    (logior (ash (sb-sys:sap-ref-8 sap (+ off 2)) 16)
            (ash (sb-sys:sap-ref-8 sap (+ off 1)) 8)
            (sb-sys:sap-ref-8 sap off))))

(defun row-has-non-bg-pixels-p (canvas ix0 iy0 iw ih bg-rgb row ch)
  "Return T if physical row ROW inside [iy0, iy0+ih) painted any pixel differing from BG-RGB."
  (let* ((ry0 (+ iy0 (* row ch)))
         (ry1 (min (+ iy0 ih) (+ ry0 ch)))
         (rx0 ix0)
         (rx1 (+ ix0 iw)))
    (when (and (>= ry0 iy0) (< ry0 ry1))
      (loop for py from ry0 below ry1 do
        (loop for px from rx0 below rx1 do
          (when (/= (bgra-pixel-at canvas px py) bg-rgb)
            (return-from row-has-non-bg-pixels-p t)))))
    nil))

(defun await-pred (fn &key (timeout-sec 3.0))
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-sec internal-time-units-per-second)))))
    (loop
      (when (funcall fn) (return t))
      (when (>= (get-internal-real-time) deadline) (return nil))
      (sleep 0.01))))

(with-checks ("Terminal Viewport HiDPI & Layout Geometry")
  (unless (terminal-library-available-p)
    (error "build/libgenerix_term.so not available"))
  (ensure-fonts-loaded)

  ;; 1. Physical-fit invariant across scales (1x, 1.25x, 1.5x, 1.75x, 2x),
  ;;    font sizes (9..24), odd/even viewport dimensions, and non-zero window origins.
  (let ((scales '(65536 81920 98304 114688 131072))
        (sizes  '(9 11 12 13 14 15 16 18 20 24))
        (geoms  '((0 0 640 360)
                  (17 29 836 698)
                  (13 31 513 417)
                  (24 45 1021 773)
                  (5 27 420 240)))
        (theme (active-theme))
        (fit-ok t)
        (maximal-ok t)
        (failure-detail nil))
    (dolist (sfp scales)
      (dolist (g geoms)
        (destructuring-bind (ox oy vw vh) g
          (let* ((cw-canvas (+ ox vw 16))
                 (ch-canvas (+ oy vh 16))
                 (canvas (make-rgba-canvas cw-canvas ch-canvas :scale-fp sfp)))
            (unwind-protect
                 (dolist (px sizes)
                   (let* ((view (make-instance 'ui-terminal-view :font-size px))
                          (root (make-instance 'ui-root :children (list view))))
                     (unwind-protect
                          (progn
                            (setf (generix.ui::root-origin-x root) ox
                                  (generix.ui::root-origin-y root) oy)
                            (ui-layout root 0 0 vw vh)
                            (ui-render root canvas theme root)
                            (multiple-value-bind (ix0 iy0 ix1 iy1 iw ih)
                                (term::%term-interior-physical-bounds ox oy vw vh sfp)
                              (declare (ignore ix0 iy0 ix1 iy1))
                              (let* ((rows (terminal-rows view))
                                     (cols (terminal-cols view))
                                     (pcw (term::%term-phys-cell-w view))
                                     (pch (term::%term-phys-cell-h view)))
                                (when (and (>= ih (* 4 pch)) (>= iw (* 10 pcw)))
                                  (unless (and (<= (* rows pch) ih)
                                               (<= (* cols pcw) iw))
                                    (setf fit-ok nil
                                          failure-detail
                                          (list :overflow sfp px g rows pch ih cols pcw iw)))
                                  (unless (and (> (* (1+ rows) pch) ih)
                                               (> (* (1+ cols) pcw) iw))
                                    (setf maximal-ok nil
                                          failure-detail
                                          (list :underfit sfp px g rows pch ih cols pcw iw)))))))
                       (terminal-destroy view))))
              (destroy-rgba-canvas canvas))))))
    (check (format nil "Physical-fit invariant rows*ch<=ih and cols*cw<=iw across all scales/fonts/geoms (~S)" failure-detail)
      fit-ok)
    (check (format nil "Grid uses maximal fitting rows/cols without wasting full cells (~S)" failure-detail)
      maximal-ok))

  ;; 2. Visual pixel proof: last row (rows - 1) paints completely inside [iy0, iy0+ih) at 1x..2x
  (let ((scales '(65536 81920 98304 114688 131072))
        (theme (active-theme))
        (all-visible t))
    (dolist (sfp scales)
      (let* ((ox 13) (oy 29) (vw 720) (vh 517)
             (canvas (make-rgba-canvas (+ ox vw 16) (+ oy vh 16) :scale-fp sfp))
             (view (make-instance 'ui-terminal-view :font-size 13))
             (root (make-instance 'ui-root :children (list view))))
        (unwind-protect
             (progn
               (setf (generix.ui::root-origin-x root) ox
                     (generix.ui::root-origin-y root) oy)
               (ui-layout root 0 0 vw vh)
               (ui-focus root view)
               ;; First render syncs HiDPI geometry
               (ui-render root canvas theme root)
               (let* ((rows (terminal-rows view))
                      (pch (term::%term-phys-cell-h view))
                      (bg-rgb (term::%rgba->rgb (theme-well-base theme))))
                 ;; Move cursor to the very last row (1-indexed) and write a prompt line
                 (terminal-feed view (format nil "~C[2J~C[~D;1Hλ> bottom-prompt-visible"
                                             #\Escape #\Escape rows))
                 (ui-render root canvas theme root)
                 (multiple-value-bind (ix0 iy0 ix1 iy1 iw ih)
                     (term::%term-interior-physical-bounds ox oy vw vh sfp)
                   (declare (ignore ix1 iy1))
                   (unless (and (<= (* rows pch) ih)
                                (row-has-non-bg-pixels-p canvas ix0 iy0 iw ih bg-rgb (1- rows) pch))
                     (setf all-visible nil)))))
          (terminal-destroy view)
          (destroy-rgba-canvas canvas))))
    (check "Bottom row (rows - 1) prompt renders visibly inside physical interior at 1x, 1.25x, 1.5x, 1.75x, 2x"
      all-visible))

  ;; 3. HiDPI pointer hit-testing (%point->cell) aligns with rendered physical grid
  (let ((scales '(65536 81920 98304 114688 131072))
        (theme (active-theme))
        (hit-ok t))
    (dolist (sfp scales)
      (let* ((ox 11) (oy 31) (vw 680) (vh 490)
             (canvas (make-rgba-canvas (+ ox vw 16) (+ oy vh 16) :scale-fp sfp))
             (view (make-instance 'ui-terminal-view :font-size 15))
             (root (make-instance 'ui-root :children (list view))))
        (unwind-protect
             (progn
               (setf (generix.ui::root-origin-x root) ox
                     (generix.ui::root-origin-y root) oy)
               (ui-layout root 0 0 vw vh)
               (ui-render root canvas theme root)
               (let* ((rows (terminal-rows view))
                      (cols (terminal-cols view))
                      (pcw (term::%term-phys-cell-w view))
                      (pch (term::%term-phys-cell-h view))
                      (scale (/ (float sfp 1.0d0) 65536.0d0)))
                 (dolist (target (list (cons 0 0)
                                       (cons (floor rows 2) (floor cols 2))
                                       (cons (1- rows) (1- cols))))
                   (let* ((tr (car target))
                          (tc (cdr target))
                          (lx (round (+ 4.0d0 (/ (+ (* tc pcw) (* 0.5d0 pcw)) scale))))
                          (ly (round (+ 4.0d0 (/ (+ (* tr pch) (* 0.5d0 pch)) scale)))))
                     (multiple-value-bind (gr gc) (term::%point->cell view lx ly)
                       (unless (and (= gr tr) (= gc tc))
                         (setf hit-ok nil)))))))
          (terminal-destroy view)
          (destroy-rgba-canvas canvas))))
    (check "Pointer hit-testing (%point->cell) maps top/middle/bottom cells accurately across 1x..2x"
      hit-ok))

  ;; 4. Live scale switch & font zoom keep physical-fit invariant without stale geometry
  (let* ((theme (active-theme))
         (c1 (make-rgba-canvas 900 700 :scale-fp 65536))
         (c15 (make-rgba-canvas 900 700 :scale-fp 98304))
         (c175 (make-rgba-canvas 900 700 :scale-fp 114688))
         (view (make-instance 'ui-terminal-view :font-size 13))
         (root (make-instance 'ui-root :children (list view))))
    (unwind-protect
         (flet ((fits-p (sfp)
                  (multiple-value-bind (ix0 iy0 ix1 iy1 iw ih)
                      (term::%term-interior-physical-bounds 0 0 840 620 sfp)
                    (declare (ignore ix0 iy0 ix1 iy1))
                    (and (<= (* (terminal-rows view) (term::%term-phys-cell-h view)) ih)
                         (<= (* (terminal-cols view) (term::%term-phys-cell-w view)) iw)))))
           (ui-layout root 0 0 840 620)
           (ui-render root c1 theme root)
           (let ((ok1 (fits-p 65536)))
             (ui-render root c15 theme root)
             (let ((ok15 (fits-p 98304)))
               (terminal-zoom-in view 3)
               (ui-render root c15 theme root)
               (let ((ok15-zoom (fits-p 98304)))
                 (ui-render root c175 theme root)
                 (let ((ok175 (fits-p 114688)))
                   (terminal-zoom-reset view)
                   (ui-render root c1 theme root)
                   (check "Dynamic scale transitions (1x -> 1.5x -> zoom -> 1.75x -> 1x) preserve physical-fit"
                     (and ok1 ok15 ok15-zoom ok175 (fits-p 65536))))))))
      (terminal-destroy view)
      (destroy-rgba-canvas c1)
      (destroy-rgba-canvas c15)
      (destroy-rgba-canvas c175)))

  ;; 5. Workbench spawn-before-layout fix: PTY spawns with real laid-out geometry (NOT 80x24)
  ;;    and status bar info label stays synchronized across layout & resize.
  (let* ((app (make-instance 'wb:workbench-app))
         (root (ui-app-root app)))
    (unwind-protect
         (progn
           (ui-layout root 0 0 1280 800)
           (wb:select-mode app :lisp-shell)
           (let* ((host (wb::%get-term-host app :lisp-shell))
                  (view (wb::active-terminal-view app :lisp-shell))
                  (info (wb::term-host-info-label host))
                  (expected-dims (format nil "~Dx~D" (terminal-cols view) (terminal-rows view))))
             (check "Switching to :lisp-shell lays out terminal BEFORE spawning (not 80x24) and updates info label"
               (and (> (ui-w view) 100)
                    (> (ui-h view) 100)
                    (/= (terminal-rows view) 24)
                    (not (null (search expected-dims (ui-label-text info))))))
             ;; Spawn a real PTY tab running `stty size` and verify it sees the laid-out size immediately
             (let* ((tab (wb::add-terminal-tab host
                           :argv '("/bin/sh" "-c" "stty size")
                           :label "stty-check"))
                    (tv (wb::term-tab-view tab))
                    (want-stty (format nil "~D ~D" (terminal-rows tv) (terminal-cols tv))))
               (let ((matched (await-pred (lambda ()
                                            (terminal-poll tv)
                                            (not (null (search want-stty (terminal-screen-text tv)))))
                                          :timeout-sec 3.0)))
                 (check (format nil "Spawned PTY `stty size` matches laid-out geometry (~A)" want-stty)
                   matched)))
             ;; Resize Workbench window and verify terminal + status bar info update
             (ui-layout root 0 0 1020 560)
             (let* ((active (wb::active-terminal-view app :lisp-shell))
                    (resized-dims (format nil "~Dx~D" (terminal-cols active) (terminal-rows active))))
               (check "Window resize updates terminal grid and status-bar dimensions"
                 (and (< (terminal-rows active) 40)
                      (not (null (search resized-dims (ui-label-text info)))))))))
      (wb::close-all-terminals app)))

  ;; 6. Strict 0 B steady-state idle allocation in ui-render (both 1x and 1.5x HiDPI) and terminal-poll
  (dolist (entry (list (cons "1.0x" 65536) (cons "1.5x" 98304)))
    (let* ((label (car entry))
           (sfp (cdr entry))
           (theme (active-theme))
           (canvas (make-rgba-canvas 720 480 :scale-fp sfp))
           (view (make-instance 'ui-terminal-view :font-size 13))
           (root (make-instance 'ui-root :children (list view))))
      (unwind-protect
           (progn
             (ui-layout root 0 0 700 460)
             (ui-focus root view)
             (terminal-feed view "λ> steady-state allocation check")
             ;; Warm up caches & font tables
             (dotimes (i 3) (ui-render root canvas theme root))
             (sb-ext:gc :full t)
             (let ((before (settled-heap-bytes)))
               (dotimes (i 64)
                 (ui-render root canvas theme root))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (check (format nil "64 steady-state ui-render frames at ~A: ~D B" label bytes)
                   (zerop bytes))))
             (sb-ext:gc :full t)
             (let ((before (settled-heap-bytes)))
               (dotimes (i 4096)
                 (terminal-poll view))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (check (format nil "4096 idle terminal-poll ticks at ~A: ~D B" label bytes)
                   (zerop bytes)))))
        (terminal-destroy view)
        (destroy-rgba-canvas canvas))))

  ;; 7. Every exported symbol in :generix.terminal and :generix.workbench carries a docstring
  (check "audit-exported-docstrings passes cleanly for :generix.terminal and :generix.workbench"
    (null (wb:audit-exported-docstrings '(:generix.terminal :generix.workbench)))))
