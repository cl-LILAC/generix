;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-ui-primitives.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ui-primitives-test
  (:use #:cl #:generix.theme #:generix.canvas #:generix.ui #:generix.test-helpers))
(in-package #:generix.ui-primitives-test)

(defmacro check (name form) `(run-check ,name ,form))

(defun contrast-ratio (fg bg)
  (let* ((l1 (rgba-relative-luminance fg))
         (l2 (rgba-relative-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05d0) (+ lo 0.05d0))))

(defun pixel-at (canvas x y)
  (let* ((w (canvas-width canvas))
         (sap (canvas-sap canvas))
         (off (* 4 (+ x (* y w))))
         (b (sb-sys:sap-ref-8 sap off))
         (g (sb-sys:sap-ref-8 sap (+ off 1)))
         (r (sb-sys:sap-ref-8 sap (+ off 2)))
         (a (sb-sys:sap-ref-8 sap (+ off 3))))
    (logior (ash r 24) (ash g 16) (ash b 8) a)))

(format t "~%=== Generix Wave U1 + U2 UI Primitives & Theme Contrast Tests ===~%")

;;; 1. Surface-aware Theme Tokens across ALL 7 bundled themes
(let ((themes '(:motif-crimson :motif-indigo :motif-broica :motif-obsidian
                :motif-parchment :genera-beos :amiga-wb3)))
  (check "mix-rgba interpolates endpoints and midpoint"
         (and (= (mix-rgba #x102030FF #x506070FF 0.0) #x102030FF)
              (= (mix-rgba #x102030FF #x506070FF 1.0) #x506070FF)
              (= (mix-rgba #x000000FF #xFFFFFFFF 0.5) #x808080FF)))

  (dolist (tid themes)
    (let* ((th (find-theme tid))
           (chrome-bg (bevel-ramp-base (theme-chrome-ramp th)))
           (well-bg (theme-well-base th)))
      (check (format nil "theme ~A well semantic contrast >= 3.0" tid)
             (every (lambda (role)
                      (>= (contrast-ratio (theme-semantic-fg th role :surface :well) well-bg) 3.0d0))
                    '(nil :ok :warn :err :accent :muted)))
      (check (format nil "theme ~A chrome semantic contrast >= 3.0" tid)
             (every (lambda (role)
                      (>= (contrast-ratio (theme-semantic-fg th role :surface :chrome) chrome-bg) 3.0d0))
                    '(nil :ok :warn :err :accent :muted)))
      (check (format nil "theme ~A pill tinted bg auto-contrast >= 4.5" tid)
             (every (lambda (bg)
                      (>= (contrast-ratio (auto-contrast-fg bg) bg) 4.5d0))
                    (list (theme-ok-bg th) (theme-warn-bg th) (theme-err-bg th))))
      (check (format nil "theme ~A ANSI palette has 16 colors" tid)
             (= 16 (length (theme-ansi-palette th)))))))

;;; 2. Canvas Line & Disc Primitives
(let ((c (make-rgba-canvas 64 64)))
  (unwind-protect
       (progn
         (canvas-clear c #x000000FF)
         (canvas-draw-line c 4 4 20 20 #xFF0000FF)
         (canvas-fill-disc c 40 40 6 #x00FF00FF)
         (check "canvas-draw-line draws endpoints and diagonal"
                (and (= (pixel-at c 4 4) #xFF0000FF)
                     (= (pixel-at c 12 12) #xFF0000FF)
                     (= (pixel-at c 20 20) #xFF0000FF)))
         (check "canvas-fill-disc fills center and leaves outside clear"
                (and (= (pixel-at c 40 40) #x00FF00FF)
                     (= (pixel-at c 45 40) #x00FF00FF)
                     (= (pixel-at c 55 40) #x000000FF)))
         (canvas-draw-line c -10 -10 80 80 #x0000FFFF)
         (canvas-fill-disc c -2 -2 5 #x0000FFFF)
         (check "canvas-draw-line and canvas-fill-disc clip cleanly out of bounds"
                (= (pixel-at c 0 0) #x0000FFFF)))
    (destroy-rgba-canvas c)))

;;; 3. Surface-aware theme-role-color & *ui-well-context-p*
(let ((th (find-theme :motif-crimson)))
  (check "theme-role-color respects *ui-well-context-p*"
         (let ((*ui-well-context-p* nil))
           (let ((chrome-col (theme-role-color th :ok)))
             (let ((*ui-well-context-p* t))
               (let ((well-col (theme-role-color th :ok)))
                 (and (= chrome-col (theme-chrome-ok-fg th))
                      (= well-col (theme-ok-fg th))
                      (/= chrome-col well-col))))))))

;;; 4. Wave U1 Upgraded Widgets
(let* ((clicked 0)
       (active-flag nil)
       (btn (make-instance 'ui-button :id :b1 :label "Run" :hint "Run buffer"
                           :active-fn (lambda () active-flag)
                           :on-click (lambda () (incf clicked))))
       (tab-events nil)
       (veto nil)
       (tabs (make-instance 'ui-tab-view :id :tabs
                            :before-change (lambda (n old new)
                                             (declare (ignore n old new))
                                             (not veto))
                            :on-change (lambda (n old new)
                                         (declare (ignore n))
                                         (push (list old new) tab-events))
                            :children (list (ui-lbl "Tab 0" :id :t0)
                                            (ui-lbl "Tab 1" :id :t1))))
       (split (make-instance 'ui-split-pane :id :split :orientation :horizontal
                             :ratio 0.25 :preserve-ratio-p t :collapse-side :second
                             :children (list (ui-lbl "Left" :id :s0)
                                             (ui-lbl "Right" :id :s1))))
       (input-log nil)
       (inp (make-instance 'ui-text-input :id :inp :value "hello"
                           :on-change (lambda (n v) (declare (ignore n)) (push v input-log))))
       (slider-commits nil)
       (sld (make-instance 'ui-slider :id :sld :min 0 :max 100 :value 20
                           :on-commit (lambda (n v) (declare (ignore n)) (push v slider-commits))))
       (tbl (make-instance 'ui-table :id :tbl :fit-viewport-p t :min-w 100
                           :headers '("Name" "Long Description Column")
                           :rows '((:a "Alpha" "Very long description string that would exceed 100px"))))
       (root (make-instance 'ui-root :children (list (ui-col :id :top btn tabs split inp sld tbl)))))
  (ui-measure root 400 300)
  (ui-layout root 0 0 400 300)

  (check "ui-find-node locates nested widgets by id"
         (and (eq btn (ui-find-node root :b1))
              (eq tabs (ui-find-node root :tabs))
              (eq (ui-find-node root :s1) (second (ui-children split)))))

  (check "ui-button :hint integrates with ui-mouse-doc and :on-click fires"
         (progn
           (generix.ui::activate btn)
           (and (= clicked 1)
                (string= "Run buffer" (nth-value 1 (ui-mouse-doc btn))))))

  (check "ui-tab-view :before-change can veto and :on-change fires on commit"
         (progn
           (setf veto t)
           (setf (ui-selected-index tabs) 1)
           (let ((stayed-zero (= (ui-selected-index tabs) 0)))
             (setf veto nil)
             (setf (ui-selected-index tabs) 1)
             (and stayed-zero
                  (= (ui-selected-index tabs) 1)
                  (equal (first tab-events) '(0 1))))))

  (check "ui-split-pane :ratio & :preserve-ratio-p track container width and :collapse-side works"
         (progn
           (ui-layout split 0 0 408 100)
           (let ((sash1 (ui-sash-position split)))
             (ui-layout split 0 0 808 100)
             (let ((sash2 (ui-sash-position split)))
               (setf (split-collapsed-p split) t)
               (ui-layout split 0 0 808 100)
               (and (= sash1 100)
                    (= sash2 200)
                    (eq (ui-split-orientation split) :horizontal)
                    (equal (ui-active-children split) (list (first (ui-children split)))))))))

  (check "ui-text-input :on-change, ui-text-set-caret, ui-text-insert work"
         (progn
           (ui-text-set-caret inp 5)
           (ui-text-insert inp " world")
           (and (string= (ui-value inp) "hello world")
                (string= (first input-log) "hello world"))))

  (check "ui-slider :on-commit fires on keyboard step"
         (progn
           (ui-handle-key sld 0 #xff53 0 1)
           (and (= (ui-value sld) 21)
                (equal (first slider-commits) 21))))

  (check "ui-table :fit-viewport-p clamps preferred width to min-w"
         (= (nth-value 0 (ui-measure tbl 500 200)) 100)))

;;; 5. Wave U2 Promoted Primitives & Compact Builder DSL
(let* ((seg-changes nil)
       (cyc-changes nil)
       (btn-clicks 0)
       (badge-well (make-instance 'ui-badge :id :bw :caption "READY" :surface :sunken-well
                                  :color-role :ok :led-role :ok :hint "System ready"))
       (badge-pill (make-instance 'ui-badge :id :bp :caption "WARN" :surface :pill :color-role :warn))
       (badge-chr  (make-instance 'ui-badge :id :bc :caption "CHROME" :surface :chrome :color-role :accent))
       (led-circ   (make-instance 'ui-status-led :id :lc :state :ok :shape :circle :text "ONLINE"))
       (led-sq     (make-instance 'ui-status-led :id :ls :state :err :shape :square :text "FAULT"))
       (wrap       (make-instance 'ui-wrapped-label :id :wl
                                  :text "The quick brown fox jumps over the lazy Motif workstation dog."))
       (seg        (make-instance 'ui-segmented-bar :id :seg
                                  :options '((:a . "Alpha") (:b . "Beta") (:c . "Gamma"))
                                  :value :a
                                  :on-change (lambda (n v) (declare (ignore n)) (push v seg-changes))))
       (deck       (make-instance 'ui-deck :id :deck
                                  :children (list (ui-lbl "Page 0" :id :p0)
                                                  (ui-lbl "Page 1" :id :p1))))
       (cyc        (make-instance 'ui-cycle-button :id :cyc :prefix "Mode: "
                                  :options '((:one . "One") (:two . "Two") (:three . "Three"))
                                  :value :one
                                  :on-change (lambda (n v) (declare (ignore n)) (push v cyc-changes))))
       (card       (make-instance 'ui-section-card :id :card :title "Telemetry" :subtitle "Live"
                                  :well-body-p t
                                  :children (list (ui-lbl "Inside Well" :id :card-lbl :color-role :ok))))
       (strip      (ui-status-bar :id :strip badge-well badge-pill badge-chr led-circ led-sq))
       (tbar       (ui-toolbar :id :tbar (ui-btn "Click" (lambda () (incf btn-clicks)) :id :dbtn :hint "Do click")
                               seg cyc))
       (tree       (ui-col :id :main-col tbar (ui-scroll wrap :id :sc :well-p t) deck card strip))
       (root       (make-instance 'ui-root :children (list tree)))
       (canvas     (make-rgba-canvas 640 480)))
  (unwind-protect
       (progn
         (ensure-fonts-loaded)
         (ui-measure root 640 480)
         (ui-layout root 0 0 640 480)
         ;; Render across all 7 themes to verify zero crashes and clean visuals
         (dolist (tid '(:motif-crimson :motif-indigo :motif-broica :motif-obsidian
                        :motif-parchment :genera-beos :amiga-wb3))
           (ui-render root canvas (find-theme tid) root))

         (check "ui-wrapped-label wraps into multiple lines when constrained"
                (progn
                  (ui-measure wrap 120 200)
                  (> (length (generix.ui::wrapped-cached-lines wrap)) 1)))

         (check "ui-segmented-bar responds to arrow keys and fires :on-change"
                (progn
                  (ui-handle-key seg 0 #xff53 0 1)
                  (and (eq (ui-value seg) :b)
                       (eq (first seg-changes) :b))))

         (check "ui-deck switches active child cleanly"
                (let ((first-active (first (ui-active-children deck))))
                  (setf (ui-selected-index deck) 1)
                  (let ((second-active (first (ui-active-children deck))))
                    (and (eq (ui-id first-active) :p0)
                         (eq (ui-id second-active) :p1)))))

         (check "ui-cycle-button cycles forward on activate and backward on right-click"
                (progn
                  (generix.ui::activate cyc)
                  (let ((after-fwd (ui-value cyc))
                        (cap-fwd (generix.ui::control-label cyc)))
                    (ui-handle-pointer cyc :press (ui-x cyc) (ui-y cyc) 273 0)
                    (and (eq after-fwd :two)
                         (string= cap-fwd "Mode: Two")
                         (eq (ui-value cyc) :one)
                         (string= (generix.ui::control-label cyc) "Mode: One")))))

         (check "ui-btn DSL fires click thunk"
                (progn
                  (generix.ui::activate (ui-find-node root :dbtn))
                  (= btn-clicks 1)))

         (check "ui-badge exposes hint via ui-mouse-doc"
                (string= "System ready" (nth-value 1 (ui-mouse-doc badge-well))))

         ;; 6. Zero-allocation steady-state render gate across Wave U2 widgets
         (let ((th (find-theme :motif-crimson)))
           ;; Warm up caches and glyph cache completely
           (dotimes (i 8) (ui-render root canvas th root))
           (sb-ext:gc :full t)
           (let ((b0 (sb-ext:get-bytes-consed)))
             (dotimes (i 256)
               (ui-render root canvas th root))
             (let ((delta (- (sb-ext:get-bytes-consed) b0)))
               (check (format nil "Wave U2 full widget tree steady-state render allocates 0 B (got ~D B)" delta)
                      (zerop delta))))))
    (destroy-rgba-canvas canvas)))

;;; 7. Docstring audit for all Wave U1+U2 exported symbols
(let ((missing nil))
  (dolist (spec '((:generix.theme mix-rgba theme-semantic-fg theme-ansi-palette
                   theme-chrome-light-p theme-well-dim-bg theme-chrome-muted-fg
                   theme-chrome-ok-fg theme-chrome-warn-fg theme-chrome-err-fg
                   theme-chrome-accent-fg theme-ok-bg theme-warn-bg theme-err-bg theme-hairline)
                  (:generix.canvas canvas-draw-line canvas-fill-disc)
                  (:generix.ui paint-bevel draw-icon draw-reticle play-sound ui-play-sound
                   with-widget-clip ui-control-height ui-repair-root ui-find-node
                   ui-widget ui-register-widget ui-scroll-to ui-text-insert ui-text-set-caret
                   *ui-well-context-p*
                   ui-badge ui-status-led ui-wrapped-label ui-segmented-bar ui-deck
                   ui-section-card ui-readout-strip ui-cycle-button
                   ui-row ui-col ui-scroll ui-well ui-toolbar ui-status-bar ui-btn ui-lbl)))
    (let ((pkg (find-package (car spec))))
      (dolist (sym-name (cdr spec))
        (let* ((sym (find-symbol (symbol-name sym-name) pkg))
               (doc (or (and (fboundp sym) (documentation sym 'function))
                        (and (find-class sym nil) (documentation (find-class sym) t))
                        (documentation sym 'variable)
                        (documentation sym 'type))))
          (unless (and doc (plusp (length doc)))
            (push (format nil "~A:~A" (car spec) sym-name) missing))))))
  (check (format nil "All Wave U1+U2 exported symbols have docstrings (missing: ~S)" missing)
         (null missing)))

(finish-checks "Wave U1 + U2 UI Primitives")
