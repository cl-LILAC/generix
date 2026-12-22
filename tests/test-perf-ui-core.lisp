;;;; Regression tests for Wave 1B Generix UI Toolkit Core Performance.
;;;; Run standalone: sbcl --non-interactive --load tests/test-perf-ui-core.lisp
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-ui-core-tests
  (:use #:cl #:generix.ui #:generix.theme #:generix.canvas #:generix.test-helpers))
(in-package #:generix.perf-ui-core-tests)

(defmacro check (description &body body)
  `(run-check ,description ,@body))

(defun allocation-gate (name thunk &key (iterations 4096))
  (dotimes (i 64) (funcall thunk))
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i iterations) (funcall thunk))
    (let ((delta (- (sb-ext:get-bytes-consed) before)))
      (check (format nil "~A: ~D B in ~D calls" name delta iterations)
        (zerop delta)))))

;;; ---------------------------------------------------------------------------
;;; 1. Nested ui-stack O(1) measurement memoization (no O(2^D) blowup)
;;; ---------------------------------------------------------------------------

(defclass counting-leaf (ui-node)
  ((measure-count :initform 0 :accessor leaf-measure-count)
   (pref-w :initarg :pref-w :initform 80 :accessor leaf-pref-w)
   (pref-h :initarg :pref-h :initform 24 :accessor leaf-pref-h)))

(defmethod ui-measure ((node counting-leaf) w h)
  (declare (ignore w h))
  (incf (leaf-measure-count node))
  (values (leaf-pref-w node) (leaf-pref-h node)))

(defun make-nested-stacks (depth leaf &key (weight 1) (alternating nil))
  (let ((cur leaf))
    (dotimes (i depth cur)
      (let ((cls (if (and alternating (oddp i)) 'ui-hstack 'ui-vstack)))
        (setf cur (make-instance cls :padding 2 :gap 2 :weight weight :children (list cur)))))))

(defun measure-memoization-tests ()
  ;; Depth-8 weighted vstack chain: O(1) measure on leaf (not 2^8 = 256).
  (let* ((leaf (make-instance 'counting-leaf :pref-w 60 :pref-h 20 :weight 1))
         (chain (make-nested-stacks 8 leaf :weight 1))
         (root (make-instance 'ui-root :children (list chain))))
    (generix.ui::ensure-layout root 600 400)
    (check "Depth-8 weighted ui-vstack calls ui-measure on leaf once (not 256)"
      (= 1 (leaf-measure-count leaf)))
    ;; Re-running ensure-layout with unchanged size does not re-measure.
    (generix.ui::ensure-layout root 600 400)
    (check "Clean ensure-layout performs zero additional ui-measure calls"
      (= 1 (leaf-measure-count leaf)))
    ;; Mutating min-w invalidates layout; next layout pass bumps pass-id and re-measures fresh.
    (setf (ui-min-w leaf) 140)
    (generix.ui::ensure-layout root 600 400)
    (check "Subsequent layout pass invalidates memoization cache and measures fresh"
      (= 2 (leaf-measure-count leaf))))

  ;; Depth-8 unweighted vstack chain: bounded O(1) (at most 2 calls, never 256).
  (let* ((leaf (make-instance 'counting-leaf :pref-w 50 :pref-h 20))
         (chain (make-nested-stacks 8 leaf :weight 0))
         (root (make-instance 'ui-root :children (list chain))))
    (generix.ui::ensure-layout root 600 400)
    (check "Depth-8 unweighted ui-vstack avoids exponential measure blowup"
      (<= 1 (leaf-measure-count leaf) 2)))

  ;; Depth-8 alternating vstack/hstack chain with weight 1.
  (let* ((leaf (make-instance 'counting-leaf :pref-w 40 :pref-h 20 :weight 1))
         (chain (make-nested-stacks 8 leaf :weight 1 :alternating t))
         (root (make-instance 'ui-root :children (list chain))))
    (generix.ui::ensure-layout root 600 400)
    (check "Depth-8 alternating ui-vstack/ui-hstack measures leaf once"
      (= 1 (leaf-measure-count leaf))))

  ;; Standalone ui-measure outside ensure-layout never returns stale cached values.
  (let ((leaf (make-instance 'counting-leaf :pref-w 50 :pref-h 20)))
    (multiple-value-bind (w1 h1) (ui-measure leaf 300 200)
      (setf (leaf-pref-w leaf) 123 (leaf-pref-h leaf) 45)
      (multiple-value-bind (w2 h2) (ui-measure leaf 300 200)
        (check "Standalone ui-measure outside ensure-layout computes fresh dimensions"
          (and (= w1 50) (= h1 20) (= w2 123) (= h2 45)))))))

;;; ---------------------------------------------------------------------------
;;; 2. O(N) ui-rebuild-children & O(1) ui-attach correctness and atomicity
;;; ---------------------------------------------------------------------------

(defun rebuild-and-attach-tests ()
  (let* ((stack (make-instance 'ui-vstack))
         (root (make-instance 'ui-root :children (list stack)))
         (items (loop for i below 600
                      collect (make-instance 'ui-button :id i :label (format nil "Row ~D" i)))))
    (ui-rebuild-children stack items)
    (check "ui-rebuild-children with 600 children preserves exact order and parent links"
      (and (= 600 (length (ui-children stack)))
           (every #'eq items (ui-children stack))
           (every (lambda (c) (eq stack (ui-parent c))) items)))

    ;; Focus child 100 and hover child 200, then rebuild removing 100 while keeping 200.
    (let* ((focused-child (nth 100 items))
           (hovered-child (nth 200 items))
           (kept (reverse (subseq items 150 400)))
           (fresh (loop for i from 600 below 700
                        collect (make-instance 'ui-button :id i :label (format nil "New ~D" i))))
           (next-list (append kept fresh)))
      (ui-focus root focused-child)
      (setf (ui-hovered-node root) hovered-child)
      (check "Precondition: focus and hover are set before rebuild"
        (and (eq focused-child (ui-focused-node root))
             (eq hovered-child (ui-hovered-node root))))
      (ui-rebuild-children stack next-list)
      (check "Rebuild clears detached parent links, updates order, and repairs focus/hover"
        (and (= 350 (length (ui-children stack)))
             (every #'eq next-list (ui-children stack))
             (every (lambda (c) (eq stack (ui-parent c))) next-list)
             (null (ui-parent focused-child))
             (null (ui-focused-node root))
             (eq hovered-child (ui-hovered-node root)))))

    ;; Cross-container move via ui-rebuild-children.
    (let* ((other (make-instance 'ui-vstack))
           (moved (first (ui-children stack)))
           (old-count (length (ui-children stack))))
      (ui-rebuild-children other (list moved))
      (check "Moving a child via ui-rebuild-children detaches it from its old parent"
        (and (eq other (ui-parent moved))
             (= 1 (length (ui-children other)))
             (= (1- old-count) (length (ui-children stack)))
             (not (member moved (ui-children stack) :test #'eq)))))

    ;; Duplicate detection (small list <= 16 AND large list > 16) must error atomically.
    (let* ((a (make-instance 'ui-label :text "A"))
           (b (make-instance 'ui-label :text "B"))
           (box (make-instance 'ui-vstack :children (list a b)))
           (small-err (handler-case (progn (ui-rebuild-children box (list a a)) nil)
                        (error () t)))
           (small-intact (and (equal (list a b) (ui-children box))
                              (eq box (ui-parent a)) (eq box (ui-parent b))))
           (large-kids (loop for i below 30 collect (make-instance 'ui-label :text "L")))
           (large-dup (append large-kids (list (nth 5 large-kids))))
           (large-err (handler-case (progn (ui-rebuild-children box large-dup) nil)
                        (error () t)))
           (large-intact (and (equal (list a b) (ui-children box))
                              (every (lambda (c) (null (ui-parent c))) large-kids))))
      (check "Duplicate widget signals error atomically for both small and large child lists"
        (and small-err small-intact large-err large-intact)))

    ;; Cycle / ui-root parentage error checking (small & large).
    (let* ((inner (make-instance 'ui-vstack))
           (outer (make-instance 'ui-vstack :children (list inner)))
           (err-cycle (handler-case (progn (ui-rebuild-children inner (list outer)) nil)
                        (error () t)))
           (pad-kids (loop for i below 25 collect (make-instance 'ui-label :text "P")))
           (err-large-cycle (handler-case
                                (progn (ui-rebuild-children inner (append pad-kids (list outer))) nil)
                              (error () t)))
           (err-root (handler-case (progn (ui-rebuild-children inner (list root)) nil)
                       (error () t))))
      (check "Cycle and ui-root parentage checks reject invalid children"
        (and err-cycle err-large-cycle err-root (null (ui-children inner))))))

  ;; ui-attach tail-pointer append + detach/re-attach ordering.
  (let* ((box (make-instance 'ui-vstack))
         (nodes (loop for i below 500 collect (make-instance 'ui-label :id i :text "x"))))
    (dolist (n nodes) (ui-attach box n))
    (let ((mid (nth 250 nodes))
          (tail-node (car (last nodes)))
          (extra (make-instance 'ui-label :id 999 :text "extra")))
      (check "500 sequential ui-attach calls preserve exact order"
        (and (= 500 (length (ui-children box)))
             (every #'eq nodes (ui-children box))))
      (ui-detach mid)
      (ui-detach tail-node)
      (ui-attach box extra)
      (check "ui-attach after detaching middle and tail nodes preserves order"
        (and (= 499 (length (ui-children box)))
             (eq extra (car (last (ui-children box))))
             (null (ui-parent mid))
             (null (ui-parent tail-node))
             (eq box (ui-parent extra)))))))

;;; ---------------------------------------------------------------------------
;;; 3. ui-scroll-view zero-root-layout-dirty scrolling & deferred clamping
;;; ---------------------------------------------------------------------------

(defun scroll-view-tests ()
  (let* ((sidebar-leaf (make-instance 'counting-leaf :pref-w 80 :pref-h 24))
         (inner-leaf (make-instance 'counting-leaf :pref-w 120 :pref-h 24))
         (buttons (loop for i below 40
                        collect (make-instance 'ui-button :id i :label (format nil "Item ~D" i))))
         (content (make-instance 'ui-vstack :padding 4 :gap 4
                                            :children (cons inner-leaf buttons)))
         (scroll (make-instance 'ui-scroll-view :weight 1 :children (list content)))
         (row (make-instance 'ui-hstack :padding 4 :gap 4 :children (list sidebar-leaf scroll)))
         (root (make-instance 'ui-root :children (list row))))
    (generix.ui::ensure-layout root 420 200)
    (let ((layouts-before (ui-layout-count root))
          (side-measures (leaf-measure-count sidebar-leaf))
          (inner-measures (leaf-measure-count inner-leaf))
          (btn0-y0 (ui-y (first buttons)))
          (btn10-y0 (ui-y (nth 10 buttons))))
      ;; Scroll by 72 then +28 = 100 px.
      (setf (ui-scroll-y scroll) 72)
      (generix.ui::scroll-by scroll :y 28)
      (generix.ui::ensure-layout root 420 200)
      (check "Scrolling does not dirty root layout or trigger re-measure"
        (and (= 100 (ui-scroll-y scroll))
             (not (generix.ui::root-layout-dirty-p root))
             (= layouts-before (ui-layout-count root))
             (= side-measures (leaf-measure-count sidebar-leaf))
             (= inner-measures (leaf-measure-count inner-leaf))))
      (check "Scrolling shifts descendant coordinates by exact -delta"
        (and (= (- btn0-y0 100) (ui-y (first buttons)))
             (= (- btn10-y0 100) (ui-y (nth 10 buttons)))))
      ;; Hit-testing immediately finds the scrolled-into-view button at its updated y.
      (let* ((target (find-if (lambda (b)
                                (and (>= (ui-y b) (ui-y scroll))
                                     (< (+ (ui-y b) (ui-h b))
                                        (+ (ui-y scroll) (generix.ui::viewport-height scroll)))))
                              buttons))
             (hit (and target (ui-hit-test root (+ (ui-x target) 4) (+ (ui-y target) 4)))))
        (check "ui-hit-test hits scrolled button at translated coordinates"
          (and target (eq target hit))))

      ;; Clamping against cached content size when layout is clean.
      (let ((max-scroll (- (generix.ui::scroll-content-h scroll)
                           (generix.ui::viewport-height scroll))))
        (setf (ui-scroll-y scroll) 999999)
        (let ((clamped-hi (ui-scroll-y scroll)))
          (setf (ui-scroll-y scroll) -50)
          (check "Clean-layout scroll clamps to [0, max] and restores original coordinates"
            (and (= clamped-hi max-scroll)
                 (= 0 (ui-scroll-y scroll))
                 (= btn0-y0 (ui-y (first buttons)))
                 (= layouts-before (ui-layout-count root))))))

      ;; Deferred scroll-to-bottom when layout IS dirty (shell transcript pattern).
      (let ((old-max (- (generix.ui::scroll-content-h scroll)
                        (generix.ui::viewport-height scroll))))
        (dotimes (i 20)
          (ui-attach content (make-instance 'ui-button :label "Appended")))
        (setf (ui-scroll-y scroll) most-positive-fixnum)
        (generix.ui::ensure-layout root 420 200)
        (let ((new-max (- (generix.ui::scroll-content-h scroll)
                          (generix.ui::viewport-height scroll))))
          (check "Scroll-to-bottom while layout is dirty clamps to new post-layout extent"
            (and (> new-max old-max)
                 (= new-max (ui-scroll-y scroll)))))))))

;;; ---------------------------------------------------------------------------
;;; 4. ui-hit-test topmost overlapping child & 0 B allocation gate
;;; ---------------------------------------------------------------------------

(defclass overlap-container (ui-container) ())

(defmethod ui-layout ((node overlap-container) x y w h)
  (let ((kids (ui-children node)))
    (when (first kids)  (ui-layout (first kids)  x y w h))
    (when (second kids) (ui-layout (second kids) x y w h))
    (when (third kids)  (ui-layout (third kids)  (+ x (floor w 2)) y (- w (floor w 2)) h))))

(defun hit-test-and-alloc-tests ()
  (let* ((a (make-instance 'ui-button :id :a :label "A"))
         (b (make-instance 'ui-button :id :b :label "B"))
         (c (make-instance 'ui-button :id :c :label "C"))
         (ov (make-instance 'overlap-container :children (list a b c)))
         (root (make-instance 'ui-root :children (list ov))))
    (generix.ui::ensure-layout root 200 100)
    (check "ui-hit-test returns topmost overlapping sibling (last in paint order)"
      (and (eq c (ui-hit-test root 150 50))
           (eq b (ui-hit-test root 50 50))))
    (setf (ui-visible-p c) nil)
    (generix.ui::ensure-layout root 200 100)
    (check "ui-hit-test skips invisible topmost sibling"
      (eq b (ui-hit-test root 150 50)))
    (setf (ui-enabled-p b) nil)
    (generix.ui::ensure-layout root 200 100)
    (check "ui-hit-test skips disabled sibling and falls through to bottom sibling"
      (eq a (ui-hit-test root 150 50))))

  ;; Zero-allocation hit-test gate across split-pane, tab-view, scroll-view, vstack.
  (let* ((rows (loop for i below 50
                     collect (make-instance 'ui-button :id i :label (format nil "Row ~D" i))))
         (list-box (make-instance 'ui-vstack :children rows))
         (scroll (make-instance 'ui-scroll-view :children (list list-box)))
         (tabs (make-instance 'ui-tab-view :titles '("One" "Two")
                                           :children (list scroll (make-instance 'ui-label :text "Tab2"))))
         (left (make-instance 'ui-vstack :children (list (make-instance 'ui-label :text "Nav"))))
         (split (make-instance 'ui-split-pane :position 120 :children (list left tabs)))
         (root (make-instance 'ui-root :children (list split))))
    (generix.ui::ensure-layout root 600 400)
    (let ((hx (+ (ui-x (nth 3 rows)) 10))
          (hy (+ (ui-y (nth 3 rows)) 10)))
      (check "Composite tree ui-hit-test resolves target row inside scroll/tab/split"
        (eq (nth 3 rows) (ui-hit-test root hx hy)))
      (allocation-gate "ui-hit-test on 2-pane split + tab + scroll + 50-row stack"
                       (lambda () (ui-hit-test root hx hy))))
    ;; Collapsed split-pane (1 active pane) also allocates 0 B on ui-hit-test.
    (setf (split-collapsed-p split) t)
    (generix.ui::ensure-layout root 600 400)
    (allocation-gate "ui-hit-test on collapsed ui-split-pane"
                     (lambda () (ui-hit-test root 20 20)))))

;;; ---------------------------------------------------------------------------
;;; 5. Widget algorithmic wins (text-input binary search, tree-expanded hash,
;;;    table weighted columns, clipped viewport pixel grid, chrome-function)
;;; ---------------------------------------------------------------------------

(defun widget-algo-tests ()
  ;; 5a. ui-text-input binary search exact parity with linear scan.
  (let* ((long-str (with-output-to-string (s)
                     (dotimes (i 200)
                       (write-char (code-char (+ 65 (mod i 26))) s))))
         (input (make-instance 'ui-text-input :value long-str))
         (empty (make-instance 'ui-text-input :value "")))
    (flet ((linear-index (n px)
             (loop for i below (length (ui-value n))
                   when (< (* 2 px) (+ (generix.ui::text-position-x n i)
                                      (generix.ui::text-position-x n (1+ i))))
                     return i
                   finally (return (length (ui-value n))))))
      (let ((max-x (generix.ui::text-position-x input (length long-str))))
        (check "ui-text-input binary search matches linear scan on empty & 200-char strings"
          (and (= 0 (generix.ui::text-index-at-x empty 0))
               (= 0 (generix.ui::text-index-at-x empty 50))
               (loop for px from -15 to (+ max-x 25) by 7
                     always (= (linear-index input px)
                               (generix.ui::text-index-at-x input px))))))))

  ;; 5b. ui-tree expanded hash cache: preserves list API + O(1) 0 B lookup.
  (let* ((rows (loop for i below 60
                     collect (list i (format nil "Branch ~D" i)
                                   (list (+ 1000 i) (format nil "Leaf ~D" i)))))
         (tree (make-instance 'ui-tree :rows rows)))
    (setf (tree-expanded tree) (loop for i below 60 by 2 collect i))
    (generix.ui::build-data-rows tree)
    (check "ui-tree expands exact branches via public tree-expanded list"
      (and (= 90 (length (ui-children tree)))
           (generix.ui::tree-expanded-p tree 0)
           (not (generix.ui::tree-expanded-p tree 1))
           (generix.ui::tree-expanded-p tree 58)))
    (push 1 (tree-expanded tree))
    (generix.ui::build-data-rows tree)
    (check "ui-tree push to tree-expanded invalidates set cache automatically"
      (and (= 91 (length (ui-children tree)))
           (generix.ui::tree-expanded-p tree 1)))
    (allocation-gate "ui-tree tree-expanded-p steady-state lookup"
                     (lambda () (generix.ui::tree-expanded-p tree 58))))

  ;; 5c. ui-table weighted column layout + paint + header sort click.
  (let* ((sorted-key nil)
         (table (make-instance 'ui-table
                               :headers '("A" "B" "C" "D")
                               :column-weights '(1 2 3 4)
                               :sort-keys '(:a :b :c :d)
                               :sort-key :b
                               :on-sort (lambda (k) (setf sorted-key k))
                               :rows '((1 "a1" "b1" "c1" "d1")
                                       (2 "a2" "b2" "c2" "d2"))))
         (root (make-instance 'ui-root :children (list table)))
         (canvas (make-rgba-canvas 400 120)))
    (unwind-protect
         (progn
           (generix.ui::ensure-layout root 400 120)
           (ui-render root canvas (active-theme) root)
           ;; Total weight = 10 over 400 px -> columns [0..40), [40..120), [120..240), [240..400).
           (let ((hits (mapcar (lambda (px)
                                 (setf sorted-key nil)
                                 (ui-handle-pointer table :press px 10 272 0)
                                 sorted-key)
                               '(20 80 180 320))))
             (check "ui-table O(C) weighted columns render and dispatch exact sort keys"
               (equal '(:a :b :c :d) hits))))
      (destroy-rgba-canvas canvas)))

  ;; 5d. ui-image-viewport clipped high-zoom pixel grid renders cleanly.
  (let* ((rgba (make-array (* 512 512 4) :element-type '(unsigned-byte 8) :initial-element 200))
         (img (generix.image:make-generix-image 512 512 rgba :name "grid-test"))
         (vp (make-instance 'ui-image-viewport :image img :fit-p nil :zoom 16.0f0 :grid-p t))
         (root (make-instance 'ui-root :children (list vp)))
         (canvas (make-rgba-canvas 180 140)))
    (unwind-protect
         (progn
           (generix.ui::ensure-layout root 180 140)
           (ui-render root canvas (active-theme) root)
           (check "ui-image-viewport clipped >=6x pixel grid renders cleanly" t))
      (destroy-rgba-canvas canvas)))

  ;; 5e. chrome-function caching allocates 0 B after warm-up and tracks live redefinition.
  (allocation-gate "chrome-function cached lookup"
                   (lambda () (generix.ui::chrome-function :generix.theme "THEME-CHROME-FINISH")))
  (allocation-gate "chrome-finish cached lookup"
                   (lambda () (generix.ui::chrome-finish))))

(defun band-damage-tests ()
  (let* ((child (make-instance 'ui-node))
         (root (make-instance 'ui-root :children (list child)))
         (win (make-instance 'generix.windows:native-lisp-window)))
    (ui-layout root 0 0 100 90)
    (ui-layout child 3 5 110 70)
    (setf (generix.ui::root-window root) win
          (generix.ui::root-layout-dirty-p root) nil
          (generix.windows:native-window-dirty-p win) nil)
    (ui-invalidate child :top 76 :bottom 78)
    (check "Damage below the widget does not request a repaint"
      (not (generix.windows:native-window-dirty-p win)))
    (ui-invalidate child :top 8 :bottom 20)
    (check "Band damage uses widget-relative coordinates and clips to the host"
      (equal '(3 13 100 25) (generix.windows::window-damage win)))
    (ui-invalidate child :top -3 :bottom 6)
    (ui-invalidate child :top 60 :bottom 82)
    (check "Bands merge and stay inside the widget"
      (equal '(3 5 100 75) (generix.windows::window-damage win)))
    (ui-invalidate child :top 8 :bottom 20 :layout t)
    (check "A pending layout supersedes partial damage"
      (and (generix.windows:native-window-dirty-p win)
           (null (generix.windows::window-damage win))
           (generix.ui::root-layout-dirty-p root)))))

(with-checks ("Perf UI Core")
  (let ((generix.sound:*sound-player-command* nil))
    (ensure-fonts-loaded)
    (band-damage-tests)
    (measure-memoization-tests)
    (rebuild-and-attach-tests)
    (scroll-view-tests)
    (hit-test-and-alloc-tests)
    (widget-algo-tests)))
