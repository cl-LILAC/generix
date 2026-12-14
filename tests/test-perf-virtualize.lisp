;;;; Regression tests for Wave 5A Viewport Virtualization (ui-table, ui-tree, ui-icon-grid).
;;;; Run standalone: sbcl --non-interactive --load tests/test-perf-virtualize.lisp
(require :asdf)

(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))

(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-virtualize-tests
  (:use #:cl #:generix.ui #:generix.theme #:generix.canvas #:generix.test-helpers))
(in-package #:generix.perf-virtualize-tests)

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
;;; Subclasses modeling app patterns (file-table / process-grid & note-table)
;;; ---------------------------------------------------------------------------

(defclass legacy-measure-table (ui-table) ())

(defmethod ui-measure ((table legacy-measure-table) w h)
  (declare (ignore h))
  ;; Mirrors apps/file-browser and apps/process-inspector ui-measure overrides.
  (values (max 300 w) (* 24 (1+ (length (ui-children table))))))

(defclass custom-hook-table (ui-table)
  ((hook-seen-count :initform 0 :accessor hook-seen-count)))

(defmethod (setf ui-rows) :after (rows (table custom-hook-table))
  (declare (ignore rows))
  (setf (hook-seen-count table) (length (ui-children table))))

;;; ---------------------------------------------------------------------------
;;; 1. 5,000-row ui-table inside ui-scroll-view
;;; ---------------------------------------------------------------------------

(defun virtualized-table-tests ()
  (let* ((rh (generix.ui::ui-control-height))
         (rows-5000 (loop for i below 5000
                          collect (list i (format nil "Row ~4,'0D" i)
                                        (format nil "Val ~D" (* i 2)))))
         (sorted-key nil)
         (selected-log nil)
         (table (make-instance 'ui-table
                               :headers '("ID" "Name" "Value")
                               :column-weights '(1 2 1)
                               :sort-keys '(:id :name :val)
                               :sort-key :id
                               :on-sort (lambda (k) (setf sorted-key k))
                               :action (lambda (n) (push (ui-value n) selected-log))
                               :rows rows-5000))
         (scroll (make-instance 'ui-scroll-view :children (list table)))
         (root (make-instance 'ui-root :children (list scroll)))
         (canvas (make-rgba-canvas 414 254)))
    (unwind-protect
         (progn
           (check "5,000-row ui-table activates virtualization and materializes < 64 rows pre-layout"
             (and (generix.ui::table-virtualized-p table)
                  (= 5000 (length (ui-rows table)))
                  (= 5000 (generix.ui::table-row-count table))
                  (< (length (ui-children table)) 64)))

           (generix.ui::ensure-layout root 414 254)
           (check "5,000-row ui-table reports exact total height while keeping < 64 children"
             (and (= (* rh 5001) (generix.ui::scroll-content-h scroll))
                  (< (length (ui-children table)) 64)))

           ;; Scroll top: render + hit-test + header sort click.
           (ui-render root canvas (active-theme) root)
           (let ((hit-0 (ui-hit-test root 50 (+ rh 4)))
                 (hit-3 (ui-hit-test root 50 (+ (* 4 rh) 4)))
                 (hit-hdr (ui-hit-test root 200 10)))
             (check "Virtualized ui-table hit-tests exact top rows and header"
               (and (typep hit-0 'generix.ui::data-row)
                    (eql 0 (ui-object hit-0))
                    (= 0 (generix.ui::row-index hit-0))
                    (typep hit-3 'generix.ui::data-row)
                    (eql 3 (ui-object hit-3))
                    (= 3 (generix.ui::row-index hit-3))
                    (eq table hit-hdr))))

           (ui-handle-pointer table :press 200 10 272 0)
           (check "Virtualized ui-table header click dispatches exact weighted sort key"
             (eq :name sorted-key))

           ;; Scroll middle (row 2500 aligned at top of viewport) without dirtying root layout.
           (let ((layouts-before (ui-layout-count root))
                 (mid-sy (* 2501 rh)))
             (setf (ui-scroll-y scroll) mid-sy)
             (ui-render root canvas (active-theme) root)
             (let ((hit-mid (ui-hit-test root 50 4))
                   (hit-mid3 (ui-hit-test root 50 (+ (* 3 rh) 4))))
               (check "Scrolling 5,000-row table to middle (row 2500) skips relayout and hit-tests exact row"
                 (and (= layouts-before (ui-layout-count root))
                      (< (length (ui-children table)) 64)
                      (typep hit-mid 'generix.ui::data-row)
                      (eql 2500 (ui-object hit-mid))
                      (= 2500 (generix.ui::row-index hit-mid))
                      (typep hit-mid3 'generix.ui::data-row)
                      (eql 2503 (ui-object hit-mid3))
                      (= 2503 (generix.ui::row-index hit-mid3)))))

             ;; Scroll bottom (row 4999 aligned at bottom of viewport).
             (let ((max-sy (- (generix.ui::scroll-content-h scroll)
                              (generix.ui::viewport-height scroll))))
               (setf (ui-scroll-y scroll) max-sy)
               (ui-render root canvas (active-theme) root)
               (let ((hit-last (ui-hit-test root 50 (- (generix.ui::viewport-height scroll) 4))))
                 (check "Scrolling 5,000-row table to bottom hit-tests row 4999"
                   (and (< (length (ui-children table)) 64)
                        (typep hit-last 'generix.ui::data-row)
                        (eql 4999 (ui-object hit-last))
                        (= 4999 (generix.ui::row-index hit-last)))))

               ;; Keyboard navigation: :first -> focus -> :last -> -1 -> :first.
               (setf (ui-scroll-y scroll) 0)
               (let ((first-row (ui-hit-test root 50 (+ rh 4))))
                 (ui-focus root first-row)
                 (table-move-selection table :last)
                 (check "table-move-selection :last scrolls to bottom, selects and focuses row 4999"
                   (and (eql 4999 (ui-value table))
                        (= max-sy (ui-scroll-y scroll))
                        (typep (ui-focused-node root) 'generix.ui::data-row)
                        (eql 4999 (ui-object (ui-focused-node root)))))
                 (table-move-selection table -1)
                 (check "table-move-selection -1 steps to row 4998 with matching focus"
                   (and (eql 4998 (ui-value table))
                        (typep (ui-focused-node root) 'generix.ui::data-row)
                        (eql 4998 (ui-object (ui-focused-node root)))))
                 (table-move-selection table :first)
                 (check "table-move-selection :first returns to row 0 and notifies action"
                   (and (eql 0 (ui-value table))
                        (zerop (ui-scroll-y scroll))
                        (eql 0 (ui-object (ui-focused-node root)))
                        (member 4999 selected-log)))))

             ;; Virtualized -> non-virtualized -> virtualized transitions (filtering).
             (setf (ui-rows table) (subseq rows-5000 0 5))
             (generix.ui::ensure-layout root 414 254)
             (check "Filtering 5,000 rows down to 5 transitions cleanly to non-virtualized"
               (and (not (generix.ui::table-virtualized-p table))
                    (= 5 (length (ui-children table)))
                    (eql 4 (ui-object (nth 4 (ui-children table))))))
             (setf (ui-rows table) rows-5000)
             (generix.ui::ensure-layout root 414 254)
             (check "Restoring 5,000 rows transitions cleanly back to virtualized"
               (and (generix.ui::table-virtualized-p table)
                    (< (length (ui-children table)) 64)
                    (= (* rh 5001) (generix.ui::scroll-content-h scroll))))

             ;; Allocation gates on 5,000-row virtualized table.
             (setf (ui-scroll-y scroll) mid-sy)
             (allocation-gate "Virtualized 5,000-row ui-table idle ensure-layout"
                              (lambda () (generix.ui::ensure-layout root 414 254)))
             (allocation-gate "Virtualized 5,000-row ui-table ui-hit-test"
                              (lambda () (ui-hit-test root 50 4)))
             (allocation-gate "Virtualized 5,000-row ui-table ui-render"
                              (lambda () (ui-render root canvas (active-theme) root))
                              :iterations 256)
             (allocation-gate "Virtualized 5,000-row ui-table steady-state scroll"
                              (lambda ()
                                (setf (ui-scroll-y scroll) mid-sy)
                                (setf (ui-scroll-y scroll) (+ mid-sy (* 5 rh))))
                              :iterations 2048)))
      (destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; 2. 2,000-node ui-tree with nested branches inside ui-scroll-view
;;; ---------------------------------------------------------------------------

(defun virtualized-tree-tests ()
  (let* ((rh (generix.ui::ui-control-height))
         ;; 200 branches * (1 branch + 9 leaves) = 2,000 visible nodes when expanded.
         (tree-rows (loop for b below 200
                          collect (list* b (format nil "Branch ~3,'0D" b)
                                         (loop for c below 9
                                               collect (list (+ 10000 (* b 10) c)
                                                             (format nil "Leaf ~3,'0D-~D" b c))))))
         (tree (make-instance 'ui-tree :rows tree-rows))
         (scroll (make-instance 'ui-scroll-view :children (list tree)))
         (root (make-instance 'ui-root :children (list scroll)))
         (canvas (make-rgba-canvas 414 254)))
    (unwind-protect
         (progn
           (setf (tree-expanded tree) (loop for b below 200 collect b))
           (generix.ui::build-data-rows tree)
           (generix.ui::ensure-layout root 414 254)
           (check "2,000-node expanded ui-tree virtualizes with < 64 materialized rows"
             (and (generix.ui::table-virtualized-p tree)
                  (= 2000 (generix.ui::table-row-count tree))
                  (< (length (ui-children tree)) 64)
                  (= (* 2000 rh) (generix.ui::scroll-content-h scroll))))

           ;; Scroll to middle (branch 100 at logical index 1000).
           (let ((mid-sy (* 1000 rh)))
             (setf (ui-scroll-y scroll) mid-sy)
             (ui-render root canvas (active-theme) root)
             (let ((hit-branch (ui-hit-test root 50 4))
                   (hit-leaf (ui-hit-test root 50 (+ rh 4))))
               (check "2,000-node ui-tree scrolls and hit-tests exact nested branch and leaf"
                 (and (typep hit-branch 'generix.ui::data-row)
                      (eql 100 (ui-object hit-branch))
                      (= 0 (generix.ui::row-depth hit-branch))
                      (not (null (generix.ui::row-branch hit-branch)))
                      (typep hit-leaf 'generix.ui::data-row)
                      (eql 11000 (ui-object hit-leaf))
                      (= 1 (generix.ui::row-depth hit-leaf))
                      (null (generix.ui::row-branch hit-leaf))))

               ;; Collapse branch 100 via activate.
               (generix.ui::activate hit-branch)
               (generix.ui::ensure-layout root 414 254)
               (let ((after-collapse (ui-hit-test root 50 (+ rh 4))))
                 (check "Collapsing a branch in virtualized ui-tree shrinks count and shifts next row"
                   (and (not (generix.ui::tree-expanded-p tree 100))
                        (= 1991 (generix.ui::table-row-count tree))
                        (= (* 1991 rh) (generix.ui::scroll-content-h scroll))
                        (eql 101 (ui-object after-collapse))
                        (= 0 (generix.ui::row-depth after-collapse)))))

               ;; Re-expand branch 100 via Right arrow key.
               (ui-handle-key tree 0 #xff53 0 1)
               (generix.ui::ensure-layout root 414 254)
               (check "Re-expanding via keyboard restores 2,000 nodes cleanly"
                 (and (generix.ui::tree-expanded-p tree 100)
                      (= 2000 (generix.ui::table-row-count tree))
                      (eql 11000 (ui-object (ui-hit-test root 50 (+ rh 4)))))))

             ;; Scroll to bottom: last leaf of branch 199 is 10000 + 199*10 + 8 = 11998.
             (let ((max-sy (- (generix.ui::scroll-content-h scroll)
                              (generix.ui::viewport-height scroll))))
               (setf (ui-scroll-y scroll) max-sy)
               (ui-render root canvas (active-theme) root)
               (let ((hit-last (ui-hit-test root 50 (- (generix.ui::viewport-height scroll) 4))))
                 (check "2,000-node ui-tree scrolls to bottom and hit-tests final nested leaf"
                   (and (< (length (ui-children tree)) 64)
                        (typep hit-last 'generix.ui::data-row)
                        (eql 11998 (ui-object hit-last))
                        (= 1 (generix.ui::row-depth hit-last))))))

             ;; 0 B allocation gates on virtualized 2,000-node ui-tree.
             (setf (ui-scroll-y scroll) mid-sy)
             (allocation-gate "Virtualized 2,000-node ui-tree ui-hit-test"
                              (lambda () (ui-hit-test root 50 4)))
             (allocation-gate "Virtualized 2,000-node ui-tree ui-render"
                              (lambda () (ui-render root canvas (active-theme) root))
                              :iterations 256)
             (allocation-gate "Virtualized 2,000-node ui-tree steady-state scroll"
                              (lambda ()
                                (setf (ui-scroll-y scroll) mid-sy)
                                (setf (ui-scroll-y scroll) (+ mid-sy (* 5 rh))))
                              :iterations 2048)))
      (destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; 3. 3,000-item ui-icon-grid inside ui-scroll-view
;;; ---------------------------------------------------------------------------

(defun virtualized-icon-grid-tests ()
  (let* ((items-3000 (loop for i below 3000
                           collect (list i (format nil "item-~4,'0D.lisp" i)
                                         (if (zerop (mod i 10)) :directory :lisp)
                                         (if (zerop (mod i 10)) "DIR" "LISP")
                                         nil
                                         (zerop (mod i 25)))))
         (activated nil)
         (grid (make-instance 'ui-icon-grid
                              :rows items-3000
                              :on-activate (lambda (g obj) (declare (ignore g)) (setf activated obj))))
         (scroll (make-instance 'ui-scroll-view :children (list grid)))
         (root (make-instance 'ui-root :children (list scroll)))
         (canvas (make-rgba-canvas 614 414)))
    (unwind-protect
         (progn
           (check "3,000-item ui-icon-grid activates virtualization and materializes < 80 tiles pre-layout"
             (and (generix.ui::grid-virtualized-p grid)
                  (= 3000 (generix.ui::grid-item-count grid))
                  (< (length (ui-children grid)) 80)))

           ;; Viewport 600x400 -> 4 cols (pad 8, tw 112, gap 8), 750 rows -> total-h = 78008.
           (generix.ui::ensure-layout root 614 414)
           (check "3,000-item ui-icon-grid computes exact columns and height with < 80 materialized tiles"
             (and (= 4 (grid-columns grid))
                  (= 78008 (generix.ui::scroll-content-h scroll))
                  (< (length (ui-children grid)) 80)))

           ;; Top render + hit-test.
           (ui-render root canvas (active-theme) root)
           (let ((hit-0 (ui-hit-test root 20 20))
                 (hit-1 (ui-hit-test root 140 20)))
             (check "Virtualized ui-icon-grid hit-tests exact top tiles and metadata"
               (and (typep hit-0 'icon-tile)
                    (eql 0 (ui-object hit-0))
                    (= 0 (generix.ui::tile-index hit-0))
                    (generix.ui::tile-marked-p hit-0)
                    (typep hit-1 'icon-tile)
                    (eql 1 (ui-object hit-1))
                    (= 1 (generix.ui::tile-index hit-1))
                    (not (generix.ui::tile-marked-p hit-1)))))

           ;; Bottom scroll: tile 2999 is row 749, col 3 -> tx=368, ty=296 in viewport.
           (let ((max-sy (- (generix.ui::scroll-content-h scroll)
                            (generix.ui::viewport-height scroll))))
             (setf (ui-scroll-y scroll) max-sy)
             (ui-render root canvas (active-theme) root)
             (let ((hit-last (ui-hit-test root 400 340)))
               (check "Scrolling 3,000-item ui-icon-grid to bottom hit-tests tile 2999"
                 (and (< (length (ui-children grid)) 80)
                      (typep hit-last 'icon-tile)
                      (eql 2999 (ui-object hit-last))
                      (= 2999 (generix.ui::tile-index hit-last))))
               ;; Double-click activate selects and invokes grid-on-activate.
               (generix.ui::activate hit-last)
               (generix.ui::activate hit-last)
               (check "Activating a virtualized bottom icon-tile selects and triggers on-activate"
                 (and (eql 2999 (ui-value grid))
                      (eql 2999 activated))))

             ;; Keyboard 2D navigation across 3,000 items.
             (setf (ui-scroll-y scroll) 0)
             (ui-focus root grid)
             (grid-move-selection grid :last)
             (check "grid-move-selection :last scrolls to bottom and focuses tile 2999"
               (and (eql 2999 (ui-value grid))
                    (= max-sy (ui-scroll-y scroll))
                    (typep (ui-focused-node root) 'icon-tile)
                    (eql 2999 (ui-object (ui-focused-node root)))))
             (grid-move-selection grid (- (grid-columns grid)))
             (check "grid-move-selection up by 1 row moves from 2999 to 2995"
               (and (eql 2995 (ui-value grid))
                    (eql 2995 (ui-object (ui-focused-node root)))))
             (grid-move-selection grid :first)
             (check "grid-move-selection :first returns to tile 0"
               (and (eql 0 (ui-value grid))
                    (zerop (ui-scroll-y scroll))
                    (eql 0 (ui-object (ui-focused-node root)))))

             ;; Allocation gates on virtualized 3,000-item ui-icon-grid.
             (let ((mid-sy (* 300 104)))
               (setf (ui-scroll-y scroll) mid-sy)
               (allocation-gate "Virtualized 3,000-item ui-icon-grid ui-hit-test"
                                (lambda () (ui-hit-test root 20 20)))
               (allocation-gate "Virtualized 3,000-item ui-icon-grid steady-state scroll"
                                (lambda ()
                                  (setf (ui-scroll-y scroll) mid-sy)
                                  (setf (ui-scroll-y scroll) (+ mid-sy 208)))
                                :iterations 2048))))
      (destroy-rgba-canvas canvas))))

;;; ---------------------------------------------------------------------------
;;; 4. Small-dataset backward compatibility & subclass protection
;;; ---------------------------------------------------------------------------

(defun compatibility-tests ()
  (let* ((rh (generix.ui::ui-control-height))
         ;; Small table (40 <= *virtualize-threshold*) keeps all children materialized.
         (small-tbl (make-instance 'ui-table
                                   :rows (loop for i below 40 collect (list i (format nil "R~D" i)))))
         ;; Small tree (91 <= *virtualize-threshold*) keeps all children materialized.
         (small-tree (make-instance 'ui-tree
                                    :rows (loop for i below 60
                                                collect (list i (format nil "B~D" i)
                                                              (list (+ 1000 i) (format nil "L~D" i))))))
         ;; Small icon grid (40 <= *virtualize-threshold*) keeps all children materialized.
         (small-grid (make-instance 'ui-icon-grid
                                    :rows (loop for i below 40 collect (list i (format nil "f~D.lisp" i)))))
         ;; Subclass with custom (setf ui-rows) :after stays non-virtualized in :auto mode.
         (custom-tbl (make-instance 'custom-hook-table))
         ;; Subclass overriding ui-measure with (length (ui-children table)) still gets exact height!
         (meas-tbl (make-instance 'legacy-measure-table
                                  :headers '("Name" "Val")
                                  :rows (loop for i below 500 collect (list i (format nil "P~D" i) "1"))))
         ;; Explicit :virtualize-p t / nil overrides.
         (forced-on (make-instance 'ui-table :virtualize-p t
                                   :rows (loop for i below 20 collect (list i (format nil "F~D" i)))))
         (forced-off (make-instance 'ui-table :virtualize-p nil
                                    :rows (loop for i below 200 collect (list i (format nil "O~D" i))))))
    (setf (tree-expanded small-tree) (loop for i below 60 by 2 collect i))
    (push 1 (tree-expanded small-tree))
    (generix.ui::build-data-rows small-tree)
    (setf (ui-rows custom-tbl) (loop for i below 200 collect (list i (format nil "Note ~D" i))))
    (check "Small tables/trees/grids (<= *virtualize-threshold*) keep full ui-children compatibility"
      (and (not (generix.ui::table-virtualized-p small-tbl))
           (= 40 (length (ui-children small-tbl)))
           (not (generix.ui::table-virtualized-p small-tree))
           (= 91 (length (ui-children small-tree)))
           (not (generix.ui::grid-virtualized-p small-grid))
           (= 40 (length (ui-children small-grid)))))
    (check "Custom (setf ui-rows) :after subclass stays non-virtualized in :auto mode"
      (and (not (generix.ui::table-virtualized-p custom-tbl))
           (= 200 (length (ui-children custom-tbl)))
           (= 200 (hook-seen-count custom-tbl))))
    (check "Subclass ui-measure overriding with (length (ui-children ...)) gets exact virtualized height"
      (and (generix.ui::table-virtualized-p meas-tbl)
           (< (length (ui-children meas-tbl)) 64)
           (= (* rh 501) (nth-value 1 (ui-measure meas-tbl 400 240)))))
    (check "Explicit :virtualize-p T / NIL overrides work on any row count"
      (and (generix.ui::table-virtualized-p forced-on)
           (not (generix.ui::table-virtualized-p forced-off))
           (= 200 (length (ui-children forced-off)))))))

(with-checks ("Perf Virtualize")
  (let ((generix.sound:*sound-player-command* nil))
    (ensure-fonts-loaded)
    (virtualized-table-tests)
    (virtualized-tree-tests)
    (virtualized-icon-grid-tests)
    (compatibility-tests)))
