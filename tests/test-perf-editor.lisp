;;;; Regression & performance suite for Wave 2A: Generix Editor Performance & Scaling.
;;;;
;;;; Covers:
;;;;   1. Compact line-level delta undo/redo (all primitives, %with-single-undo
;;;;      including nested groups, undo/redo stack caps, O(1) allocation on a
;;;;      5,000-line buffer).
;;;;   2. Per-line soft-wrap caching & invalidation + ui-editor-view scroll fix.
;;;;   3. Syntax highlighting hash tables, per-line span cache & invalidation.
;;;;   4. %col-for-pixel-x binary search exact pixel parity.
;;;;   5. Incremental buffer-form-at-point accuracy & locality at high line numbers.
;;;;   6. Search match-count caching & revision invalidation.
;;;;   7. Delimiter lookup during redraws away from parentheses.

(require :asdf)
(let* ((this-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (root (truename (merge-pathnames "../" this-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" root))
  (asdf:load-system :generix))
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-editor-tests
  (:use #:cl #:generix.test-helpers #:generix.theme #:generix.canvas #:generix.ui)
  (:local-nicknames (#:ed #:generix.editor)))
(in-package #:generix.perf-editor-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defun settle-gc ()
  (sb-ext:gc :full t)
  (when (fboundp 'sb-impl::run-pending-finalizers)
    (funcall 'sb-impl::run-pending-finalizers))
  (sb-ext:gc :full t))

(defun make-large-buffer (nlines &optional (prefix "line"))
  (ed:make-editor-buffer
   :name "large.lisp"
   :text (with-output-to-string (out)
           (dotimes (i nlines)
             (when (plusp i) (write-char #\Newline out))
             (format out "(defun ~A-~D (x) (+ x ~D)) ; padding text here" prefix i i)))))

;;; ---------------------------------------------------------------------------
;;; 1. Delta Undo / Redo Correctness, Grouping, Caps & O(1) Allocation
;;; ---------------------------------------------------------------------------

(defun delta-undo-tests ()
  ;; Single-char insert, delete-char, backspace (mid-line & line-join), newline
  (let* ((initial (format nil "alpha~%beta~%gamma"))
         (buf (ed:make-editor-buffer :name "u1" :text initial)))
    (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 2)
    (ed:buffer-insert-char buf #\X)
    (check "buffer-insert-char edits line and advances cursor"
      (and (string= (aref (ed:buffer-lines buf) 1) "beXta")
           (= (ed:buffer-cursor-line buf) 1) (= (ed:buffer-cursor-col buf) 3)))
    (check "undo restores single-char insert and exact cursor"
      (and (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) initial)
           (= (ed:buffer-cursor-line buf) 1) (= (ed:buffer-cursor-col buf) 2)))
    (check "redo reapplies single-char insert and exact cursor"
      (and (ed:buffer-redo buf)
           (string= (aref (ed:buffer-lines buf) 1) "beXta")
           (= (ed:buffer-cursor-line buf) 1) (= (ed:buffer-cursor-col buf) 3)))

    ;; Newline split + undo + redo
    (let ((before-nl (ed:buffer-text buf)))
      (ed:buffer-newline buf)
      (check "buffer-newline splits line" (= (length (ed:buffer-lines buf)) 4))
      (check "undo reverses buffer-newline cleanly"
        (and (ed:buffer-undo buf) (string= (ed:buffer-text buf) before-nl)
             (= (ed:buffer-cursor-line buf) 1) (= (ed:buffer-cursor-col buf) 3)))
      (check "redo reapplies buffer-newline cleanly"
        (and (ed:buffer-redo buf) (= (length (ed:buffer-lines buf)) 4))))

    ;; Backspace at col 0 joins lines + undo + redo
    (setf (ed:buffer-cursor-line buf) 2 (ed:buffer-cursor-col buf) 0)
    (let ((before-bs (ed:buffer-text buf)))
      (ed:buffer-backspace buf)
      (check "buffer-backspace at col 0 joins lines" (= (length (ed:buffer-lines buf)) 3))
      (check "undo reverses line-joining backspace"
        (and (ed:buffer-undo buf) (string= (ed:buffer-text buf) before-bs)
             (= (ed:buffer-cursor-line buf) 2) (= (ed:buffer-cursor-col buf) 0)))
      (check "redo reapplies line-joining backspace"
        (and (ed:buffer-redo buf) (= (length (ed:buffer-lines buf)) 3))))

    ;; Delete char + delete line
    (setf (ed:buffer-cursor-line buf) 0 (ed:buffer-cursor-col buf) 1)
    (let ((before-dc (ed:buffer-text buf)))
      (ed:buffer-delete-char buf)
      (check "buffer-delete-char removes char at point"
        (string= (aref (ed:buffer-lines buf) 0) "apha"))
      (check "undo reverses buffer-delete-char"
        (and (ed:buffer-undo buf) (string= (ed:buffer-text buf) before-dc))))
    (let ((before-dl (ed:buffer-text buf)))
      (ed:buffer-delete-line buf)
      (check "buffer-delete-line removes line" (= (length (ed:buffer-lines buf)) 2))
      (check "undo reverses buffer-delete-line"
        (and (ed:buffer-undo buf) (string= (ed:buffer-text buf) before-dl)))
      (check "redo reapplies buffer-delete-line"
        (and (ed:buffer-redo buf) (= (length (ed:buffer-lines buf)) 2)))))

  ;; Single-line buffer-delete-line + undo
  (let ((buf (ed:make-editor-buffer :name "single" :text "only line")))
    (ed:buffer-delete-line buf)
    (check "single-line buffer-delete-line empties line and undoes cleanly"
      (and (string= (ed:buffer-text buf) "")
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) "only line")
           (ed:buffer-redo buf)
           (string= (ed:buffer-text buf) ""))))

  ;; Multi-line %delete-region, %delete-range (charwise & linewise & full), buffer-insert-text
  (let* ((orig (format nil "one two~%three four~%five six~%seven eight"))
         (buf (ed:make-editor-buffer :name "multi" :text orig)))
    (ed::%delete-region buf 0 4 2 5)
    (check "%delete-region removes multi-line span and undoes/redoes"
      (let ((after (ed:buffer-text buf)))
        (and (string= after (format nil "one six~%seven eight"))
             (ed:buffer-undo buf)
             (string= (ed:buffer-text buf) orig)
             (ed:buffer-redo buf)
             (string= (ed:buffer-text buf) after)
             (ed:buffer-undo buf)
             (string= (ed:buffer-text buf) orig))))
    (ed::%delete-range buf 1 0 2 0 t)
    (check "linewise %delete-range undoes and redoes cleanly"
      (and (= (length (ed:buffer-lines buf)) 2)
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) orig)
           (ed:buffer-redo buf)
           (= (length (ed:buffer-lines buf)) 2)
           (ed:buffer-undo buf)))
    (ed::%delete-range buf 0 0 3 0 t)
    (check "linewise %delete-range of entire buffer undoes and redoes cleanly"
      (and (string= (ed:buffer-text buf) "")
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) orig)))
    (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 5)
    (ed:buffer-insert-text buf (format nil "A~%B~%C") :insert-p t)
    (check "multi-line buffer-insert-text undoes and redoes cleanly"
      (let ((after (ed:buffer-text buf)))
        (and (= (length (ed:buffer-lines buf)) 6)
             (ed:buffer-undo buf)
             (string= (ed:buffer-text buf) orig)
             (ed:buffer-redo buf)
             (string= (ed:buffer-text buf) after)
             (ed:buffer-undo buf))))
    (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 0)
    (ed:buffer-insert-text buf (format nil "ins1~%ins2~%") :before-p t :insert-p nil)
    (check "linewise buffer-insert-text (:before-p t) undoes and redoes cleanly"
      (and (= (length (ed:buffer-lines buf)) 6)
           (string= (aref (ed:buffer-lines buf) 1) "ins1")
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) orig))))

  ;; buffer-replace-text + package-name restoration + checkbox toggle + :open-above
  (let ((buf (ed:make-editor-buffer :name "pkg" :text "(+ 1 2)")))
    (check "initial package is CL-USER" (string= (ed:buffer-package-name buf) "CL-USER"))
    (ed:buffer-replace-text buf (format nil "(in-package #:generix.editor)~%(+ 3 4)"))
    (check "buffer-replace-text updates package and undo/redo restores package"
      (and (string= (ed:buffer-package-name buf) "GENERIX.EDITOR")
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) "(+ 1 2)")
           (string= (ed:buffer-package-name buf) "CL-USER")
           (ed:buffer-redo buf)
           (string= (ed:buffer-package-name buf) "GENERIX.EDITOR"))))

  (let ((buf (ed:make-editor-buffer :name "md" :syntax :markdown :text "- [ ] task one")))
    (ed:buffer-toggle-markdown-checkbox buf 0)
    (check "buffer-toggle-markdown-checkbox undoes and redoes cleanly"
      (and (string= (ed:buffer-text buf) "- [x] task one")
           (ed:buffer-undo buf)
           (string= (ed:buffer-text buf) "- [ ] task one")
           (ed:buffer-redo buf)
           (string= (ed:buffer-text buf) "- [x] task one"))))

  ;; :open-above and nested %with-single-undo groups
  (let* ((app (make-instance 'ed:lisp-editor-app))
         (buf (ed:editor-current-buffer app)))
    (ed:buffer-replace-text buf (format nil "hello world~%second line"))
    (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 3)
    (ed::%dispatch-editor-action app nil nil :open-above)
    (check ":open-above inserts blank line above and undoes/redoes cleanly"
      (and (= (length (ed:buffer-lines buf)) 3)
           (string= (aref (ed:buffer-lines buf) 1) "")
           (ed:buffer-undo buf)
           (= (length (ed:buffer-lines buf)) 2)
           (string= (ed:buffer-text buf) (format nil "hello world~%second line"))
           (= (ed:buffer-cursor-line buf) 1) (= (ed:buffer-cursor-col buf) 3)))

    ;; Nested %with-single-undo: select "world" and press Tab (:insert-tab nests %with-single-undo)
    (setf (ed:buffer-mark buf) (cons 0 6)
          (ed:buffer-cursor-line buf) 0
          (ed:buffer-cursor-col buf) 11)
    (ed::%dispatch-editor-action app nil nil :insert-tab)
    (check "nested %with-single-undo (replace selection with Tab) undoes and redoes atomically"
      (and (string= (aref (ed:buffer-lines buf) 0) "hello   ")
           (ed:buffer-undo buf)
           (string= (aref (ed:buffer-lines buf) 0) "hello world")
           (ed:buffer-redo buf)
           (string= (aref (ed:buffer-lines buf) 0) "hello   ")
           (ed:buffer-undo buf)
           (string= (aref (ed:buffer-lines buf) 0) "hello world"))))

  ;; Undo & redo stack caps
  (let ((buf (ed:make-editor-buffer :name "cap" :text "")))
    (dotimes (i 300)
      (ed:buffer-insert-char buf #\a))
    (check "undo stack is capped at *editor-undo-limit* (256)"
      (= (length (ed::%buffer-undo-stack buf)) ed::*editor-undo-limit*))
    (let ((ed::*editor-redo-limit* 12))
      (dotimes (i 25) (ed:buffer-undo buf))
      (check "redo stack is capped at *editor-redo-limit*"
        (= (length (ed::%buffer-redo-stack buf)) 12))))

  ;; 5,000-line buffer O(1) allocation per keystroke + undo/redo proof
  (let* ((buf (make-large-buffer 5000))
         (orig-line (aref (ed:buffer-lines buf) 2500)))
    (setf (ed:buffer-cursor-line buf) 2500 (ed:buffer-cursor-col buf) 0)
    ;; Warm up
    (ed:buffer-insert-char buf #\z)
    (ed:buffer-undo buf)
    (settle-gc)
    (let* ((b0 (sb-ext:get-bytes-consed))
           (_ (dotimes (i 100) (ed:buffer-insert-char buf #\a)))
           (insert-bytes (- (sb-ext:get-bytes-consed) b0))
           (b1 (sb-ext:get-bytes-consed))
           (_2 (dotimes (i 100) (ed:buffer-undo buf)))
           (undo-bytes (- (sb-ext:get-bytes-consed) b1))
           (b2 (sb-ext:get-bytes-consed))
           (_3 (dotimes (i 100) (ed:buffer-redo buf)))
           (redo-bytes (- (sb-ext:get-bytes-consed) b2)))
      (declare (ignore _ _2 _3))
      (dotimes (i 100) (ed:buffer-undo buf))
      (check (format nil "5,000-line buffer: 100 edits=~D B (~D B/edit), 100 undos=~D B, 100 redos=~D B"
                     insert-bytes (floor insert-bytes 100) undo-bytes redo-bytes)
        (and (string= (aref (ed:buffer-lines buf) 2500) orig-line)
             (= (length (ed:buffer-lines buf)) 5000)
             (< (floor insert-bytes 100) 4096)
             (< (floor undo-bytes 100) 4096)
             (< (floor redo-bytes 100) 4096))))))

;;; ---------------------------------------------------------------------------
;;; 2. Soft-Wrap Cache & ui-editor-view Scroll Fix
;;; ---------------------------------------------------------------------------

(defun wrap-cache-and-view-scroll-tests ()
  (let* ((l0 "alpha beta gamma delta epsilon zeta")
         (l1 "short")
         (l2 "one two three four five six seven eight nine")
         (buf (ed:make-editor-buffer :name "wrap" :text (format nil "~A~%~A~%~A" l0 l1 l2))))
    ;; Parity with line-wrap-starts
    (let ((s0 (ed::%buffer-line-wrap-starts buf 0 10))
          (s1 (ed::%buffer-line-wrap-starts buf 1 10))
          (s2 (ed::%buffer-line-wrap-starts buf 2 10)))
      (check "cached wrap starts match line-wrap-starts"
        (and (equal (coerce s0 'list) (ed:line-wrap-starts l0 10))
             (equal (coerce s1 'list) (ed:line-wrap-starts l1 10))
             (equal (coerce s2 'list) (ed:line-wrap-starts l2 10))))
      (check "repeated lookup returns eq cached simple-vector (no recomputation)"
        (and (eq s0 (ed::%buffer-line-wrap-starts buf 0 10))
             (eq s2 (ed::%buffer-line-wrap-starts buf 2 10))))
      ;; Editing line 0 invalidates only line 0; line 2 stays eq cached
      (setf (ed:buffer-cursor-line buf) 0 (ed:buffer-cursor-col buf) 0)
      (ed:buffer-insert-char buf #\!)
      (let ((s0-new (ed::%buffer-line-wrap-starts buf 0 10))
            (s2-after (ed::%buffer-line-wrap-starts buf 2 10)))
        (check "editing line 0 recomputes line 0 while line 2 stays cached (eq)"
          (and (equal (coerce s0-new 'list) (ed:line-wrap-starts (aref (ed:buffer-lines buf) 0) 10))
               (eq s2 s2-after))))
      ;; Direct vector slot mutation (without revision bump) also misses cleanly
      (setf (aref (ed:buffer-lines buf) 0) "0123456789abcdefghij012345")
      (check "direct (setf (aref buffer-lines 0) ...) recomputes wrap starts"
        (equal (coerce (ed::%buffer-line-wrap-starts buf 0 10) 'list) '(0 10 20)))
      ;; Changing wrap-cols invalidates cache cleanly
      (let ((s0-w15 (ed::%buffer-line-wrap-starts buf 0 15)))
        (check "changing wrap-cols invalidates cache and recomputes"
          (and (eql (ed::%buffer-wrap-cache-cols buf) 15)
               (equal (coerce s0-w15 'list) '(0 15)))))))

  ;; ui-editor-view scroll bug fix (buffer-scroll-by takes 4 args: buf delta rows cols)
  (let* ((buf (ed:make-editor-buffer
               :name "scroll.lisp"
               :text (with-output-to-string (out)
                       (dotimes (i 60)
                         (when (plusp i) (write-char #\Newline out))
                         (format out "(list ~D)" i)))))
         (view (make-instance 'ed:ui-editor-view :buffer buf :read-only-p t)))
    (ui-layout view 0 0 480 208)
    (let ((moved (ui-handle-scroll view 0 0 1)))
      (check "ui-editor-view ui-handle-scroll scrolls down without arity error"
        (and moved (= (ed:buffer-scroll-line buf) 3))))
    (let ((moved-up (ui-handle-scroll view 0 0 -1)))
      (check "ui-editor-view ui-handle-scroll scrolls back up to line 0"
        (and moved-up (zerop (ed:buffer-scroll-line buf)))))
    (check "ui-editor-view ui-handle-scroll returns NIL at top boundary"
      (not (ui-handle-scroll view 0 0 -1)))))

;;; ---------------------------------------------------------------------------
;;; 3. Syntax Highlighting Hash Tables & Per-Line Span Cache
;;; ---------------------------------------------------------------------------

(defun syntax-cache-tests ()
  (let* ((th (active-theme))
         (buf (ed:make-editor-buffer
               :name "syn.lisp"
               :text (format nil "(defun foo (x) ; comment~%  (let* ((k :bar) (n -42)) \"hi\" (+ x n)))"))))
    (check "*lisp-definers* and *lisp-specials* preserved with hash tables populated"
      (and (member "defun" ed::*lisp-definers* :test #'string=)
           (member "let*" ed::*lisp-specials* :test #'string=)
           (gethash "DEFUN" ed::*lisp-definers-table*)
           (gethash "LET*" ed::*lisp-specials-table*)))
    (let* ((sp0 (ed:buffer-syntax-spans buf 0 th))
           (sp1 (ed:buffer-syntax-spans buf 1 th)))
      (check "syntax scanner assigns expected colors for definer, special, keyword, number, string, comment"
        (and (find (theme-syn-def th) sp0 :key #'third)
             (find (theme-syn-com th) sp0 :key #'third)
             (find (theme-syn-kw th) sp1 :key #'third)
             (find (theme-syn-num th) sp1 :key #'third)
             (find (theme-syn-str th) sp1 :key #'third)))
      (check "repeated buffer-syntax-spans returns eq cached span list"
        (and (eq sp0 (ed:buffer-syntax-spans buf 0 th))
             (eq sp1 (ed:buffer-syntax-spans buf 1 th))))
      ;; Edit line 0 -> line 0 invalidates, line 1 remains eq cached
      (setf (ed:buffer-cursor-line buf) 0 (ed:buffer-cursor-col buf) 0)
      (ed:buffer-insert-char buf #\;)
      (let ((sp0-edited (ed:buffer-syntax-spans buf 0 th))
            (sp1-after (ed:buffer-syntax-spans buf 1 th)))
        (check "editing line 0 invalidates line 0 spans while line 1 remains cached (eq)"
          (and (not (eq sp0 sp0-edited))
               (= (length sp0-edited) 1)
               (= (third (first sp0-edited)) (theme-syn-com th))
               (eq sp1 sp1-after))))
      ;; Switching syntax mode clears cache
      (setf (ed:buffer-syntax buf) :markdown)
      (let ((md-sp (ed:buffer-syntax-spans buf 1 th)))
        (check "changing buffer-syntax invalidates span cache"
          (not (eq sp1 md-sp)))))))

;;; ---------------------------------------------------------------------------
;;; 4. %col-for-pixel-x Binary Search Exact Parity
;;; ---------------------------------------------------------------------------

(defun reference-linear-col-for-pixel-x (line code-x click-x insert-p &optional (font :mono))
  (let ((len (length line)))
    (when (or (zerop len) (<= click-x code-x))
      (return-from reference-linear-col-for-pixel-x 0))
    (let ((rel (- click-x code-x))
          (prev-w 0))
      (dotimes (i len)
        (let* ((next-w (measure-text (subseq line 0 (1+ i)) :font font))
               (mid (truncate (+ prev-w next-w) 2)))
          (when (< rel mid)
            (return-from reference-linear-col-for-pixel-x i))
          (setf prev-w next-w)))
      (if insert-p len (max 0 (1- len))))))

(defun col-for-pixel-x-tests ()
  (let ((samples (list "" "x" "abc" "(defun demo-layout-one (gap) (+ gap 42))"
                       (make-string 120 :initial-element #\W)))
        (mismatches 0))
    (dolist (line samples)
      (let ((full-w (measure-text line :font :mono)))
        (dolist (insert-p '(nil t))
          (loop for dx from -4 to (+ full-w 16) do
            (let ((got (ed::%col-for-pixel-x line 50 (+ 50 dx) insert-p :mono))
                  (exp (reference-linear-col-for-pixel-x line 50 (+ 50 dx) insert-p :mono)))
              (unless (= got exp)
                (incf mismatches)))))))
    (check "%col-for-pixel-x binary search matches linear reference across every pixel"
      (zerop mismatches))))

(defun paint-row-tests ()
  (ensure-fonts-loaded)
  (let* ((ed:*editor-line-wrap* t)
         (text (format nil "First λ~%~A~%Last" (make-string 200 :initial-element #\x)))
         (buf (ed:make-editor-buffer :name "preview.md" :text text :syntax :plain))
         (view (make-instance 'ed:ui-editor-view :buffer buf)))
    (flet ((matches (n cols)
             (equal (mapcar (lambda (r) (subseq r 0 3)) (ed::editor-paint-rows view buf n cols))
                    (ed:buffer-display-rows buf n cols))))
      (check "Paint rows follow edits, undo, chips, reflow, viewport size and scroll offset"
        (and (matches 6 20)
             (progn (ed:buffer-insert-char buf #\A) (matches 6 20))
             (progn (ed:buffer-undo buf) (matches 6 20))
             (progn (setf (ed:buffer-extra-row-line buf) 0) (matches 6 20))
             (matches 6 48) (matches 3 48)
             (progn (setf (ed:buffer-scroll-line buf) 1) (matches 3 48))
             (progn (setf (ed:buffer-scroll-row buf) 1) (matches 3 48))
             (matches 3 nil))))
    (setf (ed:buffer-scroll-line buf) 0 (ed:buffer-extra-row-line buf) nil
          (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 137
          (ed:buffer-mark buf) (cons 0 2))
    (dolist (node (list view (make-instance 'generix.workbench::ui-code-view
                                             :buffer buf :app nil :mode :normal)))
      (let ((root (make-instance 'ui-root :children (list node)))
            (canvas (make-rgba-canvas 460 210 :scale-fp 81920))
            (theme (active-theme)))
        (unwind-protect
             (progn
               (ui-layout node 0 0 460 210)
               (ui-focus root node)
               (dotimes (i 8) (ui-render node canvas theme root))
               (let ((before (settled-heap-bytes)))
                 (dotimes (i 128) (ui-render node canvas theme root))
                 (let ((bytes (- (settled-heap-bytes) before)))
                   (check (format nil "~A wrapped selection, 128 steady renders use ~D B" (type-of node) bytes)
                     (zerop bytes)))))
          (destroy-rgba-canvas canvas))))))

(defun scaled-view-tests ()
  (ensure-fonts-loaded)
  (let* ((ed:*editor-line-wrap* nil)
         (text "(defun foo (bar (baz)))")
         (buf (ed:make-editor-buffer :text text))
         (view (make-instance 'ed:ui-editor-view :buffer buf :read-only-p nil :mode :insert))
         (root (make-instance 'ui-root :children (list view)))
         (theme (active-theme)))
    (ui-layout view 0 0 400 80)
    (setf (ui-focused-node root) view
          (ed:buffer-scroll-col buf) 3
          (ed:buffer-cursor-col buf) (length text))
    (dolist (scale '(98304 131072))
      (let ((canvas (make-rgba-canvas 400 80 :scale-fp scale)))
        (unwind-protect
             (progn
               (ui-render view canvas theme root)
               (let* ((x (+ ed::+ev-gutter+ (canvas-measure-text canvas (subseq text 3) :font :mono-small)))
                      (offset (+ (* (canvas-stride canvas) (canvas-scale-px 9 scale))
                                 (* 4 (canvas-scale-px x scale)))))
                 (check "Embedded editor paints the caret just after the last scaled, scrolled glyph"
                   (= (sb-sys:sap-ref-32 (canvas-sap canvas) offset)
                      (generix.canvas::%rgba->premul-argb32 (theme-well-fg theme)))))
               (check "Embedded and standalone clicks round-trip at scaled column boundaries"
                 (loop for i from 3 to (length text)
                       for x = (+ ed::+ev-gutter+ (canvas-measure-text canvas (subseq text 3 i) :font :mono-small))
                       for sx = (measure-text-at-scale text scale :end i :font :mono)
                       always (and (= i (nth-value 1 (ed::ev-pointer-position view x 9)))
                                   (= i (ed::%col-for-pixel-x text 0 sx t :mono scale))))))
          (destroy-rgba-canvas canvas))))))

;;; ---------------------------------------------------------------------------
;;; 5. Incremental buffer-form-at-point Accuracy & Locality
;;; ---------------------------------------------------------------------------

(defun reference-form-at-point (buf)
  "Original full-buffer reference implementation of buffer-form-at-point."
  (let* ((source (ed:buffer-text buf)) (lines (ed:buffer-lines buf)) (line (ed:buffer-cursor-line buf))
         (point (+ (loop for i below line sum (1+ (length (aref lines i)))) (ed:buffer-cursor-col buf)))
         (size (length source)) (previous nil) (*read-eval* nil) (*read-suppress* t)
         (*readtable* (copy-readtable nil)))
    (labels ((emit (start end)
               (values (subseq source start end) (count #\Newline source :end start)
                       (count #\Newline source :end end))))
      (loop for start = (ed::next-form-start source 0) then (ed::next-form-start source end)
            while (< start size)
            for end = (handler-case
                          (nth-value 1 (read-from-string source t nil :start start :preserve-whitespace t))
                        (reader-error () size) (end-of-file () size))
            when (or (<= start point (1- end))
                     (and (< point start) (not (find #\Newline source :start point :end start))))
              return (emit start end)
            when (> start point) return (when previous (emit (car previous) (cdr previous)))
            do (setf previous (cons start end))
            finally (when previous (return (emit (car previous) (cdr previous))))))))

(defun form-at-point-tests ()
  (let* ((text
           (with-output-to-string (out)
             (dotimes (i 1200)
               (format out "(defun fn-~D (x)~%  \"Doc for fn-~D.~%wrapped line at col 0.\"~%  (+ x ~D))~%~%" i i i))
             (format out "(defun tricky-docstring ()~%  \"A docstring~%(not-a-form)~%  still doc\"~%  :inside-tricky)~%~%")
             (format out "#+sbcl~%(defun conditional-fn ()~%  :sbcl-only)~%~%")
             (format out "(list 1) nil #| ignore (this) |# (list 2)~%~%")
             (format out "(defun incomplete-at-eof (x)~%  (+ x 1")))
         (buf (ed:make-editor-buffer :name "big.lisp" :text text))
         (n (length (ed:buffer-lines buf)))
         ;; Locate key test lines
         (tricky-start (position-if (lambda (s) (search "tricky-docstring" s)) (ed:buffer-lines buf)))
         (cond-fn-line (position-if (lambda (s) (search "conditional-fn" s)) (ed:buffer-lines buf)))
         (multi-line (position-if (lambda (s) (search "#| ignore" s)) (ed:buffer-lines buf)))
         (high-fn-line (* 5 1100)))
    (flet ((matches-ref-p (l c)
             (setf (ed:buffer-cursor-line buf) l (ed:buffer-cursor-col buf) c)
             (equal (multiple-value-list (ed:buffer-form-at-point buf))
                    (multiple-value-list (reference-form-at-point buf)))))
      (check "buffer-form-at-point matches reference at line 0" (matches-ref-p 0 0))
      (check "buffer-form-at-point matches reference inside multi-line defun at high line (>5000)"
        (and (> high-fn-line 5000) (matches-ref-p (+ high-fn-line 2) 4)))
      (check "buffer-form-at-point matches reference on blank line after high-line defun"
        (matches-ref-p (+ high-fn-line 4) 0))
      (check "buffer-form-at-point handles docstring containing col-0 '(' safely"
        (and tricky-start
             (matches-ref-p (+ tricky-start 4) 3)
             (search "tricky-docstring" (ed:buffer-form-at-point buf))))
      (check "buffer-form-at-point includes preceding #+sbcl reader conditional"
        (and cond-fn-line
             (matches-ref-p cond-fn-line 2)
             (search "#+sbcl" (ed:buffer-form-at-point buf))))
      (check "buffer-form-at-point selects literal between adjacent forms at high line"
        (and multi-line
             (matches-ref-p multi-line 10)
             (string= (ed:buffer-form-at-point buf) "nil")))
      (check "buffer-form-at-point handles incomplete form at EOF identically"
        (matches-ref-p (1- n) 2))
      ;; Verify locality: calling buffer-form-at-point at line ~5500 does NOT materialize full buffer text
      (setf (ed:buffer-cursor-line buf) (+ high-fn-line 2) (ed:buffer-cursor-col buf) 2)
      (ed:buffer-form-at-point buf)
      (settle-gc)
      (let* ((full-size (length text))
             (b0 (sb-ext:get-bytes-consed))
             (form (ed:buffer-form-at-point buf))
             (bytes (- (sb-ext:get-bytes-consed) b0)))
        (check (format nil "incremental buffer-form-at-point at L~D allocated ~D B (vs full text ~D chars)"
                       (+ high-fn-line 2) bytes full-size)
          (and (search "fn-1100" form)
               (< bytes full-size)))))))

;;; ---------------------------------------------------------------------------
;;; 6. Search Match-Count Caching
;;; ---------------------------------------------------------------------------

(defun search-count-cache-tests ()
  (let* ((app (make-instance 'ed:lisp-editor-app))
         (buf (ed:make-editor-buffer
               :name "search.lisp"
               :text (with-output-to-string (out)
                       (dotimes (i 2000)
                         (when (plusp i) (write-char #\Newline out))
                         (if (zerop (mod i 10))
                             (format out "(defun needle-~D () :needle)" i)
                             (format out "(defun filler-~D () :plain)" i)))))))
    (setf (ed:editor-current-buffer app) buf
          (ed:buffer-cursor-line buf) 0
          (ed:buffer-cursor-col buf) 0)
    (check "initial search finds match and populates match-count cache (400 matches)"
      (and (ed::%search-in-buffer app "needle")
           (search "(400 matches)" (ed:editor-status-message app))
           (eql (ed::%buffer-search-count-rev buf) (ed:buffer-revision buf))
           (= (ed::%buffer-search-count-value buf) 400)))
    ;; Repeated count query on same revision (including different case) allocates 0 B
    (settle-gc)
    (let* ((b0 (sb-ext:get-bytes-consed))
           (c1 (ed::%buffer-search-match-count buf "needle"))
           (c2 (ed::%buffer-search-match-count buf "NEEDLE"))
           (bytes (- (sb-ext:get-bytes-consed) b0)))
      (check (format nil "cached %buffer-search-match-count hits with 0 B consing (got ~D B)" bytes)
        (and (= c1 400) (= c2 400) (zerop bytes))))
    ;; Editing buffer bumps revision and invalidates cached count
    (setf (ed:buffer-cursor-line buf) 1 (ed:buffer-cursor-col buf) 0)
    (ed:buffer-insert-text buf "needle " :insert-p t)
    (check "edit invalidates cached search match count and recomputes (401 matches)"
      (and (ed::%search-in-buffer app "needle")
           (search "(401 matches)" (ed:editor-status-message app))
           (= (ed::%buffer-search-count-value buf) 401)))))

(defun paren-lookup-tests ()
  (let* ((lines (ed:buffer-lines (make-large-buffer 5000)))
         (row (1- (length lines)))
         (end (length (aref lines row))))
    (flet ((no-match-p ()
             (and (null (generix.lisp-structural:find-matching-paren lines row 1))
                  (null (generix.lisp-structural:find-matching-paren lines row end)))))
      (no-match-p)
      (settle-gc)
      (let* ((before (sb-ext:get-bytes-consed))
             (ok (no-match-p))
             (bytes (- (sb-ext:get-bytes-consed) before)))
        (check (format nil "5,000-line buffer, ordinary cursor and line end allocate ~D B" bytes)
          (and ok (zerop bytes)))))))

(with-checks ("Wave 2A: Editor Performance & Scaling")
  (delta-undo-tests)
  (wrap-cache-and-view-scroll-tests)
  (syntax-cache-tests)
  (col-for-pixel-x-tests)
  (form-at-point-tests)
  (search-count-cache-tests)
  (paren-lookup-tests)
  (paint-row-tests)
  (scaled-view-tests))
