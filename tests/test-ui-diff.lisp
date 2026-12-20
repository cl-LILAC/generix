;;;; HOME=$(mktemp -d) sbcl --noinform --non-interactive --load tests/test-ui-diff.lisp
(require :asdf)
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix/git-core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.ui-diff-test
  (:use #:cl #:generix.theme #:generix.canvas #:generix.ui #:generix.git #:generix.test-helpers))
(in-package #:generix.ui-diff-test)

(defmacro check (name form) `(run-check ,name ,form))

(defun contrast-ratio (fg bg)
  (let* ((l1 (rgba-relative-luminance fg))
         (l2 (rgba-relative-luminance bg))
         (hi (max l1 l2))
         (lo (min l1 l2)))
    (/ (+ hi 0.05d0) (+ lo 0.05d0))))

(defun canvas-to-rgba-octets (canvas)
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (sap (canvas-sap canvas))
         (n (* 4 w h))
         (out (make-array n :element-type '(unsigned-byte 8))))
    (loop for off from 0 below n by 4 do
      (setf (aref out (+ off 0)) (sb-sys:sap-ref-8 sap (+ off 2))
            (aref out (+ off 1)) (sb-sys:sap-ref-8 sap (+ off 1))
            (aref out (+ off 2)) (sb-sys:sap-ref-8 sap (+ off 0))
            (aref out (+ off 3)) 255))
    out))

(defparameter *sample-lisp-diff*
  (concatenate 'string
    "diff --git a/lisp/theme.lisp b/lisp/theme.lisp" (string #\Newline)
    "--- a/lisp/theme.lisp" (string #\Newline)
    "+++ b/lisp/theme.lisp" (string #\Newline)
    "@@ -138,7 +138,11 @@ (defclass motif-theme ()" (string #\Newline)
    "    (ok-bg             :initform #x163122FF :accessor theme-ok-bg)" (string #\Newline)
    "    (warn-bg           :initform #x352B14FF :accessor theme-warn-bg)" (string #\Newline)
    "-   (err-bg            :initform #x461A22FF :accessor theme-err-bg)" (string #\Newline)
    "+   (err-bg            :initform #x4A1B24FF :accessor theme-err-bg)" (string #\Newline)
    "+   ;; Parametric diff tokens across all 8 Generix themes" (string #\Newline)
    "+   (diff-add-bg       :initform #x183024FF :accessor theme-diff-add-bg)" (string #\Newline)
    "+   (diff-del-bg       :initform #x381D24FF :accessor theme-diff-del-bg)" (string #\Newline)
    "+   (diff-hunk-bg      :initform #x1B2E42FF :accessor theme-diff-hunk-bg)" (string #\Newline)
    "    (hairline          :initform #x12161CFF :accessor theme-hairline))" (string #\Newline)
    "@@ -492,6 +496,9 @@ (defmethod %recompute-theme-derived ((theme motif-theme))" (string #\Newline)
    "           (theme-err-bg theme)  (if light-p #xF7D4DAFF #x461A22FF)" (string #\Newline)
    "-          (theme-hairline theme) (if chrome-light-p #x242A32FF #x0A0D12FF))" (string #\Newline)
    "+          (theme-hairline theme) (if chrome-light-p #x242A32FF #x0A0D12FF))" (string #\Newline)
    "+    (let* ((add-bg (mix-rgba well (if light-p #xBCEAC8FF #x1A4D2EFF) 0.45f0))" (string #\Newline)
    "+           (del-bg (mix-rgba well (if light-p #xF5BDC6FF #x5C1E2AFF) 0.45f0)))" (string #\Newline)
    "+      (setf (theme-diff-add-bg theme) add-bg (theme-diff-del-bg theme) del-bg))" (string #\Newline)
    "     (%bump-theme-generation)" (string #\Newline)))

(with-checks ("ui-diff-view & theme diff tokens")

  ;;; 1. Parametric diff token contrast checks across EVERY bundled theme
  (let ((themes (list-themes)))
    (check "At least 7 bundled themes discovered" (>= (length themes) 7))
    (dolist (th themes)
      (let ((tid (theme-name th))
            (well-fg (theme-well-fg th)))
        (check (format nil "theme ~A diff-add-fg contrast >= 4.2 on diff-add-bg" tid)
               (>= (contrast-ratio (theme-diff-add-fg th) (theme-diff-add-bg th)) 4.2d0))
        (check (format nil "theme ~A diff-del-fg contrast >= 4.2 on diff-del-bg" tid)
               (>= (contrast-ratio (theme-diff-del-fg th) (theme-diff-del-bg th)) 4.2d0))
        (check (format nil "theme ~A diff-hunk-fg contrast >= 4.2 on diff-hunk-bg" tid)
               (>= (contrast-ratio (theme-diff-hunk-fg th) (theme-diff-hunk-bg th)) 4.2d0))
        (check (format nil "theme ~A well-fg legible (>= 4.0) over diff-add-bg and diff-del-bg" tid)
               (and (>= (contrast-ratio well-fg (theme-diff-add-bg th)) 4.0d0)
                    (>= (contrast-ratio well-fg (theme-diff-del-bg th)) 4.0d0)))
        (check (format nil "theme ~A word-bg differs from row-bg for add and del" tid)
               (and (/= (theme-diff-add-bg th) (theme-diff-add-word-bg th))
                    (/= (theme-diff-del-bg th) (theme-diff-del-word-bg th)))))))

  ;;; 2. UI-DIFF-VIEW interactive behavior, folding, visual selection, callbacks, 0 B gate & PNGs
  (let* ((parsed (parse-unified-diff *sample-lisp-diff*))
         (activated nil)
         (staged nil)
         (unstaged nil)
         (discarded nil)
         (dv (make-instance 'ui-diff-view
                            :id :diff
                            :files parsed
                            :on-activate (lambda (v obj path line)
                                           (declare (ignore v))
                                           (push (list obj path line) activated))
                            :on-stage (lambda (v hunk lines file)
                                        (declare (ignore v))
                                        (push (list hunk lines file) staged))
                            :on-unstage (lambda (v hunk lines file)
                                          (declare (ignore v))
                                          (push (list hunk lines file) unstaged))
                            :on-discard (lambda (v hunk lines file)
                                          (declare (ignore v))
                                          (push (list hunk lines file) discarded))))
         (root (make-instance 'ui-root :children (list (ui-col :padding 8 :gap 4 dv))))
         (canvas (make-rgba-canvas 900 560)))
    (unwind-protect
         (progn
           (ensure-fonts-loaded)
           (ui-measure root 900 560)
           (ui-layout root 0 0 900 560)
           (ui-focus root dv)

           ;; Render across EVERY bundled theme to verify zero errors & clean baking
           (dolist (th (list-themes))
             (canvas-clear canvas (theme-backdrop-base th))
             (ui-render root canvas th root))

           ;; Check initial row count: 1 file-hdr + 2 hunk-hdrs + (9 + 7) diff lines = 19 rows
           (let ((initial-rows (diff-view-row-count dv)))
             (check (format nil "ui-diff-view baked expected rows (got ~D)" initial-rows)
                    (= initial-rows 19))

             ;; Jump to hunk 1 (`n`), then hunk 2 (`n`), then back (`p`)
             (ui-handle-key dv 0 #x6e 0 1) ; n -> row 1 (hunk 1 hdr)
             (let ((h1-row (diff-view-cursor-row dv)))
               (ui-handle-key dv 0 #x6e 0 1) ; n -> row 11 (hunk 2 hdr)
               (let ((h2-row (diff-view-cursor-row dv)))
                 (ui-handle-key dv 0 #x70 0 1) ; p -> row 1
                 (check "n/p jump between hunk headers"
                        (and (= h1-row 1) (= h2-row 11) (= (diff-view-cursor-row dv) 1)))))

             ;; Collapse hunk 1 with TAB, re-render to bake, verify row count dropped by 9
             (ui-handle-key dv 0 #xff09 0 1)
             (ui-render root canvas (find-theme :motif-crimson) root)
             (check "TAB folds current hunk"
                    (= (diff-view-row-count dv) 10))
             ;; Unfold with TAB
             (ui-handle-key dv 0 #xff09 0 1)
             (ui-render root canvas (find-theme :motif-crimson) root)
             (check "TAB unfolds current hunk"
                    (= (diff-view-row-count dv) 19))

             ;; Shift+TAB folds all, then expands all
             (ui-handle-key dv 0 #xfe20 0 1)
             (ui-render root canvas (find-theme :motif-crimson) root)
             (let ((folded-all (diff-view-row-count dv)))
               (ui-handle-key dv 0 #xfe20 0 1)
               (ui-render root canvas (find-theme :motif-crimson) root)
               (check "Shift+TAB toggles all hunks folded/expanded"
                      (and (= folded-all 3) (= (diff-view-row-count dv) 19))))

             ;; Visual selection inside hunk 1 + stage/unstage/discard + Enter jump
             (ui-handle-key dv 0 #x6a 0 1) ; j -> line 0 of hunk 1
             (ui-handle-key dv 0 #x6a 0 1) ; j -> line 1
             (ui-handle-key dv 0 #x6a 0 1) ; j -> line 2 (- err-bg)
             (ui-handle-key dv 0 #x76 0 1) ; v -> start visual at line 2
             (ui-handle-key dv 0 #x6a 0 1) ; j -> line 3 (+ err-bg)
             (ui-handle-key dv 0 #x73 0 1) ; s -> stage visual lines (2 3)
             (ui-handle-key dv 0 #x75 0 1) ; u -> unstage visual lines (2 3)
             (ui-handle-key dv 0 #x78 0 1) ; x -> discard visual lines (2 3)
             (ui-handle-key dv 0 #xff0d 0 1) ; Enter -> activate jump-to-source
             (check "Visual line selection yields exact hunk object and line indices for s/u/x"
                    (and (diff-view-visual-p dv)
                         (typep (first (first staged)) 'git-hunk)
                         (equal '(2 3) (second (first staged)))
                         (typep (third (first staged)) 'git-file-diff)
                         (equal '(2 3) (second (first unstaged)))
                         (equal '(2 3) (second (first discarded)))))
             (check "Enter fires on-activate with file path and 1-based target line"
                    (and (= 1 (length activated))
                         (string= "lisp/theme.lisp" (second (first activated)))
                         (= 140 (third (first activated)))))
             ;; Esc clears visual selection
             (ui-handle-key dv 0 #xff1b 0 1)
             (check "Esc clears visual selection" (not (diff-view-visual-p dv))))

           ;; Capture dark & light visual verification PNGs
           (let ((dark-th (find-theme :motif-crimson))
                 (light-th (or (find-theme :litho-stone) (find-theme :motif-parchment))))
             (canvas-clear canvas (theme-backdrop-base dark-th))
             (ui-render root canvas dark-th root)
             (write-rgba-png (merge-pathnames "../build/ui-diff-dark-demo.png" *load-truename*)
                             (canvas-to-rgba-octets canvas) 900 560)
             (canvas-clear canvas (theme-backdrop-base light-th))
             (ui-render root canvas light-th root)
             (write-rgba-png (merge-pathnames "../build/ui-diff-light-demo.png" *load-truename*)
                             (canvas-to-rgba-octets canvas) 900 560))

           ;; Strict 0 B steady-state render gate across 4,096 consecutive frames!
           (let ((th (find-theme :motif-crimson)))
             (dotimes (i 8) (ui-render root canvas th root))
             (sb-ext:gc :full t)
             (sb-impl::run-pending-finalizers)
             (sb-ext:gc :full t)
             (let ((b0 (sb-ext:get-bytes-consed)))
               (dotimes (i 4096)
                 (ui-render root canvas th root))
               (let ((delta (- (sb-ext:get-bytes-consed) b0)))
                 (check (format nil "ui-diff-view allocates 0 B over 4,096 steady-state renders (got ~D B)" delta)
                        (zerop delta)))))

           ;; Raw unified text convenience loader (for Epoch / Side2 without git-core)
           (diff-view-set-unified-text dv *sample-lisp-diff*)
           (ui-render root canvas (find-theme :motif-crimson) root)
           (check "diff-view-set-unified-text loads raw unified text directly"
                  (= 19 (diff-view-row-count dv))))
      (destroy-rgba-canvas canvas)))

  ;;; 3. Exported docstring audit for new theme & ui-diff symbols
  (let ((missing nil))
    (dolist (spec '((:generix.theme theme-diff-add-bg theme-diff-add-fg theme-diff-add-word-bg
                     theme-diff-del-bg theme-diff-del-fg theme-diff-del-word-bg
                     theme-diff-hunk-bg theme-diff-hunk-fg)
                    (:generix.ui ui-diff-view ui-diff-coerce-file
                     diff-view-files diff-view-set-unified-text
                     diff-view-cursor-row diff-view-row-count
                     diff-view-visual-p diff-view-clear-visual
                     diff-view-selected-hunk-and-lines
                     diff-view-toggle-hunk diff-view-toggle-all-hunks
                     diff-view-jump-hunk
                     diff-view-on-activate diff-view-on-stage
                     diff-view-on-unstage diff-view-on-discard
                     diff-view-on-cursor-change diff-view-empty-text)))
      (let ((pkg (find-package (car spec))))
        (dolist (sym-name (cdr spec))
          (let* ((sym (find-symbol (symbol-name sym-name) pkg))
                 (doc (or (and (fboundp sym) (documentation sym 'function))
                          (and (find-class sym nil) (documentation (find-class sym) t))
                          (documentation sym 'variable)
                          (documentation sym 'type))))
            (unless (and doc (plusp (length doc)))
              (push (format nil "~A:~A" (car spec) sym-name) missing))))))
    (check (format nil "All new theme & ui-diff exported symbols have docstrings (missing: ~S)" missing)
           (null missing))))
