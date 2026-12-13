;;;; Wave G3: the shared editing core (soft wrap, readline keys, mouse
;;;; selection, clipboard), Notes on that core, the grouped Notes sidebar and
;;;; the Generix Super-Workbench name.
;;;;
;;;; Part 1 drives the core directly. Part 2 drives a headless Workbench on the
;;;; mock HAL with injected keys and pointer events. The notebook is a temporary
;;;; directory and Switchyard is a table in this process.

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.wave-g3-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.test-helpers)
  (:local-nicknames (#:wb #:generix.workbench) (#:ed #:generix.editor)))
(in-package #:generix.wave-g3-tests)

(defvar *session*)
(defvar *app*)
(defvar *win*)
(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

(defconstant +left+ #xff51)
(defconstant +up+ #xff52)
(defconstant +right+ #xff53)
(defconstant +down+ #xff54)
(defconstant +backspace+ #xff08)
(defconstant +delete+ #xffff)
(defconstant +return+ #xff0d)
(defconstant +escape+ #xff1b)
(defconstant +ctrl+ 4)
(defconstant +alt+ 8)
(defconstant +shift+ 1)

(defun engine () (session-engine *session*))
(defun clipboard () (backend-clipboard-get (engine-backend (engine))))
(defun set-clipboard (text) (backend-clipboard-set (engine-backend (engine)) text))

;;; ---------------------------------------------------------------------------
;;; Part 1. The core, with the smallest possible host
;;; ---------------------------------------------------------------------------

(defclass probe (ed:editor-core)
  ((buffer :initarg :buffer :accessor probe-buffer)
   (chords :initarg :chords :initform nil :reader probe-chords)))
(defmethod ed:editor-current-buffer ((probe probe)) (probe-buffer probe))
(defmethod ed:editor-chords-p ((probe probe)) (probe-chords probe))

(defun probe (text &key (mode :insert) cols chords (syntax :lisp))
  (let ((probe (make-instance 'probe :mode mode :chords chords
                                     :buffer (ed:make-editor-buffer :name "probe" :text text :syntax syntax))))
    (setf (ed:editor-wrap-cols probe) cols)
    probe))
(defun buf (probe) (probe-buffer probe))
(defun text (probe) (ed:buffer-text (buf probe)))
(defun at-cursor (probe) (list (ed:buffer-cursor-line (buf probe)) (ed:buffer-cursor-col (buf probe))))
(defun place (probe line col)
  (setf (ed:buffer-cursor-line (buf probe)) line (ed:buffer-cursor-col (buf probe)) col))
(defun k (probe ks &optional (mods 0)) (ed:editor-handle-key probe nil (engine) ks mods))
(defun typed (probe string) (loop for ch across string do (k probe (char-code ch))))
(defun selection (probe) (ed:buffer-selection-text (buf probe)))
(defun ticks (ms) (floor (* ms internal-time-units-per-second) 1000))

(defparameter *wrapped* "alpha beta gamma delta")   ; 22 characters

(defun wrap-layout-tests ()
  (check "A row ends after the last space that fits"
    (equal '(0 11 17) (ed:line-wrap-starts *wrapped* 10)))
  (check "A token longer than the row is cut at the edge"
    (equal '(0 10 20) (ed:line-wrap-starts (make-string 25 :initial-element #\x) 10)))
  (check "Words and a long URL wrap together: word break, hard breaks, then a hanging space"
    (equal '(0 4 16 28 41)
           (ed:line-wrap-starts "see https://example.com/a/very/long/path ok" 12)))
  (check "Without a wrap width a line is one row" (equal '(0) (ed:line-wrap-starts *wrapped* nil)))
  (check "A short or empty line is one row"
    (and (equal '(0) (ed:line-wrap-starts "short" 10)) (equal '(0) (ed:line-wrap-starts "" 10))))
  (let* ((probe (probe (format nil "short~%~A~%end" *wrapped*))) (b (buf probe)))
    (check "Display rows carry the buffer line of every visual row"
      (and (equal '((0 0 5) (1 0 11) (1 11 17) (1 17 22) (2 0 3)) (ed:buffer-display-rows b 10 10))
           (= 3 (ed:buffer-line-rows b 1 10)) (= 1 (ed:buffer-line-rows b 0 10))))
    (check "Only the first visual row of a line starts at column 0, where the gutter shows its number"
      (and (equal '(t t nil nil t)
                  (mapcar (lambda (row) (zerop (second row))) (ed:buffer-display-rows b 10 10)))
           (plusp (length ed:*wrap-marker*))))
    (place probe 1 12)
    (check "The cursor's visual row is found inside a wrapped line"
      (equal '(1 1 11) (multiple-value-list (ed:buffer-cursor-row b 10))))
    (let ((rows (ed:buffer-display-rows b 10 10)))
      (flet ((under (index x) (multiple-value-list (ed:buffer-row-position b rows index x 10))))
        (check "A click on a wrapped row lands in that row of the logical line"
          (and (equal '(1 14) (under 2 3)) (equal '(1 3) (under 1 3)) (equal '(0 2) (under 0 2))))
        (check "A click past the end of a row stays in that row"
          (and (equal '(1 10) (under 1 50)) (equal '(1 22) (under 3 50)) (equal '(0 5) (under 0 50))))
        (check "A click below the last row lands in the last line" (equal '(2 3) (under 9 50)))))
    ;; Up and Down go by visual row and keep their column.
    (setf (ed:editor-wrap-cols probe) 10)
    (place probe 1 14)
    (k probe +down+)
    (check "Down moves to the next visual row of the same line" (equal '(1 20) (at-cursor probe)))
    (k probe +down+)
    (check "Down from the last visual row enters the next line" (equal '(2 3) (at-cursor probe)))
    (k probe +up+) (k probe +up+)
    (check "Up returns through the rows to the column it started from" (equal '(1 14) (at-cursor probe)))
    (k probe +up+) (k probe +up+)
    (check "Up from the first visual row enters the line above" (equal '(0 3) (at-cursor probe)))
    (k probe +escape+)
    (place probe 1 14)
    (k probe #x6a)
    (check "Evil j moves by logical line, not by visual row"
      (and (eq :normal (ed:editor-mode probe)) (= 2 (ed:buffer-cursor-line b))))
    (place probe 1 14)
    (k probe #x67) (k probe #x6a)
    (check "Evil gj moves by visual row" (equal '(1 20) (at-cursor probe)))
    ;; Scrolling counts visual rows and stops when the last row reaches the bottom.
    (setf (ed:buffer-scroll-line b) 0 (ed:buffer-scroll-row b) 0)
    (check "Scrolling one row inside a wrapped line starts the view on its second row"
      (and (ed:buffer-scroll-by b 1 3 10) (ed:buffer-scroll-by b 1 3 10)
           (= 1 (ed:buffer-scroll-line b)) (= 1 (ed:buffer-scroll-row b))
           (equal '((1 11 17) (1 17 22) (2 0 3)) (ed:buffer-display-rows b 3 10))))
    (check "The view does not scroll past the last row"
      (and (not (ed:buffer-scroll-by b 5 3 10))
           (= 1 (ed:buffer-scroll-line b)) (= 1 (ed:buffer-scroll-row b))))
    (place probe 0 0)
    (ed:buffer-reveal-cursor b 3 10)
    (check "Revealing a cursor above the view scrolls up to it"
      (and (zerop (ed:buffer-scroll-line b)) (zerop (ed:buffer-scroll-row b))))
    (place probe 2 3)
    (ed:buffer-reveal-cursor b 2 10)
    (check "Revealing a cursor below the view puts its row at the bottom"
      (and (= 1 (ed:buffer-scroll-line b)) (= 2 (ed:buffer-scroll-row b))
           (equal '((1 17 22) (2 0 3)) (ed:buffer-display-rows b 2 10))))
    (setf (ed:buffer-extra-row-line b) 0 (ed:buffer-scroll-line b) 0 (ed:buffer-scroll-row b) 0)
    (check "A view's extra row (a result chip) takes one display row below its line"
      (and (= 2 (ed:buffer-line-rows b 0 10))
           (equal '((0 0 5) (0 nil nil) (1 0 11)) (ed:buffer-display-rows b 3 10))
           (equal '(1 3) (multiple-value-list
                          (ed:buffer-row-position b (ed:buffer-display-rows b 3 10) 2 3 10)))))))

(defun readline-tests ()
  (let* ((probe (probe (format nil "foo bar-baz qux~%next line"))) (b (buf probe)))
    (flet ((walk (ks mods count) (loop repeat count do (k probe ks mods) collect (at-cursor probe))))
      (check "Ctrl+Right jumps word by word and on into the next line"
        (equal '((0 3) (0 7) (0 11) (0 15) (1 4)) (walk +right+ +ctrl+ 5)))
      (check "Ctrl+Left jumps back word by word and into the line above"
        (equal '((1 0) (0 12) (0 8) (0 4) (0 0)) (walk +left+ +ctrl+ 5)))
      (check "Ctrl+Left at the start of the buffer stays there" (equal '((0 0)) (walk +left+ +ctrl+ 1)))
      (check "Alt+F jumps a word forward" (equal '((0 3) (0 7)) (walk #x66 +alt+ 2)))
      (check "Alt+B jumps a word back" (equal '((0 4) (0 0)) (walk #x62 +alt+ 2))))
    (check "Word motion changes no text and makes no undo record"
      (and (equal (format nil "foo bar-baz qux~%next line") (text probe)) (not (ed:buffer-undo b))))
    (place probe 0 6)
    (k probe #x65 +ctrl+)
    (check "Ctrl+E moves to the end of the line" (equal '(0 15) (at-cursor probe)))
    (k probe #x61 +ctrl+)
    (check "Ctrl+A moves to the start of the line" (equal '(0 0) (at-cursor probe))))
  (set-clipboard "CLIP")
  (let ((probe (probe "foo bar-baz qux")))
    (place probe 0 4)
    (k probe #x6b +ctrl+)
    (check "Ctrl+K deletes to the end of the line and keeps the text for Ctrl+Y"
      (and (equal "foo " (text probe)) (equal "bar-baz qux" (ed:editor-yank-register probe))
           (equal '(0 4) (at-cursor probe))))
    (check "A kill leaves the system clipboard alone" (equal "CLIP" (clipboard)))
    (k probe #x79 +ctrl+)
    (check "Ctrl+Y brings the killed text back" (equal "foo bar-baz qux" (text probe)))
    (ed:buffer-undo (buf probe)) (ed:buffer-undo (buf probe))
    (check "Each kill and yank is one undo step" (equal "foo bar-baz qux" (text probe)))
    (place probe 0 4)
    (k probe #x75 +ctrl+)
    (check "Ctrl+U deletes to the start of the line"
      (and (equal "bar-baz qux" (text probe)) (equal '(0 0) (at-cursor probe))
           (equal "foo " (ed:editor-yank-register probe)))))
  (let ((probe (probe "foo bar-baz qux")))
    (place probe 0 15)
    (k probe #x77 +ctrl+)
    (check "Ctrl+W deletes back to the previous white space" (equal "foo bar-baz " (text probe)))
    (k probe #x77 +ctrl+)
    (check "Ctrl+W again takes the word and the space after it"
      (and (equal "foo " (text probe)) (equal "bar-baz " (ed:editor-yank-register probe))))
    (ed:buffer-undo (buf probe))
    (check "Undo restores a killed word in one step" (equal "foo bar-baz " (text probe)))
    (ed:buffer-redo (buf probe))
    (check "Redo takes it away again" (equal "foo " (text probe))))
  (let ((probe (probe "foo bar-baz")))
    (place probe 0 11)
    (k probe +backspace+ +alt+)
    (check "Alt+Backspace deletes the word before the cursor, stopping at punctuation"
      (and (equal "foo bar-" (text probe)) (equal "baz" (ed:editor-yank-register probe))))
    (place probe 0 0)
    (k probe #x64 +alt+)
    (check "Alt+D deletes the word after the cursor"
      (and (equal " bar-" (text probe)) (equal "foo" (ed:editor-yank-register probe))))
    (place probe 0 2)
    (k probe #x68 +ctrl+)
    (check "Ctrl+H deletes the character before the cursor" (equal " ar-" (text probe)))
    (k probe #x64 +ctrl+)
    (check "Ctrl+D deletes the character under the cursor" (equal " r-" (text probe))))
  (let ((probe (probe (format nil "one~%two"))))
    (place probe 0 3)
    (k probe +delete+)
    (check "Delete at the end of a line joins the next line" (equal "onetwo" (text probe)))
    (ed:buffer-undo (buf probe))
    (place probe 1 0)
    (k probe #x77 +ctrl+)
    (check "Ctrl+W at the start of a line joins it to the line above" (equal "onetwo" (text probe)))))

(defun selection-tests ()
  (let* ((source (format nil "hello brave world~%second line")) (probe (probe source)) (b (buf probe)))
    (check "A press places the cursor and arms a drag"
      (and (= 1 (ed:editor-pointer-press probe 0 6 :now (ticks 10000)))
           (equal '(0 6) (at-cursor probe)) (ed:editor-dragging-p probe) (null (selection probe))))
    (check "Dragging selects from the press to the pointer"
      (and (ed:editor-pointer-drag probe 0 11) (equal "brave" (selection probe))
           (equal '(0 6 0 11) (multiple-value-list (ed:editor-selection-range probe)))))
    (check "A drag that does not move reports no change" (not (ed:editor-pointer-drag probe 0 11)))
    (ed:editor-pointer-drag probe 1 6)
    (check "The drag goes on across lines"
      (equal (format nil "brave world~%second") (selection probe)))
    (ed:editor-pointer-release probe)
    (check "Releasing ends the drag and keeps the selection"
      (and (not (ed:editor-dragging-p probe)) (not (ed:editor-pointer-drag probe 0 0))
           (equal (format nil "brave world~%second") (selection probe))))
    (set-clipboard "")
    (k probe #x63 +ctrl+)
    (check "Ctrl+C copies the selection to the system clipboard and the yank register"
      (and (equal (format nil "brave world~%second") (clipboard))
           (equal (clipboard) (ed:editor-yank-register probe)) (equal source (text probe))))
    (set-clipboard "")
    (k probe #x78 +ctrl+)
    (check "Ctrl+X cuts the selection to the clipboard"
      (and (equal "hello  line" (text probe)) (equal (format nil "brave world~%second") (clipboard))
           (equal '(0 6) (at-cursor probe)) (null (selection probe))))
    (k probe #x76 +ctrl+)
    (check "Ctrl+V pastes the clipboard at the cursor" (equal source (text probe)))
    ;; Typing over a selection.
    (ed:editor-pointer-press probe 0 6 :now (ticks 20000))
    (ed:editor-pointer-drag probe 0 11)
    (ed:editor-pointer-release probe)
    (typed probe "X")
    (check "Typing replaces the selection"
      (and (equal (format nil "hello X world~%second line") (text probe)) (null (selection probe))
           (equal '(0 7) (at-cursor probe))))
    (ed:buffer-undo b)
    (check "Replacing a selection is one undo step" (equal source (text probe)))
    (flet ((select-brave (now)
             (ed:editor-pointer-press probe 0 11 :now (ticks now))
             (ed:editor-pointer-drag probe 0 6)     ; right to left
             (ed:editor-pointer-release probe)))
      (select-brave 30000)
      (check "A selection dragged right to left has the same bounds" (equal "brave" (selection probe)))
      (k probe +backspace+)
      (check "Backspace deletes the selection" (equal (format nil "hello  world~%second line") (text probe)))
      (ed:buffer-undo b)
      (select-brave 40000)
      (k probe +delete+)
      (check "Delete deletes the selection" (equal (format nil "hello  world~%second line") (text probe)))
      (ed:buffer-undo b)
      (select-brave 50000)
      (set-clipboard "calm")
      (k probe #x76 +ctrl+)
      (check "Ctrl+V replaces the selection with the clipboard"
        (equal (format nil "hello calm world~%second line") (text probe)))
      (ed:buffer-undo b)
      (check "Pasting over a selection is one undo step" (equal source (text probe)))
      (select-brave 60000)
      (k probe +left+)
      (check "A plain motion lets go of the selection and changes nothing"
        (and (null (selection probe)) (equal source (text probe)))))
    (place probe 1 3)
    (set-clipboard "")
    (k probe #x63 +ctrl+)
    (check "Ctrl+C with nothing selected copies the current line"
      (and (equal (format nil "second line~%") (clipboard)) (equal source (text probe))))
    (place probe 0 6)
    (k probe +right+ +shift+) (k probe +right+ +shift+)
    (check "Shift+Right extends a selection from the cursor" (equal "br" (selection probe)))
    (k probe +right+ (logior +shift+ +ctrl+))
    (check "Ctrl+Shift+Right extends it by a word" (equal "brave" (selection probe))))
  ;; Double and triple clicks.
  (let ((probe (probe (format nil "hello brave-new world~%second line"))))
    (check "A second press in the same place selects the word under the pointer"
      (and (= 1 (ed:editor-pointer-press probe 0 8 :now (ticks 10000)))
           (= 2 (ed:editor-pointer-press probe 0 8 :now (ticks 10100)))
           (equal "brave-new" (selection probe))))
    (check "A third press selects the logical line"
      (and (= 3 (ed:editor-pointer-press probe 0 8 :now (ticks 10200)))
           (equal "hello brave-new world" (selection probe))))
    (check "A fourth press starts over with a plain cursor"
      (and (= 1 (ed:editor-pointer-press probe 0 8 :now (ticks 10300)))
           (null (selection probe)) (equal '(0 8) (at-cursor probe))))
    (check "A slow second press is a new single click"
      (and (= 1 (ed:editor-pointer-press probe 0 8 :now (ticks 20000)))
           (= 1 (ed:editor-pointer-press probe 0 8 :now (ticks 21000)))
           (null (selection probe))))
    (check "A second press somewhere else is a new single click"
      (and (= 1 (ed:editor-pointer-press probe 1 2 :now (ticks 21100))) (null (selection probe)))))
  ;; A drag across the visual rows of one wrapped line.
  (let* ((probe (probe *wrapped* :cols 10)) (b (buf probe)) (rows (ed:buffer-display-rows b 10 10)))
    (multiple-value-bind (line col) (ed:buffer-row-position b rows 0 2 10)
      (ed:editor-pointer-press probe line col :now (ticks 10000)))
    (multiple-value-bind (line col) (ed:buffer-row-position b rows 2 3 10)
      (ed:editor-pointer-drag probe line col))
    (check "A drag from the first to the third visual row selects within one logical line"
      (and (equal "pha beta gamma del" (selection probe))
           (equal '(0 2 0 20) (multiple-value-list (ed:editor-selection-range probe))))))
  ;; Outside Insert mode the mouse makes Evil Visual selections.
  (let ((probe (probe (format nil "hello brave world~%second line") :mode :normal)))
    (ed:editor-pointer-press probe 0 6 :now (ticks 10000))
    (check "A plain click in Normal mode stays in Normal mode" (eq :normal (ed:editor-mode probe)))
    (ed:editor-pointer-drag probe 0 10)
    (check "A drag in Normal mode is a Visual selection of the same characters"
      (and (eq :visual (ed:editor-mode probe))
           (equal '(0 6 0 11 nil) (multiple-value-list (ed:editor-selection-range probe)))))
    (ed:editor-pointer-release probe)
    (set-clipboard "")
    (k probe #x79)
    (check "y yanks the dragged selection to the clipboard and returns to Normal mode"
      (and (equal "brave" (clipboard)) (eq :normal (ed:editor-mode probe))))
    (ed:editor-pointer-press probe 1 2 :now (ticks 20000))
    (ed:editor-pointer-press probe 1 2 :now (ticks 20100))
    (check "A double click in Normal mode selects the word in Visual mode"
      (and (eq :visual (ed:editor-mode probe))
           (equal '(1 0 1 6 nil) (multiple-value-list (ed:editor-selection-range probe)))))
    (ed:editor-pointer-press probe 1 2 :now (ticks 20200))
    (check "A triple click in Normal mode selects the line in Visual Line mode"
      (and (eq :visual-line (ed:editor-mode probe))
           (equal '(1 0 1 11 t) (multiple-value-list (ed:editor-selection-range probe)))))
    (set-clipboard "")
    (k probe #x63 +ctrl+)
    (check "Ctrl+C copies a Visual Line selection with its line break"
      (and (equal (format nil "second line~%") (clipboard)) (eq :normal (ed:editor-mode probe))))))

(defun evil-clipboard-tests ()
  (let* ((probe (probe (format nil "one~%two~%three") :mode :normal)) (b (buf probe)))
    (set-clipboard "")
    (k probe #x79) (k probe #x79)
    (check "yy yanks the line to the system clipboard"
      (and (equal (format nil "one~%") (clipboard)) (equal (clipboard) (ed:editor-yank-register probe))))
    (k probe #x70)
    (check "p pastes the yanked line below" (equal (format nil "one~%one~%two~%three") (text probe)))
    (k probe #x75)
    (check "u undoes the paste" (equal (format nil "one~%two~%three") (text probe)))
    (k probe #x72 +ctrl+)
    (check "Ctrl+R redoes it" (equal (format nil "one~%one~%two~%three") (text probe)))
    (k probe #x75)
    (set-clipboard "from elsewhere")
    (place probe 0 2)
    (k probe #x70)
    (check "p pastes what another program put on the clipboard"
      (equal (format nil "onefrom elsewhere~%two~%three") (text probe)))
    (k probe #x75)
    (place probe 1 0)
    (k probe #x64) (k probe #x64)
    (check "dd deletes the line into the clipboard"
      (and (equal (format nil "one~%three") (text probe)) (equal (format nil "two~%") (clipboard))))
    (place probe 0 0)
    (k probe #x50 +shift+)
    (check "P pastes it above" (equal (format nil "two~%one~%three") (text probe)))
    (place probe 0 0)
    (k probe #x76) (k probe #x6c) (k probe #x6c)
    (k probe #x64)
    (check "v, a motion and d cut the characters into the clipboard"
      (and (equal (format nil "~%one~%three") (text probe)) (equal "two" (clipboard))
           (eq :normal (ed:editor-mode probe))))
    (check "The buffer edits above changed its revision, which is how a host sees an edit"
      (plusp (ed:buffer-revision b)))
    (k probe #x2f) (typed probe "thr") (k probe +return+)
    (check "/ searches forward from the cursor"
      (and (equal '(2 0) (at-cursor probe)) (not (ed:editor-minibuffer-active-p probe))
           (equal "thr" (ed:editor-search-pattern probe))))
    (k probe #x69) (typed probe "X") (k probe +escape+)
    (check "i enters Insert mode and Escape leaves it"
      (and (equal (format nil "~%one~%Xthree") (text probe)) (eq :normal (ed:editor-mode probe)))))
  ;; A host that keeps the SLIME prefix chords, like the standalone Lisp Editor.
  (let ((probe (probe "alpha beta" :mode :insert :chords t)))
    (set-clipboard "kept")
    (k probe #x63 +ctrl+)
    (check "With prefix chords on, Ctrl+C alone starts a chord and copies nothing"
      (and (equal "kept" (clipboard)) (equal "alpha beta" (text probe))))
    (k probe +escape+)
    (ed:editor-pointer-press probe 0 0 :now (ticks 10000))
    (ed:editor-pointer-drag probe 0 5)
    (k probe #x63 +ctrl+)
    (check "With a selection, Ctrl+C copies even there" (equal "alpha" (clipboard))))
  (let ((probe (probe (format nil "- item~%  nested") :syntax :markdown)))
    (place probe 1 8)
    (k probe +return+)
    (check "A new line in a Markdown buffer keeps the indentation of its line"
      (and (equal (format nil "- item~%  nested~%  ") (text probe)) (equal '(2 2) (at-cursor probe))
           (eq :markdown (ed:buffer-syntax (buf probe)))))
    (check "A .md pathname makes a Markdown buffer and a .lisp pathname a Lisp one"
      (and (eq :markdown (ed:buffer-syntax (ed:make-editor-buffer :pathname #p"/tmp/x/page.md")))
           (eq :lisp (ed:buffer-syntax (ed:make-editor-buffer :pathname #p"/tmp/x/code.lisp")))))))

(defun setting-tests ()
  (check ":editor-line-wrap is a registered setting and defaults to on"
    (and (find-setting :editor-line-wrap) (eq t (setting-value :editor-line-wrap))
         (ed:editor-line-wrap-p)))
  (check "*editor-line-wrap* overrides the setting"
    (and (let ((ed:*editor-line-wrap* nil)) (not (ed:editor-line-wrap-p)))
         (let ((ed:*editor-line-wrap* t)) (ed:editor-line-wrap-p)))))

;;; ---------------------------------------------------------------------------
;;; Part 2. The Workbench, through injected input
;;; ---------------------------------------------------------------------------

(defun pump (&optional (n 1)) (dotimes (i n) (session-step *session* :timeout-ms 0)))
(defun key (ks &optional (mods 0))
  (let ((backend (session-backend *session*)))
    (hal-inject-key backend 0 ks mods 1)
    (hal-inject-key backend 0 ks mods 0)
    (pump 2)))
(defun at (x y)
  (let ((root (ui-app-root *app*)) (entry (window-entry *win*)))
    (hal-inject-pointer-motion (session-backend *session*)
      (coerce (+ x (surface-entry-x entry) (generix.ui::root-origin-x root)) 'single-float)
      (coerce (+ y (surface-entry-y entry) (generix.ui::root-origin-y root)) 'single-float))
    (pump)))
(defun press (button state)
  (hal-inject-pointer-button (session-backend *session*) button state 0)
  (pump))
(defun click-xy (x y) (at x y) (press 272 1) (press 272 0))
(defun click (node) (click-xy (+ (ui-x node) 5) (+ (ui-y node) 6)) (pump))
(defun find-id (id &optional (node (ui-app-root *app*)))
  (if (equal id (ui-id node)) node
      (and (typep node 'ui-container) (loop for kid in (ui-children node) thereis (find-id id kid)))))
(defun view () (wb:workbench-code *app*))
(defun buffer () (wb:code-buffer (view)))
(defun note-view () (find-id :note-view))
(defun note-buffer () (wb:code-buffer (note-view)))
(defun focused () (ui-focused-node (ui-app-root *app*)))
(defun cursor (buffer) (list (ed:buffer-cursor-line buffer) (ed:buffer-cursor-col buffer)))

(defun cell (view row col)
  "Root coordinates of the middle of column COL on display row ROW of VIEW."
  (values (+ (ui-x view) wb::+gutter+ (* col (wb::advance)))
          (+ (ui-y view) 3 (* row 21) 10)))
(defun click-cell (view row col) (multiple-value-call #'click-xy (cell view row col)))
(defun drag-cells (view row col to-row to-col)
  (multiple-value-call #'at (cell view row col))
  (press 272 1)
  (multiple-value-call #'at (cell view to-row to-col))
  (press 272 0))

(defun title-tests ()
  (check "The Workbench window is titled Generix Super-Workbench"
    (equal "Generix Super-Workbench" (app-title *app*)))
  (check "The application registry lists it under the same name"
    (equal "Generix Super-Workbench"
           (generix.protocol::application-title (generix.protocol::find-application 'wb:lisp-workbench))))
  (check "No Workbench source still says Genera Super-Workbench or Genera Workbench"
    (loop for file in (directory (merge-pathnames "apps/workbench/*.lisp" (truename "generix.asd")))
          for source = (uiop:read-file-string file)
          never (or (search "Genera Super-Workbench" source) (search "Genera Workbench" source)))))

(defun long-line () (format nil "~{~A~^ ~}" (loop for i from 0 below 80 collect (format nil "w~2,'0D" i))))

(defun code-view-tests ()
  (let ((view (view)) (line (long-line)))
    (check "Code is edited by the shared editing core and opens in Insert mode"
      (and (typep view 'ed:editor-core) (eq :insert (ed:editor-mode view))
           (eq (buffer) (ed:editor-current-buffer view))))
    (ed:buffer-replace-text (buffer) (format nil "~A~%(short)~%" line))
    (wb::edited view) (pump 2)
    (ui-focus (ui-app-root *app*) view)
    (let* ((cols (ed:editor-wrap-cols view)) (starts (ed:line-wrap-starts line cols)))
      (check "The Code view wraps a long line to its own width"
        (and (integerp cols) (> cols 20) (< cols (length line)) (>= (length starts) 2)
             (zerop (ed:buffer-scroll-col (buffer)))))
      (click-cell view 1 3)
      (check "A click on the second visual row lands in that row of the long line"
        (equal (list 0 (+ (second starts) 3)) (cursor (buffer))))
      (click-cell view (length starts) 2)
      (check "The line below a wrapped line starts under its last visual row"
        (equal '(1 2) (cursor (buffer))))
      (click-cell view 0 4)
      (key +down+)
      (check "Down moves one visual row and keeps the column"
        (equal (list 0 (+ (second starts) 4)) (cursor (buffer))))
      (key +up+)
      (check "Up moves back" (equal '(0 4) (cursor (buffer))))
      ;; Drag across a wrap, with the buttons and keys of the real input path.
      (drag-cells view 0 4 1 6)
      (let ((expected (subseq line 4 (+ (second starts) 6))))
        (check "Dragging with button 1 held selects across the wrapped rows"
          (and (equal expected (ed:buffer-selection-text (buffer)))
               (not (ed:editor-dragging-p view)) (eq :insert (ed:editor-mode view))))
        (set-clipboard "")
        (key #x63 +ctrl+)
        (check "Ctrl+C in Code copies the selection to the system clipboard"
          (and (equal expected (clipboard)) (equal line (aref (ed:buffer-lines (buffer)) 0))))
        (key #x58)
        (check "Typing over the selection replaces it"
          (equal (concatenate 'string (subseq line 0 4) "X" (subseq line (+ (second starts) 6)))
                 (aref (ed:buffer-lines (buffer)) 0)))
        (key #x7a +ctrl+)
        (check "Ctrl+Z restores the replaced text in one step"
          (equal line (aref (ed:buffer-lines (buffer)) 0)))
        (drag-cells view 0 4 1 6)
        (set-clipboard "")
        (key #x78 +ctrl+)
        (check "Ctrl+X cuts the selection to the clipboard"
          (and (equal expected (clipboard))
               (equal (concatenate 'string (subseq line 0 4) (subseq line (+ (second starts) 6)))
                      (aref (ed:buffer-lines (buffer)) 0))))
        (key #x76 +ctrl+)
        (check "Ctrl+V pastes it back" (equal line (aref (ed:buffer-lines (buffer)) 0)))))
    ;; Multi-click, readline keys and Evil, all through the session.
    (click-cell view 0 5) (click-cell view 0 5)
    (check "A double click selects the word under the pointer" (equal "w01" (ed:buffer-selection-text (buffer))))
    (click-cell view 0 5)
    (check "A triple click selects the logical line, wrapped rows and all"
      (equal line (ed:buffer-selection-text (buffer))))
    (click-cell view 0 0)
    (key +right+ +ctrl+)
    (check "Ctrl+Right jumps a word in Code" (equal '(0 3) (cursor (buffer))))
    (key #x66 +alt+)
    (check "Alt+F jumps a word in Code" (equal '(0 7) (cursor (buffer))))
    (key #x62 +alt+)
    (check "Alt+B jumps back" (equal '(0 4) (cursor (buffer))))
    (key #x65 +ctrl+)
    (check "Ctrl+E moves to the end of the logical line" (equal (list 0 (length line)) (cursor (buffer))))
    (key #x77 +ctrl+)
    (check "Ctrl+W deletes the last word" (equal (subseq line 0 (- (length line) 3))
                                                 (aref (ed:buffer-lines (buffer)) 0)))
    (key #x7a +ctrl+)
    (key #x61 +ctrl+)
    (check "Ctrl+A moves to the start of the line" (equal '(0 0) (cursor (buffer))))
    (key +escape+)
    (check "Escape reaches Evil Normal mode" (eq :normal (ed:editor-mode view)))
    (set-clipboard "")
    (key #x79) (key #x79)
    (check "yy in Code yanks the line to the system clipboard"
      (and (equal (format nil "~A~%" line) (clipboard)) (equal line (aref (ed:buffer-lines (buffer)) 0))))
    (key #x70)
    (check "p pastes it below"
      (and (equal line (aref (ed:buffer-lines (buffer)) 1)) (equal "(short)" (aref (ed:buffer-lines (buffer)) 2))))
    (key #x75)
    (check "u undoes the paste" (equal "(short)" (aref (ed:buffer-lines (buffer)) 1)))
    (key #x2f) (key #x73) (key #x68) (key +return+)
    (check "/ searches from the Code view's own prompt"
      (and (equal '(1 1) (cursor (buffer))) (not (ed:editor-minibuffer-active-p view))))
    (key #x69)
    (check "i returns to Insert mode" (eq :insert (ed:editor-mode view)))
    (let ((ed:*editor-line-wrap* nil))
      (wb::edited view) (pump 2)
      (check "With wrap off the view scrolls sideways instead"
        (and (null (ed:editor-wrap-cols view))
             (equal (list (list 0 0 (length line))) (subseq (wb::display-rows view) 0 1)))))
    (wb::edited view) (pump 2)))

;;; Notes. Switchyard is this table.
(defvar *sw-lock* (sb-thread:make-mutex :name "Fake Switchyard"))
(defvar *sw-notes* nil "Each note is (id title content revision).")
(defvar *sw-calls* nil "Each call is (operation id), newest first.")
(defvar *now* 0 "Milliseconds on the injected notes clock.")

(defun fake-switchyard (op &key id title content revision)
  (declare (ignore revision))
  (sb-thread:with-mutex (*sw-lock*)
    (push (list op id) *sw-calls*)
    (flet ((page (note)
             (wb:make-page :kind :switchyard :id (first note) :title (second note)
                           :revision (princ-to-string (fourth note)))))
      (ecase op
        (:list (append (mapcar #'page *sw-notes*)
                       (list (wb:make-page :kind :artifact :id "demo" :title "Demo artifact"))))
        (:read (let ((note (or (assoc id *sw-notes* :test #'equal) (error "No note ~A" id))))
                 (values (third note) (princ-to-string (fourth note)))))
        (:publish
         (let ((note (and id (or (assoc id *sw-notes* :test #'equal) (error "No note ~A" id)))))
           (cond (note (setf (third note) content) (incf (fourth note)))
                 (t (setf note (list (format nil "note-~D" (1+ (length *sw-notes*))) title content 1)
                          *sw-notes* (append *sw-notes* (list note)))))
           (page note)))))))
(defun sw-count (op &optional (id nil id-p))
  (sb-thread:with-mutex (*sw-lock*)
    (count-if (lambda (call) (and (eq op (first call)) (or (not id-p) (equal id (second call))))) *sw-calls*)))
(defun sw-content (id)
  (sb-thread:with-mutex (*sw-lock*) (third (assoc id *sw-notes* :test #'equal))))

(defun write-fixture (relative text)
  (let ((path (merge-pathnames relative wb:*notes-dir*)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string text s))))
(defun wait-for-notes ()
  (loop repeat 4000 do (pump)
        unless (wb::notes-busy-p *app*) return (progn (pump 2) t)
        do (sleep .001)
        finally (error "Notes worker timed out")))
(defun table () (find-id :note-pages))
(defun labels-shown () (mapcar #'ui-label-text (ui-children (table))))
(defun row (label)
  (or (find label (ui-children (table)) :key #'ui-label-text :test #'string=)
      (error "No row ~S among ~S" label (labels-shown))))
(defun shown-p (label) (and (member label (labels-shown) :test #'string=) t))
(defun depth (label) (generix.ui::row-depth (row label)))
(defun sync-label () (ui-label-text (find-id :note-status)))

(defun notes-tree-tests ()
  (invoke-command 'wb:open-workbench-notes nil)
  (wait-for-notes)
  (let ((table (table)) (filter (find-id :note-filter)))
    (check "The page rows are the four local pages, two Switchyard notes and an artifact"
      (and (eq :notes (wb:workbench-mode *app*)) (= 7 (length (ui-rows table)))
           (every (lambda (row) (typep (first row) 'wb:page)) (ui-rows table))))
    (check "The sidebar has a SilverBullet section with the folder tree and a separate Switchyard Notes section"
      (equal '("▾ SilverBullet" "▾ Memory" "First steps" "▾ Projects" "▾ nested" "Road map"
               "▾ Skills" "Guide" "Home page"
               "▾ Switchyard Notes" "Remote page" "Plan" "Demo artifact")
             (labels-shown)))
    (check "Folders, nested folders and their pages are indented by depth"
      (equal '(0 1 2 1 2 3 1 2 1 0 1 1 1)
             (mapcar #'generix.ui::row-depth (ui-children table))))
    (check "Sections and folders show how many notes they hold"
      (equal '(4 1 1 1 1 3)
             (mapcar #'wb::branch-count
                     (mapcar #'row '("▾ SilverBullet" "▾ Memory" "▾ Projects" "▾ nested" "▾ Skills"
                                     "▾ Switchyard Notes")))))
    (check "Hidden folders, non-Markdown files and the outbox are not pages"
      (notany (lambda (label) (or (search "Secret" label) (search "plug" label))) (labels-shown)))
    (check "Listing Switchyard notes reads none of them" (and (= 1 (sw-count :list)) (zerop (sw-count :read))))
    ;; Folding.
    (let ((selected (ui-value table)))
      (click (row "▾ Projects"))
      (check "Clicking a folder folds it: its chevron turns and its pages leave the list"
        (and (shown-p "▸ Projects") (not (shown-p "▾ nested")) (not (shown-p "Road map"))
             (shown-p "Guide") (shown-p "Remote page")))
      (check "Folding selects nothing, opens nothing and keeps every page row"
        (and (eq selected (ui-value table)) (= 7 (length (ui-rows table)))
             (not (generix.ui::eligible-p (note-view) (ui-app-root *app*)))))
      (click (row "▸ Projects"))
      (check "Clicking it again unfolds it, with its nested folder as it was"
        (and (shown-p "▾ Projects") (shown-p "▾ nested") (shown-p "Road map")))
      (click (row "▾ nested"))
      (check "A nested folder folds by itself"
        (and (shown-p "▸ nested") (not (shown-p "Road map")) (shown-p "▾ Projects")))
      (click (row "▸ nested"))
      (click (row "▾ Switchyard Notes"))
      (check "The Switchyard Notes section folds without touching SilverBullet"
        (and (shown-p "▸ Switchyard Notes") (not (shown-p "Remote page")) (not (shown-p "Demo artifact"))
             (shown-p "First steps") (shown-p "▾ SilverBullet")))
      (click (row "▾ SilverBullet"))
      (check "With both sections folded only their headers remain"
        (equal '("▸ SilverBullet" "▸ Switchyard Notes") (labels-shown)))
      (click (row "▸ SilverBullet")) (click (row "▸ Switchyard Notes"))
      (check "Unfolding both brings back the whole tree" (= 13 (length (ui-children table)))))
    ;; The filter lists matches flat.
    (setf (ui-value filter) "fstp") (pump)
    (check "A filter lists its matches flat, without sections"
      (and (equal '("First steps") (labels-shown)) (= 1 (length (ui-rows table)))))
    (setf (ui-value filter) "") (pump)
    (check "Clearing the filter restores the tree" (= 13 (length (ui-children table))))
    ;; Opening pages.
    (click (row "Road map")) (pump)
    (check "Clicking a page in a nested folder opens it in the editor"
      (and (equal "Road.md" (ed:buffer-name (note-buffer))) (eq (note-view) (focused))
           (eq (ui-object (row "Road map")) (ui-value table))))
    (click (row "Home page")) (pump)
    (check "A page in the root of the notebook opens too"
      (and (equal "index.md" (ed:buffer-name (note-buffer))) (equal "# Home page" (ed:buffer-text (note-buffer)))))
    (click (row "First steps")) (pump)
    (click (row "▾ Skills"))
    (setf (ed:buffer-cursor-line (note-buffer)) 1 (ed:buffer-cursor-col (note-buffer)) 9)
    (ui-focus (ui-app-root *app*) (note-view))
    (key #x2e +alt+)
    (check "Following a link into a folded folder unfolds it and selects the page"
      (and (equal "Guide.md" (ed:buffer-name (note-buffer))) (shown-p "▾ Skills") (shown-p "Guide")
           (eq (ui-object (row "Guide")) (ui-value table))))))

(defun notes-editor-tests ()
  (let ((view (note-view)))
    (check "Notes and Code are the same editor class on the same editing core"
      (and (eq (class-of view) (class-of (view))) (typep view 'ed:editor-core) (not (eq view (view)))))
    (click (row "First steps")) (pump)
    (check "A note opens as Markdown, in Insert mode, with the keyboard in the editor"
      (and (eq :markdown (ed:buffer-syntax (note-buffer))) (eq :insert (ed:editor-mode view))
           (eq view (focused))))
    (ed:buffer-replace-text (note-buffer) (format nil "# First steps~%~A~%last" (long-line)))
    (wb::edited view) (pump 2)
    (let* ((line (long-line)) (starts (ed:line-wrap-starts line (ed:editor-wrap-cols view))))
      (check "A long paragraph wraps in Notes" (>= (length starts) 2))
      (click-cell view 2 3)
      (check "A click on a wrapped row of a note lands in that row"
        (equal (list 1 (+ (second starts) 3)) (cursor (note-buffer))))
      (drag-cells view 1 2 2 5)
      (set-clipboard "")
      (key #x63 +ctrl+)
      (check "Drag-select and Ctrl+C work in Notes as in Code"
        (equal (subseq line 2 (+ (second starts) 5)) (clipboard))))
    (click-cell view 0 2) (click-cell view 0 2)
    (check "A double click selects a word of the note" (equal "First" (ed:buffer-selection-text (note-buffer))))
    (key #x4e)
    (check "Typing replaces it" (equal "# N steps" (aref (ed:buffer-lines (note-buffer)) 0)))
    (key #x7a +ctrl+)
    (check "Ctrl+Z restores it" (equal "# First steps" (aref (ed:buffer-lines (note-buffer)) 0)))
    (key #x65 +ctrl+) (key #x77 +ctrl+)
    (check "Ctrl+E and Ctrl+W work in a note" (equal "# First " (aref (ed:buffer-lines (note-buffer)) 0)))
    (key #x7a +ctrl+)
    (key +escape+)
    (set-clipboard "")
    (key #x79) (key #x79)
    (check "Escape and yy yank a line of a note to the clipboard"
      (and (eq :normal (ed:editor-mode view)) (equal (format nil "# First steps~%") (clipboard))))
    (key #x69)
    (key +return+ +ctrl+)
    (check "Ctrl+Enter in a note still evaluates nothing" (null (wb::active-job *app*))))
  ;; A Switchyard note: fetched on demand, cached, and synced after ten idle seconds.
  (setf *now* 1000)
  (click (row "Remote page")) (wait-for-notes)
  (let ((view (note-view)))
    (flet ((entry () (find (note-buffer) (wb::open-entries (wb::notes-model *app*)) :key #'wb::entry-buffer)))
      (check "Clicking a Switchyard note fetches it once and writes the disk cache"
        (and (equal "# Remote page" (ed:buffer-text (note-buffer))) (= 1 (sw-count :read "remote"))
             (probe-file (wb::note-cache-path "remote")) (eq :markdown (ed:buffer-syntax (note-buffer)))
             (eq view (focused)) (eq :insert (ed:editor-mode view))))
      (click (row "Plan")) (wait-for-notes)
      (click (row "Remote page")) (pump 2)
      (check "Coming back to a fetched note makes no second request"
        (and (= 1 (sw-count :read "remote")) (equal "# Remote page" (ed:buffer-text (note-buffer)))))
      (check "A note that was only opened is not dirty" (and (not (wb::entry-dirty-p (entry))) (equal "Synced" (sync-label))))
      (key #x61)
      (check "A typed character marks the note edited and schedules the sync"
        (and (equal "a# Remote page" (ed:buffer-text (note-buffer))) (wb::entry-dirty-p (entry))
             (zerop (sw-count :publish)) (equal "Edited — auto-sync in 10s" (sync-label))))
      (setf *now* 6000) (pump)
      (key +right+ +ctrl+)
      (check "Moving the cursor is not an edit: the countdown goes on"
        (and (equal "Edited — auto-sync in 5s" (sync-label)) (zerop (sw-count :publish))))
      ;; An Evil edit counts like a typed one.
      (key +escape+) (key #x79) (key #x79) (key #x70) (key #x69)
      (check "An Evil yy and p edit restarts the ten seconds"
        (and (equal (format nil "a# Remote page~%a# Remote page") (ed:buffer-text (note-buffer)))
             (equal "Edited — auto-sync in 10s" (sync-label))))
      (setf *now* 15999) (pump)
      (check "Nothing is sent before ten idle seconds have passed" (zerop (sw-count :publish)))
      (setf *now* 16000) (pump)
      (wait-for-notes)
      (check "Ten idle seconds send the whole note once"
        (and (= 1 (sw-count :publish)) (equal (format nil "a# Remote page~%a# Remote page") (sw-content "remote"))
             (not (wb::entry-dirty-p (entry))) (equal "Synced" (sync-label))))
      ;; Cut and paste with the mouse and the clipboard are edits too.
      (click-cell view 0 0) (click-cell view 0 0)
      (key #x78 +ctrl+)
      (check "Cutting a selection in a Switchyard note marks it edited"
        (and (equal "a" (clipboard)) (wb::entry-dirty-p (entry))
             (equal (format nil "# Remote page~%a# Remote page") (ed:buffer-text (note-buffer)))))
      (setf *now* 40000) (pump) (wait-for-notes)
      (check "That edit is synced in its turn"
        (and (= 2 (sw-count :publish)) (not (wb::entry-dirty-p (entry))))))))

(defun run-workbench-part ()
  (pump 4)
  (key #x65 #x40)
  (let* ((*win* (session-workbench-win *session*)) (*app* (native-window-app *win*))
         ;; Two clicks may be many frames apart on a loaded machine.
         (ed:*editor-multi-click-ms* 5000))
    (check "Super+e opens the Workbench" (typep *app* 'wb:workbench-app))
    (pump 4)
    (title-tests)
    (code-view-tests)
    (notes-tree-tests)
    (notes-editor-tests)
    (wait-for-notes)
    (let ((state (wb::notes-model *app*)))
      (window-close-request *win* (session-engine *session*))
      (loop repeat 4000 while (or (wb::note-worker state) (wb::note-queue state)) do (sleep .001))
      (pump 4))
    (check "Closing the window clears the session's Workbench" (null (session-workbench-win *session*)))))

(with-checks ("Wave G3")
  (with-temp-dir (dir "wave-g3-")
    (let* ((wb:*notes-dir* dir)
           (wb:*notes-outbox-dir* (merge-pathnames "outbox/" dir))
           (wb::*notes-cache-dir* (merge-pathnames "cache/" dir))
           (wb:*notes-clock-fn* (lambda () *now*))
           (generix.switchyard-app::*next-poll* most-positive-fixnum)
           (wb:*switchyard-notes-provider* 'fake-switchyard))
      (assert (not (uiop:subpathp dir (merge-pathnames "Documents/" (user-homedir-pathname)))))
      (setf *sw-notes* (list (list "remote" "Remote page" "# Remote page" 1) (list "plan" "Plan" "# Plan" 1)))
      (write-fixture "index.md" "# Home page")
      (write-fixture "Memory/Start.md" (format nil "# First steps~%Read [[Skills/Guide|the guide]]."))
      (write-fixture "Skills/Guide.md" "# Guide")
      (write-fixture "Projects/nested/Road.md" "# Road map")
      (write-fixture ".hidden/Secret.md" "# Secret page")
      (write-fixture "_plug/Plug.md" "# A plug page")
      (write-fixture "Memory/readme.txt" "not a page")
      (let ((*session* (make-workspace-session :library "build/libhal_mock.so" :headless-p t :nested-p nil
                                               :width 1280 :height 800
                                               :launch-listener-p nil :launch-inspector-p nil)))
        (unwind-protect
             (progn
               (setting-tests)
               (wrap-layout-tests)
               (readline-tests)
               (selection-tests)
               (evil-clipboard-tests)
               (run-workbench-part))
          (destroy-desktop-session *session*))))))
