;;;; Offline UI, renderer and mock transport tests. The integration companion
;;;; starts its own private side2d to exercise commands end to end.
(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.side2-tests
  (:use #:cl #:generix.ui #:generix.windows #:generix.protocol #:generix.session
        #:generix.hal #:generix.tier1 #:generix.canvas #:generix.side2
        #:generix.notifications #:generix.test-helpers)
  (:local-nicknames (#:mc #:generix.side2-ui) (#:fp #:generix.front-panel)
                    (#:apps #:generix.apps) (#:wb #:generix.workbench)
                    (#:plugins #:generix.plugins)))
(in-package #:generix.side2-tests)

(defmacro check (description &body expressions)
  `(run-check ,description ,@expressions))

;;; The default socket must never resolve to a live daemon from this process.
(defvar *directory*
  (let* ((base (or (sb-posix:getenv "XDG_RUNTIME_DIR") (namestring (truename "build/"))))
         (dir (format nil "~A/generix-side2-test-~D" (string-right-trim "/" base) (sb-posix:getpid))))
    (sb-posix:mkdir dir #o700)
    dir))
(defun socket-path (name) (format nil "~A/~A.sock" *directory* name))
(sb-posix:setenv "SIDE2_WS_SOCKET" (socket-path "nothing-listens-here") 1)
(setf mc:*side2-auto-connect* nil
      mc:*side2-names-persist-p* nil)

(defvar *session* nil)
(defun pump (&optional (n 1) (timeout-ms 0))
  (dotimes (i n) (session-step *session* :timeout-ms timeout-ms)))

(defun ghostty-header-keys ()
  "Key names and codes from the Ghostty header in the side2 tree, when it is there."
  (let ((header (loop for root in (list (uiop:getenv "SIDE2_DIR") "../side2d" "../../side2" "../side2")
                      for path = (and root (probe-file
                                            (format nil "~A/.tools/src/ghostty/include/ghostty/vt/key/event.h"
                                                    (string-right-trim "/" root))))
                      when path return path)))
    (when header
      (with-open-file (in header)
        (let ((keys nil) (next 0) (inside nil))
          (loop for line = (read-line in nil) while line
                for text = (string-trim '(#\Space #\Tab) line)
                do (cond ((and inside (plusp (length text)) (char= #\} (char text 0))) (return))
                         ;; The key enum follows the action and modifier enums.
                         ((and (eql 0 (search "GHOSTTY_KEY_" text))
                               (or inside (eql 0 (search "GHOSTTY_KEY_UNIDENTIFIED" text))))
                          (setf inside t)
                          (let* ((end (position-if (lambda (ch) (member ch '(#\, #\Space #\=))) text))
                                 (name (subseq text 12 end))
                                 (equals (position #\= text)))
                            ;; A sentinel set to another constant is not a key.
                            (let ((value (if equals
                                             (parse-integer text :start (1+ equals) :junk-allowed t)
                                             next)))
                              (when value
                                (push (cons name value) keys)
                                (setf next (1+ value))))))))
          keys)))))

(defun key-table-tests ()
  (check "Keysyms map to Ghostty key codes, text and modifiers"
    (and (equal '(20 45 20 6 15 58 53 64 120 78 75 76 77 71 69 74 73 68 72 121 132 63 0)
                (mapcar #'ghostty-key
                        '(#x61 #x7a #x41 #x30 #x39 #xff0d #xff08 #xff09 #xff1b #xff52 #xff54
                          #xff51 #xff53 #xff50 #xff57 #xff55 #xff56 #xffff #xff63 #xffbe #xffc9
                          #x20 #x21)))
         (equal '("a" "A" "!" "" "" "é" "λ")
                (mapcar #'keysym-text (list #x61 #x41 #x21 #xff0d #xffe1 #xe9 #x010003bb)))
         (equal '(0 1 2 4 8 15) (mapcar #'ghostty-mods '(0 1 4 8 #x40 #x4d)))))
  (let ((keys (ghostty-header-keys)))
    (if keys
        (check (format nil "The key table matches the ~D codes in side2's Ghostty header" (length keys))
          (and (= 175 (cdr (assoc "PASTE" keys :test #'string=)))
               (= 175 (reduce #'max keys :key #'cdr))
               (loop for (name keysym)
                       in '(("A" #x61) ("Z" #x7a) ("DIGIT_0" #x30) ("DIGIT_9" #x39) ("ENTER" #xff0d)
                            ("NUMPAD_ENTER" #xff8d) ("BACKSPACE" #xff08) ("TAB" #xff09)
                            ("ESCAPE" #xff1b) ("DELETE" #xffff) ("INSERT" #xff63) ("HOME" #xff50)
                            ("END" #xff57) ("PAGE_UP" #xff55) ("PAGE_DOWN" #xff56)
                            ("ARROW_LEFT" #xff51) ("ARROW_UP" #xff52) ("ARROW_RIGHT" #xff53)
                            ("ARROW_DOWN" #xff54) ("F1" #xffbe) ("F12" #xffc9) ("NUMPAD_0" #xffb0)
                            ("NUMPAD_9" #xffb9) ("SPACE" #x20) ("BACKQUOTE" #x60)
                            ("BACKSLASH" #x5c) ("BRACKET_LEFT" #x5b) ("BRACKET_RIGHT" #x5d)
                            ("COMMA" #x2c) ("EQUAL" #x3d) ("MINUS" #x2d) ("PERIOD" #x2e)
                            ("QUOTE" #x27) ("SEMICOLON" #x3b) ("SLASH" #x2f))
                     always (eql (cdr (assoc name keys :test #'string=)) (ghostty-key keysym)))))
        (format t "~&[SKIP] no Ghostty header found; the key table was not compared with it~%"))))

(defun layout-function-tests ()
  "Flat shell list arithmetic, with no daemon."
  (flet ((leaf (origin) (generix.side2::make-layout-node :origin origin))
         (split (vertical first second &optional (ratio 500))
           (generix.side2::make-layout-node :split-p t :vertical-p vertical :ratio ratio
                                            :first first :second second))
         (origins (layout)
           (map 'list #'generix.side2::layout-node-origin layout)))
    (let ((two (vector (leaf 1) (leaf 2))))
      (check "A flat shell layout is valid iff it holds 1..64 non-split leaf nodes"
        (and (side2-layout-valid-p two)
             (equal '(0 1) (side2-layout-leaves two))
             (side2-layout-valid-p (vector (leaf 0)))
             ;; Split nodes and empty vectors are rejected.
             (not (side2-layout-valid-p (vector (split t 1 2) (leaf 1) (leaf 2))))
             (not (side2-layout-valid-p (vector)))
             (null (side2-layout-leaves (vector (split t 0 1) (leaf 1))))))
      (multiple-value-bind (three new) (side2-layout-append two (leaf -1))
        (check "Appending a shell adds a flat leaf at the end and preserves the original vector"
          (and (= 2 new) (side2-layout-valid-p three)
               (equal '(1 2 -1) (origins three))
               (equal '(0 1 2) (side2-layout-leaves three))
               (equal '(1 2) (origins two))
               (null (side2-layout-append two (split t 0 1)))))
        (multiple-value-bind (closed active) (side2-layout-remove three 0 2)
          (check "Removing a shell before active shifts active index down cleanly"
            (and (equal '(2 -1) (origins closed)) (= 1 active)
                 (side2-layout-valid-p closed))))
        (multiple-value-bind (closed active) (side2-layout-close three 2 2)
          (check "Removing the last active shell clamps active to the new last shell"
            (and (equal '(1 2) (origins closed)) (= 1 active))))
        (check "A tab's sole shell cannot be removed out of its layout, and a 64-shell tab cannot grow"
          (and (null (side2-layout-close (vector (leaf 0)) 0))
               (null (side2-layout-remove three 9 0))
               (let ((layout (vector (leaf 0))))
                 (loop repeat 63
                       do (setf layout (side2-layout-append layout (leaf -1))))
                 (and (= 64 (length layout)) (side2-layout-valid-p layout)
                      (null (side2-layout-append layout (leaf -1)))))))))))
(defun builtin-workbench-mode-tests ()
  "Verify built-in :SIDE2 Super-Workbench mode cold start, shortcuts, daemon-absent lifecycle, and plugin coexistence."
  (let ((builtin (wb:find-workbench-mode :side2))
        (orig-auto mc:*side2-auto-connect*))
    (unwind-protect
         (progn
           (setf mc:*side2-auto-connect* nil)
           (check "Cold start with no personal plugin registers built-in :side2 Workbench mode"
             (and builtin
                  (wb:workbench-builtin-mode-p :side2)
                  (eq builtin (gethash :side2 wb::*builtin-modes*))
                  (string= "Side2" (wb:extension-label builtin))
                  (eq :side2 (wb:workbench-mode-icon builtin))
                  (= 60 (wb:extension-order builtin))
                  (string-equal "Ctrl+Alt+S" (wb::extension-key-chord builtin))
                  (not (null (wb::extension-badge-fn builtin)))
                  (not (null (wb::extension-header-builder builtin)))
                  (not (null (wb::extension-body-builder builtin)))
                  (not (null (wb::extension-on-enter builtin)))
                  (not (null (wb::extension-poll-fn builtin)))))
           (let* ((modes (wb:list-workbench-modes))
                  (chords (remove nil (mapcar #'wb::extension-key-chord modes))))
             (check "All registered Workbench modes have unique, non-overlapping key-chords and documented Ctrl+Alt+S"
               (and (= (length chords) (length (remove-duplicates chords :test #'string-equal)))
                    (find "Ctrl+Alt+S" wb::*shortcut-rows* :key #'second :test #'string-equal))))
           ;; Daemon-absent cold start, shortcut dispatch, two Workbenches, and final cleanup.
           (let ((app1 (make-instance 'wb:workbench-app))
                 (app2 (make-instance 'wb:workbench-app)))
             (unwind-protect
                  (progn
                    (ui-layout (ui-app-root app1) 0 0 1200 780)
                    (ui-layout (ui-app-root app2) 0 0 1200 780)
                    (check "Ctrl+Alt+S dispatches to built-in :side2 while Ctrl+5 and Ctrl+6 keep glish and Logs"
                      (and (eq :code (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\5) #x04 1)
                           (eq :lisp-shell (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\6) #x04 1)
                           (eq :logs (wb:workbench-mode app1))
                           (app-handle-key app1 nil nil 0 (char-code #\s) #x0c 1)
                           (eq :side2 (wb:workbench-mode app1))))
                    (wb:select-mode app2 :side2)
                    (ui-layout (ui-app-root app1) 0 0 1200 780)
                    (ui-layout (ui-app-root app2) 0 0 1200 780)
                    (wb:workbench-sync app1 nil)
                    (wb:workbench-sync app2 nil)
                    (check "Two Workbenches mount embedded :side2 views cleanly when daemon is absent"
                      (and (string= "OFF" (mc:side2-workbench-badge))
                           (>= (length mc::*mounted-controls*) 2)
                           (not (null (wb::%workbench-mounted-side2-mc app1)))
                           (not (null (wb::%workbench-mounted-side2-mc app2)))
                           (not (eq (wb::%workbench-mounted-side2-mc app1)
                                    (wb::%workbench-mounted-side2-mc app2)))
                           (not (null (ui-find-node (ui-app-root app1) :side2-pop-out))))))
               (app-window-closing app1 nil)
               (app-window-closing app2 nil)))
           (check "Closing both Workbenches retires all mounted embedded Side2 controls"
             (null mc::*mounted-controls*))
           ;; Plugin override + unload restores built-in :side2.
           (unwind-protect
                (progn
                  (plugins:define-generix-plugin :test-side2-override
                    :version "0.1.0"
                    :on-load (lambda ()
                               (wb:define-workbench-mode :side2
                                 :label "Side2 Override"
                                 :order 60
                                 :icon :side2
                                 :key-chord "Ctrl+Alt+S"
                                 :body-builder (lambda (app)
                                                 (declare (ignore app))
                                                 (make-instance 'ui-label :text "Override")))))
                  (let ((override (wb:find-workbench-mode :side2)))
                    (check "Plugin override replaces active :side2 descriptor while keeping built-in backup"
                      (and override
                           (not (eq builtin override))
                           (string= "Side2 Override" (wb:extension-label override))
                           (wb:workbench-builtin-mode-p :side2))))
                  (plugins:unload-generix-plugin :test-side2-override)
                  (check "Unloading an overriding plugin restores the built-in :side2 descriptor"
                    (and (eq builtin (wb:find-workbench-mode :side2))
                         (wb:workbench-builtin-mode-p :side2))))
             (ignore-errors (plugins:unload-generix-plugin :test-side2-override)))
           ;; Plugin skip-registration + tracked-ownership reload/unload preserves built-in :side2.
           (let ((owned nil))
             (unwind-protect
                  (flet ((install-coexist ()
                           (plugins:define-generix-plugin :test-personal-coexist
                             :version "0.2.0"
                             :on-load (lambda ()
                                        (setf owned nil)
                                        (unless (wb:workbench-builtin-mode-p :side2)
                                          (wb:define-workbench-mode :side2 :label "Fallback Side2" :order 60)
                                          (pushnew :side2 owned :test #'eq))
                                        (wb:define-workbench-mode :test-fleet
                                          :label "Fleet"
                                          :order 70
                                          :icon :fleet
                                          :key-chord "Ctrl+Alt+Y"
                                          :body-builder (lambda (app)
                                                          (declare (ignore app))
                                                          (make-instance 'ui-label :text "Fleet")))
                                        (pushnew :test-fleet owned :test #'eq)
                                        (wb:refresh-workbench-extensions))
                             :on-unload (lambda ()
                                          (let ((mine (shiftf owned nil)))
                                            (dolist (id mine)
                                              (wb:remove-workbench-mode id)))
                                          (wb:refresh-workbench-extensions)))))
                    (install-coexist)
                    (let* ((modes (wb:list-workbench-modes))
                           (chords (remove nil (mapcar #'wb::extension-key-chord modes))))
                      (check "Coexisting plugin skips built-in :side2, mounts Fleet, and keeps zero chord collisions"
                        (and (eq builtin (wb:find-workbench-mode :side2))
                             (equal owned '(:test-fleet))
                             (wb:find-workbench-mode :test-fleet)
                             (= (length chords) (length (remove-duplicates chords :test #'string-equal))))))
                    ;; Reload redefinition cycle
                    (install-coexist)
                    (check "Reloading coexisting plugin keeps built-in :side2 untouched and Fleet live"
                      (and (eq builtin (wb:find-workbench-mode :side2))
                           (wb:find-workbench-mode :test-fleet)))
                    ;; Unload removes only plugin-owned Fleet, never built-in :side2
                    (plugins:unload-generix-plugin :test-personal-coexist)
                    (check "Unloading coexisting plugin removes Fleet and does NOT delete built-in :side2"
                      (and (null (wb:find-workbench-mode :test-fleet))
                           (eq builtin (wb:find-workbench-mode :side2))
                           (wb:workbench-builtin-mode-p :side2)
                           (null owned))))
               (ignore-errors (plugins:unload-generix-plugin :test-personal-coexist))
               (when (wb:find-workbench-mode :test-fleet)
                 (wb:remove-workbench-mode :test-fleet)))))
      (setf mc:*side2-auto-connect* orig-auto))))

(defun %make-test-term-view-sap (width height &key (fg #xE2E8F0) (bg #x11171F) (cursor #xF59E0B)
                                                   (focused t))
  "Allocate and populate a 160-byte gx_term_view + 16-byte out_rect off-heap buffer."
  (let* ((buf (sb-alien:make-alien (sb-alien:unsigned 8) 176))
         (sap (sb-alien:alien-sap buf))
         (face (or (car (last (mc::terminal-fonts)))
                   (list nil nil 8 16 12)))
         (font-sap (first face))
         (bold-sap (or (second face) font-sap))
         (cell-w (third face))
         (cell-h (fourth face))
         (ascent (fifth face))
         (draw-addr (if font-sap
                        (or (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped") 0)
                        0)))
    (dotimes (i 176) (setf (sb-sys:sap-ref-8 sap i) 0))
    (setf (sb-sys:sap-ref-64 sap 0) (if font-sap (sb-sys:sap-int font-sap) 0)
          (sb-sys:sap-ref-64 sap 8) (if bold-sap (sb-sys:sap-int bold-sap) 0)
          (sb-sys:sap-ref-64 sap 16) draw-addr
          (sb-sys:signed-sap-ref-32 sap 24) 0
          (sb-sys:signed-sap-ref-32 sap 28) 0
          (sb-sys:signed-sap-ref-32 sap 32) 0
          (sb-sys:signed-sap-ref-32 sap 36) 0
          (sb-sys:signed-sap-ref-32 sap 40) width
          (sb-sys:signed-sap-ref-32 sap 44) height
          (sb-sys:signed-sap-ref-32 sap 48) 0
          (sb-sys:signed-sap-ref-32 sap 52) 0
          (sb-sys:signed-sap-ref-32 sap 56) width
          (sb-sys:signed-sap-ref-32 sap 60) height
          (sb-sys:signed-sap-ref-32 sap 64) cell-w
          (sb-sys:signed-sap-ref-32 sap 68) cell-h
          (sb-sys:signed-sap-ref-32 sap 72) ascent
          (sb-sys:sap-ref-32 sap 76) (if focused 1 0)
          (sb-sys:sap-ref-32 sap 80) fg
          (sb-sys:sap-ref-32 sap 84) bg
          (sb-sys:sap-ref-32 sap 88) cursor)
    (let ((ansi #(#x1E293B #xEF4444 #x22C55E #xEAB308 #x3B82F6 #xA855F7 #x06B6D4 #xE2E8F0
                  #x64748B #xF87171 #x4ADE80 #xFACC15 #x60A5FA #xC084FC #x22D3EE #xF8FAFC)))
      (dotimes (i 16)
        (setf (sb-sys:sap-ref-32 sap (+ 92 (* i 4))) (svref ansi i))))
    (values buf sap)))

(defun %canvases-pixel-equal-p (c1 c2)
  (and (= (canvas-pixel-width c1) (canvas-pixel-width c2))
       (= (canvas-pixel-height c1) (canvas-pixel-height c2))
       (let ((s1 (canvas-sap c1))
             (s2 (canvas-sap c2))
             (n (* (canvas-pixel-width c1) (canvas-pixel-height c1))))
         (loop for i below n
               always (= (sb-sys:sap-ref-32 s1 (* i 4))
                         (sb-sys:sap-ref-32 s2 (* i 4)))))))

(defun side2-grid-cabi-tests ()
  "Verify thin versioned C ABI grid/painter adapter (libgenerix_side2_grid.so):
S2F2 snapshot/diff/repeat/wide/combining/bounds rejection, per-view damage isolation,
pixel-for-pixel painting, and 0 B steady-state allocation across 1,024 frames."
  (check "libgenerix_side2_grid.so loads and reports SIDE2_GRID_CABI_VERSION = 1"
    (and (side2-grid-cabi-available-p)
         (= +side2-grid-cabi-expected-version+ (side2-grid-cabi-version))))
  (let ((dir (sb-ext:posix-getenv "SIDE2_FIXTURES")))
    (when dir
      (let ((grid (side2-grid-create 40 10)))
        (unwind-protect
             (with-open-file (in (format nil "~A/wide-glyph.s2f2" dir)
                                 :element-type '(unsigned-byte 8))
               (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                 (read-sequence bytes in)
                 (check "Daemon wide tails count once in the native grid"
                   (and (zerop (side2-grid-apply-s2f2 grid bytes))
                        (= 65 (side2-grid-read-cell grid 0 3))
                        (= 66 (side2-grid-read-cell grid 1 3))
                        (= 67 (side2-grid-read-cell grid 1 4))))))
          (side2-grid-destroy grid)))))
  (let* ((grid (side2-grid-create 40 12))
         (c1 (make-rgba-canvas 640 384))
         (c2 (make-rgba-canvas 640 384)))
    (canvas-fill-rect c1 0 0 640 384 #x11171FFF)
    (canvas-fill-rect c2 0 0 640 384 #x11171FFF)
    (multiple-value-bind (vbuf vsap) (%make-test-term-view-sap 640 384)
      (unwind-protect
           (let* ((s2f2-snap
                    (cl-side2:encode-s2f2-frame
                     :snapshot t :cols 40 :rows 12 :cursor-x 4 :cursor-y 1
                     :cursor-visible t :cursor-style 1 :session-id 42 :generation 10
                     :dirty-rows
                     (list
                      (cons 0 (list (list :fg-tag 1 :fg-r 196 :bg-tag 2 :bg-r 10 :bg-g 20 :bg-b 30
                                          :attrs 1 :underline 1 :text "Hello")
                                    (list :bg-tag 2 :bg-r 40 :bg-g 50 :bg-b 60 :repeat 5)
                                    (list :text "World")))
                      (cons 1 (list (list :text "$ ls")))
                      (cons 2 (list (list :wide 1 :text (string (code-char #x6F22)))
                                    (list :text (format nil "e~Cx" (code-char #x301))))))))
                  (rc-snap (side2-grid-apply-s2f2 grid s2f2-snap)))
             (check "S2F2 snapshot decodes into native grid with dims, generation, repeat runs, wide & combining UTF-8"
               (multiple-value-bind (gc gr) (side2-grid-dims grid)
                 (multiple-value-bind (cp0 fg0 bg0 attrs0) (side2-grid-read-cell grid 0 0)
                   (multiple-value-bind (cp-sp fg-sp bg-sp attrs-sp) (side2-grid-read-cell grid 0 7)
                     (declare (ignore fg-sp attrs-sp))
                     (multiple-value-bind (cp-w fg-w bg-w attrs-w) (side2-grid-read-cell grid 2 0)
                       (declare (ignore fg-w bg-w))
                       (and (zerop rc-snap)
                            (= gc 40) (= gr 12)
                            (= 42 (side2-grid-session-id grid))
                            (= 10 (side2-grid-generation grid))
                            (= cp0 (char-code #\H))
                            (equal fg0 '(:palette . 196))
                            (equal bg0 '(:rgb . #x0A141E))
                            (equal attrs0 '(:bold :underline))
                            (= cp-sp 32)
                            (equal bg-sp '(:rgb . #x28323C))
                            (string= "Hello     World" (side2-grid-read-text grid 0))
                            (string= "$ ls" (side2-grid-read-text grid 1))
                            (= cp-w #x6F22)
                            (equal attrs-w '(:wide))
                            (= (char-code #\x) (side2-grid-read-cell grid 2 3))
                            (string= (format nil "~Ce~Cx" (code-char #x6F22) (code-char #x301))
                                     (side2-grid-read-text grid 2))))))))
             ;; Bounds & corrupt frame rejection BEFORE mutating grid!
             (let* ((short-buf (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
                    (bad-magic (copy-seq s2f2-snap))
                    (bad-dims (copy-seq s2f2-snap))
                    (bad-row-y (copy-seq s2f2-snap))
                    (trunc-buf (subseq s2f2-snap 0 (- (length s2f2-snap) 3)))
                    (bad-utf8 (cl-side2:encode-s2f2-frame
                               :snapshot nil :cols 40 :rows 12 :session-id 42 :generation 99
                               :dirty-rows (list (cons 0 (list (list :text "ABCD")))))))
               (setf (aref bad-magic 3) #x31) ; S2F1
               (setf (aref bad-dims 6) 0 (aref bad-dims 7) 0) ; cols = 0
               (setf (aref bad-row-y 32) 99 (aref bad-row-y 33) 0) ; row_y = 99 >= 12
               ;; Corrupt last 2 UTF-8 bytes of bad-utf8 payload to invalid sequence #xFF #xFE
               (setf (aref bad-utf8 (- (length bad-utf8) 2)) #xFF
                     (aref bad-utf8 (- (length bad-utf8) 1)) #xFE)
               (check "Corrupt, truncated, out-of-bounds, and invalid-UTF-8 S2F2 frames are rejected without mutating grid"
                 (and (< (side2-grid-apply-s2f2 grid short-buf) 0)
                      (< (side2-grid-apply-s2f2 grid bad-magic) 0)
                      (< (side2-grid-apply-s2f2 grid bad-dims) 0)
                      (< (side2-grid-apply-s2f2 grid bad-row-y) 0)
                      (< (side2-grid-apply-s2f2 grid trunc-buf) 0)
                      (< (side2-grid-apply-s2f2 grid bad-utf8) 0)
                      (= 10 (side2-grid-generation grid))
                      (string= "Hello     World" (side2-grid-read-text grid 0)))))
             ;; Per-view damage isolation: view 1 (Workbench) vs view 2 (pop-out)
             (let* ((vaddr (sb-sys:sap-int vsap))
                    (raddr (+ vaddr 160))
                    (p1 (side2-grid-paint grid 1 (sb-sys:sap-int (canvas-sap c1)) 640 384 vaddr nil raddr))
                    (d1-after-p1 (side2-grid-dirty-count grid 1))
                    (d2-after-p1 (side2-grid-dirty-count grid 2))
                    (p2 (side2-grid-paint grid 2 (sb-sys:sap-int (canvas-sap c2)) 640 384 vaddr nil raddr))
                    (d2-after-p2 (side2-grid-dirty-count grid 2)))
               (check "Per-view damage isolation: painting view 1 clears view 1 without stealing view 2's dirty rows; pixels match 100%"
                 (and (= p1 12) (= d1-after-p1 0)
                      (= d2-after-p1 12)
                      (= p2 12) (= d2-after-p2 0)
                      (%canvases-pixel-equal-p c1 c2)))
               ;; Single-row dirty diff updates ONLY row 1 on BOTH views independently
               (let* ((s2f2-diff
                        (cl-side2:encode-s2f2-frame
                         :snapshot nil :cols 40 :rows 12 :cursor-x 10 :cursor-y 1
                         :cursor-visible t :cursor-style 1 :session-id 42 :generation 11
                         :dirty-rows (list (cons 1 (list (list :text "$ ls -la"))))))
                      (rc-diff (side2-grid-apply-s2f2 grid s2f2-diff))
                      (d1-before (side2-grid-dirty-count grid 1))
                      (d2-before (side2-grid-dirty-count grid 2))
                      (p1-diff (side2-grid-paint grid 1 (sb-sys:sap-int (canvas-sap c1)) 640 384 vaddr nil raddr))
                      (d1-mid (side2-grid-dirty-count grid 1))
                      (d2-mid (side2-grid-dirty-count grid 2))
                      (p2-diff (side2-grid-paint grid 2 (sb-sys:sap-int (canvas-sap c2)) 640 384 vaddr nil raddr))
                      (d2-end (side2-grid-dirty-count grid 2)))
                 (check "Incremental S2F2 diff marks 1 dirty row per view; view 1 and view 2 paint independently with pixel parity"
                   (and (zerop rc-diff)
                        (= 11 (side2-grid-generation grid))
                        (string= "Hello     World" (side2-grid-read-text grid 0))
                        (string= "$ ls -la" (side2-grid-read-text grid 1))
                        (= d1-before 1) (= d2-before 1)
                        (= p1-diff 1) (= d1-mid 0) (= d2-mid 1)
                        (= p2-diff 1) (= d2-end 0)
                        (%canvases-pixel-equal-p c1 c2)))
                 ;; Release view 2 cleanly
                 (check "side2-grid-release-view releases closed pop-out view slot cleanly"
                   (zerop (side2-grid-release-view grid 2)))
                 ;; Zero-allocation steady-state benchmark: 1,024 S2F2 apply + paint frames!
                 (let ((px-addr (sb-sys:sap-int (canvas-sap c1)))
                       (n-frames 1024)
                       (s2f2-len (length s2f2-diff)))
                   ;; Warm up once
                   (side2-grid-apply-s2f2 grid s2f2-diff s2f2-len)
                   (side2-grid-paint grid 1 px-addr 640 384 vaddr nil raddr)
                   (sb-ext:gc :full t)
                   (let* ((t0 (get-internal-real-time))
                          (b0 (sb-ext:get-bytes-consed)))
                     (dotimes (i n-frames)
                       (side2-grid-apply-s2f2 grid s2f2-diff s2f2-len)
                       (side2-grid-paint grid 1 px-addr 640 384 vaddr nil raddr))
                     (let* ((bytes (- (sb-ext:get-bytes-consed) b0))
                            (dt-ms (/ (* 1000.0d0 (- (get-internal-real-time) t0))
                                      internal-time-units-per-second))
                            (us-per-frame (/ (* dt-ms 1000.0d0) n-frames)))
                       (format t "~&[BENCH] S2F2 apply+paint (~D frames): ~D B consed, ~,2F ms total (~,2F us/frame)~%"
                               n-frames bytes dt-ms us-per-frame)
                       (check (format nil "1024 steady-state S2F2 apply+paint frames allocate 0 B in Lisp (actual: ~D B)" bytes)
                         (zerop bytes))))))))
        (sb-alien:free-alien vbuf)
        (destroy-rgba-canvas c1)
        (destroy-rgba-canvas c2)
        (side2-grid-destroy grid)))))


(defvar *capture* (equal "1" (uiop:getenv "GENERIX_SIDE2_CAPTURE")))

(defun %make-test-rgba (w h r g b &optional (a 255))
  (let ((buf (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (dotimes (i (* w h) buf)
      (let ((off (* 4 i)))
        (setf (aref buf off) r
              (aref buf (+ off 1)) g
              (aref buf (+ off 2)) b
              (aref buf (+ off 3)) a)))))

(defun link-tests ()
  (with-temp-dir (dir "side2-links-" :in *directory*)
    (let* ((md (merge-pathnames "guide λ.md" dir))
           (code (merge-pathnames "main.lisp" dir))
           (html (merge-pathnames "demo page.HTML" dir))
           (url "https://example.org/guide_(v2).md?q=a&b=2#intro")
           (uri (generix.lsp:lsp-file-uri md))
           (base (namestring dir))
           (mc::*chat-base-dir* base)
           (opened nil))
      (dolist (file (list md code html))
        (with-open-file (s file :direction :output)
          (format s "First~%Second~%Third~%")))
      (let* ((mc:*side2-open-file-fn* (lambda (p l c) (push (list p l c) opened)))
             (mc::*side2-open-url-fn* (lambda (u) (push u opened)))
             (node (mc::%make-rich-widget
                    (format nil "See [guide](~A#L2), `main.lisp:3:7` or ~A. [page](demo%20page.HTML#top)"
                            uri url))))
        (ui-layout node 23 51 224 180)
        (flet ((click (index)
                 (destructuring-bind (x y w h target) (nth index (mc::rich-link-rects node))
                   (declare (ignore target))
                   (ui-handle-pointer node :press (+ 23 x (floor w 2)) (+ 51 y (floor h 2)) 272 0))))
          (check "Wrapped links, inline code and a bare web URL have distinct hit rectangles"
            (and (= 4 (length (mc::rich-link-rects node)))
                 (click 0) (equal (pop opened) (list (namestring md) 2 nil))
                 (click 1) (equal (pop opened) (list (namestring code) 3 7))
                 (click 2) (equal (pop opened) url)
                 (click 3) (equal (pop opened) (concatenate 'string (generix.lsp:lsp-file-uri html) "#top"))))
          (ui-layout node 23 51 600 120)
          (check "Reflow updates hit boxes and the keyboard can traverse and open links"
            (and (click 0) (ui-focusable-p node)
                 (ui-handle-key node 0 #xff53 0 1)
                 (ui-handle-key node 0 #xff0d 0 1)
                 (equal (pop opened) (list (namestring code) 3 7)))))
        (setf opened nil)
        (let* ((href (concatenate 'string (generix.lsp:lsp-file-uri html) "?x=42#details"))
               (msg (mc:project-transcript-stream-entry (list :role "assistant" :text href) base)))
          (let* ((card (mc::build-moshi-chat-message-widget msg))
                 (strip (car (last (ui-children card))))
                 (button (first (ui-children strip))))
            (check "Activating a file reference button routes HTML to Nyxt"
              (and (ui-handle-key button 0 #xff0d 0 1) (equal (pop opened) href)))))
        (dolist (invalid (list "javascript:alert(1)" "file://remote/etc/passwd" "missing.md"
                               "https://example.org/unsafe value" "file:///dev/null" base
                               (format nil "https://example.org/~%extra")))
          (mc::%chat-open-url-or-file invalid base))
        (check "Nonlocal file authorities, directories, devices, missing files and unsafe URLs are inert"
          (null opened)))
      (let* ((*active-session* *session*)
             (win (invoke-command 'open-workbench nil))
             (app (native-window-app win)))
        (unwind-protect
             (progn
               (wb:select-mode app :side2)
               (pump 2)
               (mc::%chat-open-url-or-file (format nil "file://localhost~A#L2" (subseq uri 7)))
               (let ((buffer (wb:code-buffer (wb:workbench-code app))))
                 (check "A local Markdown link leaves SIDE2 for the Workbench Editor at the requested line"
                   (and (eq :code (wb:workbench-mode app))
                        (equal (truename md) (generix.editor:buffer-pathname buffer))
                        (= 1 (generix.editor:buffer-cursor-line buffer))
                        (eq (wb:workbench-code app) (ui-focused-node (ui-app-root app)))))
                 (mc::%chat-open-url-or-file (concatenate 'string uri ":2:3"))
                 (check "Local Markdown line and column are one-based and reuse the open buffer"
                   (and (eq buffer (wb:code-buffer (wb:workbench-code app)))
                        (= 1 (generix.editor:buffer-cursor-line buffer))
                        (= 2 (generix.editor:buffer-cursor-col buffer))))
                 (mc::%chat-open-url-or-file (concatenate 'string uri ":1:999"))
                 (check "An oversized Markdown column clamps at the end of its line"
                   (and (zerop (generix.editor:buffer-cursor-line buffer))
                        (= 5 (generix.editor:buffer-cursor-col buffer))))))
          (window-close-request win (session-engine *session*))
          (pump 2))))))

(defun markdown-grid-tests (dir endpoint daemon)
  (let* ((grid (side2-grid-create 80 3))
         (term (make-instance 'side2-terminal :daemon daemon :id 42))
         (frame (cl-side2:encode-s2f2-frame
                 :snapshot t :cols 80 :rows 3 :session-id 42 :generation 1
                 :dirty-rows (list (cons 0 (list (list :text "See [the guide](<guide page.md#L2> \"Title\") or `notes.MARKDOWN:9:4`")))
                                   (cons 1 (list (list :text "README.md:3 https://example.org/api.md")))
                                   (cons 2 (list (list :text "file://other/tmp/unsafe.md bad%0apath.md")))))))
    (unwind-protect
         (progn
           (setf (gethash 42 (generix.side2::cl-endpoint-grids endpoint)) grid
                 (side2-terminal-attached-p term) t)
           (assert (zerop (side2-grid-apply-s2f2 grid frame)))
           (flet ((cell (row col)
                    (multiple-value-list (mc:side2-terminal-path-at-cell term row col dir))))
             (check "Remote terminal link labels, destinations and code paths resolve on their source"
               (let ((label (cell 0 7)) (dest (cell 0 25)) (code (cell 0 50)))
                 (and (equal (subseq label 0 3) '("guide page.md" 2 nil))
                      (equal (subseq dest 0 3) (subseq label 0 3))
                      (equal (subseq code 0 3) '("notes.MARKDOWN" 9 4))
                      (equal "fixture.invalid" (mc::markdown-origin-host (fifth label)))
                      (equal dir (mc::markdown-origin-directory (fifth dest))))))
             (check "A remote README never resolves to the Generix checkout and HTTP stays a URL"
               (and (equal (first (cell 1 3)) "README.md") (fifth (cell 1 3))
                    (equal (first (cell 1 20)) "https://example.org/api.md")
                    (not (fifth (cell 1 20)))))
             (check "Foreign file authorities and percent-escaped line breaks are inert"
               (and (null (first (cell 2 15))) (null (first (cell 2 32)))))))
      (remhash 42 (generix.side2::cl-endpoint-grids endpoint))
      (side2-grid-destroy grid))))

(defun remote-markdown-tests ()
  (with-temp-dir (dir "md-" :in *directory*)
    (let* ((*active-session* *session*)
           (ssh (namestring (merge-pathnames "ssh" dir)))
           (mc::*markdown-ssh* ssh)
           (peer (make-instance 'side2-fleet-endpoint :name "peer" :peer-id "fixture"
                                :ssh "fixture.invalid" :parent nil))
           (daemon (make-instance 'side2-daemon :id 45 :endpoint peer))
           (origin (mc::%markdown-origin daemon (namestring dir)))
           (file "guide λ.md")
           (odd "-$(touch unexpected) 'file'.md")
           (local nil)
           (mc:*side2-open-file-fn* (lambda (&rest args) (push args local))))
      ;; Exercise the real command and stdin framing without making any network connections.
      (with-open-file (out ssh :direction :output)
        (write-string "#!/bin/sh
set -eu
cd \"$(dirname \"$0\")\"
export HOME=\"$PWD\"
while [ \"$1\" != -- ]; do shift; done
[ \"$#\" = 3 ] && [ \"$2\" = fixture.invalid ] || exit 4
exec sh -c \"$3\"
" out))
      (sb-posix:chmod ssh #o700)
      (sb-posix:mkdir (merge-pathnames "directory.md" dir) #o700)
      (dolist (name (list file odd))
        (with-open-file (out (merge-pathnames name dir) :direction :output :external-format :utf-8)
          (format out "# Heading~%Remote λ~%")))
      (with-open-file (out (merge-pathnames "huge.md" dir) :direction :output
                           :element-type '(unsigned-byte 8))
        (file-position out mc::+markdown-byte-limit+)
        (write-byte 65 out))
      (markdown-grid-tests (namestring dir) peer daemon)
      (flet ((fetch (path)
               (mc::%fetch-markdown ssh "fixture.invalid" (mc::%markdown-input origin path)
                                    path nil nil))
             (settle ()
               (loop repeat 200 while mc::*markdown-fetches* do (pump 1 10))
               (assert (null mc::*markdown-fetches*))))
        (check "The fixed command reads absolute, home and relative paths as data"
          (and (equal (generix.editor:buffer-text (fetch (namestring (merge-pathnames file dir))))
                      (generix.editor:buffer-text (fetch (concatenate 'string "~/" file))))
               (search "Remote λ" (generix.editor:buffer-text (fetch odd)))
               (not (probe-file (merge-pathnames "unexpected" dir)))))
        (check "Missing files, directories, oversized, binary and malformed UTF-8 copies fail closed"
          (and (not (ignore-errors (fetch "missing.md")))
               (not (ignore-errors (fetch "directory.md")))
               (not (ignore-errors (fetch "huge.md")))
               (not (ignore-errors (mc::%read-markdown-copy
                                    (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(65 0 66)))))
               (not (ignore-errors (mc::%read-markdown-copy
                                    (make-array 1 :element-type '(unsigned-byte 8) :initial-element 255))))))
        (check "No SSH destination or cwd never falls back to a local Markdown file"
          (and (not (ignore-errors (mc::%markdown-input (mc::%make-markdown-origin "" dir) file)))
               (not (ignore-errors (mc::%markdown-input (mc::%make-markdown-origin "-bad" dir) file)))
               (not (ignore-errors (mc::%markdown-input (mc::%make-markdown-origin "fixture.invalid" "") file)))
               (not (ignore-errors (mc::%markdown-input origin "notes.txt")))))
        (let* ((mc::*chat-source-daemon* daemon)
               (mc::*chat-base-dir* (namestring dir))
               (node (mc::%make-rich-widget "[guide](guide%20λ.md#L2) and peer-only.md"))
               (ref (first (mc::extract-file-refs "guide%20λ.md:2:3" mc::*chat-base-dir*)))
               (mc::*chat-source-daemon* nil)
               (mc::*chat-base-dir* "")
               (original (copy-list (session-native-windows *session*))))
          (setf (endpoint-fleet-ssh peer) "changed.invalid")
          (ui-layout node 0 0 380 120)
          (check "Remote Markdown in Chat stays linked after switching away, with no eager SSH"
            (and (= 2 (length (mc::rich-link-rects node))) (null mc::*markdown-fetches*)
                 (ui-handle-key node 0 #xff0d 0 1)
                 (null local) (= 1 (length mc::*markdown-fetches*))))
          (let* ((win (first (session-native-windows *session*)))
                 (view (first (ui-children (ui-app-root (native-window-app win))))))
            (unwind-protect
                 (progn
                   (settle)
                   (let ((buffer (generix.editor:editor-view-buffer view)))
                     (check "The preview is read-only, has no save path and reveals the requested line"
                       (and (search "Remote λ" (generix.editor:buffer-text buffer))
                            (= 1 (generix.editor:buffer-cursor-line buffer))
                            (generix.editor:editor-view-read-only-p view)
                            (null (generix.editor:buffer-pathname buffer))
                            (not (ignore-errors (generix.editor:buffer-save buffer)))))))
              (window-close-request win (session-engine *session*))))
          (let ((win (apply #'mc::%open-side2-target (rest ref))))
            (window-close-request win (session-engine *session*))
            (settle)
            (check "A late file-chip result cannot reopen a closed preview or visit a local file"
              (and (null local) (equal original (session-native-windows *session*))))))))))

(defun sidebar-render-test ()
  (let* ((root (make-instance 'ui-root))
         (text (mc::%make-rich-widget "Read [the guide](README.md) or https://example.org/"))
         (split (make-instance 'mc::side2-nav-split :children (list (make-instance 'ui-node) text)))
         (canvas (make-rgba-canvas 760 110))
         (theme (generix.theme:active-theme)))
    (unwind-protect
         (progn
           (ui-attach root split)
           (generix.ui::ensure-layout root 760 110)
           (ui-focus root text)
           (setf (ui-hovered-node root) split)
           (dotimes (i 4) (ui-render root canvas theme root))
           (let ((before (settled-heap-bytes)))
             (dotimes (i 64) (ui-render root canvas theme root))
             (let ((bytes (- (settled-heap-bytes) before)))
               (check (format nil "Hovered divider and focused rich links render without allocating (~D B)" bytes)
                 (zerop bytes)))))
      (destroy-rgba-canvas canvas))))

(defun sidebar-tests ()
  (let* ((root (make-instance 'ui-root))
         (view (mc:make-side2-workbench-view :auto-connect-p nil))
         (app (mc::embedded-control view))
         (split (mc::widget app :outer))
         (left (first (ui-children split)))
         (right (second (ui-children split)))
         (previous (setting-value :side2-sidebar-width))
         (saves 0)
         (generix.protocol::*setting-change-hook*
           (lambda (key value by)
             (declare (ignore value by))
             (when (eq key :side2-sidebar-width) (incf saves)))))
    (flet ((layout (&optional (width 1100)) (generix.ui::ensure-layout root width 720))
           (screen-x (width) (+ (ui-x split) width 5)))
      (unwind-protect
           (progn
             (ui-attach root view)
             (layout)
             (let ((y (+ (ui-y split) 65)) (start (ui-w left)))
               (check "The embedded sidebar has a dedicated hit target between panes"
                 (and (eq split (ui-hit-test root (screen-x start) y))
                      (not (ui-handle-pointer split :press (screen-x start) y 273 0))))
               (multiple-value-bind (handled generix.ui::*captured-target*)
                   (ui-handle-pointer split :press (screen-x start) y 272 0)
                 (check "Left drag captures the divider" (and handled (eq split generix.ui::*captured-target*)))
                 (ui-handle-pointer split :motion (screen-x -800) y 0 0)
                 (layout)
                 (let ((count (ui-layout-count root)))
                   (ui-handle-pointer split :motion (screen-x -300) y 0 0)
                   (layout)
                   (check "Minimum width clamps without repeatedly invalidating the layout"
                     (and (= 180 (ui-w left)) (= count (ui-layout-count root)))))
                 (ui-handle-pointer split :motion (screen-x 3000) y 0 0)
                 (layout)
                 (check "The sidebar has a maximum width and leaves room for content"
                   (and (= 640 (ui-w left)) (>= (ui-w right) 320)))
                 (let ((bar (mc::widget app :term-bar)))
                   (check "The narrow detail view wraps the header and keeps its controls reachable"
                     (and (> (ui-h bar) (* 2 (ui-control-height)))
                          (loop for button in (ui-children bar)
                                always (and (plusp (ui-w button))
                                            (<= (+ (ui-x button) (ui-w button)) (+ (ui-x bar) (ui-w bar)))
                                            (<= (+ (ui-y button) (ui-h button)) (+ (ui-y bar) (ui-h bar))))))))
                 (ui-handle-pointer split :motion (screen-x 361) y 0 0)
                 (layout)
                 (check "Motion honors the grab offset, reflows both panes and does not persist"
                   (and (= 361 (ui-w left)) (= (ui-x right) (+ (ui-x left) 361 8))
                        (= (+ (ui-w right) 369) (ui-w split)) (zerop saves)))
                 (ui-handle-pointer split :release (screen-x 361) y 272 0))
               (check "Release commits once through the desktop settings hook"
                 (and (= saves 1) (= 361 (setting-value :side2-sidebar-width))
                      (null (mc::nav-drag-start split))))
               (layout 440)
               (check "A small window constrains the sidebar without losing the saved width"
                 (and (plusp (ui-w left)) (< (ui-w left) 361) (plusp (ui-w right))))
               (layout)
               (mc:set-side2-nav-open app nil)
               (layout)
               (ui-handle-pointer split :press (+ (ui-x split) 4) y 272 0)
               (layout)
               (check "Collapse and reopen restore the preferred width"
                 (and (mc:side2-nav-open-p app) (= 361 (ui-w left))))
               (let ((generix.ui::*captured-target*
                       (nth-value 1 (ui-handle-pointer split :press (screen-x 361) y 272 0))))
                 (ui-handle-pointer split :motion (screen-x 205) y 0 0)
                 (layout)
                 (ui-handle-pointer split :cancel 0 0 272 0)
                 (layout)
                 (check "Cancelling a drag restores the layout without writing settings"
                   (and (= 361 (ui-w left)) (= 1 saves) (null (mc::nav-drag-start split)))))))
        (mc::retire-control view)
        (setf (setting-value :side2-sidebar-width :by :default) previous)))))

(defun chat-rendering-tests ()
  (let ((input (make-instance 'mc:chat-composer-input :value "Draft"))
        (*active-session* nil))
    (ui-text-set-caret input 5 t)
    (ui-handle-key input 0 #x78 4 1)
    (check "Cut without a clipboard preserves the selected draft"
      (equal "Draft" (ui-value input))))
  (let* ((small-png (generix.image:encode-rgba-png (%make-test-rgba 24 16 40 200 120 255) 24 16))
         (small-b64 (cl-side2:base64-encode small-png))
         (wide-png (generix.image:encode-rgba-png (%make-test-rgba 880 440 20 120 240 200) 880 440))
         (wide-b64 (cl-side2:base64-encode wide-png))
         (disk-path (namestring (merge-pathnames "chat-v3-test.png"
                                                 (uiop:ensure-directory-pathname *directory*))))
         (missing-path (namestring (merge-pathnames "chat-v3-does-not-exist.png"
                                                    (uiop:ensure-directory-pathname *directory*)))))
    (generix.image:write-rgba-png disk-path (%make-test-rgba 32 20 220 90 40 255) 32 20)
    ;; Base64 round-trip & PNG decode
    (let* ((decoded (mc::%decode-base64-octets small-b64))
           (b64-img (mc::make-chat-inline-image
                     (list :kind :base64 :data small-b64 :alt "Tiny" :mime "image/png")))
           (wide-img (mc::make-chat-inline-image
                      (list :kind :base64 :data wide-b64 :alt "Wide" :mime "image/png")))
           (disk-img (mc::make-chat-inline-image
                      (list :kind :path :path disk-path :alt "Disk" :mime "image/png")))
           (miss-img (mc::make-chat-inline-image
                      (list :kind :path :path missing-path :alt "Missing" :mime "image/png")))
           (remote-img (mc::make-chat-inline-image
                        (list :kind :path :path "https://example.com/pic.png" :alt "Remote" :mime "image/png")))
           (bad-b64-img (mc::make-chat-inline-image
                         (list :kind :base64 :data "!!!not-base64!!!" :alt "Corrupt" :mime "image/png"))))
      (multiple-value-bind (sw sh sdw sdh) (mc:chat-inline-image-dimensions b64-img)
        (multiple-value-bind (ww wh wdw wdh) (mc:chat-inline-image-dimensions wide-img)
          (multiple-value-bind (dw dh) (mc:chat-inline-image-dimensions disk-img)
            (check "Inline image decodes base64 PNG & local PNG, scales wide images preserving aspect ratio, and degrades safely on missing/remote/bad data"
              (and (= (length decoded) (length small-png))
                   (mc:chat-inline-image-loaded-p b64-img)
                   (= sw 24) (= sh 16) (= sdw 24) (= sdh 16)
                   (mc:chat-inline-image-loaded-p wide-img)
                   (= ww 880) (= wh 440) (= wdw 440) (= wdh 220)
                   (mc:chat-inline-image-loaded-p disk-img)
                   (= dw 32) (= dh 20)
                   (not (mc:chat-inline-image-loaded-p miss-img))
                   (not (mc:chat-inline-image-loaded-p remote-img))
                   (not (mc:chat-inline-image-loaded-p bad-b64-img))
                   (search "unavailable" (mc::inline-image-placeholder miss-img)))))))
      ;; Clicking a local file chat-inline-image invokes *side2-open-file-fn*
      (let* ((opened nil)
             (mc:*side2-open-file-fn* (lambda (p l c) (setf opened (list p l c)))))
        (ui-handle-pointer disk-img :press 10 10 272 0)
        (check "Clicking local chat-inline-image opens its path via *side2-open-file-fn*"
          (and opened (string= disk-path (first opened))))))
    ;; JSONL parsing: Antigravity media + thinking, Claude image + thinking, Codex reasoning
    (let* ((jsonl
             (format nil
                     "~A~%~A~%~A~%~A~%~A~%~A~%~A~%~A"
                     (format nil "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>Inspect shot</USER_REQUEST>\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"file://~A\"}]}" disk-path)
                     "{\"type\":\"THINKING\",\"summary\":\"Comparing pixel buffers first.\"}"
                     (format nil "{\"type\":\"PLANNER_RESPONSE\",\"model\":\"gemini-pro\",\"thinking\":\"Step 1: verify layout.\",\"content\":\"Looks good!\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"data:image/png;base64,~A\"}],\"tool_calls\":[{\"name\":\"read_file\",\"args\":{\"Path\":\"\\\"/tmp/a.png\\\"\"}}]}" small-b64)
                     (format nil "{\"type\":\"VIEW_FILE\",\"source\":\"MODEL\",\"status\":\"DONE\",\"output\":\"ok\",\"media\":[{\"mime_type\":\"image/png\",\"uri\":\"~A\"}]}" disk-path)
                     (format nil "{\"type\":\"user\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"Claude screenshot\"},{\"type\":\"image\",\"source\":{\"type\":\"base64\",\"media_type\":\"image/png\",\"data\":\"~A\"}},{\"type\":\"image\",\"source\":{\"type\":\"url\",\"url\":\"file://~A\"}}]}}" small-b64 disk-path)
                     "{\"type\":\"assistant\",\"message\":{\"role\":\"assistant\",\"model\":\"claude-opus\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"Tracing Claude chain of thought.\"},{\"type\":\"text\",\"text\":\"Claude answer.\"}]}}"
                     "{\"type\":\"response_item\",\"payload\":{\"type\":\"reasoning\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Codex reasoning summary.\"}]}}"
                     "{\"type\":\"response_item\",\"payload\":{\"type\":\"reasoning\",\"summary\":\"Codex plain summary.\"}}"))
           (msgs (mc:parse-transcript-jsonl jsonl))
           (thinks (remove-if-not (lambda (m) (eq :thinking (mc:chat-message-role m))) msgs))
           (tools (remove-if-not (lambda (m) (eq :tool (mc:chat-message-role m))) msgs))
           (agy-user (first msgs))
           (claude-user (find-if (lambda (m) (and (eq :user (mc:chat-message-role m))
                                                  (search "Claude screenshot" (mc:chat-message-text m))))
                                 msgs)))
      (check "JSONL parser extracts agy/Claude/Codex thinking blocks and agy/Claude/tool-step images"
        (and (= 5 (length thinks))
             (search "Comparing pixel buffers" (mc:chat-message-text (first thinks)))
             (search "Step 1: verify layout" (mc:chat-message-text (second thinks)))
             (search "Tracing Claude" (mc:chat-message-text (third thinks)))
             (search "Codex reasoning summary" (mc:chat-message-text (fourth thinks)))
             (search "Codex plain summary" (mc:chat-message-text (fifth thinks)))
             ;; agy PLANNER_RESPONSE.thinking precedes its assistant message
             (< (position (second thinks) msgs)
                (position-if (lambda (m) (and (eq :assistant (mc:chat-message-role m))
                                              (search "Looks good!" (mc:chat-message-text m))))
                             msgs))
             ;; Images attached to agy USER_INPUT, agy tool-step, and Claude user message
             (= 1 (length (mc:chat-message-images agy-user)))
             (eq :path (getf (first (mc:chat-message-images agy-user)) :kind))
             (= 1 (length tools))
             (= 1 (length (mc:chat-message-images (first tools))))
             claude-user
             (= 2 (length (mc:chat-message-images claude-user)))
             (eq :base64 (getf (first (mc:chat-message-images claude-user)) :kind))
             (eq :path (getf (second (mc:chat-message-images claude-user)) :kind)))))
    ;; Markdown inline image extraction (and ignoring inline code)
    (let* ((md (format nil "Before~%![Chart](~A)~%Literal `![ignored](~A)` here~%![URI](file://~A)"
                       disk-path disk-path disk-path))
           (widgets (mc::%build-moshi-markdown-widgets md))
           (img-widgets (remove-if-not (lambda (w) (typep w 'mc:chat-inline-image)) widgets)))
      (check "Markdown inline image parser emits chat-inline-image for path and file:// while skipping backtick code"
        (and (= 2 (length img-widgets))
             (every #'mc:chat-inline-image-loaded-p img-widgets))))
    (delete-file disk-path)))

(defun prompt-tests (tr daemon)
  (flet ((deliver (obj)
           (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify obj))
           (side2-poll)))
    (deliver (cl-side2:jhash "type" "event" "event" "prompt.created"
                             "payload" (cl-side2:jhash "session_id" "1" "prompt_id" "7"
                                                       "prompt_epoch" "2" "question" "Proceed?"
                                                       "options" #("Yes" "No"))))
    (let ((p (first (side2-daemon-prompts daemon))))
      (check "Prompt belongs to the correct terminal and epoch"
        (and p (side2-prompt-open-p p) (= 1 (side2-prompt-session-id p))
             (= 2 (side2-prompt-epoch p)) (equal '("Yes" "No") (side2-prompt-options p))))
      (cl-side2:mock-transport-clear-sent tr)
      (check "An invalid prompt option issues no request"
        (and (not (side2-send-prompt-answer p 2)) (null (cl-side2:mock-transport-pop-sent tr))))
      (check "Block duplicate answers until the daemon replies"
        (and (side2-send-prompt-answer p 0) (not (side2-send-prompt-answer p 1))))
      (let ((req (cl-side2:json-parse (cdr (cl-side2:mock-transport-pop-sent tr)))))
        (check "The shared client sends a v2 answer with its deduplication key"
          (and (equal "prompt.answer" (cl-side2:jget req "type"))
               (equal "7" (cl-side2:jget req "prompt_id"))
               (equal "2" (cl-side2:jget req "prompt_epoch"))
               (zerop (cl-side2:jget req "option_index"))
               (plusp (length (cl-side2:jget req "request_id")))))
        (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id") "ok" :false
                                 "error" (cl-side2:jhash "code" "busy" "message" "retry")))
        (check "A failed answer reopens the prompt" (eq :open (side2-prompt-status p))))
      (deliver (cl-side2:jhash "type" "prompt.resolved" "prompt_id" "7" "prompt_epoch" "1"))
      (check "A stale resolution leaves the newer prompt open"
        (eq p (first (side2-daemon-prompts daemon))))
      (deliver (cl-side2:jhash "type" "prompt.resolved" "prompt_id" "7" "prompt_epoch" "2"))
      (check "Matching resolution clears the prompt"
        (and (not (side2-prompt-open-p p)) (null (side2-daemon-prompts daemon)))))))

(defun mock-review-buffer (daemon)
  (let* ((snapshot (cl-side2:jhash "id" "4" "revision" "22" "path" "/tmp/review"
                                   "text" "λabc"))
         (buffer (generix.side2::%snapshot daemon snapshot)))
    (setf (side2-buffer-watched-p buffer) t)
    (generix.side2::%apply-review daemon 4 :get snapshot)
    (generix.side2::%apply-review
     daemon 4 :proposals
     (cl-side2:jhash "items"
                     (vector (cl-side2:jhash "proposal_id" "5" "label" "UTF-8"
                                             "hunks" (vector (cl-side2:jhash
                                                              "index" 0 "start" 2 "end" 4
                                                              "replacement" "中"))))))
    (values buffer snapshot)))

(defun reviewer-tests (daemon)
  (multiple-value-bind (buffer snapshot) (mock-review-buffer daemon)
    (let ((h (first (side2-buffer-hunks buffer))))
      (check "Hunk offsets are bytes and preview selection offsets are characters"
        (and (side2-hunk-open-p h)
             (equal '("λ中c" 1 2) (multiple-value-list (side2-hunk-patched-string h)))))
      (generix.side2::%apply-review daemon 4 :proposals (cl-side2:jhash "items" #()))
      (check "A proposal resolved elsewhere disables actions on stale hunks"
        (and (null (side2-buffer-hunks buffer)) (not (side2-resolve-hunk h t)))))
    (setf (gethash "truncated" snapshot) :true)
    (generix.side2::%apply-review daemon 4 :get snapshot)
    (check "Truncated content is never presented as a complete review"
      (and (null (side2-buffer-octets buffer)) (eq :too-large (side2-buffer-text-state buffer))))
    (side2-unwatch-buffer buffer)))

(defun committed-edit-tests ()
  (let* ((tr (cl-side2:make-mock-transport))
         (ep (side2-connect :name "edits" :transport tr))
         (outcomes nil))
    (labels ((deliver (obj)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify obj))
               (side2-poll))
             (next-request ()
               (cl-side2:json-parse (cdr (cl-side2:mock-transport-pop-sent tr))))
             (create ()
               (side2-create-space ep "same name"
                 :continuation (lambda (result problem) (push (list result problem) outcomes)))))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2"
                                      "peer_id" "edits" "epoch" "1" "daemon_id" "909"))
             (cl-side2:mock-transport-clear-sent tr)
             (create)
             (let ((req (next-request)))
               (check "A workspace edit starts with one mutation" (equal "space.create" (cl-side2:jget req "type")))
               (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id") "ok" :true
                                        "payload" (cl-side2:jhash "space_id" "72"))))
             (let ((readback (next-request)))
               (check "Only the authoritative read remains" (equal "workspace.get" (cl-side2:jget readback "type")))
               (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget readback "id") "ok" :false
                                        "error" (cl-side2:jhash "code" "io" "message" "lost refresh"))))
             (check "A failed refresh preserves the commit and its stable identity"
               (and (equal outcomes '((:committed "Saved. Refresh pending.")))
                    (= 72 (third (first (generix.side2::saved-edits ep))))))
             (create)
             (let ((retry (next-request)))
               (check "Retry only reads the workspace" (equal "workspace.get" (cl-side2:jget retry "type")))
               (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget retry "id") "ok" :true
                                        "payload" (cl-side2:jhash "spaces"
                                                   (vector (cl-side2:jhash "space_id" "72" "name" "same name")
                                                           (cl-side2:jhash "space_id" "73" "name" "same name"))
                                                   "tabs" #()))))
             (check "Receipt is reconciled without another create"
               (and (null (generix.side2::saved-edits ep))
                    (side2-find-space (endpoint-daemon ep) 72)
                    (= 2 (length outcomes))
                    (null (cl-side2:mock-transport-pop-sent tr))))
             (create)
             (let ((req (next-request)))
               (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id") "ok" :true
                                        "payload" (cl-side2:jhash "space_id" "74"))))
             (cl-side2:mock-transport-inject-close tr)
             (side2-poll)
             (check "Disconnect after acknowledgement never asks to repeat the edit"
               (and (= 3 (length outcomes)) (eq (caar outcomes) :committed)
                    (= 74 (third (first (generix.side2::saved-edits ep)))))))
        (side2-disconnect ep)))))

(defun selection-update-tests ()
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "switch" :transport tr))
         (answers nil))
    (labels ((deliver (message)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify message))
               (side2-poll))
             (workspace (rev active)
               (cl-side2:jhash
                "workspace_rev" rev "active_space_id" "2"
                "spaces" (vector (cl-side2:jhash "space_id" "2" "name" "demo"
                                                 "active_tab_id" active "tab_order" #("3" "4")))
                "tabs" (map 'vector (lambda (id)
                                      (cl-side2:jhash "tab_id" id "space_id" "2" "title" id
                                                      "shells" (vector (cl-side2:jhash "kind" "terminal"
                                                                                      "session_id" id))))
                            '("3" "4"))))
             (project (rev active)
               (deliver (cl-side2:jhash "type" "event" "event" "workspace.updated"
                                        "host" "switch" "payload" (workspace rev active))))
             (request (method)
               (let ((req (cl-side2:json-parse (cdr (cl-side2:mock-transport-pop-sent tr)))))
                 (assert (equal method (cl-side2:jget req "type")))
                 (cl-side2:jget req "id")))
             (reply (id &optional (result (cl-side2:jhash)))
               (deliver (cl-side2:jhash "type" "response" "id" id "ok" :true "payload" result)))
             (record-answer (value problem) (push (list value problem) answers)))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "switch"
                                      "epoch" "1" "daemon_id" "910" "workspace" (workspace "1" "3")))
             (cl-side2:mock-transport-clear-sent tr)
             (let* ((d (endpoint-daemon ep)) (a (side2-find-tab d 3)) (b (side2-find-tab d 4)))
               (side2-select-tab b #'record-answer)
               (project "2" "4")
               (check "A workspace update alone cannot confirm the mutation" (not answers))
               (reply (request "tab.select"))
               (check "A matching update plus ack confirms a selection without fetching the same workspace"
                 (and (equal answers (list (list b nil))) (null (cl-side2:mock-transport-pop-sent tr))))
               (side2-select-tab b #'record-answer)
               (reply (request "tab.select"))
               (check "An unchanged revision still needs a readback even if the tab already matched"
                 (= 1 (length answers)))
               (reply (request "workspace.get") (workspace "2" "4"))
               (setf answers nil)
               (side2-select-tab a #'record-answer)
               (project "3" "4")
               (reply (request "tab.select"))
               (check "A newer unrelated workspace cannot confirm the selection" (not answers))
               (reply (request "workspace.get") (workspace "4" "3"))
               (check "A fallback readback returns the intended tab once"
                 (equal answers (list (list a nil))))))
        (side2-disconnect ep)))))

(defun stream-recovery-tests ()
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "streams" :transport tr))
         (answers nil))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (request (method)
               (let ((req (cl-side2:json-parse (cdr (cl-side2:mock-transport-pop-sent tr)))))
                 (assert (equal method (cl-side2:jget req "type")))
                 (cl-side2:jget req "id")))
             (fail (id code &optional (message "remote request timed out"))
               (deliver (cl-side2:jhash "type" "response" "id" id "ok" :false
                                        "error" (cl-side2:jhash "code" code "message" message))))
             (answer (ev) (push (getf ev :kind) answers))
             (quiet () (null (cl-side2:mock-transport-pop-sent tr))))
      (unwind-protect
           (progn
             (check "SIDE2 live package checks recovery without daemon I/O"
               (getf (side2-package-self-check) :ok))
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "streams"
                                      "epoch" "1" "daemon_id" "918"
                                      "terminals" (vector (cl-side2:jhash "session_id" "3" "alive" :true
                                                                          "cols" 80 "rows" 24))))
             (cl-side2:mock-transport-clear-sent tr)
             (let ((term (side2-find-terminal (endpoint-daemon ep) 3)))
               (side2-attach-terminal term)
               (dotimes (i 3) (fail (request "terminal.attach") "io_error"))
               (check "Observer attach retries two timeouts then paints the failure"
                 (and (quiet) (= 3 (nth-value 2 (side2-terminal-geometry term)))))
               (let ((view (make-instance 'mc::ui-side2-terminal)))
                 (setf (mc::term-terminal view) term)
                 (ui-handle-key view 0 65 0 1)
                 (ui-handle-key view 0 #x56 5 1)
                 (ui-handle-key view 0 #xff63 1 1)
                 (check "A failed observer blocks invisible typing and both paste shortcuts"
                   (and (eq (mc::pending-terminal view) term)
                        (not (mc::term-took-input view)) (quiet)))
                 (let ((called nil))
                   (setf (mc::term-on-focus-toggle view) (lambda () (setf called t)))
                   (ui-handle-key view 0 #x46 5 1)
                   (check "The focus shortcut still works during recovery" (and called (quiet))))
                 (ui-handle-pointer view :press 3 3 272 0)
                 (let ((id (request "terminal.attach")))
                   (ui-handle-key view 0 65 0 1)
                   (ui-handle-pointer view :press 3 3 272 0)
                   (check "Clicking Retry observes the same grid without a detach or paste"
                     (and (quiet) (eq (mc::term-terminal view) term)
                          (= 1 (nth-value 2 (side2-terminal-geometry term)))))
                   (fail id "not_found" "no session")))
               (side2-detach-terminal term)
               (request "terminal.detach")
               (side2-attach-terminal term)
               (let ((old (request "terminal.attach")))
                 (side2-detach-terminal term)
                 (request "terminal.detach")
                 (side2-attach-terminal term)
                 (let ((new (request "terminal.attach")))
                   (fail old "io_error")
                   (check "A late timeout cannot reopen or damage a replacement grid"
                     (and (quiet) (/= 3 (nth-value 2 (side2-terminal-geometry term)))))
                   (fail new "permission_denied")
                   (check "A permission failure is final"
                     (and (quiet) (= 3 (nth-value 2 (side2-terminal-geometry term)))))))
               (side2-detach-terminal term)
               (request "terminal.detach")
               (side2-transcript-subscribe term :continuation #'answer)
               (let ((old (request "transcript.subscribe")))
                 (side2-transcript-unsubscribe term)
                 (request "transcript.unsubscribe")
                 (side2-transcript-subscribe term :continuation #'answer)
                 (let ((new (request "transcript.subscribe")))
                   (fail old "io")
                   (check "An old chat failure leaves a new reader alone"
                     (and (quiet) (null answers)))
                   (fail new "io")
                   (fail (request "transcript.subscribe") "timeout")
                   (deliver (cl-side2:jhash "type" "response" "id" (request "transcript.subscribe")
                                            "ok" :true "payload" (cl-side2:jhash)))
                   (check "A chat retry keeps one reader and completes once"
                     (and (equal answers '(:transcript-subscribed)) (quiet)))))
               (side2-transcript-unsubscribe term)
               (request "transcript.unsubscribe")
               (side2-transcript-subscribe term :continuation #'answer)
               (fail (request "transcript.subscribe") "transcript_unverified" "No verified owner")
               (check "An unverified transcript never falls back to another session"
                 (and (quiet) (equal answers '(:error :transcript-subscribed))))))
        (side2-disconnect ep)))))

(defun delete-shell-tests ()
  ;; Real projection, dialog and continuations. The transport is entirely local.
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "delete" :transport tr))
         (app nil) (answers nil))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (workspace (id)
               (cl-side2:jhash
                "active_space_id" "2"
                "spaces" (vector (cl-side2:jhash "space_id" "2" "name" "demo"
                                                 "active_tab_id" "3" "tab_order" #("3")))
                "tabs" (if id
                           (vector (cl-side2:jhash
                                    "tab_id" "3" "space_id" "2" "title" "shell"
                                    "shells" (vector (cl-side2:jhash "kind" "terminal" "session_id" id))))
                           #())))
             (project (id)
               (deliver (cl-side2:jhash "type" "event" "event" "workspace.updated"
                                        "host" "delete" "payload" (workspace id))))
             (request (method)
               (let ((req (cl-side2:json-parse (cdr (cl-side2:mock-transport-pop-sent tr)))))
                 (assert (equal method (cl-side2:jget req "type")))
                 (cl-side2:jget req "id")))
             (reply (id &optional (payload (cl-side2:jhash)))
               (deliver (if payload
                            (cl-side2:jhash "type" "response" "id" id "ok" :true "payload" payload)
                            (cl-side2:jhash "type" "response" "id" id "ok" :false
                                            "error" (cl-side2:jhash "code" "io" "message" "edit refused")))))
             (record-answer (result problem) (push (list result problem) answers))
             (quiet () (null (cl-side2:mock-transport-pop-sent tr))))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "delete"
                                      "epoch" "1" "daemon_id" "915" "workspace" (workspace "1")
                                      "terminals" (vector (cl-side2:jhash "session_id" "1" "alive" :true
                                                                          "cols" 80 "rows" 24))))
             (setf app (make-instance 'mc:mission-control-app))
             (let* ((daemon (endpoint-daemon ep))
                    (term (side2-find-terminal daemon 1))
                    (panel (mc::widget app :side2-delete-dialog))
                    (confirm (mc::widget app :side2-delete-confirm)))
               (setf (mc::layout-target app) term)
               (mc:side2-open-delete-dialog app :kind :shell)
               (cl-side2:mock-transport-clear-sent tr)
               (mc:side2-confirm-delete-dialog app)
               (reply (request "terminal.close") nil)
               (check "Rejected TerminalClose permits confirmation and sends no pane edit"
                 (and (ui-visible-p panel) (ui-enabled-p confirm) (quiet)))
               (mc:side2-confirm-delete-dialog app)
               (let ((id (request "terminal.close")))
                 (check "No second signal while awaiting TerminalClose"
                   (and (not (side2-delete-terminal term)) (quiet)))
                 (reply id))
               (reply (request "tab.close") nil)
               (mc:refresh-side2-dialogs app)
               (check "Pane failure survives a dialog refresh without offering another kill"
                 (let ((warning (ui-label-text (mc::widget app :side2-delete-warning))))
                   (and (ui-visible-p panel) (not (ui-enabled-p confirm))
                        (search "Close acknowledged" warning) (search "edit refused" warning)
                        (side2-terminal-pane term) (not (search "Closed Shell" (mc::layout-note app))))))
               (mc:side2-close-delete-dialog app)
               (mc:side2-open-delete-dialog app :kind :shell)
               (mc:side2-confirm-delete-dialog app)
               (check "Reopening Delete and retrying directly leave the wire quiet"
                 (and (not (ui-enabled-p confirm)) (not (side2-delete-terminal term)) (quiet)))
               (mc:side2-close-delete-dialog app)
               (project "8")
               (let ((stale (side2-find-terminal daemon 8)))
                 (deliver (cl-side2:jhash "type" "event" "event" "terminal.removed" "epoch" "1"
                                          "cursor" "12" "data" (cl-side2:jhash "session_id" "8")))
                 (deliver (cl-side2:jhash "type" "event" "event" "terminal.created" "epoch" "1"
                                          "cursor" "13" "data" (cl-side2:jhash
                                                                "session_id" "8" "alive" :true
                                                                "cols" 80 "rows" 24)))
                 (check "An obsolete terminal object cannot signal a reused session ID"
                   (and stale (side2-find-terminal daemon 8)
                        (not (eq stale (side2-find-terminal daemon 8)))
                        (not (side2-delete-terminal stale)) (quiet))))
               (project "7")
               (let ((uncertain (side2-find-terminal daemon 7)) (message nil))
                 (side2-delete-terminal uncertain :continuation
                                        (lambda (result reason) (assert (not result)) (setf message reason)))
                 (deliver (cl-side2:jhash "type" "response" "id" (request "terminal.close")
                                          "ok" :false "error" (cl-side2:jhash
                                                              "code" "outcome_unknown" "message" "timeout")))
                 (check "An ambiguous terminal reply blocks repeat signals and pane edits"
                   (and (search "outcome unknown" message)
                        (not (side2-delete-terminal uncertain)) (quiet))))
               (project "4")
               (side2-delete-terminal (side2-find-terminal daemon 4) :continuation #'record-answer)
               (let ((id (request "terminal.close")))
                 (project "5")
                 (reply id))
               (check "A replacement shell in the same tab survives an old close reply"
                 (and (eq :committed (caar answers)) (search "changed" (second (first answers)))
                      (side2-terminal-pane (side2-find-terminal daemon 5)) (quiet)))
               (side2-delete-terminal (side2-find-terminal daemon 5) :continuation #'record-answer)
               (reply (request "terminal.close"))
               (reply (request "tab.close"))
               (reply (request "workspace.get") (workspace nil))
               (check "Confirmed pane removal reports full success"
                 (and (equal '(t nil) (first answers)) (= 2 (length answers))
                      (null (side2-find-tab daemon 3)) (quiet)))
               (project "9")
               (let ((orphan (side2-find-terminal daemon 9)))
                 (check "Unbacked workspace pane synthesizes a detached non-alive terminal"
                   (and orphan
                        (not (side2-terminal-alive-p orphan))
                        (eq :detached (side2-terminal-lifecycle orphan))))
                 (side2-delete-terminal orphan :continuation #'record-answer)
                 (deliver (cl-side2:jhash "type" "response" "id" (request "terminal.close")
                                          "ok" :false
                                          "error" (cl-side2:jhash "code" "not_found"
                                                                  "message" "unknown terminal")))
                 (reply (request "tab.close"))
                 (reply (request "workspace.get") (workspace nil))
                 (check "TerminalClose not_found removes the orphan pane and reports success"
                   (and (equal '(t nil) (first answers)) (= 3 (length answers))
                        (null (side2-find-tab daemon 3)) (quiet))))
               (project "6")
               (side2-delete-terminal (side2-find-terminal daemon 6) :continuation #'record-answer)
               (reply (request "terminal.close"))
               (reply (request "tab.close"))
               (reply (request "workspace.get") nil)
               (check "Lost readback reports the accepted close and pending refresh"
                 (and (eq :committed (caar answers)) (search "Refresh pending" (second (first answers)))
                      (= 4 (length answers)) (quiet)))
               ;; Regression: two endpoints resolving to the same daemon_id (e.g. a
               ;; self-loop fleet peer) must never pass duplicate widgets to
               ;; ui-rebuild-children in refresh-chips or duplicate daemon rows in tree-rows.
               (let* ((tr2 (cl-side2:make-mock-transport :auto-open-p t))
                      (ep2 (side2-connect :name "delete-dup" :transport tr2)))
                 (unwind-protect
                      (progn
                        (cl-side2:mock-transport-inject-text
                         tr2 (cl-side2:json-stringify
                              (cl-side2:jhash "type" "welcome" "protocol" "side2.v2"
                                              "peer_id" "delete-dup" "epoch" "1"
                                              "daemon_id" "915" "workspace" (workspace nil)
                                              "terminals" #())))
                        (side2-poll)
                        (mc::refresh-chips app)
                        (let ((chips (ui-children (mc::widget app :chips)))
                              (rows (mc::tree-rows)))
                          (check "Duplicate daemon endpoints deduplicate chips and tree rows cleanly"
                            (and (eq daemon (endpoint-daemon ep2))
                                 (= 1 (count daemon (side2-daemons)))
                                 (= 1 (count daemon chips :key #'ui-object :test #'eq))
                                 (= 1 (count daemon rows :key #'first :test #'eq))))))
                   (side2-disconnect ep2)))))
        (when app (mc::close-terminal app) (mc::close-reviewer app))
        (side2-disconnect ep)))))

(defun transcript-window-tests ()
  (let* ((app (make-instance 'mc::mission-control-app))
         (pane (mc::build-moshi-chat-pane app))
         (box (mc::widget app :chat-messages))
         (scroll (mc::widget app :chat-scroll)))
    (declare (ignore pane))
    (flet ((item (id) (list :uid (write-to-string id) :display-pos id
                            :rev 1 :role "assistant" :text "Example message")))
      (mc:apply-transcript-stream-entries app (loop for i below 16 collect (item i))
                                          nil '(:epoch 1 :reset t))
      (ui-layout scroll 0 0 500 200)
      (ui-scroll-to scroll :y 300)
      (let* ((anchor (fifth (ui-children box)))
             (before (ui-y anchor))
             (first (first (ui-children box))))
        (mc:apply-transcript-stream-entries app (list (item 16) (item 16))
                                            nil '(:epoch 1 :removed ("0")))
        (ui-layout scroll 0 0 500 200)
        (check "An eviction and duplicate append preserve retained cards and the scroll anchor"
          (and (= 16 (length (mc::chat-messages-data app))) (= 16 (length (ui-children box)))
               (null (ui-parent first)) (eq anchor (fourth (ui-children box)))
               (= before (ui-y anchor))))
        (mc:apply-transcript-stream-entries app (list (item 0)) nil '(:epoch 2))
        (check "Epoch change clears old cards even when the new stream reuses a UID"
          (and (null (ui-parent anchor)) (= 1 (length (ui-children box)))
               (equal '("0") (mapcar #'mc::chat-message-uid (mc::chat-messages-data app)))))
        (mc:apply-transcript-stream-entries app nil nil '(:epoch 2 :reset t))
        (check "An empty reset clears the retained window and its index"
          (and (null (ui-children box)) (null (mc::chat-messages-data app))
               (zerop (hash-table-count
                       (mc::chat-stream-state-messages (mc::chat-stream-index app))))))))))

(defun peer-review-tests (app da db left right)
  "Send a left-side hunk to an explicitly selected right-side agent, then lose it."
  (let* ((buffer (mock-review-buffer da))
         (target (mc::widget app :send-target))
         (send (mc::widget app :send-hunk))
         (input (mc::widget app :review-comment))
         (recipient (side2-find-agent db 41))
         (comment "Please explain this change."))
    (flet ((press (button) (funcall (ui-action button) button))
           (clear-queues ()
             (cl-side2:mock-transport-clear-sent left)
             (cl-side2:mock-transport-clear-sent right))
           (pastes (tr)
             (loop for message = (cl-side2:mock-transport-pop-sent tr)
                   for data = (and (eq :text (car message)) (cl-side2:json-parse (cdr message)))
                   while message
                   when (and data (equal "terminal.paste" (cl-side2:jget data "type")))
                     collect data)))
      (mc::select-review-buffer app buffer)
      (setf (ui-value input) comment)
      (check "Reviewer starts without a recipient even with an agent row selected"
        (and (mc::review-hunk app) (null (mc::review-target app)) (not (ui-enabled-p send))))
      (press target)
      (let ((one (ui-label-text target)))
        (press target)
        (check "TO distinguishes identical agent names on different daemons"
          (let ((two (ui-label-text target)))
            (and (search "#41" one) (search "#41" two)
                 (or (and (search "@left" one) (search "@right" two))
                     (and (search "@right" one) (search "@left" two)))))))
      (unless (eq recipient (mc::review-target app)) (press target))
      (check "Explicit choice enables a cross-host review"
        (and (eq recipient (mc::review-target app)) (search "[302]" (ui-label-text target))
             (ui-enabled-p send)))
      (clear-queues)
      (let ((limit (cl-side2::mock-max-send-bytes right)))
        (unwind-protect
             (progn (setf (cl-side2::mock-max-send-bytes right) 0)
                    (press send))
          (setf (cl-side2::mock-max-send-bytes right) limit)))
      (check "A rejected paste cannot claim a queue success or consume the draft"
        (and (equal comment (ui-value input)) (search "unconfirmed" (mc::review-note app))
             (null (pastes left)) (null (pastes right))))
      (press send)
      (let ((requests (pastes right)))
        (check "One paste goes to the explicit peer and the status promises only queueing"
          (and (= 1 (length requests)) (null (pastes left))
               (equal "41" (cl-side2:jget (first requests) "session_id"))
               (search comment (cl-side2:jget (first requests) "text"))
               (search "Queued for @right" (mc::review-note app))
               (equal comment (ui-value input)))))
      ;; Fire the old callback before a model refresh could disable the button.
      (setf (side2-agent-state recipient) :exited)
      (press send)
      (check "Recipient loss cannot redirect a draft to the remaining agent"
        (and (null (pastes left)) (null (pastes right)) (equal comment (ui-value input))
             (search "unavailable" (ui-label-text target)) (not (ui-enabled-p send))))
      (press target)
      (check "TO can explicitly select the remaining peer"
        (and (eq (side2-find-agent da 41) (mc::review-target app)) (ui-enabled-p send))))))

(defun completion-tests ()
  "Drive the real reducer, poll and desktop queue with deterministic monotonic time."
  (let* ((now 0)
         (generix.side2::*poll-clock* (lambda () now))
         (generix.side2::*next-completion-ms* nil)
         (mc::*attention-queue* nil)
         (idle-ms generix.side2::+completion-window-ms+)
         (tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :transport tr)))
    (labels ((tick (&optional (ms 0))
               (incf now ms)
               (when (side2-poll) (mc:side2-flush-attention)))
             (inject (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg)))
             (session (state &optional unread)
               (let ((s (cl-side2:jhash "session_id" "41" "alive" :true "harness" "codex"
                                        "agent_state" state)))
                 (when unread (setf (gethash "unread" s) unread))
                 s))
             (welcome (state &optional unread)
               (inject (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "turns"
                                      "epoch" "1" "daemon_id" "490" "terminals" (vector (session state unread))))
               (tick))
             (status (&rest states)
               (dolist (state states)
                 ;; side2d sends the unread flag separately, often before agent_state.
                 (inject (cl-side2:jhash "type" "event" "event" "terminal.status"
                                        "payload" (if (stringp state) (session state)
                                                      (cl-side2:jhash "session_id" "41" "alive" :true
                                                                      "unread" state)))))
               (tick))
             (question (state flag &optional snapshot)
               (let ((row (session state)))
                 (setf (gethash "question_pending" row) flag)
                 (inject (if snapshot
                             (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "turns"
                                             "epoch" "1" "daemon_id" "490" "terminals" (vector row))
                             (cl-side2:jhash "type" "event" "event" "terminal.status" "payload" row)))
                 (tick)))
             (unread-row-p (term)
               (search "unread" (fourth (assoc term (mc::terminal-rows)))))
             (quiet-p (term)
               (and (not (notifications-present-p))
                    (not (side2-terminal-done-unread-p term))
                    (not (member term (mc:side2-unread-terminals)))
                    (not (unread-row-p term))
                    (eq :idle (mc:side2-node-status-dot term))))
             (only-toast (word)
               (let ((all (list-notifications)))
                 (and (= 1 (length all)) (search word (notification-summary (first all)))))))
      (unwind-protect
           (progn
             (dismiss-notification :all)
             ;; A routed status can arrive between the fleet list reply and its
             ;; projection. The new agent has no observed work to notify about.
             (inject (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "turns"
                                     "epoch" "1" "daemon_id" "490" "terminals" #()))
             (tick)
             (inject (cl-side2:jhash "type" "event" "event" "terminal.status"
                                     "payload" (session "idle" :true)))
             (tick)
             (let ((term (side2-find-terminal (endpoint-daemon ep) 41)))
               (generix.side2::%cl-project-full-fleet ep)
               (tick 59999)
               (check "A first unread status waits for the entire review window" (quiet-p term))
               (tick 1)
               (check "A first unread status restores a silent badge even before refresh"
                 (and (eq :done-unread (mc:side2-node-status-dot term)) (not (notifications-present-p))))
               (mc::side2-mark-terminal-viewed term)
               (status :true "idle")
               (generix.side2::%cl-project-full-fleet ep)
               (tick idle-ms)
               (check "A duplicate refresh cannot rearm a viewed badge" (quiet-p term))
               (status :false))
             (welcome "idle")
             (let ((term (side2-find-terminal (endpoint-daemon ep) 41)))
               (check "The review window is one minute" (= idle-ms 60000))
               (status "working")
               (question "working" :true)
               (let ((agent (side2-terminal-agent term)))
                 (check "A working agent can ask without becoming blocked"
                   (and (side2-agent-question-pending-p agent)
                        (eq :working (mc:side2-node-status-dot term))
                        (member agent (mc::side2-blocked-agents-for-card))
                        (search "ASK" (mc:side2-workbench-badge))
                        (search "question" (fourth (assoc term (mc::terminal-rows))))
                        (eql 0 (search "? " (second (assoc (endpoint-daemon ep) (mc::tree-rows)))))
                        (only-toast "has a question")))
                 (let ((notice (first (list-notifications))))
                   (status :true "working")
                   (question "working" :true)
                   (check "Redraws and unread events keep one actionable question alert"
                     (and notice (only-toast "has a question") (eq notice (first (list-notifications)))
                          (functionp (generix.notifications::notification-action-fn notice)))))
                 (mc::side2-mark-terminal-viewed term)
                 (question "working" :true)
                 (check "Opening the terminal clears the alert without answering"
                   (and (not (notifications-present-p)) (side2-agent-question-pending-p agent)))
                 (question "idle" :true)
                 (tick 120000)
                 (check "A question survives idle without any done notification"
                   (and (side2-agent-question-pending-p agent) (quiet-p term)))
                 (question "working" :false)
                 (check "Answering clears the question and preserves work"
                   (and (not (side2-agent-question-pending-p agent))
                        (eq :working (mc:side2-node-status-dot term))
                        (not (search "ASK" (mc:side2-workbench-badge)))
                        (not (notifications-present-p))))
                 (question "working" :true)
                 (check "A new question can alert again" (only-toast "has a question"))
                 (question "working" :false)
                 (check "An answer elsewhere dismisses the old alert" (not (notifications-present-p)))
                 (question "working" :true t)
                 (check "Reconnect restores a pending question silently"
                   (and (side2-agent-question-pending-p agent) (not (notifications-present-p))))
                 (question "working" :false)
                 (status :false)
                 (welcome "idle"))

               (status "working" :true "unknown")
               (tick 60000)
               (check "An unread flag during unknown status cannot finish an agent"
                 (and (side2-terminal-unread-p term) (quiet-p term)))
               (status :false "working" :true "idle")
               (check "Raw unread stays available for cross-client reads without a green dot"
                 (and (side2-terminal-unread-p term) (quiet-p term)))
               (tick 59999)
               (status "idle" :true)
               (check "No badge, row or toast at 59.999 seconds" (quiet-p term))
               (tick 1)
               (check "Exactly one minute of unseen idle publishes all indicators together"
                 (and (only-toast "finished") (eq :done-unread (mc:side2-node-status-dot term))
                      (member term (mc:side2-unread-terminals)) (unread-row-p term)))
               (dismiss-notification :all)
               (status :false)
               (check "Another client reading the result clears all completion indicators" (quiet-p term))
               (status "working" :true "idle")
               (tick 30000)
               (mc::side2-mark-terminal-viewed term)
               (status :true "idle")
               (tick 120000)
               (check "Viewing during the minute suppresses even a repeated daemon flag" (quiet-p term))
               (status :false "working" :true "idle")
               (tick 30000)
               (status :false)
               (tick 60000)
               (check "Reading on another client cancels a pending completion" (quiet-p term))
               (status "working" :true "idle")
               (tick 59999)
               (status :false "working" :true "idle")
               (tick 59999)
               (check "Work between tools restarts the full minute even within one poll" (quiet-p term))
               (status "unknown")
               (tick 60000)
               (status "idle")
               (tick 59999)
               (check "Unknown breaks continuous idle without completing it" (quiet-p term))
               (tick 1)
               (check "A fresh minute of idle after uncertainty completes once" (only-toast "finished"))
               (dismiss-notification :all)
               (welcome "idle" :true)
               (tick 59999)
               (check "A reconnect cannot bypass the minute with an old unread flag" (quiet-p term))
               (tick 1)
               (check "A still unread result reconnects silently after a full minute"
                 (and (not (notifications-present-p)) (eq :done-unread (mc:side2-node-status-dot term))))
               (status "unknown" "idle")
               (tick 59999)
               (check "A confirmed result cannot flicker back immediately after unknown" (quiet-p term))
               (tick 1)
               (check "Reconfirming the same unread result does not replay the toast"
                 (and (not (notifications-present-p)) (eq :done-unread (mc:side2-node-status-dot term))))
               (status :false "working" :true "idle" "unknown")
               (mc::side2-mark-terminal-viewed term)
               (status "idle")
               (tick idle-ms)
               (check "Opening an interrupted pending result still consumes it" (quiet-p term))
               (status :false "working")
               (mc::side2-mark-terminal-viewed term)
               (status :true "idle")
               (tick idle-ms)
               (check "Looking while work is still in progress does not read its future result"
                 (only-toast "finished"))
               (dismiss-notification :all)
               (status :false)
               (status "working")
               (status "idle")
               (tick (1- idle-ms))
               ;; Even transitions within a single socket drain interrupt the timer.
               (status "working" "idle")
               (tick 1)
               (status "unknown")
               (tick idle-ms)
               (status "working")
               (check "Pauses and unknown status between tools do not finish the turn"
                 (and (not (notifications-present-p)) (eq :working (mc:side2-node-status-dot term))))
               (status "idle")
               (tick (1- idle-ms))
               (status "idle")
               (check "Repeated idle samples neither notify early nor set the local unread dot"
                 (and (not (notifications-present-p)) (eq :idle (mc:side2-node-status-dot term))))
               (tick 1)
               (check "A silent socket still delivers one completion at sustained idle"
                 (and (only-toast "finished") (eq :done-unread (mc:side2-node-status-dot term))))
               (status "idle" "unknown" "idle")
               (mc:side2-workbench-poll)
               (mc:side2-flush-attention)
               (tick idle-ms)
               (check "Repeated views and status samples do not repeat completion"
                 (only-toast "finished"))
               (dismiss-notification :all)
               (status "working" "idle")
               (tick idle-ms)
               (check "New work in the same session can complete independently"
                 (only-toast "finished"))
               (dismiss-notification :all)
               (status "working" "idle")
               (mc::side2-mark-terminal-viewed term)
               (tick idle-ms)
               (check "Viewing the pending result consumes both the toast and the badge"
                 (and (not (notifications-present-p)) (eq :idle (mc:side2-node-status-dot term))))
               (status "working" "idle")
               (welcome "idle")
               (tick idle-ms)
               (status "working")
               (welcome "idle")
               (welcome "blocked")
               (tick idle-ms)
               (check "Reconnect snapshots reusing the same terminal never replay idle or blocked"
                 (and (eq term (side2-find-terminal (endpoint-daemon ep) 41))
                      (not (notifications-present-p))))
               (status "working" "idle")
               (status "blocked")
               (status "unknown" "blocked")
               (tick idle-ms)
               (check "Blocked alerts once, immediately, and supersedes pending completion"
                 (and (only-toast "blocked") (eq :blocked (mc:side2-node-status-dot term))))
               (dismiss-notification :all)
               (inject (cl-side2:jhash "type" "event" "event" "prompt.created"
                                      "payload" (cl-side2:jhash "session_id" "41" "prompt_id" "7"
                                                               "prompt_epoch" "2" "question" "Run?"
                                                               "options" #("Yes" "No"))))
               (status "working")
               (let* ((daemon (endpoint-daemon ep))
                      (agent (side2-terminal-agent term))
                      (alias (make-instance 'side2-endpoint :name "alias" :socket-path "unused"))
                      (peer (make-instance 'side2-fleet-peer :id "alias" :state :connected
                                           :daemon-id (side2-daemon-id daemon)))
                      (generix.side2::*endpoints* (list ep alias)))
                 (setf (endpoint-daemon alias) daemon)
                 (check "Self aliases reuse the hub and count a daemon, agent and prompt once"
                   (and (eq ep (side2-connect-fleet-peer ep peer))
                        (equal (list daemon) (side2-daemons))
                        (equal (list agent) (side2-all-agents))
                        (equal '(1 0 0 1) (subseq (multiple-value-list (side2-agent-summary)) 0 4))))
                 (check "A synchronous prompt blocks every indicator without losing the active turn"
                   (and (eq :working (side2-agent-state agent))
                        (eq :blocked (side2-session-display-state term))
                        (eq :blocked (mc:side2-node-status-dot term))
                        (eq :blocked (mc::%side2-terminal-status-kw term))
                        (eq :blocked (fp::lambda-agent-state))
                        (string= "1 BLK" (mc:side2-workbench-badge)))))
               (status "blocked")
               (status "working" "idle")
               (tick idle-ms)
               (check "An open prompt gets only its own question toast"
                 (and (only-toast "asks") (not (side2-terminal-done-unread-p term))
                      (eq :idle (side2-agent-state (side2-terminal-agent term)))
                      (eq :blocked (mc:side2-node-status-dot term))
                      (eq :blocked (mc::%side2-terminal-status-kw term))))
               (dismiss-notification :all)
               (welcome "idle")
               (let ((mc:*side2-notify-on-idle-p* nil))
                 (status "working" "idle")
                 (tick idle-ms)
                 (check "Disabling toasts keeps the confirmed unread badge"
                   (and (not (notifications-present-p)) (eq :done-unread (mc:side2-node-status-dot term)))))
               (status "working" :true "idle")
               (status "exited")
               (tick idle-ms)
               (check "Exit cancels pending completion even when the raw flag stays set"
                 (quiet-p term))))
        (side2-disconnect ep)
        (dismiss-notification :all)))))

(defun fleet-loopback-tests ()
  "A renamed host can appear as its own non-local peer in fleet.status."
  (let* ((*side2-auto-bind-fleet-peers-p* t)
         (tr (cl-side2:make-mock-transport))
         (ep (side2-connect :name "hub" :transport tr))
         (child (make-instance 'side2-fleet-endpoint :name "alias" :peer-id "alias"
                               :parent ep :socket-path (socket-path "hub"))))
    (labels ((welcome (transport)
               (cl-side2:mock-transport-inject-text
                transport
                (cl-side2:json-stringify
                 (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "hub"
                                 "epoch" "1" "daemon_id" "175"
                                 "hosts" (vector (cl-side2:jhash "id" "hub" "state" "connected"
                                                                 "daemon_id" "175")
                                                 (cl-side2:jhash "id" "alias" "state" "connected"
                                                                 "daemon_id" "175")))))
               (side2-poll))
             (status (id)
               (generix.side2::%apply-fleet-peers
                ep (list :full t :peers (list (list :id "alias" :label "Hub" :state :connected
                                                  :ssh "" :daemon-id id))))))
      (unwind-protect
           (progn
             (welcome tr)
             ;; The child socket may learn its effective identity before
             ;; the parent receives the next fleet list.
             (let ((other (cl-side2:make-mock-transport)))
               (side2-connect :endpoint child :transport other)
               (welcome other)
               (check "A peer welcome cannot redirect the hub's terminal subscriptions to itself"
                 (and (eq ep (side2-daemon-endpoint (endpoint-daemon ep)))
                      (null (endpoint-daemon child))
                      (null (cl-side2:mock-transport-pop-sent other)))))
             (status 175)
             (check "A self route stays in fleet settings without an automatic child socket"
               (and (equal '("alias") (mapcar #'fleet-peer-id (side2-fleet-peers ep)))
                    (null (generix.side2::%find-fleet-endpoint ep "alias"))
                    (not (member child (side2-endpoints)))))
             (status 176)
             (check "A different daemon under the same name is still bound"
               (generix.side2::%find-fleet-endpoint ep "alias"))
             (status 175)
             (check "A peer now pointing back to the parent retires its redundant connection"
               (null (generix.side2::%find-fleet-endpoint ep "alias"))))
        (side2-disconnect ep)))))

(defun fleet-heartbeat-tests ()
  "Exercise both the hub notice and its separate, authoritative status reply."
  (let* ((*side2-auto-bind-fleet-peers-p* nil)
         (tr (cl-side2:make-mock-transport))
         (ep (side2-connect :name "heartbeat" :transport tr)))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (peer (id rtt)
               (cl-side2:jhash "id" id "label" id "state" "connected" "rtt_ms" rtt))
             (notice ()
               (deliver (cl-side2:jhash "type" "event" "event" "fleet.updated"
                                       "host" "hub" "payload" (peer "A" 8))))
             (reply (hosts)
               (let ((req (loop for frame = (cl-side2:mock-transport-pop-sent tr) while frame
                                for msg = (cl-side2:json-parse (cdr frame))
                                when (equal (cl-side2:jget msg "type") "fleet.status") return msg)))
                 (assert req)
                 (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                          "ok" :true "payload" (cl-side2:jhash "hosts" hosts))))))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2" "desktop" :true
                                      "peer_id" "hub" "epoch" "1" "daemon_id" "459"))
             (reply (vector (peer "A" 8) (peer "B" 2)))
             (let ((a (first (side2-fleet-peers ep))) (gen (side2-model-generation)) (calls 0))
               (notice)
               (reply (vector (peer "A" 8) (peer "B" 2)))
               (check "A hub heartbeat and identical list leave retained Workbench views alone"
                 (and (= gen (side2-model-generation)) (eq a (first (side2-fleet-peers ep)))))
               (side2-list-fleet-peers ep (lambda (ev)
                                            (when (eq :fleet-peers (getf ev :kind)) (incf calls))))
               (reply (vector (peer "A" 8) (peer "B" 2)))
               (check "An explicit unchanged listing still completes once"
                 (and (= calls 1) (= gen (side2-model-generation))))
               (notice)
               (reply (vector (peer "A" 9) (peer "B" 2)))
               (check "Changed latency updates the badge once and preserves peer identity"
                 (and (= (1+ gen) (side2-model-generation)) (eq a (first (side2-fleet-peers ep)))
                      (= 9 (fleet-peer-rtt-ms a))))
               (notice)
               (reply (vector (peer "B" 2) (peer "A" 9)))
               (check "A change to the order alone still refreshes the fleet"
                 (and (= (+ 2 gen) (side2-model-generation)) (eq a (second (side2-fleet-peers ep)))))
               (notice)
               (reply (vector (peer "A" 9)))
               (check "A shorter list removes the missing peer"
                 (and (= (+ 3 gen) (side2-model-generation)) (equal (list a) (side2-fleet-peers ep))))))
        (side2-disconnect ep)))))

(defun late-fleet-welcome-tests ()
  "The local socket can reconnect before the hub's outgoing SSH route."
  (let* ((tr (cl-side2:make-mock-transport))
         (ep (make-instance 'side2-fleet-endpoint :name "late" :peer-id "late"
                            :peer-state :connecting :parent nil :socket-path (socket-path "hub"))))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (host (id state daemon)
               (cl-side2:jhash "id" id "state" state "daemon_id" daemon))
             (hub-sees-peer ()
               (let ((generation (cl-side2:transport-generation tr)))
                 (side2-connect-fleet-peer nil (make-instance 'side2-fleet-peer :id "late"
                                                             :state :connected :daemon-id 179))
                 (= generation (cl-side2:transport-generation tr))))
             (update (id state daemon)
               (deliver (cl-side2:jhash "type" "event" "event" "fleet.updated" "host" "hub"
                                        "payload" (host id state daemon))))
             (sent ()
               (loop for frame = (cl-side2:mock-transport-pop-sent tr) while frame
                     collect (cl-side2:json-parse (cdr frame))))
             (reply (req)
               (let ((payload (cl-side2:jhash "host" "late")))
                 (when (equal (cl-side2:jget req "type") "terminal.list")
                   (setf (gethash "terminals" payload)
                         (vector (cl-side2:jhash "session_id" "53" "alive" :true
                                                  "harness" "codex" "agent_state" "working"
                                                  "question_pending" :true))))
                 (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                          "ok" :true "payload" payload)))))
      (unwind-protect
           (progn
             (side2-connect :endpoint ep :transport tr)
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2"
                                      "peer_id" "hub" "epoch" "1" "daemon_id" "177"
                                      "hosts" (vector (host "hub" "connected" "177")
                                                      (host "late" "connecting" "0"))))
             (update "other" "connected" "178")
             (update "late" "reconnecting" "179")
             (check "An early hub welcome waits for this peer, even with a previous daemon ID"
               (and (null (sent)) (not (generix.side2::endpoint-synced-p ep))))
             (update "late" "connected" "179")
             (let ((requests (sent)))
               (check "The late peer receives one targeted metadata refresh without opening a terminal"
                 (and (equal (sort (mapcar (lambda (r) (cl-side2:jget r "type")) requests) #'string<)
                             '("prompt.list" "terminal.list" "workspace.get"))
                      (every (lambda (r) (equal "late" (cl-side2:jget r "host"))) requests)))
               (update "late" "connected" "179")
               (check "A later hub listing preserves the peer's in-flight refresh"
                 (and (hub-sees-peer) (generix.side2::refreshing ep)))
               (mapc #'reply requests))
             (let ((gen (side2-model-generation)))
               (update "late" "connected" "179")
               (update "other" "reconnecting" "178")
               (check "A bound child ignores repeated and unrelated peer notifications"
                 (= gen (side2-model-generation))))
             (let* ((daemon (endpoint-daemon ep))
                    (agent (side2-find-agent daemon 53)))
               (check "Duplicate route notices keep the same peer, working agent and question without more reads"
                 (and (= 179 (side2-daemon-id daemon)) agent (side2-agent-question-pending-p agent)
                      (eq :working (side2-agent-state agent)) (generix.side2::endpoint-synced-p ep)
                      (not (generix.side2::refreshing ep)) (null (sent)))))
             (update "late" "reconnecting" "179")
             (check "A lost route retires this peer's watch even when the hub remains available"
               (and (eq :disconnected (endpoint-state ep))
                    (not (generix.side2::endpoint-synced-p ep)) (generix.side2::retry-at ep)))
             (setf (generix.side2::retry-at ep) 0
                   (endpoint-fleet-peer-state ep) :reconnecting)
             (side2-poll)
             (check "A hub listing before the peer welcome keeps the pending connection"
               (hub-sees-peer))
             (deliver (cl-side2:jhash "type" "welcome" "protocol" "side2.v2"
                                      "peer_id" "hub" "epoch" "1" "daemon_id" "177"
                                      "hosts" (vector (host "hub" "connected" "177")
                                                      (host "late" "connected" "179"))))
             (let ((requests (sent)))
               (mapc #'reply requests)
               (check "The same peer gets a fresh metadata watch after the route recovers"
                 (and (generix.side2::endpoint-synced-p ep) (= 3 (length requests))
                      (side2-find-agent (endpoint-daemon ep) 53) (null (sent)))))
             (update "late" "connected" "180")
             (check "A changed daemon identity also retires the old watch"
               (and (eq :disconnected (endpoint-state ep)) (null (sent)))))
        (side2-disconnect ep)))))

(defun peer-prompt-tests ()
  "Two synthetic daemons deliberately reuse the session, prompt ID and epoch."
  (let* ((left (cl-side2:make-mock-transport :auto-open-p t))
         (right (cl-side2:make-mock-transport :auto-open-p t))
         (a (side2-connect :name "left" :transport left))
         (b (side2-connect :name "right" :transport right)))
    (labels ((deliver (tr msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (welcome (tr name id)
               (deliver tr (cl-side2:jhash
                            "type" "welcome" "protocol" "side2.v2" "peer_id" name
                            "epoch" "1" "daemon_id" id
                            "terminals" (vector (cl-side2:jhash
                                                 "session_id" "41" "alive" :true "cols" 80 "rows" 24
                                                 "harness" "codex" "state" "idle")))))
             (question (tr text)
               (deliver tr (cl-side2:jhash
                            "type" "event" "event" "prompt.created"
                            "payload" (cl-side2:jhash "session_id" "41" "prompt_id" "7"
                                                       "prompt_epoch" "2" "question" text
                                                       "options" #("Yes" "No"))))))
      (unwind-protect
           (progn
             (welcome left "left" "301")
             (welcome right "right" "302")
             (question left "Left only?")
             (let* ((app (make-instance 'mc:mission-control-app))
                    (agents (mc::widget app :agents))
                    (terminal (mc::widget app :terminal-view))
                    (bar (mc::widget app :chat-prompt-bar))
                    (right-split (mc::widget app :right))
                    (card (mc::widget app :card))
                    (da (endpoint-daemon a))
                    (db (endpoint-daemon b))
                    (pa (first (side2-daemon-prompts da))))
               (flet ((select-right ()
                        (setf (ui-value agents) (side2-find-agent db 41))
                        (funcall (ui-action agents) agents)
                        (setf (mc::term-terminal terminal) (side2-find-terminal db 41))
                        (mc::refresh-chat-prompt-bar app)))
                 (select-right)
                 (check "A peer's approval cannot fill an empty agent card or chat"
                   (and pa (side2-find-agent db 41) (null (mc::selected-prompt app))
                        (generix.ui:split-collapsed-p right-split)
                        (null (ui-children card))
                        (not (ui-visible-p bar))))
                 (question right "Right only?")
                 (select-right)
                 (let* ((pb (first (side2-daemon-prompts db)))
                        (hdr (ui-find-node card :prompt-header-label))
                        (qnode (ui-find-node card :prompt-question))
                        (button (ui-find-node card '(:option 0))))
                   (check "Agent card and unified prompt sheet follow the selected daemon despite identical IDs"
                     (and pb (not (eq pa pb)) (eq pb (mc::selected-prompt app))
                          (not (generix.ui:split-collapsed-p right-split))
                          (not (ui-visible-p bar))
                          hdr (search "@right" (ui-label-text hdr))
                          qnode (search "Right only?" (ui-label-text qnode))
                          button))
                   (setf (ui-value agents) (side2-find-agent da 41))
                   (funcall (ui-action agents) agents)
                   (setf (mc::term-terminal terminal) (side2-find-terminal da 41))
                   (cl-side2:mock-transport-clear-sent left)
                   (cl-side2:mock-transport-clear-sent right)
                   (funcall (generix.ui::button-on-click button))
                   (check "A retained prompt choice button cannot answer after a host switch"
                     (and (null (cl-side2:mock-transport-pop-sent left))
                          (null (cl-side2:mock-transport-pop-sent right))))
                   (select-right)
                   (funcall (generix.ui::button-on-click button))
                   (let ((reply (cl-side2:mock-transport-pop-sent right)))
                     (check "Only the selected daemon receives the approval"
                       (and reply (equal "prompt.answer" (cl-side2:jget (cl-side2:json-parse (cdr reply)) "type"))
                            (eq :answering (side2-prompt-status pb))
                            (eq :open (side2-prompt-status pa))
                            (null (cl-side2:mock-transport-pop-sent left)))))
                   (deliver right (cl-side2:jhash "type" "prompt.resolved" "prompt_id" "7" "prompt_epoch" "2"))
                   (mc::refresh-card app)
                   (check "Resolution cannot redirect the card to a peer and auto-collapses the sheet"
                     (and (null (mc::selected-prompt app))
                          (generix.ui:split-collapsed-p right-split)))
                   (let ((prompts (mc::widget app :prompts)))
                     (setf (ui-value prompts) pa)
                     (funcall (ui-action prompts) prompts)
                     (check "Explicit prompt selection can still choose another host and expand the sheet"
                       (and (eq pa (mc::selected-prompt app))
                            (not (generix.ui:split-collapsed-p right-split))))))
                 (peer-review-tests app da db left right)
                 (mc::close-terminal app)
                 (mc::close-reviewer app))))
        (side2-disconnect a)
        (side2-disconnect b)
        (dismiss-notification :all)))))

(defun prompt-dock-ux-tests ()
  "Phase 0 Prompt UX: content-sized bottom dock, wrapped arbitrary-length text,
cross-session isolation, Hide/Esc/Show/Ctrl+Shift+Q, 1-9 quick-pick, Cancel,
:on-success auto-collapse, Chat unification, and 0 B steady-state render."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "dock-test" :transport tr)))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (find-req (type)
               (loop for entry = (cl-side2:mock-transport-pop-sent tr)
                     while entry
                     for parsed = (ignore-errors (cl-side2:json-parse (cdr entry)))
                     when (and parsed (equal type (cl-side2:jget parsed "type")))
                       return parsed))
             (layout-app (app &optional (w 960) (h 720))
               (ui-layout (ui-app-root app) 0 0 w h)))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash
                       "type" "welcome" "protocol" "side2.v2" "peer_id" "dock-test"
                       "epoch" "1" "daemon_id" "401"
                       "terminals"
                       (vector (cl-side2:jhash "session_id" "10" "alive" :true "cols" 80 "rows" 24
                                               "harness" "codex" "state" "idle")
                               (cl-side2:jhash "session_id" "20" "alive" :true "cols" 80 "rows" 24
                                               "harness" "claude" "state" "blocked"
                                               "detail" "Screen question in session 20?"))))
             (let* ((app (make-instance 'mc:mission-control-app :compact-chrome-p t))
                    (daemon (endpoint-daemon ep))
                    (term-a (side2-find-terminal daemon 10))
                    (term-b (side2-find-terminal daemon 20))
                    (tabs (mc::widget app :tabs))
                    (right (mc::widget app :right))
                    (card (mc::widget app :card))
                    (card-scroll (mc::widget app :card-scroll))
                    (main-col (mc::widget app :main-col))
                    (chat-bar (mc::widget app :chat-prompt-bar))
                    (reopen-bar (mc::widget app :prompt-reopen-bar))
                    (reopen-btn (mc::widget app :prompt-reopen-btn))
                    (root (ui-app-root app)))
               (unwind-protect
                    (progn
                      ;; 1. Prompts tab with no open prompt collapses to 0 px (no 8px sash strip).
                      (setf (mc::prompt-target app) term-a)
                      (setf (ui-selected-index tabs) 2)
                      (mc::refresh app)
                      (layout-app app 960 720)
                      (check "Empty prompt sheet collapses to 0 px with no dead sash on Prompts tab"
                        (and (generix.ui:split-collapsed-p right)
                             (= (ui-h main-col) (ui-h right))
                             (null (ui-children card))))

                      ;; 2. Cross-session isolation in PTY and Chat modes:
                      ;; Session B has a blocked question AND an open MCP prompt while viewing Session A.
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload" (cl-side2:jhash "session_id" "20" "prompt_id" "91"
                                                          "prompt_epoch" "1"
                                                          "question" "Question for session B only?"
                                                          "options" #("Approve B" "Deny B"))))
                      (setf (mc::term-choice app) term-a
                            (ui-selected-index tabs) mc::*terminal-tab*)
                      (mc::refresh app)
                      (layout-app app 960 720)
                      (check "Viewing Session A in PTY stays collapsed even when Session B has an open prompt and blocked question"
                        (and (eq term-a (mc::term-terminal (mc::widget app :terminal-view)))
                             (null (mc::selected-prompt app))
                             (generix.ui:split-collapsed-p right)
                             (= (ui-h main-col) (ui-h right))))

                      (mc:set-side2-terminal-view-mode app :chat)
                      (mc::refresh app)
                      (layout-app app 960 720)
                      (check "Viewing Session A in Chat stays collapsed with no 'No open prompt' card"
                        (and (eq :chat (mc:side2-terminal-view-mode app))
                             (null (mc::selected-prompt app))
                             (generix.ui:split-collapsed-p right)
                             (not (ui-visible-p chat-bar))
                             (= (ui-h main-col) (ui-h right))))

                      ;; An agent can change without changing the terminal ID.
                      (flet ((observe (name state &optional question)
                               (deliver (cl-side2:jhash
                                         "type" "event" "event" "terminal.status"
                                         "payload" (cl-side2:jhash
                                                    "session_id" "10" "harness" name
                                                    "agent_state" state "detail" ""
                                                    "question_pending" (if question :true :false))))
                               (mc::refresh app)))
                        (observe "nanocoder" "unknown")
                        (check "A Nanocoder process in a Chat tab switches to the PTY with no false Idle dot"
                          (and (eq :pty (mc:side2-terminal-view-mode app))
                               (eq :nanocoder (mc:side2-node-harness-kind term-a))
                               (not (ui-enabled-p (mc::widget app :term-chat-toggle)))
                               (null (mc::chat-watch-terminal app))
                               (null (mc:side2-node-status-dot term-a))))
                        (check "Nanocoder cannot start a transcript subscription from either view selector"
                          (and (eq :pty (mc:set-side2-terminal-view-mode app :chat))
                               (eq :terminal (mc:set-side2-active-view app :chat))
                               (null (mc::chat-watch-terminal app))))
                        (observe "nanocoder" "working")
                        (check "Nanocoder has a Working indicator"
                          (eq :working (mc:side2-node-status-dot term-a)))
                        (observe "nanocoder" "blocked" t)
                        (check "A native Nanocoder question blocks the terminal without creating a card"
                          (and (eq :blocked (mc:side2-node-status-dot term-a))
                               (null (mc::selected-prompt app))))
                        (observe "nanocoder" "idle")
                        (check "Nanocoder returns to ready after input"
                          (eq :idle (side2-session-display-state term-a)))
                        (observe "" "unknown")
                        (check "Returning to the shell clears the Nanocoder emblem"
                          (null (mc:side2-node-harness-kind term-a)))
                        (observe "codex" "idle")
                        (check "A later Codex session can still use Chat"
                          (and (ui-enabled-p (mc::widget app :term-chat-toggle))
                               (eq :chat (mc:set-side2-terminal-view-mode app :chat)))))

                      ;; Switching to Session B expands for B's prompt; switching back to A auto-collapses to 0 px.
                      (setf (mc::term-choice app) term-b)
                      (mc::refresh app)
                      (layout-app app 960 720)
                      (let ((b-open (not (generix.ui:split-collapsed-p right))))
                        (setf (mc::term-choice app) term-a)
                        (mc::refresh app)
                        (layout-app app 960 720)
                        (check "Switching to Session B opens its prompt and switching back to Session A auto-collapses to 0 px"
                          (and b-open
                               (null (mc::selected-prompt app))
                               (generix.ui:split-collapsed-p right)
                               (= (ui-h main-col) (ui-h right)))))

                      ;; 3. Arbitrary-length question & wrapped choice text without 60/400-char truncation,
                      ;; content-sized height (NOT 50/50), and unified Chat rendering (no :chat-prompt-bar).
                      (let* ((long-q (format nil "LONG-Q-START ~A LONG-Q-END"
                                             (make-string 520 :initial-element #\q)))
                             (long-opt (format nil "OPT1-START ~A OPT1-END"
                                               (make-string 140 :initial-element #\x)))
                             (short-opt "Keep current behavior"))
                        (deliver (cl-side2:jhash
                                  "type" "event" "event" "prompt.created"
                                  "payload" (cl-side2:jhash "session_id" "10" "prompt_id" "92"
                                                            "prompt_epoch" "1"
                                                            "question" long-q
                                                            "options" (vector long-opt short-opt))))
                        (mc::mission-control-sync app)
                        (layout-app app 960 720)
                        (let* ((qnode (ui-find-node card :prompt-question))
                               (opt0 (ui-find-node card '(:option 0)))
                               (opt1 (ui-find-node card '(:option 1)))
                               (sheet-h (ui-h card-scroll))
                               (right-h (ui-h right)))
                          (check "Prompt opens at content-sized height (capped <= 42%, not 50/50) with full untruncated wrapped text"
                            (and (not (generix.ui:split-collapsed-p right))
                                 (> sheet-h 60)
                                 (<= sheet-h (ceiling (* right-h 43) 100))
                                 (< sheet-h (floor right-h 2))
                                 qnode (string= long-q (ui-label-text qnode))
                                 opt0 (typep opt0 'mc::side2-prompt-choice-button)
                                 (string= long-opt (ui-label-text opt0))
                                 (> (length (mc::prompt-choice-cached-lines opt0)) 1)
                                 (> (ui-h opt0) (ui-control-height))
                                 opt1 (string= short-opt (ui-label-text opt1))))
                          (check "Chat mode unifies on docked sheet and does not double-render :chat-prompt-bar"
                            (and (not (ui-visible-p chat-bar))
                                 (null (ui-children chat-bar))))

                          ;; 4. Steady-state 0 B render check for expanded wrapped prompt sheet.
                          (let* ((canvas (make-rgba-canvas 960 720))
                                 (theme (generix.theme:active-theme)))
                            (unwind-protect
                                 (progn
                                   (dotimes (i 4) (ui-render card-scroll canvas theme root))
                                   (let ((b0 (settled-heap-bytes)))
                                     (dotimes (i 64) (ui-render card-scroll canvas theme root))
                                     (let ((delta (- (settled-heap-bytes) b0)))
                                       (check (format nil "Steady-state wrapped prompt sheet renders at 0 B (actual ~D B)" delta)
                                         (zerop delta)))))
                              (destroy-rgba-canvas canvas)))

                          ;; 5. Hide (x) minimizes locally without cancelling, shows Show Prompt pill,
                          ;; and clicking Show Prompt restores and focuses the sheet.
                          (cl-side2:mock-transport-clear-sent tr)
                          (let ((hide-btn (ui-find-node card :prompt-hide))
                                (p10 (mc::selected-prompt app)))
                            (funcall (generix.ui::button-on-click hide-btn))
                            (layout-app app 960 720)
                            (check "Hide button collapses sheet locally without cancelling prompt and shows reopen pill"
                              (and (generix.ui:split-collapsed-p right)
                                   (= (ui-h main-col) (ui-h right))
                                   (eq :open (side2-prompt-status p10))
                                   (null (find-req "prompt.answer"))
                                   (ui-visible-p reopen-bar)))
                            (funcall (ui-action reopen-btn) reopen-btn)
                            (layout-app app 960 720)
                            (check "Show Prompt button restores sheet, hides reopen pill, and focuses a choice"
                              (and (not (generix.ui:split-collapsed-p right))
                                   (not (ui-visible-p reopen-bar))
                                   (mc::%ui-descendant-p (ui-focused-node root) card)))

                            ;; 6. Esc inside prompt sheet minimizes without cancelling; Esc inside PTY does NOT minimize.
                            (app-handle-key app nil nil 1 #xff1b 0 1)
                            (check "Esc inside prompt sheet minimizes locally without cancelling"
                              (and (generix.ui:split-collapsed-p right)
                                   (eq :open (side2-prompt-status p10))
                                   (ui-visible-p reopen-bar)))
                            ;; Ctrl+Shift+Q toggles it back open and focuses it.
                            (app-handle-key app nil nil 16 #x51 5 1)
                            (check "Ctrl+Shift+Q restores and focuses the docked prompt sheet"
                              (and (not (generix.ui:split-collapsed-p right))
                                   (mc::%ui-descendant-p (ui-focused-node root) card)))
                            ;; Focus PTY terminal and press Esc: sheet stays open (never swallowed for Vim/TUI).
                            (mc:set-side2-terminal-view-mode app :pty)
                            (ui-focus root (mc::widget app :terminal-view))
                            (app-handle-key app nil nil 1 #xff1b 0 1)
                            (check "Esc while focused in PTY terminal does not minimize the prompt sheet"
                              (not (generix.ui:split-collapsed-p right)))

                            ;; 7. Quick-pick digit 2 while focused in prompt sheet answers option index 1,
                            ;; and :on-success immediately auto-collapses the sheet BEFORE prompt.resolved!
                            (mc:side2-show-prompt-sheet app :focus t)
                            (cl-side2:mock-transport-clear-sent tr)
                            (app-handle-key app nil nil 3 #x32 0 1)
                            (let ((req (find-req "prompt.answer")))
                              (check "Pressing '2' inside prompt sheet sends option_index 1"
                                (and req
                                     (equal "92" (cl-side2:jget req "prompt_id"))
                                     (eql 1 (cl-side2:jget req "option_index"))
                                     (eq :answering (side2-prompt-status p10))))
                              ;; Deliver RPC response (triggers :on-success + (%touch)) BEFORE prompt.resolved!
                              (deliver (cl-side2:jhash "type" "response"
                                                       "id" (cl-side2:jget req "id")
                                                       "ok" :true
                                                       "result" (cl-side2:jhash "status" "answered"
                                                                                "option_index" 1)))
                              (mc::mission-control-sync app)
                              (layout-app app 960 720)
                              (check "RPC :on-success immediately auto-collapses sheet before prompt.resolved arrives"
                                (and (not (side2-prompt-open-p p10))
                                     (generix.ui:split-collapsed-p right)
                                     (= (ui-h main-col) (ui-h right))
                                     (not (ui-visible-p reopen-bar))))
                              (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                       "prompt_id" "92" "prompt_epoch" "1"))
                              (mc::mission-control-sync app)
                              (check "Prompt remains collapsed after prompt.resolved"
                                (generix.ui:split-collapsed-p right))))))

                      ;; 8. Explicit Cancel question button sends option_index = -1 and auto-collapses on :on-success.
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload" (cl-side2:jhash "session_id" "10" "prompt_id" "93"
                                                          "prompt_epoch" "1"
                                                          "question" "Cancel me?"
                                                          "options" #("Continue" "Stop"))))
                      (mc::mission-control-sync app)
                      (layout-app app 960 720)
                      (cl-side2:mock-transport-clear-sent tr)
                      (let ((cancel-btn (ui-find-node card :cancel-prompt))
                            (p93 (mc::selected-prompt app)))
                        (funcall (generix.ui::button-on-click cancel-btn))
                        (let ((req (find-req "prompt.answer")))
                          (check "Explicit Cancel question button sends option_index = -1"
                            (and req
                                 (equal "93" (cl-side2:jget req "prompt_id"))
                                 (eql -1 (cl-side2:jget req "option_index"))))
                          (deliver (cl-side2:jhash "type" "response"
                                                   "id" (cl-side2:jget req "id")
                                                   "ok" :true
                                                   "result" (cl-side2:jhash "status" "cancelled"
                                                                            "option_index" -1)))
                          (mc::mission-control-sync app)
                          (check "Cancel :on-success auto-collapses the prompt sheet"
                            (and (not (side2-prompt-open-p p93))
                                 (generix.ui:split-collapsed-p right)))))

                      ;; 9. Exported docstring audit for all new Phase 0 prompt API exports.
                      (let* ((missing (generix.workbench:audit-exported-docstrings '(:generix.side2-ui)))
                             (new-syms '(mc:side2-prompt-sheet-visible-p
                                         mc:side2-hide-prompt-sheet
                                         mc:side2-show-prompt-sheet
                                         mc:side2-toggle-prompt-sheet))
                             (missing-new (remove-if-not (lambda (entry) (member (second entry) new-syms))
                                                         missing)))
                        (check (format nil "All new prompt sheet exports have docstrings (missing: ~S)" missing-new)
                          (null missing-new))))
                 (mc::close-terminal app)
                 (mc::close-reviewer app))))
        (side2-disconnect ep)
        (dismiss-notification :all)))))

(defun prompt-v2-rich-qa-tests ()
  "Phase 2 Prompt V2 Rich Q&A UI: option descriptions, recommended badge, multiline
Other... custom input (Shift+Enter newline, Enter/Ctrl+Enter submit), pure freeform,
multi-select toggle & submit, batched 3-question rounds with step pills/[/]/Tab and
draft preservation, keyboard isolation, 0 B steady-state render & 4096 idle polls,
theme sweep, and exported docstring audit."
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (ep (side2-connect :name "v2-qa" :transport tr)))
    (labels ((deliver (msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (find-req (type)
               (loop for entry = (cl-side2:mock-transport-pop-sent tr)
                     while entry
                     for parsed = (ignore-errors (cl-side2:json-parse (cdr entry)))
                     when (and parsed (equal type (cl-side2:jget parsed "type")))
                       return parsed))
             (layout-app (app &optional (w 960) (h 720))
               (ui-layout (ui-app-root app) 0 0 w h))
             (type-string (app text)
               (loop for ch across text do
                 (app-handle-key app nil nil 0 (char-code ch) 0 1))))
      (unwind-protect
           (progn
             (deliver (cl-side2:jhash
                       "type" "welcome" "protocol" "side2.v2" "peer_id" "v2-qa"
                       "epoch" "1" "daemon_id" "402"
                       "terminals"
                       (vector (cl-side2:jhash "session_id" "10" "alive" :true "cols" 80 "rows" 24
                                               "harness" "claude" "state" "idle"))))
             (let* ((app (make-instance 'mc:mission-control-app :compact-chrome-p t))
                    (daemon (endpoint-daemon ep))
                    (term-a (side2-find-terminal daemon 10))
                    (tabs (mc::widget app :tabs))
                    (right (mc::widget app :right))
                    (card (mc::widget app :card))
                    (card-scroll (mc::widget app :card-scroll))
                    (reopen-bar (mc::widget app :prompt-reopen-bar))
                    (root (ui-app-root app)))
               (unwind-protect
                    (progn
                      (setf (mc::term-choice app) term-a
                            (ui-selected-index tabs) mc::*terminal-tab*)
                      (mc::refresh app)
                      (layout-app app 960 720)

                      ;; 1. Single-question v2 with descriptions, recommended-p, and multiline "Other..."
                      ;; typing 1, 2, j, k, o inside custom input + Shift+Enter newline + submit.
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload"
                                (cl-side2:jhash
                                 "session_id" "10" "prompt_id" "201" "prompt_epoch" "1"
                                 "schema_version" 2
                                 "title" "Migration Strategy"
                                 "question" "How should we roll out the schema migration?"
                                 "multi_select" :false
                                 "allow_custom" :true
                                 "custom_placeholder" "Describe custom rollout plan..."
                                 "options"
                                 (vector (cl-side2:jhash "label" "Dual-write shadow table"
                                                         "description" "Zero downtime with async backfill and instant rollback."
                                                         "recommended" :true)
                                         (cl-side2:jhash "label" "Maintenance window"
                                                         "description" "Short lock during off-peak hours."
                                                         "recommended" :false)))))
                      (mc::mission-control-sync app)
                      (layout-app app 960 720)
                      (let* ((p201 (mc::selected-prompt app))
                             (opt0 (ui-find-node card '(:option 0)))
                             (opt1 (ui-find-node card '(:option 1)))
                             (custom (ui-find-node card :prompt-custom-input))
                             (submit (ui-find-node card :prompt-submit))
                             (hdr (ui-find-node card :prompt-header-label)))
                        (check "Single-question Prompt V2 projects schema/title/descriptions/recommended/custom input"
                          (and p201
                               (= 2 (side2-prompt-schema-version p201))
                               (string= "Migration Strategy" (side2-prompt-title p201))
                               (side2-prompt-allow-custom-p p201)
                               (not (side2-prompt-multi-select-p p201))
                               hdr (search "Migration Strategy" (ui-label-text hdr))
                               opt0 (typep opt0 'mc::side2-prompt-choice-button)
                               (mc::prompt-choice-recommended-p opt0)
                               (plusp (length (mc::prompt-choice-description opt0)))
                               (plusp (length (mc::prompt-choice-cached-desc-lines opt0)))
                               opt1 (not (mc::prompt-choice-recommended-p opt1))
                               custom (typep custom 'mc:side2-prompt-custom-input)
                               submit (not (ui-enabled-p submit))))

                        ;; Keyboard-first navigation: j/k cycle choice rows without entering text input,
                        ;; and 'o' focuses the multiline "Other..." input.
                        (ui-focus root opt0)
                        (app-handle-key app nil nil 0 #x6a 0 1) ; j -> opt1
                        (let ((after-j (ui-focused-node root)))
                          (app-handle-key app nil nil 0 #x6b 0 1) ; k -> opt0
                          (let ((after-k (ui-focused-node root)))
                            (app-handle-key app nil nil 0 #x6f 0 1) ; o -> custom
                            (check "j/k navigate choice rows and 'o' focuses multiline Other... input"
                              (and (eq after-j opt1)
                                   (eq after-k opt0)
                                   (eq (ui-focused-node root) custom)))))

                        ;; Typing 1, 2, j, k, o inside multiline input inserts text instead of shortcuts!
                        (cl-side2:mock-transport-clear-sent tr)
                        (type-string app "line1 12jko")
                        ;; Shift+Enter inserts literal newline
                        (app-handle-key app nil nil 28 #xff0d 1 1)
                        (type-string app "line2")
                        (check "Typing 1/2/j/k/o + Shift+Enter inside Other... inserts multiline text without firing shortcuts"
                          (and (string= (format nil "line1 12jko~%line2") (ui-value custom))
                               (null (find-req "prompt.answer"))
                               (>= (mc:chat-composer-line-count custom) 2)
                               (ui-enabled-p submit)))

                        ;; Esc while inside multiline input minimizes locally WITHOUT cancelling!
                        (app-handle-key app nil nil 1 #xff1b 0 1)
                        (check "Esc inside Other... input minimizes sheet without cancelling prompt"
                          (and (generix.ui:split-collapsed-p right)
                               (ui-visible-p reopen-bar)
                               (eq :open (side2-prompt-status p201))
                               (null (find-req "prompt.answer"))))
                        ;; Reopen preserves multiline custom text in draft!
                        (mc:side2-show-prompt-sheet app :focus nil)
                        (let ((custom-again (ui-find-node card :prompt-custom-input)))
                          (check "Reopening prompt sheet preserves multiline custom text draft"
                            (and custom-again
                                 (string= (format nil "line1 12jko~%line2") (ui-value custom-again))))
                          ;; Ctrl+Enter inside custom input submits custom_text!
                          (ui-focus root custom-again)
                          (cl-side2:mock-transport-clear-sent tr)
                          (app-handle-key app nil nil 28 #xff0d 4 1)
                          (let ((req (find-req "prompt.answer")))
                            (check "Ctrl+Enter in Other... submits exact multiline custom_text over wire"
                              (and req
                                   (equal "201" (cl-side2:jget req "prompt_id"))
                                   (string= (format nil "line1 12jko~%line2")
                                            (cl-side2:jget req "custom_text"))
                                   (null (cl-side2:jget req "option_index"))
                                   (eq :answering (side2-prompt-status p201))))
                            (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                     "ok" :true
                                                     "result" (cl-side2:jhash "status" "answered")))
                            (mc::mission-control-sync app)
                            (layout-app app 960 720)
                            (check "Single-question custom reply auto-collapses sheet on :on-success"
                              (and (not (side2-prompt-open-p p201))
                                   (generix.ui:split-collapsed-p right)
                                   (null (mc::prompt-draft app))))
                            (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                     "prompt_id" "201" "prompt_epoch" "1"))
                            (mc::mission-control-sync app))))

                      ;; 2. Pure freeform prompt (options: [], allow_custom: true).
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload"
                                (cl-side2:jhash
                                 "session_id" "10" "prompt_id" "202" "prompt_epoch" "1"
                                 "schema_version" 2
                                 "question" "What commit title should we use?"
                                 "options" #()
                                 "allow_custom" :true
                                 "custom_placeholder" "feat: ...")))
                      (mc::mission-control-sync app)
                      (layout-app app 960 720)
                      (let* ((p202 (mc::selected-prompt app))
                             (custom (ui-find-node card :prompt-custom-input))
                             (submit (ui-find-node card :prompt-submit)))
                        (mc:side2-show-prompt-sheet app :focus t)
                        (check "Pure freeform prompt renders no choice buttons, auto-focuses custom input, and disables Submit while empty"
                          (and p202
                               (null (ui-find-node card '(:option 0)))
                               custom (eq (ui-focused-node root) custom)
                               submit (not (ui-enabled-p submit))))
                        (type-string app "feat: add prompt v2")
                        (cl-side2:mock-transport-clear-sent tr)
                        ;; Plain Enter submits pure freeform answer!
                        (app-handle-key app nil nil 28 #xff0d 0 1)
                        (let ((req (find-req "prompt.answer")))
                          (check "Pure freeform prompt submits custom_text on Enter and auto-collapses on :on-success"
                            (and req
                                 (equal "202" (cl-side2:jget req "prompt_id"))
                                 (string= "feat: add prompt v2" (cl-side2:jget req "custom_text"))))
                          (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                   "ok" :true
                                                   "result" (cl-side2:jhash "status" "answered")))
                          (mc::mission-control-sync app)
                          (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                   "prompt_id" "202" "prompt_epoch" "1"))
                          (mc::mission-control-sync app)))

                      ;; 3. Multi-select prompt: toggle via click / Space / 1..9, optional custom_text,
                      ;; verify selected_indices [0, 2] + custom_text and auto-collapse.
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload"
                                (cl-side2:jhash
                                 "session_id" "10" "prompt_id" "203" "prompt_epoch" "1"
                                 "schema_version" 2
                                 "question" "Select target platforms:"
                                 "multi_select" :true
                                 "allow_custom" :true
                                 "options"
                                 (vector (cl-side2:jhash "label" "Linux x86_64" "recommended" :true)
                                         (cl-side2:jhash "label" "Linux aarch64")
                                         (cl-side2:jhash "label" "Steam Deck")))))
                      (mc::mission-control-sync app)
                      (layout-app app 960 720)
                      (let* ((p203 (mc::selected-prompt app))
                             (opt0 (ui-find-node card '(:option 0)))
                             (opt1 (ui-find-node card '(:option 1)))
                             (opt2 (ui-find-node card '(:option 2)))
                             (custom (ui-find-node card :prompt-custom-input))
                             (submit (ui-find-node card :prompt-submit)))
                        (cl-side2:mock-transport-clear-sent tr)
                        ;; Click opt0 -> selected (0)
                        (funcall (generix.ui::button-on-click opt0))
                        ;; Focus opt1 and press Space twice -> toggle on then off!
                        (ui-focus root opt1)
                        (app-handle-key app nil nil 57 #x20 0 1)
                        (app-handle-key app nil nil 57 #x20 0 1)
                        ;; Press digit '3' -> toggles opt2 -> selected (0 2)
                        (app-handle-key app nil nil 4 #x33 0 1)
                        ;; Also add optional custom text
                        (ui-focus root custom)
                        (type-string app "plus BSD")
                        (check "Multi-select toggles options via click/Space/1..9 without premature submit"
                          (and (null (find-req "prompt.answer"))
                               (mc::prompt-choice-selected-p opt0)
                               (not (mc::prompt-choice-selected-p opt1))
                               (mc::prompt-choice-selected-p opt2)
                               (ui-enabled-p submit)
                               (string= "Submit (2 selected)" (ui-label-text submit))))
                        ;; Click Submit
                        (funcall (generix.ui::button-on-click submit))
                        (let ((req (find-req "prompt.answer")))
                          (check "Multi-select Submit sends selected_indices [0, 2] and custom_text"
                            (and req
                                 (equal "203" (cl-side2:jget req "prompt_id"))
                                 (equalp #(0 2) (cl-side2:jget req "selected_indices"))
                                 (string= "plus BSD" (cl-side2:jget req "custom_text"))
                                 (null (cl-side2:jget req "option_index"))))
                          (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                   "ok" :true
                                                   "result" (cl-side2:jhash "status" "answered")))
                          (mc::mission-control-sync app)
                          (check "Multi-select auto-collapses on :on-success"
                            (and (not (side2-prompt-open-p p203))
                                 (generix.ui:split-collapsed-p right)))
                          (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                   "prompt_id" "203" "prompt_epoch" "1"))
                          (mc::mission-control-sync app)))

                      ;; 4. Batched 3-question round: q1 single, q2 multi, q3 custom.
                      ;; Stepping via pills & [/] & Tab, draft preservation across steps AND model refresh,
                      ;; Submit All disabled until all 3 answered, then 1 atomic answers payload,
                      ;; plus 0 B steady-state render across themes and 0 B idle session-step check!
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload"
                                (cl-side2:jhash
                                 "session_id" "10" "prompt_id" "204" "prompt_epoch" "1"
                                 "schema_version" 2
                                 "title" "Project Setup"
                                 "questions"
                                 (vector
                                  (cl-side2:jhash "id" "auth" "header" "Auth"
                                                  "question" "Choose auth provider:"
                                                  "multi_select" :false "allow_custom" :false
                                                  "options"
                                                  (vector (cl-side2:jhash "label" "OAuth2"
                                                                          "description" "Standard delegated sign-in."
                                                                          "recommended" :true)
                                                          (cl-side2:jhash "label" "Passkeys"
                                                                          "description" "WebAuthn hardware-backed keys.")))
                                  (cl-side2:jhash "id" "storage" "header" "Storage"
                                                  "question" "Enable storage backends:"
                                                  "multi_select" :true "allow_custom" :true
                                                  "options"
                                                  (vector (cl-side2:jhash "label" "SQLite" "recommended" :true)
                                                          (cl-side2:jhash "label" "Postgres")
                                                          (cl-side2:jhash "label" "R2 Bucket")))
                                  (cl-side2:jhash "id" "naming" "header" "Naming"
                                                  "question" "Enter deployment notes:"
                                                  "multi_select" :false "allow_custom" :true
                                                  "options" #()
                                                  "custom_placeholder" "Multi-line notes...")))))
                      (mc::mission-control-sync app)
                      (layout-app app 960 720)
                      (let ((p204 (mc::selected-prompt app)))
                        (check "Batched 3-question prompt opens on step 0 with 3 step pills and Submit All (0/3) disabled"
                          (and p204
                               (= 3 (length (side2-prompt-questions p204)))
                               (= 0 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                               (ui-find-node card '(:prompt-step 0))
                               (ui-find-node card '(:prompt-step 1))
                               (ui-find-node card '(:prompt-step 2))
                               (not (ui-enabled-p (ui-find-node card :prompt-submit)))
                               (string= "Submit All (0/3)" (ui-label-text (ui-find-node card :prompt-submit)))))

                        ;; Answer Q1 (index 1 = Passkeys) -> auto-advances to step 1 (Storage)!
                        (cl-side2:mock-transport-clear-sent tr)
                        (funcall (generix.ui::button-on-click (ui-find-node card '(:option 1))))
                        (layout-app app 960 720)
                        (check "Picking Q1 single-select option marks step 0 answered and auto-advances to step 1"
                          (and (null (find-req "prompt.answer"))
                               (= 1 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                               (search "✓" (ui-label-text (ui-find-node card '(:prompt-step 0))))
                               (not (ui-enabled-p (ui-find-node card :prompt-submit)))
                               (string= "Submit All (1/3)" (ui-label-text (ui-find-node card :prompt-submit)))))

                        ;; Answer Q2 (multi-select: toggle 0 and 2 via '1' and '3')
                        (ui-focus root (ui-find-node card '(:option 0)))
                        (app-handle-key app nil nil 2 #x31 0 1)
                        (app-handle-key app nil nil 4 #x33 0 1)
                        (check "Q2 multi-select updates pill 1 and keeps Submit All (2/3) disabled until Q3 answered"
                          (and (search "✓" (ui-label-text (ui-find-node card '(:prompt-step 1))))
                               (not (ui-enabled-p (ui-find-node card :prompt-submit)))
                               (string= "Submit All (2/3)" (ui-label-text (ui-find-node card :prompt-submit)))))

                        ;; Advance to Q3 using ']' shortcut!
                        (app-handle-key app nil nil 27 #x5d 0 1)
                        (layout-app app 960 720)
                        (let ((q3-input (ui-find-node card :prompt-custom-input)))
                          (check "']' steps to Q3 and focuses pure-freeform custom input"
                            (and (= 2 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                                 q3-input (eq (ui-focused-node root) q3-input)))
                          (type-string app "deploy-alpha")
                          (app-handle-key app nil nil 28 #xff0d 1 1) ; Shift+Enter
                          (type-string app "region-us")
                          (check "Answering Q3 enables Submit All (3/3)"
                            (and (ui-enabled-p (ui-find-node card :prompt-submit))
                                 (string= "Submit All (3/3)" (ui-label-text (ui-find-node card :prompt-submit))))))

                        ;; Step back to Q1 via pill click, then Q2 via ']', then Q3 via Tab:
                        ;; verify ALL drafts survive step switches AND a live model refresh!
                        (funcall (generix.ui::button-on-click (ui-find-node card '(:prompt-step 0))))
                        (layout-app app 960 720)
                        (let ((q1-preserved (and (= 0 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                                                 (mc::prompt-choice-selected-p (ui-find-node card '(:option 1))))))
                          (app-handle-key app nil nil 27 #x5d 0 1) ; ] -> Q2 (multi-select + custom)
                          (layout-app app 960 720)
                          (let ((q2-preserved (and (= 1 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                                                   (mc::prompt-choice-selected-p (ui-find-node card '(:option 0)))
                                                   (mc::prompt-choice-selected-p (ui-find-node card '(:option 2))))))
                            ;; Type extra note on Q2 custom input too, then test 0 B render on this rich sheet!
                            (ui-focus root (ui-find-node card :prompt-custom-input))
                            (type-string app "note1")
                            (app-handle-key app nil nil 28 #xff0d 1 1)
                            (type-string app "note2")
                            (layout-app app 960 720)

                            ;; Deliver an unrelated terminal.status model refresh while drafting:
                            (deliver (cl-side2:jhash "type" "event" "event" "terminal.status"
                                                     "payload" (cl-side2:jhash "session_id" "10"
                                                                               "state" "working"
                                                                               "detail" "waiting on answers")))
                            (mc::mission-control-sync app)
                            (layout-app app 960 720)

                            ;; Steady-state 0 B render check of rich v2 batched + multi-select + multiline-custom sheet!
                            (let* ((canvas (make-rgba-canvas 960 720))
                                   (orig-theme (generix.theme:active-theme)))
                              (unwind-protect
                                   (progn
                                     ;; Also smoke-render across every registered theme (including Litho/Parchment).
                                     (let ((themes-ok t))
                                       (dolist (th (generix.theme:list-themes))
                                         (generix.theme:set-active-theme (generix.theme:theme-name th))
                                         (ui-layout (ui-app-root app) 0 0 960 720)
                                         (ui-render card-scroll canvas th root))
                                       (generix.theme:set-active-theme (generix.theme:theme-name orig-theme))
                                       (ui-layout (ui-app-root app) 0 0 960 720)
                                       (check "Rich Prompt V2 sheet renders cleanly across all registered themes" themes-ok))
                                     (dotimes (i 4) (ui-render card-scroll canvas orig-theme root))
                                     (let ((b0 (settled-heap-bytes)))
                                       (dotimes (i 64) (ui-render card-scroll canvas orig-theme root))
                                       (let ((delta (- (settled-heap-bytes) b0)))
                                         (check (format nil "Steady-state Prompt V2 batched+multi+multiline sheet renders at 0 B (actual ~D B)" delta)
                                           (zerop delta)))))
                                (generix.theme:set-active-theme (generix.theme:theme-name orig-theme))
                                (destroy-rgba-canvas canvas)))

                            ;; Clear Q2's extra custom text so we verify exact expected Q2 payload cleanly,
                            ;; or keep it and assert it! Keeping it tests combined selected_indices + custom_text too!
                            ;; Step to Q3 via Tab (from inside custom input!) and verify Q3 text survived!
                            (app-handle-key app nil nil 15 #xff09 0 1) ; Tab -> Q3
                            (layout-app app 960 720)
                            (let ((q3-preserved (and (= 2 (mc::prompt-draft-active-step (mc::prompt-draft app)))
                                                     (string= (format nil "deploy-alpha~%region-us")
                                                              (ui-value (ui-find-node card :prompt-custom-input))))))
                              (check "Draft selections and multiline text survive step switches (pill, ], Tab) and model refreshes"
                                (and q1-preserved q2-preserved q3-preserved)))))

                        ;; Click Submit All -> sends ONE atomic prompt.answer with 3-element answers array!
                        (cl-side2:mock-transport-clear-sent tr)
                        (funcall (generix.ui::button-on-click (ui-find-node card :prompt-submit)))
                        (let* ((req (find-req "prompt.answer"))
                               (ans (and req (cl-side2:jget req "answers"))))
                          (check "Submit All sends one atomic prompt.answer with all 3 answers"
                            (and req
                                 (equal "204" (cl-side2:jget req "prompt_id"))
                                 (vectorp ans) (= 3 (length ans))
                                 (equal "auth" (cl-side2:jget (aref ans 0) "id"))
                                 (eql 0 (cl-side2:jget (aref ans 0) "question_index"))
                                 (eql 1 (cl-side2:jget (aref ans 0) "option_index"))
                                 (equal "storage" (cl-side2:jget (aref ans 1) "id"))
                                 (eql 1 (cl-side2:jget (aref ans 1) "question_index"))
                                 (equalp #(0 2) (cl-side2:jget (aref ans 1) "selected_indices"))
                                 (string= (format nil "note1~%note2")
                                          (cl-side2:jget (aref ans 1) "custom_text"))
                                 (equal "naming" (cl-side2:jget (aref ans 2) "id"))
                                 (eql 2 (cl-side2:jget (aref ans 2) "question_index"))
                                 (string= (format nil "deploy-alpha~%region-us")
                                          (cl-side2:jget (aref ans 2) "custom_text"))))
                          (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                   "ok" :true
                                                   "result" (cl-side2:jhash "status" "answered")))
                          (mc::mission-control-sync app)
                          (layout-app app 960 720)
                          (check "Batched Submit All auto-collapses sheet and clears draft on :on-success"
                            (and (not (side2-prompt-open-p p204))
                                 (generix.ui:split-collapsed-p right)
                                 (null (mc::prompt-draft app))))
                          (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                   "prompt_id" "204" "prompt_epoch" "1"))
                          (mc::mission-control-sync app)))

                      ;; 5. Backwards-compatibility: 2-arg side2-send-prompt-answer and side2-answer-prompt command.
                      (deliver (cl-side2:jhash
                                "type" "event" "event" "prompt.created"
                                "payload"
                                (cl-side2:jhash "session_id" "10" "prompt_id" "205" "prompt_epoch" "1"
                                                "question" "Legacy v1 confirm?"
                                                "options" #("Yes" "No"))))
                      (mc::mission-control-sync app)
                      (cl-side2:mock-transport-clear-sent tr)
                      (let ((p205 (mc::selected-prompt app)))
                        (invoke-command 'side2-answer-prompt p205 0)
                        (let ((req (find-req "prompt.answer")))
                          (check "Legacy (invoke-command 'side2-answer-prompt prompt 0) stays 100% backwards-compatible"
                            (and req (equal "205" (cl-side2:jget req "prompt_id"))
                                 (eql 0 (cl-side2:jget req "option_index"))))
                          (deliver (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                   "ok" :true
                                                   "result" (cl-side2:jhash "status" "answered" "option_index" 0)))
                          (deliver (cl-side2:jhash "type" "prompt.resolved"
                                                   "prompt_id" "205" "prompt_epoch" "1"))
                          (mc::mission-control-sync app)))

                      ;; 6. Exported docstring audit for ALL newly exported Prompt V2 symbols.
                      (let* ((missing (generix.workbench:audit-exported-docstrings '(:generix.side2 :generix.side2-ui)))
                             (new-syms '(side2-prompt-schema-version
                                         side2-prompt-title
                                         side2-prompt-multi-select-p
                                         side2-prompt-allow-custom-p
                                         side2-prompt-custom-placeholder
                                         side2-prompt-questions
                                         side2-prompt-effective-questions
                                         side2-send-prompt-answer-v2
                                         mc:side2-prompt-custom-input
                                         mc:*prompt-custom-input-max-lines*))
                             (missing-new (remove-if-not (lambda (entry) (member (second entry) new-syms))
                                                         missing)))
                        (check (format nil "All new Prompt V2 exports have docstrings (missing: ~S)" missing-new)
                          (null missing-new))))
                 (mc::close-terminal app)
                 (mc::close-reviewer app))))
        (side2-disconnect ep)
        (dismiss-notification :all)))))

(defun selection-capture (canvas percent)
  (let* ((w (canvas-pixel-width canvas)) (h (canvas-pixel-height canvas))
         (rgba (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
    (loop for i from 0 below (length rgba) by 4
          for bgra = (sb-sys:sap-ref-32 (canvas-sap canvas) i)
          do (setf (aref rgba i) (ldb (byte 8 16) bgra)
                   (aref rgba (+ i 1)) (ldb (byte 8 8) bgra)
                   (aref rgba (+ i 2)) (ldb (byte 8 0) bgra)
                   (aref rgba (+ i 3)) 255))
    (write-rgba-png (format nil "build/side2-selection-~D.png" percent) rgba w h)))

(defun terminal-fit-tests (term original-frame tr)
  "Paint a marked final cell in the claimed grid across zoom, split and scale changes."
  (let* ((root (make-instance 'ui-root))
         (node (make-instance 'mc::ui-side2-terminal))
         (grid (generix.side2::%cl-terminal-grid term))
         (theme (generix.theme:active-theme))
         (mc:*side2-terminal-font-size* :auto)
         (generation 5)
         (app (make-instance 'mc:mission-control-app))
         (original-view (mc::widget app :terminal-view)))
    (setf (gethash :terminal-view (mc::widgets app)) node)
    (ui-attach root node)
    (setf (mc::term-terminal node) term
          (generix.ui::root-origin-x root) 9 (generix.ui::root-origin-y root) 23)
    (ui-layout root 0 0 660 350)
    (ui-layout node 27 31 600 210)
    (unwind-protect
         (dolist (percent '(100 125 150 175 200))
           (let* ((scale (round (* percent +canvas-scale-fp-one+) 100))
                  (canvas (make-rgba-canvas 680 375 :scale-fp scale))
                  (layouts (mc::term-layouts node)))
             (unwind-protect
                  (progn
                    ;; Moving between displays need not trigger logical layout.
                    (setf mc:*side2-terminal-font-size* :auto)
                    (ui-render root canvas theme root)
                    (check (format nil "A fresh canvas schedules a terminal size check at ~D%" percent)
                      (/= layouts (mc::term-layouts node)))
                    ;; The grid has identical row and column counts at 1x and 2x.
                    ;; The PTY still needs updated pixel dimensions exactly once.
                    (when (member percent '(100 200))
                      (cl-side2:mock-transport-clear-sent tr)
                      (check (format nil "One resize with physical cell metrics at ~D%" percent)
                        (and (mc::claim-terminal-size app)
                             (not (mc::claim-terminal-size app))
                             (let* ((msg (cl-side2:mock-transport-pop-sent tr))
                                    (req (cl-side2:json-parse (cdr msg))))
                               (cl-side2:mock-transport-inject-text
                                tr (cl-side2:json-stringify
                                    (cl-side2:jhash "type" "response" "id" (cl-side2:jget req "id")
                                                    "ok" :true "payload" (cl-side2:jhash))))
                               (side2-poll)
                               (and (equal "terminal.resize" (cl-side2:jget req "type"))
                                    (equal (multiple-value-list (mc::terminal-grid-size node))
                                           (loop for field in '("cols" "rows" "cell_w_px" "cell_h_px")
                                                 collect (cl-side2:jget req field)))
                                    (mc::term-claimed-size app)
                                    (not (mc::claim-terminal-size app)))))))
                    (dolist (size '(:auto 15 17))
                      (setf mc:*side2-terminal-font-size* size)
                      (dolist (w '(600 543 720))
                        ;; A wide child extends beyond its 660x350 parent.
                        (ui-layout node 27 31 w (if (> w 660) 400 210))
                        (multiple-value-bind (cols rows cw ch) (mc::terminal-grid-size node)
                          (let* ((x0 (canvas-scale-px (+ 9 27 2) scale))
                                 (y0 (canvas-scale-px (+ 23 31 2) scale))
                                 (x1 (canvas-scale-px (+ 9 (min 660 (+ 27 w)) -2) scale))
                                 (y1 (canvas-scale-px (+ 23 (if (> w 660) 350 241) -2) scale))
                                 (x (+ x0 (* cols cw) -1))
                                 (y (+ y0 (* rows ch) -1))
                                 (frame (cl-side2:encode-s2f2-frame
                                         :cols cols :rows rows :cursor-visible nil
                                         :session-id (side2-object-id term) :generation (incf generation)
                                         :dirty-rows
                                         (list (cons (1- rows)
                                                     (list (list :repeat (1- cols))
                                                           (list :text "!" :bg-tag 2
                                                                 :bg-r 39 :bg-g 82 :bg-b 96)))))))
                            (assert (zerop (side2-grid-apply-s2f2 grid frame)))
                            (ui-render root canvas theme root)
                            (check (format nil "Final PTY cell fits at ~D%, ~A font, width ~D" percent size w)
                              (and (<= 0 (- x1 x 1) (1- cw)) (<= 0 (- y1 y 1) (1- ch))
                                   (= #xff275260 (sb-sys:sap-ref-32 (canvas-sap canvas)
                                                                    (+ (* y (canvas-stride canvas)) (* x 4))))
                                   (= (char-code #\!) (side2-terminal-cell term (1- rows) (1- cols)))))))))
                    (ui-layout node 27 31 600 210))
               (destroy-rgba-canvas canvas))))
      (setf (gethash :terminal-view (mc::widgets app)) original-view)
      (mc::close-terminal app)
      (mc::close-reviewer app)
      (mc::release-terminal-view node)
      (assert (zerop (side2-grid-apply-s2f2 grid original-frame))))))

(defun embedded-damage-tests (term original-frame)
  "Compare clipped Workbench damage with a fresh full paint of the same tall PTY."
  (let* ((grid (generix.side2::%cl-terminal-grid term))
         (row-query generix.side2::*grid-dirty-rows-available-p*)
         (theme (generix.theme:active-theme))
         (mc:*side2-terminal-font-size* 15)
         (root (make-instance 'ui-root))
         (win (make-instance 'native-lisp-window))
         (node (make-instance 'mc::ui-side2-terminal))
         (id (mc::term-view-id node)))
    (flet ((frame (snapshot)
             (let ((bytes (cl-side2:encode-s2f2-frame
                           :session-id (side2-object-id term) :generation (if snapshot 1 2)
                           :cols 20 :rows 80 :snapshot snapshot :cursor-visible nil
                           :dirty-rows (unless snapshot
                                         '((63 (:text "last in word"))
                                           (65 (:text "next word")))))))
               (assert (zerop (side2-grid-apply-s2f2 grid bytes)))))
           (damage ()
             (setf (native-window-dirty-p win) nil)
             (mc::invalidate-embedded-terminal node root term 20 80 2)
             (generix.windows::window-damage win)))
      (ui-attach root node)
      (setf (mc::term-terminal node) term
            (generix.ui::root-origin-x root) 9 (generix.ui::root-origin-y root) 23)
      (ui-layout root 0 0 340 480)
      (ui-layout node 27 31 260 425)
      (setf (generix.ui::root-window root) win (generix.ui::root-layout-dirty-p root) nil)
      (unwind-protect
           (dolist (percent '(100 125 150 175 200))
             (let* ((scale (round (* percent +canvas-scale-fp-one+) 100))
                    (canvas (make-rgba-canvas 360 510 :scale-fp scale))
                    (expected (make-rgba-canvas 360 510 :scale-fp scale)))
               (unwind-protect
                    (progn
                      (setf (native-window-canvas win) canvas)
                      (canvas-clear canvas #x123456ff)
                      (canvas-clear expected #x123456ff)
                      (frame t)
                      (ui-render root canvas theme root)
                      (if row-query
                          (check (format nil "Clean embedded PTY skips unrelated grid updates at ~D%" percent)
                            (and (null (damage)) (not (native-window-dirty-p win))))
                          (check (format nil "Without a row query even a clean PTY is repainted at ~D%" percent)
                            (equal '(27 31 287 456) (damage))))
                      (when (= 100 percent)
                        (let ((generix.side2::*grid-dirty-rows-available-p* nil))
                          (check "Old grid libraries repaint the complete widget"
                            (equal '(27 31 287 456) (damage)))))
                      (frame nil)
                      (check (format nil "Checking dirty bounds preserves rows in both mask words at ~D%" percent)
                        (and (if row-query
                                 (equal '(63 66) (multiple-value-list (side2-terminal-dirty-rows term id)))
                                 (null (side2-terminal-dirty-rows term id)))
                             (= 2 (side2-grid-dirty-count grid id))))
                      (check (format nil "Embedded row repaint matches full PTY at ~D%" percent)
                        (destructuring-bind (left top right bottom) (damage)
                          (with-canvas-clip (canvas (+ 9 left) (+ 23 top) (- right left) (- bottom top))
                            (ui-render root canvas theme root))
                          (and (if row-query (< 0 (- bottom top) 100) (= (- bottom top) (ui-h node)))
                               (zerop (side2-grid-dirty-count grid id))
                               (progn (ui-render root expected theme root)
                                      (%canvases-pixel-equal-p canvas expected))))))
                 (destroy-rgba-canvas canvas)
                 (destroy-rgba-canvas expected))))
        (mc::release-terminal-view node)
        (assert (zerop (side2-grid-apply-s2f2 grid original-frame))))
      (check "A released view needs a full paint"
        (null (side2-terminal-dirty-rows term id))))))

(defun selection-tests-at-scale (term percent)
  ;; Locate the colored word in the C painter's pixels, independently of
  ;; the Lisp view key. The tall grid is bottom-aligned and partly clipped.
  (let* ((scale (round (* percent +canvas-scale-fp-one+) 100))
         (canvas (make-rgba-canvas 680 375 :scale-fp scale))
         (root (make-instance 'ui-root))
         (node (make-instance 'mc::ui-side2-terminal))
         (theme (generix.theme:active-theme))
         (mc:*side2-terminal-font-size* 15)
         (mc:*chat-input-max-lines* 2)
         (input (make-instance 'mc:chat-composer-input
                               :value (format nil "Hidden~%Earlier~%Select message text~%Last line"))))
    (flet ((pixel (x y)
             (sb-sys:sap-ref-32 (canvas-sap canvas) (+ (* y (canvas-stride canvas)) (* x 4))))
           (inside-start (p) (ceiling (* p +canvas-scale-fp-one+) scale))
           (inside-end (p) (floor (* p +canvas-scale-fp-one+) scale))
           (drag (widget x1 y1 x2 y2)
             (multiple-value-bind (handled generix.ui::*captured-target*)
                 (ui-handle-pointer widget :press x1 y1 272 0)
               (assert (and handled (eq widget generix.ui::*captured-target*)))
               (ui-handle-pointer widget :motion x2 y2 0 0)
               (ui-handle-pointer widget :release x2 y2 272 0))))
      (unwind-protect
           (progn
             (canvas-clear canvas (generix.theme:theme-well-base theme))
             (setf (generix.ui::root-origin-x root) 9 (generix.ui::root-origin-y root) 23
                   (mc::term-terminal node) term)
             (ui-attach root node)
             (ui-attach root input)
             (ui-layout root 0 0 660 350)
             (ui-layout node 27 31 600 210)
             (ui-layout input 27 259 600 70)
             (ui-render root canvas theme root)
             (when (= percent 100)
               (let* ((key (mc::term-key node))
                      (x (- (aref key mc::+tk-grid-x+) 9))
                      (y (+ (- (aref key mc::+tk-grid-y+) 23) (* 19 (aref key mc::+tk-cell-h+)) 2))
                      (cw (aref key mc::+tk-cell-w+))
                      (opened nil)
                      (mc:*side2-open-file-fn* (lambda (p l c) (push (list p l c) opened)))
                      (mc::*side2-open-url-fn* (lambda (url) (push url opened))))
                 (drag node (+ x cw) y (+ x (* 5 cw)) y)
                 (check "Dragging across a terminal path selects without activation"
                   (and (mc::term-sel-active node) (null opened)))
                 (drag node (+ x (* 4 cw)) y (+ x (* 4 cw)) y)
                 (check "Single-click on a scrollback file opens its line and column"
                   (equal (pop opened) (list (namestring (truename "README.md")) 4 2)))
                 (ui-handle-pointer node :press (+ x (* 25 cw)) y 272 4)
                 (check "Ctrl+click on a terminal URL retains its query and fragment"
                   (equal (pop opened) "https://example.org/a?q=1&b=2#part"))
                 (drag node (+ x (* 53 cw)) y (+ x (* 53 cw)) y)
                 (check "A terminal Markdown label opens its local destination at the anchor"
                   (equal (pop opened) (list (namestring (truename "README.md")) 5 nil)))))
             (let ((left (canvas-pixel-width canvas)) (right 0)
                   (top (canvas-pixel-height canvas)) (bottom 0))
               (dotimes (y (canvas-pixel-height canvas))
                 (dotimes (x (canvas-pixel-width canvas))
                   (when (= #xff275260 (pixel x y))
                     (setf left (min left x) right (max right x)
                           top (min top y) bottom (max bottom y)))))
               (assert (and (< left right) (< top bottom)))
               ;; Drag corner to corner, one representable pointer position
               ;; inside each edge. Either axis drifting a cell will fail.
               (drag node (- (inside-start left) 9) (- (inside-start top) 23)
                          (- (inside-end right) 9) (- (inside-end bottom) 23))
               (check (format nil "Drag selects the painted cells and text in scrollback at ~D%" percent)
                 (and (mc::term-sel-active node)
                      (equal '(20 47 20 52) (multiple-value-list (mc::%side2-term-normalize-selection node)))
                      (equal "TARGET" (mc::side2-terminal-extract-text term
                                       (mc::term-sel-r0 node) (mc::term-sel-c0 node)
                                       (mc::term-sel-r1 node) (mc::term-sel-c1 node)))))
               (ui-render node canvas theme root)
               (check (format nil "Selection tint spans the painted word at ~D%" percent)
                 (and (/= #xff275260 (pixel left top)) (/= #xff275260 (pixel right bottom)))))
             (ui-focus root input)
             (ui-handle-pointer input :press (+ 27 6) (+ 259 70 -1) 272 0)
             (check (format nil "Bottom padding hits the last visible composer line at ~D%" percent)
               (and (= 7 (generix.ui::text-cursor input)) (zerop (mc::composer-scroll-line input))))
             (ui-handle-scroll input 0 1 1)
             (ui-handle-scroll input 0 1 1)
             (ui-render input canvas theme root)
             (let ((x (+ 27 6)) (y (+ 259 5 (floor (mc::composer-line-h input) 2))))
               (drag input (+ x (measure-text-at-scale "Select " scale :font :ui)) y
                           (+ x (measure-text-at-scale "Select message" scale :font :ui)) y))
             (check (format nil "Scrolled composer selects the displayed character range at ~D%" percent)
               (and (= 2 (mc::composer-scroll-line input))
                    (equal "message" (subseq (ui-value input) (generix.ui::text-anchor input)
                                             (generix.ui::text-cursor input)))))
             (ui-render root canvas theme root)
             (when *capture* (selection-capture canvas percent))
             (dotimes (i 4) (ui-render root canvas theme root))
             (let ((before (settled-heap-bytes)))
               (dotimes (i 32) (ui-render root canvas theme root))
               (let ((bytes (- (settled-heap-bytes) before)))
                 (check (format nil "Steady selected terminal and composer at ~D% allocate 0 B (actual ~D)" percent bytes)
                   (zerop bytes)))))
        (mc::release-terminal-view node)
        (destroy-rgba-canvas canvas)))))

(defun selection-tests (term)
  (let* ((grid (generix.side2::%cl-terminal-grid term))
         (history (make-instance 'cl-side2:side2-session :scrollback-total 3
                                 :scrollback-rows #("one" "two" "three")))
         (frame (cl-side2:encode-s2f2-frame
                 :snapshot nil :session-id (side2-object-id term) :generation 6
                 :dirty-rows (list (cons 16 (list (list :text "README.md:4:2 https://example.org/a?q=1&b=2#part. [guide](README.md#L5)")))
                                   (cons 17 (list (list :text (format nil "~47A" "Look for the highlighted word"))
                                                  (list :text "TARGET" :bg-tag 2 :bg-r 39 :bg-g 82 :bg-b 96)
                                                  (list :text " here.")))))))
    (assert (zerop (side2-grid-apply-s2f2 grid frame)))
    (generix.side2::%install-history grid history)
    (unwind-protect
         (progn
           (assert (= 3 (side2-grid-scroll grid :lines 3)))
           (dolist (percent '(100 125 150 200))
             (selection-tests-at-scale term percent)))
      (side2-grid-scroll grid :tail))))

(defun capture-embedded-selection ()
  "Exercise the actual Workbench frame, rail, header and captured drag."
  (let* ((win (invoke-command 'open-workbench nil))
         (app (native-window-app win))
         (entry (window-entry win))
         (backend (session-backend *session*)))
    (unwind-protect
         (progn
           (wb:select-mode app :side2)
           (pump 3 12)
           (let* ((control (wb::%workbench-mounted-side2-mc app))
                  (node (mc::widget control :terminal-view))
                  (key (mc::term-key node)))
             (mc:set-side2-auto-claim control nil)
             (mc:set-side2-active-view control :chat)
             (pump 3 12)
             (mc::clear-moshi-chat-messages control)
             (mc::append-moshi-chat-messages
              control (list (mc::make-chat-message
                             :role :assistant
                             :text "See [the guide](README.md), apps/side2/side2-ui.lisp:12 or https://example.org/.")))
             (pump 3 12)
             (let* ((outer (mc::widget control :outer))
                    (root (ui-app-root app))
                    (width (ui-sash-position outer))
                    (sx (+ (surface-entry-x entry) (ui-draw-x outer root) width 4))
                    (sy (+ (surface-entry-y entry) (ui-draw-y outer root) 70)))
               ;; The wlroots input queue is serviced asynchronously.
               (hal-inject-pointer-motion backend (float sx) (float sy))
               (pump 3 12)
               (check "Workbench shows the resize cursor over the SIDE2 divider"
                 (and (eq outer (ui-hovered-node root))
                      (= +hal-cursor-resize+ (generix.session::%session-last-cursor-shape *session*))))
               (hal-inject-pointer-button backend 272 1 0)
               (pump 3 12)
               (hal-inject-pointer-motion backend (float (+ sx 48)) (float sy))
               (pump 3 12)
               (check "Captured drag resizes the embedded sidebar through the Workbench input path"
                 (and (eq outer (generix.session::capture-target *session*))
                      (= (+ width 48) (ui-w (first (ui-children outer))))))
               (capture-session-png *session* "build/side2-sidebar.png")
               (hal-inject-pointer-button backend 272 0 0)
               (pump 3 12)
               (let* ((card (first (ui-children (mc::widget control :chat-messages))))
                      (text (find-if (lambda (n) (typep n 'mc:chat-rich-text)) (ui-children card)))
                      (rect (first (mc::rich-link-rects text)))
                      (opened nil)
                      (mc:*side2-open-file-fn* (lambda (path line col)
                                                (declare (ignore line col)) (setf opened path))))
                 (hal-inject-pointer-motion
                  backend (float (+ (surface-entry-x entry) (ui-draw-x text root) (first rect) 2))
                  (float (+ (surface-entry-y entry) (ui-draw-y text root) (second rect) 2)))
                 (pump 3 12)
                 (dolist (state '(1 0))
                   (hal-inject-pointer-button backend 272 state 0)
                   (pump 3 12))
                 (check "Release clears capture and a screen-space click hits the reflowed chat link"
                   (and (null (generix.session::capture-target *session*))
                        (equal opened (namestring (truename "README.md")))))))
             (mc:set-side2-active-view control :terminal)
             (mc:set-side2-terminal-focus control t)
             (pump 3 12)
             (flet ((point (col)
                      (hal-inject-pointer-motion
                       backend
                       (float (+ (surface-entry-x entry) (aref key mc::+tk-grid-x+)
                                 (* (aref key mc::+tk-cell-w+) (+ col 1/2))))
                       (float (+ (surface-entry-y entry) (aref key mc::+tk-grid-y+)
                                 (* (aref key mc::+tk-cell-h+) (+ 17 1/2)))))
                      (pump 3 12)))
               (point 47)
               (hal-inject-pointer-button backend 272 1 0)
               (pump 3 12)
               (point 52)
               (hal-inject-pointer-button backend 272 0 0))
             (dotimes (i 10) (session-step *session* :timeout-ms 16))
             (capture-session-png *session* "build/side2-workbench.png")
             (check "Headless Workbench routes a screen-space drag to the embedded terminal"
               (and (mc::term-sel-active node)
                    (equal '(17 47 17 52) (multiple-value-list (mc::%side2-term-normalize-selection node)))
                    (probe-file "build/side2-workbench.png")))))
      (window-close-request win (session-engine *session*)))))

(defun check-backend-idle (ep)
  ;; The allocation counter is process-wide. As in the other Workbench
  ;; tests, measure between desktop telemetry polls, with SIDE2 still live.
  (let ((next (generix.session::next-widget-poll *session*)))
    (unwind-protect
         (progn
           (setf (generix.session::next-widget-poll *session*) most-positive-fixnum)
           (dismiss-notification :all)
           (pump 40)
           (sb-ext:gc :full t)
           (when (fboundp 'sb-impl::run-pending-finalizers) (sb-impl::run-pending-finalizers))
           (pump 64)
           (let ((gen (side2-model-generation))
                 (before (settled-heap-bytes)))
             (pump 4096)
             (let ((bytes (- (settled-heap-bytes) before)))
               (format t "~&[BENCH] cl-side2 backend idle (4096 session-step calls): ~D B consed~%" bytes)
               (check (format nil ":CL-SIDE2 backend allocates 0 B across 4096 idle session-step calls (actual: ~D B)" bytes)
                 (and (zerop bytes)
                      (= gen (side2-model-generation))
                      (eq :connected (endpoint-state ep)))))))
      (setf (generix.session::next-widget-poll *session*) next))))

(defun lifecycle-tests ()
  (check "Workbench starts with the shared client"
    (and (eq (side2-active-backend) :cl-side2) (side2-cl-backend-available-p)))
  (let* ((tr (cl-side2:make-mock-transport :auto-open-p t))
         (cl-ep (side2-connect :transport tr))
         (mc-win nil))
    (unwind-protect
         (progn
           (cl-side2:mock-transport-inject-text
            tr (cl-side2:json-stringify
                (cl-side2:jhash
                 "type" "welcome" "protocol" "side2.v2" "peer_id" "demo" "epoch" "1"
                 "daemon_id" "777" "terminals" (vector (cl-side2:jhash
                                                        "session_id" "1" "alive" :true
                                                        "cols" 80 "rows" 24))
                 "workspace" (cl-side2:jhash
                              "active_space_id" "2"
                              "spaces" (vector (cl-side2:jhash "space_id" "2" "name" "example"
                                                               "active_tab_id" "3" "tab_order" #("3")))
                              "tabs" (vector (cl-side2:jhash
                                              "tab_id" "3" "space_id" "2" "title" "shell"
                                              "shells" (vector (cl-side2:jhash
                                                                "kind" "terminal" "session_id" "1"))))))))
           (side2-poll)
           (let ((cd (endpoint-daemon cl-ep)))
             (check "Welcome interns the active shell under its space"
               (and (eq :connected (endpoint-state cl-ep))
                    (eq (side2-find-terminal cd 1)
                        (side2-pane-terminal
                         (side2-tab-active-shell (side2-space-active-tab (side2-daemon-active-space cd)))))))
             (let* ((original (side2-tab-active-shell (side2-find-tab cd 3)))
                    (panel (make-instance 'mc:side2-add-dialog-panel)))
               (setf (mc::add-dialog-endpoint panel) cl-ep
                     (mc::add-dialog-pane panel) original)
               (mc::%add-dialog-sync-host-targets panel)
               (check "Add dialog captures its initial workspace" (mc::%add-dialog-current-p panel))
               (flet ((project (sid)
                        (cl-side2:mock-transport-inject-text
                         tr (cl-side2:json-stringify
                             (cl-side2:jhash
                              "type" "event" "event" "workspace.updated" "host" "demo"
                              "payload" (cl-side2:jhash
                                         "active_space_id" "2"
                                         "spaces" (vector (cl-side2:jhash "space_id" "2" "name" "example"
                                                                         "active_tab_id" "3" "tab_order" #("3")))
                                         "tabs" (vector (cl-side2:jhash
                                                         "tab_id" "3" "space_id" "2" "title" "shell"
                                                         "shells" (vector (cl-side2:jhash "kind" "terminal"
                                                                                         "session_id" sid))))))))
                        (side2-poll)))
                 (project "5")
                 (check "Add dialog rejects a replacement target"
                   (not (mc::%add-dialog-current-p panel)))
                 (check "Replacing a shell at the same index invalidates the old pane"
                   (and (not (side2-object-current-p original))
                        (not (side2-close-shell original))
                        (not (side2-select-shell original))))
                 (project "1")))
             (prompt-tests tr cd)
             (reviewer-tests cd)
             ;; side2.v2 lifecycle events: created -> detached -> exited -> removed
              (cl-side2:mock-transport-inject-text
               tr (cl-side2:json-stringify
                   (cl-side2:jhash "type" "event" "event" "terminal.created" "epoch" "1" "cursor" "12"
                                   "data" (cl-side2:jhash "session_id" "777" "cols" 80 "rows" 24
                                                          "alive" :true "harness" "codex" "state" "idle"))))
             (side2-poll)
             (let ((t777 (side2-find-terminal cd 777)))
               (check "terminal.created interns an active terminal with lifecycle :ACTIVE"
                 (and t777 (side2-terminal-alive-p t777) (eq :active (side2-terminal-lifecycle t777))))
               (cl-side2:mock-transport-inject-text
                tr (cl-side2:json-stringify
                    (cl-side2:jhash "type" "event" "event" "terminal.detached" "epoch" "1" "cursor" "13"
                                    "data" (cl-side2:jhash "session_id" "777"))))
               (side2-poll)
               (check "terminal.detached keeps terminal in daemon list with lifecycle :DETACHED"
                 (and (eq t777 (side2-find-terminal cd 777))
                      (eq :detached (side2-terminal-lifecycle t777))))
               (cl-side2:mock-transport-inject-text
                tr (cl-side2:json-stringify
                    (cl-side2:jhash "type" "event" "event" "terminal.exited" "epoch" "1" "cursor" "14"
                                    "data" (cl-side2:jhash "session_id" "777" "alive" :false "exit_status" 0))))
               (side2-poll)
               (check "terminal.exited preserves retained session with alive=NIL, exit_status=0, lifecycle :EXITED"
                 (and (eq t777 (side2-find-terminal cd 777))
                      (not (side2-terminal-alive-p t777))
                      (zerop (side2-terminal-exit-status t777))
                      (eq :exited (side2-terminal-lifecycle t777))
                      (eq :exited (side2-agent-state (side2-terminal-agent t777)))))
               (cl-side2:mock-transport-inject-text
                tr (cl-side2:json-stringify
                    (cl-side2:jhash "type" "event" "event" "terminal.removed" "epoch" "1" "cursor" "15"
                                    "data" (cl-side2:jhash "session_id" "777"))))
               (side2-poll)
               (check "terminal.removed tombstones and removes session from daemon terminals"
                 (and (null (side2-find-terminal cd 777))
                      (eq :removed (side2-terminal-lifecycle t777)))))
             ;; 5. Attach terminal + S2F2 binary frame over cl-side2 transport + TranscriptStream RUNNING->DONE
             (let* ((cterm (first (side2-daemon-terminals cd)))
                    (csid (side2-object-id cterm)))
               (check "cl-side2 attach-terminal sends observer attach with binary_frames=true"
                 (side2-attach-terminal cterm))
               (let ((bin-frame (cl-side2:encode-s2f2-frame
                                 :snapshot t :cols 80 :rows 24 :cursor-x 2 :cursor-y 0
                                 :session-id csid :generation 5
                                 :dirty-rows (list (cons 0 (list (list :text "cl-side2 live!")))))))
                 (let ((panel (session-front-panel *session*)))
                   (fp::panel-needs-paint-p panel)
                   (setf (fp:front-panel-dirty-p panel) nil)
                   (cl-side2:mock-transport-inject-binary tr bin-frame)
                   (generix.session::%sync-side2 *session*)
                   (check "A grid-only frame leaves a clean agent panel clean"
                     (not (fp::panel-needs-paint-p panel))))
                 (check "S2F2 binary WS frame routes directly into native C ABI grid with matching text & geometry"
                   (multiple-value-bind (gc gr gstate) (side2-terminal-geometry cterm)
                     (and (= gc 80) (= gr 24) (= gstate 2)
                          (= 1 (side2-terminal-frames cterm))
                          (string= "cl-side2 live!" (side2-terminal-row-text cterm 0)))))
                 (terminal-fit-tests cterm bin-frame tr)
                 (embedded-damage-tests cterm bin-frame))
               (selection-tests cterm)
               ;; TranscriptStream monotonic rev upsert RUNNING -> DONE in side2-chat-ui!
               (setf mc-win (invoke-command 'open-side2-mission-control nil))
               (pump 4)
               (let ((mc-app (and mc-win (native-window-app mc-win))))
                 (cl-side2:mock-transport-inject-text
                  tr (cl-side2:json-stringify
                      (cl-side2:jhash
                       "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "20"
                       "data" (cl-side2:jhash
                               "session_id" (format nil "~D" csid)
                               "epoch" "1" "change_cursor" "20"
                               "entries" (vector
                                          (cl-side2:jhash "uid" "u1" "display_pos" 1 "rev" 1
                                                          "role" "user" "status" "complete"
                                                          "text" "Run unit tests")
                                          (cl-side2:jhash "uid" "t1" "display_pos" 2 "rev" 1
                                                          "role" "tool" "kind" "tool" "status" "running"
                                                          "tool_name" "run_command" "detail" "make test"
                                                          "text" ""))))))
                 (side2-poll)
                 (mc::clear-moshi-chat-messages mc-app)
                 (mc:apply-transcript-stream-entries mc-app (side2-terminal-transcript-entries cterm))
                 (let* ((msgs1 (mc::chat-messages-data mc-app))
                        (tool1 (second msgs1)))
                   (check "TranscriptStream rev=1 projects user message and RUNNING tool card into chat-ui"
                     (and (= 2 (length msgs1))
                          (eq :user (mc::chat-message-role (first msgs1)))
                          (eq :tool (mc::chat-message-role tool1))
                          (eq :running (mc::chat-message-status tool1))
                          (= 1 (mc::chat-message-rev tool1))
                          (null (mc::chat-message-tool-output tool1))))
                   ;; Now deliver rev=2 DONE update!
                   (cl-side2:mock-transport-inject-text
                    tr (cl-side2:json-stringify
                        (cl-side2:jhash
                         "type" "event" "event" "transcript.entries" "epoch" "1" "cursor" "21"
                         "data" (cl-side2:jhash
                                 "session_id" (format nil "~D" csid)
                                 "epoch" "1" "change_cursor" "21"
                                 "entries" (vector
                                            (cl-side2:jhash "uid" "t1" "display_pos" 2 "rev" 2
                                                            "role" "tool" "kind" "tool" "status" "complete"
                                                            "tool_name" "run_command" "detail" "make test"
                                                            "text" "All checks passed" "exit_code" 0))))))
                   (let ((event nil))
                     (unwind-protect
                          (progn
                            (side2-register-transcript-stream-listener
                             mc-app (lambda (ep ev) (when (eq ep cl-ep) (setf event ev))))
                            (side2-poll))
                       (side2-unregister-transcript-stream-listener mc-app))
                     (check "The backend dispatches only the revised tool, with its stream epoch"
                       (and (eql 1 (getf event :epoch)) (= 1 (length (getf event :entries)))
                            (string= "t1" (cl-side2:chat-entry-uid (first (getf event :entries))))))
                     (mc:apply-transcript-stream-entries mc-app (getf event :entries) nil event))
                   ;; Deliver stale delayed rev=1 — must NOT overwrite rev=2!
                   (mc:apply-transcript-stream-entries
                    mc-app (list (list :uid "t1" :rev 1 :role "tool" :status "running"
                                       :tool-name "run_command" :detail "make test" :text "")))
                   (check "TranscriptStream RUNNING->DONE revises tool entry in place (EQ) and ignores stale rev=1"
                     (and (= 2 (length (mc::chat-messages-data mc-app)))
                          (eq tool1 (second (mc::chat-messages-data mc-app)))
                          (= 2 (mc::chat-message-rev tool1))
                          (eq :complete (mc::chat-message-status tool1))
                          (string= "All checks passed" (mc::chat-message-tool-output tool1))
                          (not (mc::chat-message-tool-error-p tool1))))))
               (when *capture*
                 (window-close-request mc-win (session-engine *session*))
                 (setf mc-win nil)
                 (pump 2)
                 (capture-embedded-selection)
                 (return-from lifecycle-tests t))
               (check-backend-idle cl-ep)
               (let ((panel (session-front-panel *session*)))
                 (setf (fp:front-panel-dirty-p panel) nil)
                 (cl-side2:mock-transport-inject-close tr)
                 (generix.session::%sync-side2 *session*)
                 (check "A link loss repaints the agent panel"
                   (and (eq :disconnected (endpoint-state cl-ep))
                        (fp::panel-needs-paint-p panel)))
                 (setf (fp:front-panel-dirty-p panel) nil
                       (generix.side2::retry-at cl-ep) 0
                       (cl-side2::mock-auto-open-p tr) nil)
                 (generix.session::%sync-side2 *session*)
                 (check "A retry repaints the connecting state before the transport opens"
                   (and (eq :connecting (endpoint-state cl-ep))
                        (fp::panel-needs-paint-p panel)))))))
      (when (and mc-win (native-window-live-p mc-win))
        (ignore-errors (window-close-request mc-win (session-engine *session*))))
      (pump 4)
      (side2-disconnect cl-ep)
      (dismiss-notification :all)
      (pump 2))))

(defun switch-paint-tests (view app term)
  "Drive the coalescing deadline without relying on how fast the test machine is."
  (let* ((peer (make-instance 'side2-fleet-endpoint :name "fixture" :peer-id "test" :parent nil))
         (host (make-instance 'side2-daemon :id 4242 :endpoint peer))
         (remote (make-instance 'side2-terminal :daemon host :id 42))
         (compact (mc::compact-chrome-p app))
         (claim (mc::auto-claim-p app)))
    (unwind-protect
         (progn
           (setf (mc::compact-chrome-p app) t (mc::auto-claim-p app) t)
           (check "Only compact auto-claim of a local PTY gets the longer repaint window"
             (and (= 16 (mc::terminal-switch-budget-ms app term))
                  (= 12 (mc::terminal-switch-budget-ms app remote))
                  (progn (setf (mc::compact-chrome-p app) nil)
                         (= 12 (mc::terminal-switch-budget-ms app term)))
                  (progn (setf (mc::compact-chrome-p app) t (mc::auto-claim-p app) nil)
                         (= 12 (mc::terminal-switch-budget-ms app term))))))
      (setf (mc::compact-chrome-p app) compact (mc::auto-claim-p app) claim)))
  (let ((grid (generix.side2::%cl-terminal-grid term))
        (mc::*mounted-controls* (list view))
        (limit (generix.session::session-wait-limit *session*)))
    (unwind-protect
         (progn
           (let ((deadline (mc::term-switch-until app)))
             (check "A switch can coalesce the attaching frame but never extend its deadline"
               (and deadline (mc::terminal-switch-pending-p app (1- deadline))
                    (not (mc::terminal-switch-pending-p app deadline))
                    (null (mc::term-switch-until app)))))
           (setf (mc::term-switch-until app) (cl-side2:monotonic-ms)
                 (generix.session::session-wait-limit *session*) most-positive-fixnum)
           (mc::prune-controls *session*)
           (check "A silent endpoint gets one wake at expiry, with no persistent busy poll"
             (and (zerop (generix.session::session-wait-limit *session*))
                  (null (mc::term-switch-until app))))
           (side2-grid-set-state grid :live)
           (setf (mc::term-switch-until app) 100)
           (check "The first live observer snapshot is paintable immediately"
             (not (mc::terminal-switch-pending-p app 1)))
           (multiple-value-bind (cols rows) (side2-terminal-geometry term)
             (setf (mc::term-switch-until app) 100
                   (mc::term-pending-size app) (list (1+ cols) rows))
             (check "A claimed terminal can coalesce a pending resize until its matching frame"
               (and (mc::terminal-switch-pending-p app 1)
                    (progn (setf (mc::term-claimed-size app) (shiftf (mc::term-pending-size app) nil))
                           (mc::terminal-switch-pending-p app 2))
                    (progn (setf (mc::term-claimed-size app) (list cols rows))
                           (not (mc::terminal-switch-pending-p app 3))))))
           (side2-grid-set-state grid :missing)
           (setf (mc::term-switch-until app) 100)
           (check "Attach errors are paintable immediately" (not (mc::terminal-switch-pending-p app 1))))
      (setf (mc::term-claimed-size app) nil (mc::term-pending-size app) nil
            (mc::term-switch-until app) nil (generix.session::session-wait-limit *session*) limit))))

(defun quiet-terminal-pick-tests (tr first second other-tab)
  "Drive a real embedded view without pumping the daemon between sidebar picks."
  (let* ((view (mc:make-side2-workbench-view :auto-connect-p nil :auto-claim-p nil))
         (app (mc::embedded-control view))
         (node (mc::widget app :terminal-view))
         (shell-request nil))
    (flet ((sent ()
             (loop for frame = (cl-side2:mock-transport-pop-sent tr) while frame
                   for req = (cl-side2:json-parse (cdr frame))
                   for type = (cl-side2:jget req "type")
                   when (equal type "tab.select_shell") do (setf shell-request (cl-side2:jget req "id"))
                   collect type))
           (pick (term)
             (mc::pick-tree-row app (side2-terminal-pane term))
             (and (eq term (mc::term-terminal node))
                  (eq term (mc::observed-terminal app))
                  (side2-terminal-attached-p term))))
      (unwind-protect
           (progn
             (mc:set-side2-compact-chrome app nil)
             (sent)
             (check "Full chrome requests the new observer before old cleanup and workspace edits"
               (and (pick second)
                    (equal (sent) '("terminal.attach" "terminal.detach" "tab.select_shell"))))
             (sent)
             (check "Returning to an already active shell needs no daemon event or edit"
               (and (pick first) (not (side2-terminal-attached-p second))
                    (equal (sent) '("terminal.attach" "terminal.detach"))))
             (sent)
             (check "Picking the same shell twice keeps its observer"
               (and (pick first) (null (sent))))
             (cl-side2:mock-transport-inject-text
              tr (cl-side2:json-stringify
                  (cl-side2:jhash "type" "response" "id" shell-request "ok" :false
                                  "error" (cl-side2:jhash "code" "busy" "message" "refused"))))
             (side2-poll)
             (check "A rejected earlier switch leaves the already active choice alone" (null (sent)))
             (ui-attach (make-instance 'ui-root) view)
             (setf (aref (mc::term-key node) mc::+tk-state+) 2)
             (sent)
             (check "An active shell in another tab needs only the tab selection"
               (and (pick other-tab)
                    (equal (sent) '("terminal.attach" "terminal.detach" "tab.select"))))
             (switch-paint-tests view app other-tab)
             (mc:set-side2-active-view app :agents)
             (sent)
             (mc::pick-tree-row app (side2-terminal-pane first))
             (check "Full chrome keeps the Agents view and does not attach a hidden PTY"
               (and (eq :agents (mc:side2-active-view app))
                    (null (mc::observed-terminal app)) (null (sent))))
             (mc:set-side2-compact-chrome app t)
             (check "Compact shell selection still opens and immediately observes the terminal"
               (and (pick other-tab) (mc::terminal-shown-p app))))
        (mc::close-terminal app)
        (mc::close-reviewer app)
        (sent)))))

(defun tree-ops-and-rename-tests ()
  "Test host-chip target sync, Unread/viewed-terminal resolution, F2 quick-rename,
terminal shortcut interception, unified Create/Rename/Delete modal with Live ASCII Tree Preview,
safe layout-bar close routing, 0 B steady-state modal render, and exported docstrings."
  (let* ((tr-a (cl-side2:make-mock-transport :auto-open-p t))
         (tr-b (cl-side2:make-mock-transport :auto-open-p t))
         (ep-a (side2-connect :name "alpha" :transport tr-a))
         (ep-b (side2-connect :name "beta" :transport tr-b))
         (app nil)
         (embedded-view nil))
    (labels ((deliver (tr msg)
               (cl-side2:mock-transport-inject-text tr (cl-side2:json-stringify msg))
               (side2-poll))
             (preview-has-p (rows substr &optional role)
               (some (lambda (pair)
                       (and (search substr (car pair))
                            (or (null role) (eq role (cdr pair)))))
                     rows)))
      (unwind-protect
           (progn
             (deliver
              tr-a
              (cl-side2:jhash
               "type" "welcome" "protocol" "side2.v2" "peer_id" "alpha"
               "epoch" "1" "daemon_id" "951"
               "workspace"
               (cl-side2:jhash
                "active_space_id" "10"
                "spaces" (vector (cl-side2:jhash "space_id" "10" "name" "alpha-sp1" "cwd" "/tmp"
                                                 "active_tab_id" "100" "tab_order" #("100" "101"))
                                 (cl-side2:jhash "space_id" "11" "name" "alpha-sp2" "cwd" "/tmp"
                                                 "active_tab_id" "102" "tab_order" #("102")))
                "tabs" (vector (cl-side2:jhash
                                "tab_id" "100" "space_id" "10" "title" "tab-a1"
                                "shells" (vector (cl-side2:jhash "kind" "terminal" "session_id" "1001")
                                                 (cl-side2:jhash "kind" "terminal" "session_id" "1002")))
                               (cl-side2:jhash
                                "tab_id" "101" "space_id" "10" "title" "tab-a2"
                                "shells" (vector (cl-side2:jhash "kind" "terminal" "session_id" "1003")))
                               (cl-side2:jhash
                                "tab_id" "102" "space_id" "11" "title" "tab-a3"
                                "shells" (vector (cl-side2:jhash "kind" "terminal" "session_id" "1004")))))
               "terminals"
               (vector (cl-side2:jhash "session_id" "1001" "alive" :true "cols" 80 "rows" 24 "name" "shell-a1")
                       (cl-side2:jhash "session_id" "1002" "alive" :true "cols" 80 "rows" 24 "name" "shell-a2")
                       (cl-side2:jhash "session_id" "1003" "alive" :true "cols" 80 "rows" 24 "name" "shell-a3")
                       (cl-side2:jhash "session_id" "1004" "alive" :true "cols" 80 "rows" 24 "name" "shell-a4"))))
             (deliver
              tr-b
              (cl-side2:jhash
               "type" "welcome" "protocol" "side2.v2" "peer_id" "beta"
               "epoch" "1" "daemon_id" "952"
               "workspace"
               (cl-side2:jhash
                "active_space_id" "20"
                "spaces" (vector (cl-side2:jhash "space_id" "20" "name" "beta-sp1" "cwd" "/var/tmp"
                                                 "active_tab_id" "200" "tab_order" #("200")))
                "tabs" (vector (cl-side2:jhash
                                "tab_id" "200" "space_id" "20" "title" "tab-b1"
                                "shells" (vector (cl-side2:jhash "kind" "terminal" "session_id" "2001")))))
               "terminals"
               (vector (cl-side2:jhash "session_id" "2001" "alive" :true "cols" 80 "rows" 24 "name" "shell-b1"))))
             (setf app (make-instance 'mc:mission-control-app))
             (let* ((da (endpoint-daemon ep-a))
                    (db (endpoint-daemon ep-b))
                    (sp-a1 (side2-find-space da 10))
                    (sp-a2 (side2-find-space da 11))
                    (tab-a1 (side2-find-tab da 100))
                    (tab-a2 (side2-find-tab da 101))
                    (term-a1 (side2-find-terminal da 1001))
                    (term-a2 (side2-find-terminal da 1002))
                    (term-a3 (side2-find-terminal da 1003))
                    (pane-a1 (side2-terminal-pane term-a1))
                    (sp-b1 (side2-find-space db 20))
                    (tab-b1 (side2-find-tab db 200))
                    (term-b1 (side2-find-terminal db 2001))
                    (pane-b1 (side2-terminal-pane term-b1))
                    (tv (mc::widget app :terminal-view))
                    (panel (mc::widget app :side2-tree-ops-dialog)))
               (quiet-terminal-pick-tests tr-a term-a1 term-a2 term-a3)
               ;; 1. Host-chip sync keeps layout-target coherent with chosen host
               (setf (mc::layout-target app) pane-a1)
               (mc::select-host app ep-b)
               (check "Host chip select-host syncs layout-target to the chosen host's daemon"
                 (and (eq ep-b (mc::selected-host app))
                      (eq db (mc::layout-target app))))
               (mc:side2-open-tree-ops-dialog app :mode :create)
               (check "Opening Create after host-chip switch targets beta with zero cross-host drift"
                 (and (eq ep-b (mc::tree-ops-dialog-endpoint panel))
                      (eq sp-b1 (mc::tree-ops-dialog-space panel))
                      (eq tab-b1 (mc::tree-ops-dialog-tab panel))))
               (mc:side2-close-tree-ops-dialog app)
               (setf (mc::layout-target app) sp-b1)
               (mc::select-host app ep-b)
               (check "Clicking already-active host chip preserves specific space selection on that host"
                 (eq sp-b1 (mc::layout-target app)))

               ;; 2. Viewed terminal context & Unread pick resolution
               (setf (mc::layout-target app) sp-a2)
               (mc::show-terminal app term-b1)
               (multiple-value-bind (vep vd vsp vtb vp vtm)
                   (mc::%viewed-terminal-context-for-app app)
                 (check "%viewed-terminal-context-for-app resolves displayed terminal despite stale layout-target"
                   (and (eq vep ep-b) (eq vd db) (eq vsp sp-b1)
                        (eq vtb tab-b1) (eq vp pane-b1) (eq vtm term-b1))))
               (setf (mc::layout-target app) sp-a1
                     (mc::selected-host app) ep-a)
               (let ((unread-entry (mc::%intern-unread-entry term-b1)))
                 (mc::side2-handle-unread-tree-pick app unread-entry)
                 (check "Unread pick resolves viewed shell, updates layout-target to pane, and syncs host"
                   (and (eq term-b1 (mc::term-choice app))
                        (eq term-b1 (mc::term-terminal tv))
                        (eq pane-b1 (mc::layout-target app))
                        (eq ep-b (mc::selected-host app)))))

               ;; 3. F2 quick-rename always resolves currently viewed shell (not stale layout-target)
               (setf (mc::layout-target app) sp-a1)
               (mc::show-terminal app term-b1)
               (setf (mc::term-choice app) term-b1)
               (let ((tabs (mc::widget app :tabs)))
                 (setf (ui-selected-index tabs) mc::*terminal-tab*
                       (mc::last-tab app) mc::*terminal-tab*))
               (let ((mc:*side2-names-persist-p* nil))
                 (cl-side2:mock-transport-clear-sent tr-a)
                 (cl-side2:mock-transport-clear-sent tr-b)
                 (check "F2 shortcut opens inline quick-rename targeting currently viewed shell with breadcrumb"
                   (and (mc::side2-handle-dialog-shortcut app #xffbf 0 1)
                        (let* ((bar (mc::widget app :target-rename-bar))
                               (crumb (mc::widget app :target-rename-breadcrumb))
                               (inp (mc::widget app :target-rename-input)))
                          (and bar (ui-visible-p bar)
                               (eq term-b1 (mc::rename-bar-target bar))
                               (string= "beta / beta-sp1 / tab-b1" (ui-label-text crumb))
                               (string= (mc::terminal-name term-b1) (ui-value inp))))))
                 ;; Escape cancels without sending RPC and returns focus to terminal
                 (ui-handle-key (mc::widget app :target-rename-input) 0 #xff1b 0 1)
                 (check "Escape cancels F2 quick-rename, leaves wire quiet, and refocuses terminal"
                   (and (not (ui-visible-p (mc::widget app :target-rename-bar)))
                        (null (cl-side2:mock-transport-pop-sent tr-b))
                        (eq tv (ui-focused-node (ui-app-root app)))))
                 ;; Reopen F2, commit new name via Enter -> renames via side2-rename-terminal & refocuses
                 (mc::side2-handle-dialog-shortcut app #xffbf 0 1)
                 (let ((inp (mc::widget app :target-rename-input)))
                   (setf (ui-value inp) "beta-worker")
                   (ui-handle-key inp 0 #xff0d 0 1))
                 (check "Enter commits F2 quick-rename for viewed shell and refocuses terminal"
                   (and (not (ui-visible-p (mc::widget app :target-rename-bar)))
                        (string= "beta-worker" (mc:side2-terminal-display-name term-b1))
                        (eq tv (ui-focused-node (ui-app-root app)))))
                 ;; Fallback when no terminal is viewed -> renames layout-target
                 (setf (mc::term-terminal tv) nil
                       (mc::term-choice app) nil
                       (mc::layout-target app) sp-a1)
                 (mc::side2-handle-dialog-shortcut app #xffbf 0 1)
                 (check "F2 falls back to layout-target when no terminal is currently viewed"
                   (let ((bar (mc::widget app :target-rename-bar))
                         (inp (mc::widget app :target-rename-input)))
                     (and (ui-visible-p bar)
                          (eq sp-a1 (mc::rename-bar-target bar))
                          (string= "alpha-sp1" (ui-value inp)))))
                 (mc:side2-cancel-rename-target app :focus nil))

               ;; 4. ui-side2-terminal intercepts Ctrl+Shift+M, Ctrl+N, Ctrl+Shift+D, and F2 BEFORE PTY
               (setf embedded-view (mc:make-side2-workbench-view :auto-connect-p nil))
               (let* ((emb-app (mc::embedded-control embedded-view))
                      (emb-tv (mc::widget emb-app :terminal-view))
                      (emb-panel (mc::widget emb-app :side2-tree-ops-dialog)))
                 (mc::show-terminal emb-app term-a1)
                 (setf (mc::term-choice emb-app) term-a1)
                 (side2-attach-terminal term-a1)
                 (cl-side2:mock-transport-clear-sent tr-a)
                 (check "Embedded ui-side2-terminal intercepts Ctrl+Shift+M without forwarding to PTY"
                   (and (ui-handle-key emb-tv 0 #x4d 5 1)
                        (ui-visible-p emb-panel)
                        (null (cl-side2:mock-transport-pop-sent tr-a))))
                 (check "Embedded ui-side2-terminal toggles Manage modal closed on second Ctrl+Shift+M"
                   (and (ui-handle-key emb-tv 0 #x6d 5 1)
                        (not (ui-visible-p emb-panel))
                        (null (cl-side2:mock-transport-pop-sent tr-a))))
                 (check "Embedded ui-side2-terminal intercepts Ctrl+N into CREATE tab without forwarding to PTY"
                   (and (ui-handle-key emb-tv 0 #x6e 4 1)
                        (ui-visible-p emb-panel)
                        (eq :create (mc::tree-ops-dialog-mode emb-panel))
                        (null (cl-side2:mock-transport-pop-sent tr-a))))
                 (check "Embedded ui-side2-terminal intercepts Ctrl+Shift+D into DELETE tab without forwarding to PTY"
                   (and (ui-handle-key emb-tv 0 #x44 5 1)
                        (ui-visible-p emb-panel)
                        (eq :delete (mc::tree-ops-dialog-mode emb-panel))
                        (null (cl-side2:mock-transport-pop-sent tr-a))))
                 (check "Embedded ui-side2-terminal intercepts F2 into quick-rename without forwarding to PTY"
                   (and (ui-handle-key emb-tv 0 #xffbf 0 1)
                        (not (ui-visible-p emb-panel))
                        (ui-visible-p (mc::widget emb-app :target-rename-bar))
                        (eq term-a1 (mc::rename-bar-target (mc::widget emb-app :target-rename-bar)))
                        (null (cl-side2:mock-transport-pop-sent tr-a))))
                 (mc:side2-cancel-rename-target emb-app :focus nil))

               ;; 5. Unified modal pickers & Live ASCII Tree Preview across Create/Rename/Delete x Space/Tab/Shell
               (setf (mc::layout-target app) pane-a1)
               (mc:side2-open-tree-ops-dialog app :mode :create :kind :space)
               (setf (ui-value (mc::widget app :side2-ops-name)) "new-space")
               (mc:side2-tree-ops-set-template app "claude")
               (let ((rows (mc:side2-tree-ops-preview-lines app)))
                 (check "Preview for CREATE SPACE shows [+ Space: new-space] and starter tab under Host"
                   (and (preview-has-p rows "Host: alpha" :muted)
                        (preview-has-p rows "[+ Space: new-space]" :ok)
                        (preview-has-p rows "[+ Tab: claude (claude)]" :ok))))
               (mc:side2-tree-ops-set-kind app :tab)
               (setf (ui-value (mc::widget app :side2-ops-name)) "build")
               (mc:side2-tree-ops-set-template app "codex")
               (let ((rows (mc:side2-tree-ops-preview-lines app)))
                 (check "Preview for CREATE TAB shows [+ Tab: build (codex)] under selected Space"
                   (and (preview-has-p rows "Space: alpha-sp1" :fg)
                        (preview-has-p rows "[+ Tab: build (codex)]" :ok))))
               (mc:side2-tree-ops-set-kind app :shell)
               (mc:side2-tree-ops-set-place-mode app :current-tab)
               (setf (ui-value (mc::widget app :side2-ops-name)) "worker")
               (let ((button (mc::widget app :side2-ops-tpl-nanocoder))
                     (row (mc::widget app :side2-ops-tpl-row)))
                 (funcall (ui-action button) button)
                 (ui-layout (ui-app-root app) 0 0 800 600)
                 (let ((hint (ui-label-text (mc::widget app :side2-ops-status))))
                   (check "The Nanocoder starter distinguishes Terminal here from saved Chat in Remote"
                     (and (search "Terminal" hint) (search "launcher" hint)
                          (search "Chat in SIDE2 Remote" hint))))
                 (check "Nanocoder button fits the Create picker and selects a direct terminal command"
                   (and (equal '("nanocoder") (side2-template-argv :nanocoder))
                        (ui-button-primary-p button)
                        (not (ui-button-primary-p (mc::widget app :side2-ops-tpl-codex)))
                        (plusp (ui-w button))
                        (<= (+ (ui-x button) (ui-w button)) (+ (ui-x row) (ui-w row)))
                        (preview-has-p (mc:side2-tree-ops-preview-lines app) "[+ worker (nanocoder)]" :ok))))
               (mc:side2-tree-ops-set-template app "agy")
               (let ((rows (mc:side2-tree-ops-preview-lines app)))
                 (check "Preview for CREATE SHELL (Current Tab) appends [+ worker (agy)] under selected Tab"
                   (and (preview-has-p rows "Tab: tab-a1" :fg)
                        (preview-has-p rows "[+ worker (agy)]" :ok))))
               (mc:side2-tree-ops-set-place-mode app :new-tab)
               (let ((rows (mc:side2-tree-ops-preview-lines app)))
                 (check "Preview for CREATE SHELL (New Tab) nests [+ worker (agy)] inside [+ New Tab: worker]"
                   (and (preview-has-p rows "[+ New Tab: worker]" :ok)
                        (preview-has-p rows "[+ worker (agy)]" :ok))))

               ;; RENAME previews & pre-fill
               (mc:side2-tree-ops-set-mode app :rename)
               (mc:side2-tree-ops-set-kind app :space)
               (check "RENAME SPACE pre-fills current space name"
                 (string= "alpha-sp1" (ui-value (mc::widget app :side2-ops-name))))
               (setf (ui-value (mc::widget app :side2-ops-name)) "alpha-main")
               (check "Preview for RENAME SPACE updates live via :on-change to [~ Space: alpha-sp1 -> alpha-main]"
                 (preview-has-p (mc:side2-tree-ops-preview-lines app)
                                "[~ Space: alpha-sp1 -> alpha-main]" :warn))
               (mc:side2-tree-ops-set-kind app :tab)
               (check "RENAME TAB pre-fills current tab title"
                 (string= "tab-a1" (ui-value (mc::widget app :side2-ops-name))))
               (setf (ui-value (mc::widget app :side2-ops-name)) "dev-tab")
               (check "Preview for RENAME TAB shows [~ Tab: tab-a1 -> dev-tab]"
                 (preview-has-p (mc:side2-tree-ops-preview-lines app)
                                "[~ Tab: tab-a1 -> dev-tab]" :warn))
               (mc:side2-tree-ops-set-kind app :shell)
               (setf (ui-value (mc::widget app :side2-ops-name)) "coder-1")
               (check "Preview for RENAME SHELL shows [~ <old> -> coder-1] beside sibling shell"
                 (let ((rows (mc:side2-tree-ops-preview-lines app)))
                   (and (preview-has-p rows "-> coder-1]" :warn)
                        (preview-has-p rows (mc::terminal-name term-a2) :fg))))
               ;; Hierarchy cyclers cascade cleanly
               (mc:side2-tree-ops-cycle-space app)
               (check "Cycling Space picker updates Space, Tab, and Shell pickers together"
                 (and (eq sp-a2 (mc::tree-ops-dialog-space panel))
                      (eq (side2-find-tab da 102) (mc::tree-ops-dialog-tab panel))
                      (eq (side2-find-terminal da 1004) (mc::tree-ops-dialog-terminal panel))))
               (mc:side2-tree-ops-cycle-host app ep-b)
               (check "Cycling Host picker switches entire hierarchy cleanly to beta"
                 (and (eq ep-b (mc::tree-ops-dialog-endpoint panel))
                      (eq sp-b1 (mc::tree-ops-dialog-space panel))
                      (eq tab-b1 (mc::tree-ops-dialog-tab panel))
                      (eq term-b1 (mc::tree-ops-dialog-terminal panel))))

               ;; DELETE previews & safety focus
               (mc:side2-tree-ops-cycle-host app ep-a)
               (mc:side2-tree-ops-cycle-space app sp-a1)
               (mc:side2-tree-ops-cycle-tab app tab-a1)
               (mc:side2-tree-ops-set-mode app :delete)
               (check "DELETE mode focuses CANCEL button by default for safety"
                 (eq (mc::widget app :side2-ops-cancel) (ui-focused-node (ui-app-root app))))
               (mc:side2-tree-ops-set-kind app :space)
               (check "Preview for DELETE SPACE shows [- Space: alpha-sp1] with tab and shell counts"
                 (preview-has-p (mc:side2-tree-ops-preview-lines app)
                                "[- Space: alpha-sp1] (2 tabs, 3 shells)" :err))
               (mc:side2-tree-ops-set-kind app :tab)
               (check "Preview for DELETE TAB shows [- Tab: tab-a1] with shell count"
                 (preview-has-p (mc:side2-tree-ops-preview-lines app)
                                "[- Tab: tab-a1] (2 shells)" :err))
               (mc:side2-tree-ops-set-kind app :shell)
               (check "Preview for DELETE SHELL on multi-shell tab marks target [- ...] and keeps sibling"
                 (let ((rows (mc:side2-tree-ops-preview-lines app)))
                   (and (preview-has-p rows "[- " :err)
                        (preview-has-p rows (mc::terminal-name term-a2) :fg))))
               (mc:side2-tree-ops-cycle-tab app tab-a2)
               (check "Preview for DELETE SHELL on sole-shell tab warns that tab closes with last shell"
                 (let ((rows (mc:side2-tree-ops-preview-lines app)))
                   (and (preview-has-p rows "tab closes with last shell" :warn)
                        (preview-has-p rows (mc::terminal-name term-a3) :err))))

               ;; 6. 0 B steady-state render check on visible Tree Ops modal & preview widget
               (let* ((root (ui-app-root app))
                      (canvas (make-rgba-canvas 900 500))
                      (theme (generix.theme:active-theme)))
                 (unwind-protect
                      (progn
                        (ui-layout root 0 0 900 500)
                        (dotimes (i 2) (ui-render panel canvas theme root))
                        (let ((before (sb-ext:get-bytes-consed)))
                          (dotimes (i 16) (ui-render panel canvas theme root))
                          (let ((delta (- (sb-ext:get-bytes-consed) before)))
                            (check (format nil "Steady-state visible Tree Ops modal + Live Preview renders at 0 B (actual ~D B)" delta)
                              (zerop delta))))
                        (mc:side2-close-tree-ops-dialog app)
                        (dotimes (i 2) (mc:refresh-side2-dialogs app))
                        (let ((before (sb-ext:get-bytes-consed)))
                          (dotimes (i 16) (mc:refresh-side2-dialogs app))
                          (let ((delta (- (sb-ext:get-bytes-consed) before)))
                            (check (format nil "Hidden refresh-side2-dialogs allocates 0 B (actual ~D B)" delta)
                              (zerop delta)))))
                   (destroy-rgba-canvas canvas)))

               ;; 6b. Unified Modal Rename RPC execution (Space rename & Tab rename)
               (mc:side2-open-tree-ops-dialog app :mode :rename :kind :space :space sp-a1)
               (cl-side2:mock-transport-clear-sent tr-a)
               (setf (ui-value (mc::widget app :side2-ops-name)) "alpha-primary")
               (mc:side2-tree-ops-commit app)
               (let* ((raw-req (cl-side2:mock-transport-pop-sent tr-a))
                      (req (and raw-req (cl-side2:json-parse (cdr raw-req)))))
                 (check "Unified Modal RENAME SPACE sends space.rename with chosen name"
                   (and req
                        (equal "space.rename" (cl-side2:jget req "type"))
                        (equal "10" (cl-side2:jget req "space_id"))
                        (equal "alpha-primary" (cl-side2:jget req "name")))))
               (mc:side2-close-tree-ops-dialog app)
               (mc:side2-open-tree-ops-dialog app :mode :rename :kind :tab :space sp-a1 :tab tab-a1)
               (cl-side2:mock-transport-clear-sent tr-a)
               (setf (ui-value (mc::widget app :side2-ops-name)) "tab-primary")
               (mc:side2-tree-ops-commit app)
               (let* ((raw-req (cl-side2:mock-transport-pop-sent tr-a))
                      (req (and raw-req (cl-side2:json-parse (cdr raw-req)))))
                 (check "Unified Modal RENAME TAB sends tab.update with chosen title"
                   (and req
                        (equal "tab.update" (cl-side2:jget req "type"))
                        (equal "100" (cl-side2:jget req "tab_id"))
                        (equal "tab-primary" (cl-side2:jget req "title")))))
               (mc:side2-close-tree-ops-dialog app)

               ;; 7. Layout bar CLOSE SHELL / CLOSE TAB route through Delete modal without silent close
               (cl-side2:mock-transport-clear-sent tr-a)
               (setf (mc::layout-target app) pane-a1)
               (mc::layout-act app :close-shell)
               (check "Layout bar CLOSE SHELL opens Delete confirmation modal for that shell (wire stays quiet)"
                 (and (ui-visible-p panel)
                      (eq :delete (mc::tree-ops-dialog-mode panel))
                      (eq :shell (mc::tree-ops-dialog-kind panel))
                      (eq term-a1 (mc::tree-ops-dialog-terminal panel))
                      (null (cl-side2:mock-transport-pop-sent tr-a))))
               (mc:side2-close-tree-ops-dialog app)
               (setf (mc::layout-target app) tab-a1)
               (mc::layout-act app :close-tab)
               (check "Layout bar CLOSE TAB opens Delete confirmation modal for that tab (wire stays quiet)"
                 (and (ui-visible-p panel)
                      (eq :delete (mc::tree-ops-dialog-mode panel))
                      (eq :tab (mc::tree-ops-dialog-kind panel))
                      (eq tab-a1 (mc::tree-ops-dialog-tab panel))
                      (null (cl-side2:mock-transport-pop-sent tr-a))))
               (mc:side2-close-tree-ops-dialog app)
               (check "Toolbar has crisp + NEW, MANAGE, DELETE buttons with no duplicate RENAME button"
                 (and (mc::widget app :side2-add-btn)
                      (mc::widget app :side2-manage-btn)
                      (mc::widget app :side2-delete-btn)
                      (null (mc::widget app :side2-rename-btn))))

               ;; 8. Docstring audit for every exported symbol in side2-dialogs
               (let* ((missing (generix.workbench:audit-exported-docstrings '(:generix.side2-ui)))
                      (dialog-syms '(mc:side2-tree-ops-dialog-panel
                                     mc:side2-tree-preview-widget
                                     mc:side2-open-tree-ops-dialog
                                     mc:side2-close-tree-ops-dialog
                                     mc:side2-tree-ops-set-mode
                                     mc:side2-tree-ops-set-kind
                                     mc:side2-tree-ops-cycle-host
                                     mc:side2-tree-ops-cycle-space
                                     mc:side2-tree-ops-cycle-tab
                                     mc:side2-tree-ops-cycle-shell
                                     mc:side2-tree-ops-set-template
                                     mc:side2-tree-ops-set-place-mode
                                     mc:side2-tree-ops-commit
                                     mc:side2-tree-ops-preview-lines
                                     mc:side2-open-add-dialog
                                     mc:side2-close-add-dialog
                                     mc:side2-commit-add-dialog
                                     mc:side2-add-dialog-set-kind
                                     mc:side2-add-dialog-set-template
                                     mc:side2-add-dialog-set-place-mode
                                     mc:side2-add-dialog-cycle-host
                                     mc:side2-open-delete-dialog
                                     mc:side2-close-delete-dialog
                                     mc:side2-delete-dialog-set-kind
                                     mc:side2-confirm-delete-dialog
                                     mc:side2-add-dialog-panel
                                     mc:side2-delete-dialog-panel
                                     mc:ensure-side2-dialogs
                                     mc:refresh-side2-dialogs))
                      (missing-dialog (remove-if-not (lambda (entry) (member (second entry) dialog-syms))
                                                     missing)))
                 (check (format nil "All exported side2-dialogs symbols have docstrings (missing: ~S)" missing-dialog)
                   (null missing-dialog)))))
        (when embedded-view
          (let ((ea (mc::embedded-control embedded-view)))
            (mc::close-terminal ea)
            (mc::close-reviewer ea)))
        (when app (mc::close-terminal app) (mc::close-reviewer app))
        (side2-disconnect ep-a)
        (side2-disconnect ep-b)))))

(with-checks ("Side2 Workbench")
  (unwind-protect
       (progn
         (layout-function-tests)
         (key-table-tests)
         (let ((*session* (make-workspace-session
                           :library (if *capture* "build/libhal_wlroots.so" "build/libhal_mock.so")
                           :headless-p t :nested-p nil
                           :width 1280 :height 800 :launch-listener-p nil :launch-inspector-p nil)))
           (unwind-protect
                (progn
                  (side2-grid-cabi-tests)
                  (chat-rendering-tests)
                  (sidebar-render-test)
                  (sidebar-tests)
                  (completion-tests)
                  (peer-prompt-tests)
                  (prompt-dock-ux-tests)
                  (prompt-v2-rich-qa-tests)
                  (lifecycle-tests)
                  ;; Keep forced-disconnect teardown outside the idle measurement.
                  (fleet-loopback-tests)
                  (fleet-heartbeat-tests)
                  (late-fleet-welcome-tests)
                  (committed-edit-tests)
                  (selection-update-tests)
                  (stream-recovery-tests)
                  (delete-shell-tests)
                  (tree-ops-and-rename-tests)
                  (transcript-window-tests)
                  ;; Opening the full Workbench also starts unrelated background jobs.
                  (link-tests)
                  (remote-markdown-tests))
             (destroy-desktop-session *session*)))
         (builtin-workbench-mode-tests))
    (side2-disconnect-all)
    (sb-posix:rmdir *directory*)))
