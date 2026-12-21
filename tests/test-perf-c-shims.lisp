;;;; Standalone regression tests for Wave 3C:
;;;; Generix Native Shims Performance & Concurrency Fixes
;;;; (c/font_ft.c, c/term_emu.c, lisp/terminal.lisp, apps/side2/side2-cl-backend.lisp).
;;;;
;;;; Run standalone via:
;;;;   make font term side2-grid
;;;;   sbcl --noinform --non-interactive --load tests/test-perf-c-shims.lisp

(require :asdf)
(asdf:load-asd (truename "generix.asd"))
(asdf:load-system :generix/core)
(load (merge-pathnames "test-helpers.lisp" *load-truename*))

(defpackage #:generix.perf-c-shims-tests
  (:use #:cl #:generix.canvas #:generix.terminal #:generix.test-helpers)
  (:local-nicknames (#:term #:generix.terminal)
                    (#:ft #:generix.canvas)
                    (#:s2 #:generix.side2)))
(in-package #:generix.perf-c-shims-tests)

(sb-alien:define-alien-routine ("generix_term_dirty_row_count" %term-dirty-row-count)
    sb-alien:int
  (term sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_term_row_dirty" %term-row-dirty)
    sb-alien:int
  (term sb-sys:system-area-pointer)
  (row sb-alien:int))

(defun %canvas-bytes (canvas)
  (let* ((w (canvas-width canvas))
         (h (canvas-height canvas))
         (n (* 4 w h))
         (out (make-array n :element-type '(unsigned-byte 8))))
    (sb-kernel:copy-ub8-from-system-area (canvas-sap canvas) 0 out 0 n)
    out))

(defun %canvas-equal-p (a b)
  (equalp (%canvas-bytes a) (%canvas-bytes b)))

(defun %make-test-bdf (path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string "STARTFONT 2.1
FONT -Generix-PerfTest-Medium-R-Normal--13-130-72-72-C-20-ISO10646-1
SIZE 13 72 72
FONTBOUNDINGBOX 2 13 0 -2
STARTPROPERTIES 5
FONT_ASCENT 11
FONT_DESCENT 2
PIXEL_SIZE 13
CHARSET_REGISTRY \"ISO10646\"
CHARSET_ENCODING \"1\"
ENDPROPERTIES
CHARS 1
STARTCHAR question
ENCODING 63
SWIDTH 154 0
DWIDTH 2 0
BBX 2 1 0 0
BITMAP
C0
ENDCHAR
ENDFONT
" out)))

(defun %fill-term-cfg (cfg font-reg font-bld draw-addr cw ch
                       &key (x 0) (y 0) (w 320) (h 204)
                            (clip-x0 0) (clip-y0 0) (clip-x1 320) (clip-y1 204)
                            (flags 1) (sel-active 0)
                            (sel-r0 0) (sel-c0 0) (sel-r1 0) (sel-c1 0))
  (setf (sb-alien:slot cfg 'term::font) (if font-reg (sb-sys:sap-int font-reg) 0)
        (sb-alien:slot cfg 'term::font-bold) (if font-bld (sb-sys:sap-int font-bld) 0)
        (sb-alien:slot cfg 'term::draw-fn) (or draw-addr 0)
        (sb-alien:slot cfg 'term::x) x
        (sb-alien:slot cfg 'term::y) y
        (sb-alien:slot cfg 'term::w) w
        (sb-alien:slot cfg 'term::h) h
        (sb-alien:slot cfg 'term::clip-x0) clip-x0
        (sb-alien:slot cfg 'term::clip-y0) clip-y0
        (sb-alien:slot cfg 'term::clip-x1) clip-x1
        (sb-alien:slot cfg 'term::clip-y1) clip-y1
        (sb-alien:slot cfg 'term::cell-w) cw
        (sb-alien:slot cfg 'term::cell-h) ch
        (sb-alien:slot cfg 'term::sel-active) sel-active
        (sb-alien:slot cfg 'term::sel-r0) sel-r0
        (sb-alien:slot cfg 'term::sel-c0) sel-c0
        (sb-alien:slot cfg 'term::sel-r1) sel-r1
        (sb-alien:slot cfg 'term::sel-c1) sel-c1
        (sb-alien:slot cfg 'term::flags) flags
        (sb-alien:slot cfg 'term::fg) #xE0E6F0
        (sb-alien:slot cfg 'term::bg) #x141820
        (sb-alien:slot cfg 'term::cursor-bg) #x66AAFF
        (sb-alien:slot cfg 'term::sel-bg) #x334466)
  (dotimes (i 16)
    (setf (sb-alien:deref (sb-alien:slot cfg 'term::ansi) i)
          (aref term::*ansi-16-dark* i)))
  cfg)

(defun test-font-shim ()
  (run-check "Shift div255 rounding formula is bit-identical to (v+127)/255 over 0..65025"
    (loop for v from 0 to 65025
          for u = (+ v 127)
          for fast = (ash (+ u 1 (ash u -8)) -8)
          for exact = (floor u 255)
          always (= fast exact)))

  (if (not (ensure-fonts-loaded))
      (run-check "libgenerix_font.so not built; skipping live font checks cleanly" t)
      (let* ((font (mono-font-handle 13 :bold-p nil))
             (w 160) (h 40)
             (c-full (make-rgba-canvas w h))
             (c-clip (make-rgba-canvas w h))
             (c-zero (make-rgba-canvas w h)))
        (unwind-protect
             (progn
               (run-check "Clip-once glyph blending matches masked unclipped draw bit-for-bit (opaque alpha=255)"
                 (let ((bg #x223344FF)
                       (fg #xDDEEFFff)
                       (cx0 17) (cy0 7) (cx1 73) (cy1 23))
                   (canvas-clear c-full bg)
                   (canvas-clear c-clip bg)
                   (let ((adv1 (ft::%ft-draw-clipped font (canvas-sap c-full) w h 8 6 fg "Hello World! 0123" 0 0 w h))
                         (adv2 (ft::%ft-draw-clipped font (canvas-sap c-clip) w h 8 6 fg "Hello World! 0123" cx0 cy0 cx1 cy1))
                         (b-full (%canvas-bytes c-full))
                         (b-clip (%canvas-bytes c-clip)))
                     (and (= adv1 adv2)
                          (plusp adv1)
                          (loop for y from 0 below h
                                always
                                (loop for x from 0 below w
                                      for off = (* 4 (+ (* y w) x))
                                      for inside = (and (<= cx0 x (1- cx1)) (<= cy0 y (1- cy1)))
                                      always
                                      (if inside
                                          (and (= (aref b-clip (+ off 0)) (aref b-full (+ off 0)))
                                               (= (aref b-clip (+ off 1)) (aref b-full (+ off 1)))
                                               (= (aref b-clip (+ off 2)) (aref b-full (+ off 2)))
                                               (= (aref b-clip (+ off 3)) (aref b-full (+ off 3))))
                                          (and (= (aref b-clip (+ off 0)) #x44)
                                               (= (aref b-clip (+ off 1)) #x33)
                                               (= (aref b-clip (+ off 2)) #x22)
                                               (= (aref b-clip (+ off 3)) #xFF)))))))))

               (run-check "Translucent alpha=128 clip-once draw matches masked unclipped draw bit-for-bit"
                 (let ((bg #x204060FF)
                       (fg #xFFAA5580)
                       (cx0 12) (cy0 8) (cx1 64) (cy1 22))
                   (canvas-clear c-full bg)
                   (canvas-clear c-clip bg)
                   (ft::%ft-draw-clipped font (canvas-sap c-full) w h 6 6 fg "AlphaBlendTest" 0 0 w h)
                   (ft::%ft-draw-clipped font (canvas-sap c-clip) w h 6 6 fg "AlphaBlendTest" cx0 cy0 cx1 cy1)
                   (let ((b-full (%canvas-bytes c-full))
                         (b-clip (%canvas-bytes c-clip)))
                     (loop for y from 0 below h
                           always
                           (loop for x from 0 below w
                                 for off = (* 4 (+ (* y w) x))
                                 for inside = (and (<= cx0 x (1- cx1)) (<= cy0 y (1- cy1)))
                                 always
                                 (if inside
                                     (and (= (aref b-clip (+ off 0)) (aref b-full (+ off 0)))
                                          (= (aref b-clip (+ off 1)) (aref b-full (+ off 1)))
                                          (= (aref b-clip (+ off 2)) (aref b-full (+ off 2)))
                                          (= (aref b-clip (+ off 3)) (aref b-full (+ off 3))))
                                     (and (= (aref b-clip (+ off 0)) #x60)
                                          (= (aref b-clip (+ off 1)) #x40)
                                          (= (aref b-clip (+ off 2)) #x20)
                                          (= (aref b-clip (+ off 3)) #xFF))))))))

               (run-check "Zero-alpha and empty-clip draws leave pixels untouched while preserving advance"
                 (let ((bg #x112233FF))
                   (canvas-clear c-zero bg)
                   (let* ((before (%canvas-bytes c-zero))
                          (adv-ref (ft::%ft-measure font "AdvanceCheck"))
                          (adv-a0 (ft::%ft-draw-clipped font (canvas-sap c-zero) w h 4 4 #xFFFFFF00 "AdvanceCheck" 0 0 w h))
                          (adv-empty (ft::%ft-draw-clipped font (canvas-sap c-zero) w h 4 4 #xFFFFFFFF "AdvanceCheck" 10 10 10 10))
                          (after (%canvas-bytes c-zero)))
                     (and (= adv-a0 adv-ref)
                          (= adv-empty adv-ref)
                          (equalp before after)))))

               (with-temp-dir (dir "generix-perf-font-")
                 (let* ((bdf-path (namestring (merge-pathnames "tiny.bdf" dir)))
                        (fallback-path (ft::%find-font-path ft::*candidate-ui-fonts* '("sans-serif"))))
                   (%make-test-bdf bdf-path)
                   (let ((f (ft::%ft-open bdf-path 13)))
                     (unwind-protect
                          (run-check "Missing-glyph cache and lazy fallback registration behave consistently"
                            (and (not (sb-sys:sap= f (sb-sys:int-sap 0)))
                                 ;; Nonexistent fallback rejected immediately
                                 (zerop (ft::%ft-add-fallback f "/no/such/generix/perf-missing.ttf"))
                                 ;; Repeated distinct missing PUA glyphs all report missing & share replacement width
                                 (zerop (ft::%ft-has-glyph f #xE900))
                                 (zerop (ft::%ft-has-glyph f #xE901))
                                 (zerop (ft::%ft-has-glyph f #xE902))
                                 (= (ft::%ft-measure f (string (code-char #xE900)))
                                    (ft::%ft-measure f (string (code-char #xE901))))
                                 ;; The built-in symbols include é. Use ñ to exercise a real miss.
                                 (zerop (ft::%ft-has-glyph f #x00F1))
                                 ;; Lazy fallback registration accepts valid path & resolves 'ñ' on demand
                                 (or (null fallback-path)
                                     (and (plusp (ft::%ft-add-fallback f fallback-path))
                                          (plusp (ft::%ft-has-glyph f #x00F1))
                                          (zerop (ft::%ft-has-glyph f #xE900))))))
                       (when (and f (not (sb-sys:sap= f (sb-sys:int-sap 0))))
                         (ft::%ft-close f)))))))
          (destroy-rgba-canvas c-full)
          (destroy-rgba-canvas c-clip)
          (destroy-rgba-canvas c-zero)))))

(defun test-terminal-shim ()
  (if (not (and (terminal-library-available-p) (ensure-fonts-loaded)))
      (run-check "libgenerix_term.so or libgenerix_font.so unavailable; skipping live terminal checks cleanly" t)
      (progn
        (run-check "Cached generix_font_draw_clipped address matches find-foreign-symbol-address"
          (let ((direct (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped"))
                (c1 (term::%font-draw-clipped-addr))
                (c2 (term::%font-draw-clipped-addr)))
            (and (integerp direct) (plusp direct) (= direct c1) (= c1 c2))))

        (let* ((cols 40) (rows 12)
               (font-reg (mono-font-handle 13 :bold-p nil))
               (font-bld (or (mono-font-handle 13 :bold-p t) font-reg))
               (draw-addr (term::%font-draw-clipped-addr))
               (v1 (make-instance 'ui-terminal-view :cols cols :rows rows))
               (v2 (make-instance 'ui-terminal-view :cols cols :rows rows))
               (v-inc (make-instance 'ui-terminal-view :cols cols :rows rows))
               (cw (term::%term-cell-w v1))
               (ch (term::%term-cell-h v1))
               (w (* cols cw))
               (h (* rows ch))
               (c1 (make-rgba-canvas w h))
               (c2 (make-rgba-canvas w h))
               (c-inc (make-rgba-canvas w h))
               (cfg (sb-alien:make-alien term::gx-term-paint-cfg)))
          (unwind-protect
               (let ((initial (format nil "Row 0 plain ascii words here~C~C~
                                           ~C[31;1mRow 1 bold red~C[0m and ~C[32mgreen~C[0m~C~C~
                                           Row 2 unicode: λ ──► ✓~C~C~
                                           ~C[4;9mRow 3 underline strike~C[0m~C~C~
                                           ~C[7mRow 4 inverse~C[0m"
                                      #\Return #\Newline
                                      #\Escape #\Escape #\Escape #\Escape #\Return #\Newline
                                      #\Return #\Newline
                                      #\Escape #\Escape #\Return #\Newline
                                      #\Escape #\Escape))
                     (update (format nil "~C[4;1HRow 3 UPDATED with ~C[33myellow~C[0m!"
                                     #\Escape #\Escape #\Escape)))
                 (terminal-feed v1 initial)
                 (terminal-feed v-inc initial)
                 (terminal-feed v2 initial)
                 (terminal-feed v2 update)

                 (%fill-term-cfg cfg font-reg font-bld draw-addr cw ch
                                 :w w :h h :clip-x1 w :clip-y1 h :flags 1)
                 (canvas-clear c1 0)
                 (term::%term-paint (terminal-handle v1) (canvas-sap c1) w h cfg)

                 (run-check "Full paint clears all per-row dirty flags"
                   (zerop (%term-dirty-row-count (terminal-handle v1))))

                 ;; Feed a single-row update on row 3 (0-indexed)
                 (terminal-feed v1 update)
                 (run-check "Single-row update dirties only affected row, leaving untouched rows clean"
                   (let ((h1 (terminal-handle v1)))
                     (and (= 1 (%term-row-dirty h1 3))
                          (zerop (%term-row-dirty h1 0))
                          (zerop (%term-row-dirty h1 8))
                          (< (%term-dirty-row-count h1) rows))))

                 ;; Wipe destination canvas (simulating pane-begin) and repaint v1 using retained cache
                 (canvas-clear c1 #xFF00FFff)
                 (term::%term-paint (terminal-handle v1) (canvas-sap c1) w h cfg)
                 ;; Paint fresh v2 (which had both initial + update before its first paint)
                 (canvas-clear c2 0)
                 (term::%term-paint (terminal-handle v2) (canvas-sap c2) w h cfg)

                 (run-check "Dirty-row cached repaint after canvas clear is pixel-identical to fresh full paint"
                   (and (zerop (%term-dirty-row-count (terminal-handle v1)))
                        (%canvas-equal-p c1 c2)))

                 ;; Test GX_TERM_PAINT_INCREMENTAL (flags = 3 = focused | incremental)
                 (%fill-term-cfg cfg font-reg font-bld draw-addr cw ch
                                 :w w :h h :clip-x1 w :clip-y1 h :flags 3)
                 (canvas-clear c-inc 0)
                 (term::%term-paint (terminal-handle v-inc) (canvas-sap c-inc) w h cfg)
                 (terminal-feed v-inc update)
                 ;; Do NOT clear c-inc: incremental mode paints only dirty rows directly
                 (term::%term-paint (terminal-handle v-inc) (canvas-sap c-inc) w h cfg)
                 (run-check "Incremental direct dirty-row paint is pixel-identical to fresh full paint"
                   (and (zerop (%term-dirty-row-count (terminal-handle v-inc)))
                        (%canvas-equal-p c-inc c2)))

                 ;; Test selection + focus changes stay pixel-identical
                 (%fill-term-cfg cfg font-reg font-bld draw-addr cw ch
                                 :w w :h h :clip-x1 w :clip-y1 h :flags 0
                                 :sel-active 1 :sel-r0 1 :sel-c0 2 :sel-r1 2 :sel-c1 10)
                 (canvas-clear c1 0)
                 (term::%term-paint (terminal-handle v1) (canvas-sap c1) w h cfg)
                 (canvas-clear c2 0)
                 (term::%term-paint (terminal-handle v2) (canvas-sap c2) w h cfg)
                 (run-check "Selection and focus transitions remain pixel-identical"
                   (%canvas-equal-p c1 c2)))
            (sb-alien:free-alien cfg)
            (destroy-rgba-canvas c1)
            (destroy-rgba-canvas c2)
            (destroy-rgba-canvas c-inc)
            (terminal-destroy v1)
            (terminal-destroy v2)
            (terminal-destroy v-inc)))

        ;; Scrollback clear (CSI 3 J + terminal-clear :scrollback t) and refill
        (let ((v (make-instance 'ui-terminal-view :cols 40 :rows 10)))
          (unwind-protect
               (run-check "CSI 3 J and terminal-clear free and reset scrollback cleanly, and allow refill"
                 (flet ((push-lines (n)
                          (let ((chunk (with-output-to-string (s)
                                         (dotimes (i n)
                                           (format s "scrollback line ~4,'0D~C~C" i #\Return #\Newline)))))
                            (terminal-feed v chunk))))
                   (push-lines 150)
                   (let ((sb1 (terminal-scrollback-count v)))
                     (terminal-feed v (format nil "~C[3J" #\Escape))
                     (let ((sb-after-csi3j (terminal-scrollback-count v))
                           (off-after-csi3j (terminal-scroll-offset v)))
                       (push-lines 120)
                       (let ((sb-refilled (terminal-scrollback-count v)))
                         (terminal-clear v :scrollback t)
                         (and (> sb1 100)
                              (zerop sb-after-csi3j)
                              (zerop off-after-csi3j)
                              (> sb-refilled 100)
                              (zerop (terminal-scrollback-count v))))))))
            (terminal-destroy v)))

        ;; terminal-extract-text > 64 KiB without truncation
        (let ((v (make-instance 'ui-terminal-view :cols 300 :rows 250)))
          (unwind-protect
               (run-check "terminal-extract-text handles >64 KiB screens without truncation"
                 (let ((payload
                         (with-output-to-string (s)
                           (dotimes (r 250)
                             (format s "L~3,'0D:" r)
                             (dotimes (k 275) (write-char #\A s))
                             (format s ":END-~3,'0D" r)
                             (when (< r 249)
                               (write-char #\Return s)
                               (write-char #\Newline s))))))
                   (terminal-feed v payload)
                   (let ((extracted (terminal-screen-text v)))
                     (and (> (length extracted) 70000)
                          (search "L000:" extracted)
                          (search ":END-249" extracted)))))
            (terminal-destroy v))))))

(defun test-side2-pinned-frame ()
  ;; The shared client pins received octets instead of copying a foreign buffer.
  ;; Only the used prefix of a reusable receive buffer belongs to this frame.
  (let* ((frame (cl-side2:encode-s2f2-frame
                 :snapshot t :cols 40 :rows 12 :session-id 42 :generation 1
                 :dirty-rows (list (cons 0 (list (list :text "AB"))))))
         (buffer (make-array 131072 :element-type '(unsigned-byte 8) :initial-element 255))
         (grid (s2:side2-grid-create 40 12)))
    (replace buffer frame)
    (unwind-protect
         (run-check "Native SIDE2 grid consumes only the indicated prefix of a 128 KiB buffer"
           (and grid
                (minusp (s2:side2-grid-apply-s2f2 grid buffer (1- (length frame))))
                (zerop (s2:side2-grid-apply-s2f2 grid buffer (length frame)))
                (= (char-code #\A) (s2:side2-grid-read-cell grid 0 0))
                (= (char-code #\B) (s2:side2-grid-read-cell grid 0 1))))
      (s2:side2-grid-destroy grid))))

(with-checks ("perf-c-shims")
  (test-font-shim)
  (test-terminal-shim)
  (test-side2-pinned-frame))
