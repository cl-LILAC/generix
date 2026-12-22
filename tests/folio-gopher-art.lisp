;;;; Gopher menu fields are untrusted. Never emit sample escape sequences on the console.
(in-package #:generix.smallweb-tests)

(defun ansi-demo (&rest parts)
  (with-output-to-string (out)
    (dolist (part parts)
      (if (integerp part) (write-char (code-char part) out) (write-string part out)))))

(defun gopher-page (text &optional (type "0"))
  (f:sw-decode (make-instance 'f::gopher)
               (f::make-request :url (f::cat "gopher://radio.example/" type))
               (f::make-result :data (f::cat (f::crlf text) (f::crlf ".")))))

(defun art-checks (dir)
  (flet ((grid (&rest parts) (f::parse-art (apply #'ansi-demo parts) :utf-8))
         (pen (art i) (aref (f::art-line-pens (aref (f::gopher-art-lines art) 0)) i)))
    (let* ((art (grid 27 "[1;4;31;44mA" 27 "[0;38;5;150;48;2;1;2;3mB" 27 "[7;9mC" 27 "[0mD"))
           (a (pen art 0)) (b (pen art 1)) (c (pen art 2)) (d (pen art 3)))
      (run-check "SGR attributes, indexed and RGB colors reset independently"
        (and (equal "ABCD" (f::art-plain art)) (f::art-pen-bold a) (f::art-pen-under a)
             (= 1 (f::art-pen-fg a)) (= 4 (f::art-pen-bg a))
             (= 150 (f::art-pen-fg b)) (= (f::art-rgb 1 2 3) (f::art-pen-bg b))
             (f::art-pen-reverse c) (f::art-pen-strike c) (null (f::art-pen-fg d))
             (not (f::art-pen-bold b)) (not (f::art-pen-under d)))))
    (run-check "80 columns wrap once, with no extra line on an explicit CRLF"
      (let ((line (make-string 80 :initial-element #\x)))
        (and (equal (f::art-plain (grid line "Z")) (format nil "~A~%Z" line))
             (equal (f::art-plain (grid line 13 10 "Z")) (format nil "~A~%Z" line)))))
    (run-check "Cursor movement, save/restore, tabs, return, erase and overstrike"
      (and (equal (f::art-plain (grid "abc" 8 "X" 27 "[s" 27 "[2;3H@" 27 "[u" "!"))
                  (format nil "abX!~%  @"))
           (equal "X" (f::art-plain (grid "old" 13 "X" 27 "[K")))
           (equal "        T" (f::art-plain (grid "old" 27 "[2J" 9 "T")))
           (equal "AZ" (f::art-plain (grid "A" 27 "7" 27 "[20G" 27 "8Z")))))
    (run-check "DEC line drawing, bank shifts and saved graphic attributes"
      (let ((art (grid 27 "(0lqk" 27 "(B" 10 27 ")0" 14 "mqj" 15 "q"
                       27 "[36m" 27 "7" 27 "[0mx" 27 "8!")))
        (and (equal (format nil "┌─┐~%└─┘q!") (f::art-plain art))
             (= 6 (f::art-pen-fg (aref (f::art-line-pens (aref (f::gopher-art-lines art) 1)) 4))))))
    (run-check "Control strings, terminal queries, private modes and truncated CSI remain inert"
      (let* ((art (grid "a" 27 "]52;c;ignored" 7 "b" 27 "Pignored" 27 "\\" 27 "[6n"
                        27 "[?25l" 157 "ignored" 156 "c" 27 "[9999;"))
             (plain (f::art-plain art)))
        (and (equal "abc" plain) (not (find #\Escape (f::art-escapes art)))
             (equal "ok" (f::art-plain (grid "ok" 27 "]unterminated")))
             (equal "X" (f::art-plain (grid 27 "[" (make-string 6000 :initial-element #\9) "CX"))))))
    (run-check "Rows and repeated screen operations are bounded"
      (and (let ((f::*art-rows-left* (list 8)))
             (fails (lambda () (grid 27 "[999;999H!"))))
           (let ((f::*art-controls-left* (list 3)))
             (fails (lambda () (grid "A" 10 "B" 10 "C" 27 "[2J"))))))
    (run-check "Plain text and clipped output never contain active controls"
      (let* ((doc (gopher-page (ansi-demo 27 "[1mVisible" 27 "[m" 27 "]8;;hidden" 7)))
             (clip (f::clip-text doc)))
        (and (search "Visible" clip) (not (search "hidden" clip)) (not (find #\Esc clip))
             (equal "Visible" (f::trim (f::plain-text doc))))))
    (run-check "An invalid UTF-8 display field falls back to DOS line art"
      (let* ((bytes (make-array 8 :element-type '(unsigned-byte 8)
                                :initial-contents '(218 196 191 13 10 46 13 10)))
             (doc (f:sw-decode (make-instance 'f::gopher) (f::make-request :url "gopher://host.test/0")
                               (f::make-result :data bytes))))
        (and (equal "┌─┐" (f::trim (f::plain-text doc)))
             (eq :cp437 (f::gopher-art-encoding (fourth (first (f::blocks doc))))))))
    (let* ((f::*storage-root* dir)
           (doc (gopher-page (ansi-demo "i" 27 "[32mTOP" 9 "fake" 9 "null" 9 "0" 13 10
                                        "i" 27 "[4Gbottom" 13 10
                                        "1" 27 "[31mNext" 27 "[0m" 9 "/select" 9 "host.test" 9 "70") "1"))
           (blocks (f::blocks doc)) (target "gopher://host.test:70/1/select"))
      (run-check "Menu artwork spans info rows, preserves independent real links"
        (and (= 2 (length blocks)) (equal (format nil "TOP~%   bottom") (second (first blocks)))
             (equal "+ Next" (second (second blocks))) (equal target (third (second blocks)))))
      (run-check "Saved color art round-trips through the on-disk shelf with link identity"
        (f::persist (f::make-shelf :saved (list doc)))
        (let* ((copy (first (f::shelf-saved (f::restore-shelf))))
               (saved (f::blocks copy)))
          (and (equal (f::plain-text copy) (f::plain-text doc))
               (= 2 (f::art-pen-fg (pen (fourth (first saved)) 0)))
               (equal target (third (second saved)))))))))

(defun art-screen (s win app narrow)
  (let ((doc (find "sample:chate" (f::examples app) :key #'f:document-url :test #'equal)))
    (labels ((node (id) (f::widget app id))
             (bar (id index)
               (generix.ui::%select-segment-index (node id) index)
               (pump s))
             (strip () (find-if (lambda (w) (typep w 'f::gopher-strip)) (ui-children (node :article))))
             (grid () (if (strip) (first (ui-children (strip)))
                          (find-if (lambda (w) (typep w 'f::gopher-grid)) (ui-children (node :article))))))
      (f::open-row app doc) (pump s)
      (run-check "Sample Gopher art fits the reader without a network request"
        (and (grid) (not (f::active app)) (node :gopher-display)
             (<= (* 80 (f::grid-cw (grid))) (generix.ui::viewport-width (node :scroll)))))
      (capture s (if narrow "ansi-narrow" "ansi"))
      (idle-check s win)
      (when (and (not narrow) (uiop:getenvp "GENERIX_FOLIO_THEMES"))
        (dolist (theme '(:motif-parchment :motif-crimson :litho-charcoal))
          (generix.theme:switch-theme theme) (capture s (format nil "ansi-~(~a~)" theme)))
        (generix.theme:switch-theme :litho-stone) (pump s))
      (bar :gopher-width 1)
      (when narrow
        (ui-scroll-to (strip) :x 90) (pump s)
        (run-check "Panning moves the fixed grid and leaves the page and its links in place"
          (and (f::grid-fixed-p (grid)) (plusp (ui-scroll-x (strip)))
               (zerop (ui-scroll-x (node :scroll)))
               (= (ui-h (grid)) (generix.ui::viewport-height (strip)))))
        (capture s "ansi-pan"))
      (bar :gopher-width 0)
      (bar :gopher-display 1)
      (run-check "Plain mode retains the cell grid and resets horizontal scrolling"
        (and (null (strip)) (f::grid-plain-p (grid)) (zerop (ui-scroll-x (node :scroll)))))
      (unless narrow (capture s "ansi-plain"))
      (bar :gopher-display 2)
      (run-check "Escapes is a local source view with no width toggle"
        (and (null (grid)) (null (node :gopher-width)) (eq :escapes (f::art-mode app))))
      (unless narrow (capture s "ansi-escapes"))
      (bar :gopher-display 0)
      (f::draw-page app t) (pump s)
      (run-check "Link hints survive the display changes"
        (equal (f::hints app) '("sample:ridge" "sample:map"))))))
