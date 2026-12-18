;;;; Standalone: sbcl --noinform --non-interactive --load tests/test-wave-g1a.lisp
(load (merge-pathnames "test-helpers.lisp" *load-truename*))
(asdf:load-asd (truename (merge-pathnames "../generix.asd" *load-truename*)))
(asdf:load-system :generix)

(defpackage #:generix.test-g1a
  (:use #:cl #:generix.hal #:generix.canvas #:generix.test-helpers))
(in-package #:generix.test-g1a)

(defparameter *script* *load-truename*)
(defparameter *root* (asdf:system-source-directory :generix))
(defparameter *symbols*
  "▸▾◂▴▶▼◀▲×÷±•·…—–λ≡⊞⊟●○◆◇■□✓✔✗✕←→↑↓↔↕↩⇒⌘⌥⇧⌃⊕⊗⊢⊣─│┌┐└┘├┤┬┴┼═║╔╗╚╝╠╣╦╩╬«»‹›°∞≠≤≥≈★☆☀☾🔊🔇½éΔ‘’“”Ⅱ↗↳↻−▌▪◈◦☐☑♫✦✳⟳⬇－�")

(defun tap-tests (library)
  (load-hal-library (merge-pathnames library *root*))
  (let ((backend (make-c-hal-backend :headless-p t :width 64 :height 64)))
    (unwind-protect
         (progn
           (run-check "Tap defaults to enabled before input discovery"
             (= 1 (backend-get-touchpad-tap backend)))
           (run-check "Policy can be set before startup"
             (zerop (backend-set-touchpad-tap backend 0)))
           (backend-start backend)
           (unwind-protect
                (run-check "Running backend remembers pre-start policy and accepts live changes"
                  (and (= 0 (backend-get-touchpad-tap backend))
                       (zerop (backend-set-touchpad-tap backend t))
                       (= 1 (backend-get-touchpad-tap backend))
                       (zerop (backend-set-touchpad-tap backend nil))
                       (= 0 (backend-get-touchpad-tap backend))
                       (zerop (backend-set-touchpad-tap backend 1))
                       (= 1 (backend-get-touchpad-tap backend))))
             (backend-stop backend)))
      (destroy-c-hal-backend backend))))

(defun source-symbols ()
  (let ((found (coerce *symbols* 'list)))
    (dolist (pattern '("lisp/**/*.lisp" "apps/**/*.lisp"))
      (let ((files (directory (merge-pathnames pattern *root*))))
        (assert files)
        (dolist (file files)
          (with-open-file (in file :external-format :utf-8)
            (loop for ch = (read-char in nil) while ch
                  when (> (char-code ch) 127) do (pushnew ch found))))))
    (sort found #'char<)))

(defun write-strike (path size &optional fallback)
  ;; M fixes the primary cell advance. The only other primary glyph is '?'.
  ;; The optional second face provides a distinctive one-pixel lambda.
  (with-open-file (s path :direction :output :if-exists :supersede)
    (format s "STARTFONT 2.1~%FONT -Generix-Test-Medium-R-Normal--~D-~D-72-72-C-~D-ISO10646-1~%"
            size (* size 10) (* size 10))
    (format s "SIZE ~D 72 72~%FONTBOUNDINGBOX ~D ~D 0 0~%STARTPROPERTIES 5~%" size size size)
    (format s "FONT_ASCENT ~D~%FONT_DESCENT 0~%PIXEL_SIZE ~D~%CHARSET_REGISTRY \"ISO10646\"~%CHARSET_ENCODING \"1\"~%ENDPROPERTIES~%" size size)
    (flet ((glyph (name code advance bitmap)
             (format s "STARTCHAR ~A~%ENCODING ~D~%SWIDTH 1000 0~%DWIDTH ~D 0~%BBX 8 ~D 0 0~%BITMAP~%"
                     name code advance (length bitmap))
             (dolist (row bitmap) (write-line row s))
             (write-line "ENDCHAR" s)))
      (write-line (if fallback "CHARS 1" "CHARS 2") s)
      (if fallback
          (glyph "lambda" 955 3 '("80"))
          (progn (glyph "question" 63 size '("3C" "42" "02" "04" "08" "00" "08"))
                 (glyph "M" 77 size '("42" "66" "5A" "42"))))
      (write-line "ENDFONT" s))))

(defun ink (canvas text)
  (canvas-clear canvas 0)
  (canvas-draw-text canvas text 0 0 #xffffffff)
  (let ((bits (make-array (* (canvas-width canvas) (canvas-height canvas)) :element-type 'bit)))
    (dotimes (i (length bits) bits)
      (setf (bit bits i) (if (zerop (sb-sys:sap-ref-32 (canvas-sap canvas) (* 4 i))) 0 1)))))

(defun paint-repeatedly (canvas text)
  (dotimes (i 4096)
    (canvas-draw-text canvas text 0 0 #xffffffff)))

(defun font-tests (dir)
  (assert (generix.canvas::load-font-library (merge-pathnames "build/libgenerix_font.so" *root*)))
  (let ((primary (merge-pathnames "primary.bdf" dir))
        (fallback (merge-pathnames "secondary.bdf" dir)))
    (dolist (size '(8 16))
      (write-strike primary size)
      (write-strike fallback size t)
      (let* ((f (generix.canvas::%open-ft-checked (namestring primary) size))
             (generix.canvas::*font-regular* f)
             (canvas (make-rgba-canvas size size)))
        (unwind-protect
             (progn
               (assert f)
               (let ((question (ink canvas "?")) (replacement (ink canvas "�")))
                 (assert (and (find 1 question) (find 1 replacement) (not (equalp question replacement))))
                 (dolist (ch (source-symbols))
                   (let ((pixels (ink canvas (string ch))))
                     (run-check (format nil "~D px U+~4,'0X ~A has exact coverage and visible ink" size (char-code ch) ch)
                       (and (= 1 (generix.canvas::%ft-has-glyph f (char-code ch)))
                            (find 1 pixels) (not (equalp pixels question))
                            (or (char= ch #\�) (not (equalp pixels replacement)))))))
                 (run-check "Unknown scalar draws replacement but reports no exact coverage"
                   (and (zerop (generix.canvas::%ft-has-glyph f #x10ffff))
                        (equalp replacement (ink canvas (string (code-char #x10ffff)))))))
               (run-check "Braille has 256 distinct patterns including blank"
                 (let ((seen (make-hash-table :test 'equalp)))
                   (loop for cp from #x2800 to #x28ff
                         always (let ((pixels (ink canvas (string (code-char cp)))))
                                  (and (= 1 (generix.canvas::%ft-has-glyph f cp))
                                       (eql (= cp #x2800) (null (find 1 pixels)))
                                       (not (gethash pixels seen))
                                       (setf (gethash pixels seen) t))))))
               (run-check "Box strokes traverse the full cell at both strike sizes"
                 (let ((horizontal (ink canvas "─")) (vertical (ink canvas "│")))
                   (loop for i below size always
                     (and (= 1 (bit horizontal (+ (* (floor (* 3 size) 8) size) i)))
                          (= 1 (bit vertical (+ (* i size) (floor (* 3 size) 8))))))))
               (let* ((text "λ▸┌─┐🔊")
                      (base (coerce "M?" 'simple-base-string))
                      (slice (make-array 2 :element-type 'character :displaced-to text
                                          :displaced-index-offset 1)))
                 (run-check "Displaced string paints from its own start"
                   (equalp (ink canvas slice) (ink canvas "▸┌")))
                 (dolist (label (list text base slice))
                   (paint-repeatedly canvas label)
                   (let ((before (sb-ext:get-bytes-consed)))
                     (paint-repeatedly canvas label)
                     (let ((bytes (- (sb-ext:get-bytes-consed) before)))
                       (record-check (format nil "4096 draws of ~S allocate zero Lisp bytes" label)
                                     (zerop bytes) bytes)))))
               (run-check "Registering a fallback face supersedes the cached built-in lambda"
                 (and (= size (measure-text "λ"))
                      (plusp (generix.canvas::%ft-add-fallback f (namestring fallback)))
                      (= 3 (measure-text "λ"))
                      (= 1 (count 1 (ink canvas "λ"))))))
          (destroy-rgba-canvas canvas)
          (when f (generix.canvas::%ft-close f)))))))

(if (member :g1a-wlroots *features*)
    (with-checks ("G1-A headless wlroots tap policy")
      (tap-tests "build/libhal_wlroots.so"))
    (with-checks ("G1-A")
      (with-temp-dir (dir "generix-g1a-")
        ;; Separate SBCL images keep identical mock and wlroots ABI names isolated.
        (run-check "Headless wlroots tap contract"
          (uiop:run-program (list "env" (format nil "XDG_RUNTIME_DIR=~A" (namestring dir))
                                  "sbcl" "--noinform" "--non-interactive" "--eval"
                                  "(pushnew :g1a-wlroots *features*)" "--load" (namestring *script*))
                            :output *standard-output* :error-output *error-output*)
          t)
        (tap-tests "build/libhal_mock.so")
        (font-tests dir))))
