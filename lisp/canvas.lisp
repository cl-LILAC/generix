(in-package #:generix.canvas)

;;; ---------------------------------------------------------------------------
;;; Optional FreeType2 Anti-Aliased Font Helper (build/libgenerix_font.so)
;;; Renders directly into premultiplied BGRA8888 (zero-swizzle HAL fast path!)
;;; ---------------------------------------------------------------------------

(sb-alien:define-alien-routine ("generix_font_open" %ft-open)
    sb-sys:system-area-pointer
  (path sb-alien:c-string)
  (px-size sb-alien:int))

(sb-alien:define-alien-routine ("generix_font_close" %ft-close)
    sb-alien:void
  (font sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("generix_font_add_fallback" %ft-add-fallback)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (path sb-alien:c-string))

(sb-alien:define-alien-routine ("generix_font_has_glyph" %ft-has-glyph) sb-alien:int
  (font sb-sys:system-area-pointer) (codepoint (sb-alien:unsigned 32)))

(declaim (inline %ft-metrics))
(sb-alien:define-alien-routine ("generix_font_metrics" %ft-metrics) sb-alien:void
  (font sb-sys:system-area-pointer)
  (out-cell-w (* sb-alien:int))
  (out-cell-h (* sb-alien:int))
  (out-ascender (* sb-alien:int)))

(sb-alien:define-alien-routine ("generix_font_measure_ascii" %ft-measure)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (text (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("generix_font_draw_ascii_bgra" %ft-draw-bgra)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (bgra-buf sb-sys:system-area-pointer)
  (buf-w sb-alien:int)
  (buf-h sb-alien:int)
  (x sb-alien:int)
  (y sb-alien:int)
  (rgba-u32 (sb-alien:unsigned 32))
  (text (sb-alien:c-string :external-format :utf-8)))

(sb-alien:define-alien-routine ("generix_font_draw_clipped" %ft-draw-clipped)
    sb-alien:int
  (font sb-sys:system-area-pointer)
  (bgra-buf sb-sys:system-area-pointer)
  (buf-w sb-alien:int)
  (buf-h sb-alien:int)
  (x sb-alien:int)
  (y sb-alien:int)
  (rgba-u32 (sb-alien:unsigned 32))
  (text (sb-alien:c-string :external-format :utf-8))
  (x0 sb-alien:int) (y0 sb-alien:int) (x1 sb-alien:int) (y1 sb-alien:int))

;; Inline the alien call so the pinned data pointer stays in a register.
(declaim (inline %ft-draw-cells))
(sb-alien:define-alien-routine ("generix_font_draw_cells" %ft-draw-cells) sb-alien:int
  (font sb-sys:system-area-pointer) (buf sb-sys:system-area-pointer)
  (w sb-alien:int) (h sb-alien:int) (x sb-alien:int) (y sb-alien:int)
  (color (sb-alien:unsigned 32)) (text sb-sys:system-area-pointer)
  (length sb-alien:size-t) (unit sb-alien:int)
  (x0 sb-alien:int) (y0 sb-alien:int) (x1 sb-alien:int) (y1 sb-alien:int))

(defvar *font-cells-available* :unknown)

(defun %font-cells-available-p ()
  (when (eq *font-cells-available* :unknown)
    (setf *font-cells-available*
          (not (null (sb-sys:find-foreign-symbol-address "generix_font_draw_cells")))))
  *font-cells-available*)

(defvar *font-lib-loaded* nil)
(defvar *font-regular* nil)
(defvar *font-large* nil)
(defvar *font-mono-bold* nil)
(defvar *font-mono-small* nil)
(defvar *font-ui-regular* nil)
(defvar *font-ui-bold* nil)
(defvar *font-ui-small* nil)
(defvar *ui-font-use-mono-p* nil)
(defvar *ui-font-size* 13
  "Base pixel size for :UI / :UI-BOLD / :UI-SMALL fonts (clamped 9..22).")
(defvar *mono-font-path* nil)
(defvar *mono-bold-font-path* nil)
(defvar *ui-font-path* nil)
(defvar *ui-bold-font-path* nil)
(defvar *font-fallbacks* nil)
(defvar *mono-fonts-by-size* (make-hash-table :test #'eql))
(defvar *mono-bold-fonts-by-size* (make-hash-table :test #'eql))
(defvar *ui-fonts-by-size* (make-hash-table :test #'eql))
(defvar *ui-bold-fonts-by-size* (make-hash-table :test #'eql))
(defvar *scaled-fonts* (make-hash-table :test #'eql)
  "Cache of HiDPI-scaled FreeType handles keyed by (logior (ash kind-code 16) phys-px).")
(defvar *font-sap-info* (make-hash-table :test #'eql)
  "Reverse map from base FreeType handle address to (logior (ash kind-code 16) base-px).")
(defvar *font-metrics-available* :unknown)

(defun %record-font-sap-info (handle kind-code px)
  (when (and handle (sb-sys:system-area-pointer-p handle)
             (not (sb-sys:sap= handle (sb-sys:int-sap 0))))
    (setf (gethash (sb-sys:sap-int handle) *font-sap-info*)
          (logior (ash kind-code 16) (logand px #xFFFF))))
  handle)

(defun %font-metrics-available-p ()
  (when (eq *font-metrics-available* :unknown)
    (setf *font-metrics-available*
          (not (null (sb-sys:find-foreign-symbol-address "generix_font_metrics")))))
  *font-metrics-available*)

(defparameter *candidate-mono-fonts*
  '(;; Arch / CachyOS
    "/usr/share/fonts/TTF/Hack-Regular.ttf"
    "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
    "/usr/share/fonts/TTF/MesloLGLNerdFontMono-Regular.ttf"
    "/usr/share/fonts/TTF/JetBrainsMono-Regular.ttf"
    ;; Fedora / Bazzite
    "/usr/share/fonts/source-foundry-hack-fonts/Hack-Regular.ttf"
    "/usr/share/fonts/dejavu-sans-mono-fonts/DejaVuSansMono.ttf"
    "/usr/share/fonts/google-noto/NotoSansMono-Regular.ttf"
    "/usr/share/fonts/jetbrains-mono-fonts/JetBrainsMono-Regular.ttf"
    ;; Debian / Ubuntu
    "/usr/share/fonts/truetype/hack/Hack-Regular.ttf"
    "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
    "/usr/share/fonts/truetype/noto/NotoSansMono-Regular.ttf"))

(defparameter *candidate-mono-bold-fonts*
  '(;; Arch / CachyOS
    "/usr/share/fonts/TTF/Hack-Bold.ttf"
    "/usr/share/fonts/TTF/DejaVuSansMono-Bold.ttf"
    ;; Fedora / Bazzite
    "/usr/share/fonts/source-foundry-hack-fonts/Hack-Bold.ttf"
    "/usr/share/fonts/dejavu-sans-mono-fonts/DejaVuSansMono-Bold.ttf"
    "/usr/share/fonts/google-noto/NotoSansMono-Bold.ttf"
    ;; Debian / Ubuntu
    "/usr/share/fonts/truetype/hack/Hack-Bold.ttf"
    "/usr/share/fonts/truetype/dejavu/DejaVuSansMono-Bold.ttf"
    "/usr/share/fonts/truetype/noto/NotoSansMono-Bold.ttf"))

(defparameter *candidate-ui-fonts*
  '(;; Arch / CachyOS
    "/usr/share/fonts/TTF/DejaVuSans.ttf"
    "/usr/share/fonts/TTF/LiberationSans-Regular.ttf"
    "/usr/share/fonts/TTF/NotoSans-Regular.ttf"
    ;; Fedora / Bazzite
    "/usr/share/fonts/dejavu-sans-fonts/DejaVuSans.ttf"
    "/usr/share/fonts/liberation-sans-fonts/LiberationSans-Regular.ttf"
    "/usr/share/fonts/google-noto/NotoSans-Regular.ttf"
    ;; Debian / Ubuntu
    "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
    "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf"
    "/usr/share/fonts/truetype/noto/NotoSans-Regular.ttf"))

(defparameter *candidate-ui-bold-fonts*
  '(;; Arch / CachyOS
    "/usr/share/fonts/TTF/DejaVuSans-Bold.ttf"
    "/usr/share/fonts/TTF/LiberationSans-Bold.ttf"
    "/usr/share/fonts/TTF/NotoSans-Bold.ttf"
    ;; Fedora / Bazzite
    "/usr/share/fonts/dejavu-sans-fonts/DejaVuSans-Bold.ttf"
    "/usr/share/fonts/liberation-sans-fonts/LiberationSans-Bold.ttf"
    "/usr/share/fonts/google-noto/NotoSans-Bold.ttf"
    ;; Debian / Ubuntu
    "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"
    "/usr/share/fonts/truetype/liberation/LiberationSans-Bold.ttf"
    "/usr/share/fonts/truetype/noto/NotoSans-Bold.ttf"))

(defun %fc-match-font (pattern &optional exact-family)
  "Resolve PATTERN, optionally rejecting Fontconfig's substitute for an absent family."
  (ignore-errors
    (let* ((out (with-output-to-string (stream)
                  (sb-ext:run-program "fc-match"
                    (list "-f" (format nil "%{family}~%%{file}") pattern)
                    :search t :wait t :output stream :error nil)))
           (separator (position #\Newline out)))
      (when (and separator
                 (or (null exact-family)
                     (member exact-family (uiop:split-string (subseq out 0 separator) :separator '(#\,))
                             :test #'string-equal)))
        (let ((path (uiop:parse-native-namestring (subseq out (1+ separator)))))
          (when (probe-file path) (uiop:native-namestring path)))))))

(defun %generix-font-candidates (filename)
  "Return ordered candidate paths for a bespoke Generix CADR font FILENAME."
  (let* ((env-dir (uiop:getenv "GENERIX_FONT_DIR"))
         (home (user-homedir-pathname))
         (paths nil))
    (flet ((add (p) (when p (push (uiop:native-namestring p) paths))))
      (when (and env-dir (plusp (length env-dir)))
        (let ((dir (uiop:ensure-directory-pathname env-dir)))
          (add (merge-pathnames filename dir))
          (add (merge-pathnames (format nil "TTF/~A" filename) dir))
          (add (merge-pathnames (format nil "dist/TTF/~A" filename) dir))))
      (add (merge-pathnames (format nil ".local/share/fonts/generix-font/~A" filename) home))
      (add (format nil "/usr/local/share/fonts/generix-font/~A" filename))
      (add (format nil "/usr/share/fonts/generix-font/~A" filename))
      (add (format nil "../generix-font/dist/TTF/~A" filename))
      (add (merge-pathnames (format nil "Repos/lilac/generix-font/dist/TTF/~A" filename) home))
      (add (merge-pathnames (format nil "Repos/cl-lilac/generix-font/dist/TTF/~A" filename) home)))
    (nreverse paths)))

(defun %find-font-path (candidates fc-patterns &optional preferred-files preferred-fc-pairs)
  "Find the first existing font path: PREFERRED-FILES, exact PREFERRED-FC-PAIRS,
CANDIDATES, then Fontconfig FC-PATTERNS."
  (or (find-if #'probe-file preferred-files)
      (loop for (pat . exact) in preferred-fc-pairs
            for hit = (%fc-match-font pat exact)
            when hit return hit)
      (find-if #'probe-file candidates)
      (loop for pat in fc-patterns
            for hit = (%fc-match-font pat)
            when hit return hit)))

(defparameter *fallback-fonts*
  '(("DejaVu Sans Mono" "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
                        "/usr/share/fonts/dejavu-sans-mono-fonts/DejaVuSansMono.ttf"
                        "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf")
    ("Noto Sans Symbols 2" "/usr/share/fonts/noto/NotoSansSymbols2-Regular.ttf"
                           "/usr/share/fonts/google-noto/NotoSansSymbols2-Regular.ttf"
                           "/usr/share/fonts/google-noto-sans-symbols-2-fonts/NotoSansSymbols2-Regular.ttf"
                           "/usr/share/fonts/truetype/noto/NotoSansSymbols2-Regular.ttf")
    ("Noto Sans Symbols" "/usr/share/fonts/google-noto-sans-symbols-fonts/NotoSansSymbols-Regular.ttf"
                         "/usr/share/fonts/google-noto-sans-symbols-fonts/NotoSansSymbols[wght].ttf")
    ("Symbols Nerd Font Mono" "/usr/share/fonts/TTF/SymbolsNerdFontMono-Regular.ttf")
    ("Symbols Nerd Font" "/usr/share/fonts/TTF/SymbolsNerdFont-Regular.ttf")
    ("Noto Sans Mono" "/usr/share/fonts/noto/NotoSansMono-Regular.ttf"
                      "/usr/share/fonts/google-noto/NotoSansMono-Regular.ttf"
                      "/usr/share/fonts/truetype/noto/NotoSansMono-Regular.ttf")
    ("JetBrains Mono" "/usr/share/fonts/jetbrains-mono-fonts/JetBrainsMono-Regular.ttf")
    ("Cantarell" "/usr/share/fonts/abattis-cantarell-fonts/Cantarell-Regular.otf"
                 "/usr/share/fonts/abattis-cantarell-fonts/Cantarell-VF.otf")
    ("Liberation Sans" "/usr/share/fonts/liberation-sans-fonts/LiberationSans-Regular.ttf")
    ;; Also covers Braille on minimal installations without Symbols2.
    ("DejaVu Sans" "/usr/share/fonts/TTF/DejaVuSans.ttf"
                   "/usr/share/fonts/dejavu-sans-fonts/DejaVuSans.ttf"
                   "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf")))

(defun %installed-fallbacks ()
  (remove-duplicates
   (loop for (family . paths) in *fallback-fonts*
         for path = (or (find-if #'probe-file paths :key #'uiop:parse-native-namestring)
                        (%fc-match-font family family))
         when path collect (truename (uiop:parse-native-namestring path)))
   :test #'equal :from-end t))

(defvar *font-fallback-available* :unknown)

(defun %unicode-font-available-p ()
  (when (eq *font-fallback-available* :unknown)
    (setf *font-fallback-available*
          (not (null (sb-sys:find-foreign-symbol-address "generix_font_add_fallback")))))
  *font-fallback-available*)

(defun %font-text (text)
  ;; Old DSOs interpret individual bytes as glyphs. Preserve character counts
  ;; and caret positioning when reloading Lisp into such an image.
  (if (or (%unicode-font-available-p) (every (lambda (ch) (< (char-code ch) 128)) text))
      text
      (substitute-if #\? (lambda (ch) (>= (char-code ch) 128)) text)))

(defun %open-ft-checked (path px-size &optional fallbacks)
  (when path
    (let ((f (%ft-open path px-size)))
      (unless (sb-sys:sap= f (sb-sys:int-sap 0))
        (dolist (fallback fallbacks)
          (unless (equal (truename (uiop:parse-native-namestring path)) fallback)
            (%ft-add-fallback f (uiop:native-namestring fallback))))
        f))))

(defun load-font-library (&optional (path "build/libgenerix_font.so"))
  (handler-case
      (let ((truename (namestring (truename path))))
        (unless *font-lib-loaded*
          (sb-alien:load-shared-object truename :dont-save t)
          ;; An early text probe can run before the font library is mapped.
          ;; Check the loaded library before choosing the ASCII fallback.
          (setf *font-fallback-available* :unknown
                *font-lib-loaded* t))
        t)
    (error () nil)))

(defun ensure-fonts-loaded (&optional (lib-path "build/libgenerix_font.so"))
  "Ensure the FreeType2 font library and Generix font faces are loaded, preferring Generix CADR."
  (when (and (not *font-regular*) (load-font-library lib-path))
    (let ((fallbacks
            ;; A running image may still have the original ASCII-only DSO.
            (when (%unicode-font-available-p) (%installed-fallbacks)))
          (mono      (%find-font-path *candidate-mono-fonts*
                                      '("Hack:style=Regular" "DejaVu Sans Mono:style=Regular"
                                        "monospace:style=Regular" "monospace")
                                      (%generix-font-candidates "GenerixCADRMono-Regular.ttf")
                                      '(("Generix CADR Mono:style=Regular" . "Generix CADR Mono"))))
          (mono-bold (%find-font-path *candidate-mono-bold-fonts*
                                      '("Hack:style=Bold" "DejaVu Sans Mono:style=Bold"
                                        "monospace:style=Bold")
                                      (%generix-font-candidates "GenerixCADRMono-Bold.ttf")
                                      '(("Generix CADR Mono:style=Bold" . "Generix CADR Mono"))))
          (ui        (%find-font-path *candidate-ui-fonts*
                                      '("DejaVu Sans:style=Regular" "Liberation Sans:style=Regular"
                                        "Noto Sans:style=Regular" "sans-serif:style=Regular"
                                        "sans-serif")
                                      (%generix-font-candidates "GenerixCADRUI-Regular.ttf")
                                      '(("Generix CADR UI:style=Regular" . "Generix CADR UI"))))
          (ui-bold   (%find-font-path *candidate-ui-bold-fonts*
                                      '("DejaVu Sans:style=Bold" "Liberation Sans:style=Bold"
                                        "Noto Sans:style=Bold" "sans-serif:style=Bold")
                                      (%generix-font-candidates "GenerixCADRUI-Bold.ttf")
                                      '(("Generix CADR UI:style=Bold" . "Generix CADR UI")))))
      (setf *mono-font-path* mono
            *mono-bold-font-path* mono-bold
            *ui-font-path* ui
            *ui-bold-font-path* ui-bold
            *font-fallbacks* fallbacks)
      (when mono
        (setf *font-regular*    (%open-ft-checked mono 13 fallbacks)
              *font-large*      (%open-ft-checked mono 15 fallbacks)
              *font-mono-small* (%open-ft-checked mono 11 fallbacks))
        (when *font-regular*
          (setf (gethash 13 *mono-fonts-by-size*) *font-regular*)
          (%record-font-sap-info *font-regular* 0 13))
        (when *font-large*
          (setf (gethash 15 *mono-fonts-by-size*) *font-large*)
          (%record-font-sap-info *font-large* 0 15))
        (when *font-mono-small*
          (setf (gethash 11 *mono-fonts-by-size*) *font-mono-small*)
          (%record-font-sap-info *font-mono-small* 0 11)))
      (setf *font-mono-bold*  (or (%open-ft-checked mono-bold 13 fallbacks) *font-regular*)
            *font-ui-regular* (or (%open-ft-checked ui 13 fallbacks) *font-regular*)
            *font-ui-bold*    (or (%open-ft-checked ui-bold 13 fallbacks) *font-mono-bold* *font-regular*)
            *font-ui-small*   (or (%open-ft-checked ui 11 fallbacks) *font-mono-small* *font-regular*))
      (when *font-mono-bold*
        (setf (gethash 13 *mono-bold-fonts-by-size*) *font-mono-bold*)
        (unless (eq *font-mono-bold* *font-regular*)
          (%record-font-sap-info *font-mono-bold* 1 13)))
      (when *font-ui-regular*
        (setf (gethash 13 *ui-fonts-by-size*) *font-ui-regular*)
        (unless (eq *font-ui-regular* *font-regular*)
          (%record-font-sap-info *font-ui-regular* 2 13)))
      (when *font-ui-small*
        (setf (gethash 11 *ui-fonts-by-size*) *font-ui-small*)
        (unless (or (eq *font-ui-small* *font-mono-small*) (eq *font-ui-small* *font-regular*))
          (%record-font-sap-info *font-ui-small* 2 11)))
      (when *font-ui-bold*
        (setf (gethash 13 *ui-bold-fonts-by-size*) *font-ui-bold*)
        (unless (or (eq *font-ui-bold* *font-mono-bold*) (eq *font-ui-bold* *font-regular*))
          (%record-font-sap-info *font-ui-bold* 3 13)))))
  (not (null *font-regular*)))

(defun active-font-paths ()
  "Return a plist of the resolved font file paths currently active in Generix."
  (list :mono *mono-font-path*
        :mono-bold *mono-bold-font-path*
        :ui *ui-font-path*
        :ui-bold *ui-bold-font-path*))

(defun reload-fonts (&optional (lib-path "build/libgenerix_font.so"))
  "Close all cached FreeType handles and re-resolve Generix fonts live without restarting."
  (let ((seen (make-hash-table :test #'eql)))
    (flet ((close-once (sap)
             (when (and sap (sb-sys:system-area-pointer-p sap)
                        (not (sb-sys:sap= sap (sb-sys:int-sap 0))))
               (let ((addr (sb-sys:sap-int sap)))
                 (unless (gethash addr seen)
                   (setf (gethash addr seen) t)
                   (%ft-close sap))))))
      (maphash (lambda (k v) (declare (ignore k)) (close-once v)) *mono-fonts-by-size*)
      (maphash (lambda (k v) (declare (ignore k)) (close-once v)) *mono-bold-fonts-by-size*)
      (maphash (lambda (k v) (declare (ignore k)) (close-once v)) *ui-fonts-by-size*)
      (maphash (lambda (k v) (declare (ignore k)) (close-once v)) *ui-bold-fonts-by-size*)
      (maphash (lambda (k v) (declare (ignore k)) (close-once v)) *scaled-fonts*)
      (dolist (f (list *font-regular* *font-large* *font-mono-bold* *font-mono-small*
                       *font-ui-regular* *font-ui-bold* *font-ui-small*))
        (close-once f))))
  (clrhash *mono-fonts-by-size*)
  (clrhash *mono-bold-fonts-by-size*)
  (clrhash *ui-fonts-by-size*)
  (clrhash *ui-bold-fonts-by-size*)
  (clrhash *scaled-fonts*)
  (clrhash *font-sap-info*)
  (setf *font-regular* nil
        *font-large* nil
        *font-mono-bold* nil
        *font-mono-small* nil
        *font-ui-regular* nil
        *font-ui-bold* nil
        *font-ui-small* nil
        *mono-font-path* nil
        *mono-bold-font-path* nil
        *ui-font-path* nil
        *ui-bold-font-path* nil
        *font-fallbacks* nil)
  (ensure-fonts-loaded lib-path))

(defun mono-font-handle (px-size &key bold-p)
  "Return a cached FreeType monospace font handle at PX-SIZE (clamped 8..36), or NIL if unavailable."
  (let* ((px (max 8 (min 36 (round px-size))))
         (table (if bold-p *mono-bold-fonts-by-size* *mono-fonts-by-size*)))
    (or (gethash px table)
        (when *font-lib-loaded*
          (let* ((path (if bold-p (or *mono-bold-font-path* *mono-font-path*) *mono-font-path*))
                 (handle (and path (%open-ft-checked path px *font-fallbacks*))))
            (when handle
              (setf (gethash px table) handle)
              (%record-font-sap-info handle (if bold-p 1 0) px)
              handle)))
        (if bold-p (or *font-mono-bold* *font-regular*) *font-regular*))))

(defun ui-font-handle (px-size &key bold-p)
  "Return a cached FreeType UI font handle at PX-SIZE (clamped 8..36), or NIL if unavailable."
  (if *ui-font-use-mono-p*
      (mono-font-handle px-size :bold-p bold-p)
      (let* ((px (max 8 (min 36 (round px-size))))
             (table (if bold-p *ui-bold-fonts-by-size* *ui-fonts-by-size*)))
        (or (gethash px table)
            (when *font-lib-loaded*
              (let* ((path (if bold-p
                               (or *ui-bold-font-path* *ui-font-path* *mono-bold-font-path* *mono-font-path*)
                               (or *ui-font-path* *mono-font-path*)))
                     (handle (and path (%open-ft-checked path px *font-fallbacks*))))
                (when handle
                  (setf (gethash px table) handle)
                  (%record-font-sap-info handle (if bold-p 3 2) px)
                  handle)))
            (if bold-p (or *font-ui-bold* *font-mono-bold* *font-regular*)
                (or *font-ui-regular* *font-regular*))))))

(defun set-ui-font-size (px-size)
  "Set the global UI chrome font pixel size (clamped 9..22) and return the clamped value."
  (setf *ui-font-size* (max 9 (min 22 (round px-size)))))

;;; ---------------------------------------------------------------------------
;;; Off-Heap Premultiplied BGRA8888 Canvas (Zero GC heap, Zero C swizzle!)
;;; ---------------------------------------------------------------------------

(defconstant +canvas-scale-fp-one+ 65536
  "16.16 fixed-point identity backing scale factor (1.0x).")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+canvas-scale-fp-one+
            canvas-pixel-width canvas-pixel-height canvas-stride
            canvas-scale-fp canvas-scale-px scaled-font-handle)))

(defstruct (rgba-canvas (:constructor %make-rgba-canvas)
                        (:conc-name canvas-))
  (width 0 :type (unsigned-byte 32))
  (height 0 :type (unsigned-byte 32))
  (alien nil)
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer))

;; Keep RGBA-CANVAS struct layout unchanged for live reload safety; store HiDPI
;; backing metadata externally ONLY for canvases with scale-fp > 65536 (0 B at 1x).
(defstruct (canvas-hidpi-meta (:conc-name chm-))
  (logical-w 0 :type (unsigned-byte 32))
  (logical-h 0 :type (unsigned-byte 32))
  (pixel-width 0 :type (unsigned-byte 32))
  (pixel-height 0 :type (unsigned-byte 32))
  (scale-fp 65536 :type (unsigned-byte 32)))

(defvar *canvas-hidpi-meta* (make-hash-table :test #'eq :weakness :key :synchronized t)
  "Weak-key map from HiDPI RGBA-CANVAS (scale-fp > 65536) to CANVAS-HIDPI-META.")
(defvar *canvas-hidpi-by-sap* (make-hash-table :test #'eql :synchronized t)
  "Secondary map from HiDPI canvas SAP address to CANVAS-HIDPI-META for C-address callers.")
(defvar *canvas-gpu-dl* (make-hash-table :test #'eq :weakness :key :synchronized t)
  "Weak-key map from GPU-backed RGBA-CANVAS to its active GPU-DISPLAY-LIST recorder.")
(defvar *gpu-ui-fill-rect-hook* nil)
(defvar *gpu-ui-machined-sheen-hook* nil)
(defvar *gpu-ui-drop-shadow-hook* nil)
(defvar *gpu-ui-disc-hook* nil)
(defvar *gpu-ui-line-hook* nil)
(defvar *gpu-ui-text-hook* nil)
(defvar *gpu-ui-blit-hook* nil)
(defvar *gpu-ui-sprite-hook* nil)
(defvar *gpu-ui-destroy-canvas-hook* nil)

(declaim (inline %sap-memcpy))
(defun %sap-memcpy (dst src nbytes)
  "Zero-allocation C memcpy between raw SAP pointers."
  (declare (type sb-sys:system-area-pointer dst src)
           (type fixnum nbytes)
           (optimize (speed 3) (safety 0)))
  (when (plusp nbytes)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "memcpy"
                            (function sb-sys:system-area-pointer
                                      sb-sys:system-area-pointer
                                      sb-sys:system-area-pointer
                                      sb-alien:size-t))
     dst src nbytes))
  (values))

(declaim (inline %canvas-gpu-dl))
(defun %canvas-gpu-dl (canvas)
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((ht *canvas-gpu-dl*))
    (unless (zerop (hash-table-count ht))
      (gethash canvas ht))))

(defun attach-canvas-gpu-dl (canvas dl)
  "Attach GPU display-list recorder DL to CANVAS (or detach when DL is NIL)."
  (if dl
      (setf (gethash canvas *canvas-gpu-dl*) dl)
      (remhash canvas *canvas-gpu-dl*))
  dl)

(declaim (inline canvas-scale-px %scale-canvas-dim %canvas-hidpi-meta %lookup-hidpi-meta-by-sap
                 canvas-pixel-width canvas-pixel-height canvas-stride canvas-scale-fp))

(defun canvas-scale-px (v scale-fp)
  "Scale signed logical pixel coordinate or extent V by 16.16 SCALE-FP (identity at <= 1.0x, 0 B GC)."
  (declare (type fixnum v) (type (unsigned-byte 32) scale-fp)
           (optimize (speed 3) (safety 1)))
  (if (<= scale-fp +canvas-scale-fp-one+)
      v
      (the fixnum (values (round (the fixnum (* v (the fixnum scale-fp))) +canvas-scale-fp-one+)))))

(defun %scale-canvas-dim (px scale-fp)
  (declare (type fixnum px) (type (unsigned-byte 32) scale-fp)
           (optimize (speed 3) (safety 1)))
  (if (<= scale-fp +canvas-scale-fp-one+)
      px
      (max 1 (canvas-scale-px (max 1 px) scale-fp))))

(defun %canvas-hidpi-meta (canvas)
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((ht *canvas-hidpi-meta*))
    (unless (zerop (hash-table-count ht))
      (gethash canvas ht))))

(defun %lookup-hidpi-meta-by-sap (sap-int)
  (declare (type (unsigned-byte 64) sap-int) (optimize (speed 3) (safety 1)))
  (let ((ht *canvas-hidpi-by-sap*))
    (unless (zerop (hash-table-count ht))
      (gethash sap-int ht))))

(defun canvas-pixel-width (canvas)
  "Return CANVAS's physical backing buffer width in pixels (equals CANVAS-WIDTH at 1.0x)."
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((meta (%canvas-hidpi-meta canvas)))
    (if meta
        (chm-pixel-width (the canvas-hidpi-meta meta))
        (canvas-width canvas))))

(defun canvas-pixel-height (canvas)
  "Return CANVAS's physical backing buffer height in pixels (equals CANVAS-HEIGHT at 1.0x)."
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((meta (%canvas-hidpi-meta canvas)))
    (if meta
        (chm-pixel-height (the canvas-hidpi-meta meta))
        (canvas-height canvas))))

(defun canvas-stride (canvas)
  "Return CANVAS's physical row stride in bytes (4 * CANVAS-PIXEL-WIDTH)."
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (the fixnum (ash (the fixnum (canvas-pixel-width canvas)) 2)))

(defun canvas-scale-fp (canvas)
  "Return CANVAS's 16.16 fixed-point HiDPI scale factor (65536 = 1.0x)."
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((meta (%canvas-hidpi-meta canvas)))
    (if meta
        (chm-scale-fp (the canvas-hidpi-meta meta))
        +canvas-scale-fp-one+)))

(defun make-rgba-canvas (width height &key (scale-fp +canvas-scale-fp-one+))
  (let* ((sfp (if (and (integerp scale-fp) (> scale-fp +canvas-scale-fp-one+))
                  scale-fp
                  +canvas-scale-fp-one+))
         (pw (if (> sfp +canvas-scale-fp-one+) (%scale-canvas-dim width sfp) width))
         (ph (if (> sfp +canvas-scale-fp-one+) (%scale-canvas-dim height sfp) height))
         (nbytes (* pw ph 4))
         (alien (sb-alien:make-alien (sb-alien:unsigned 8) nbytes))
         (sap (sb-alien:alien-sap alien))
         (canvas (%make-rgba-canvas :width width
                                    :height height
                                    :alien alien
                                    :sap sap)))
    (when (> sfp +canvas-scale-fp-one+)
      (let ((meta (make-canvas-hidpi-meta :logical-w width
                                          :logical-h height
                                          :pixel-width pw
                                          :pixel-height ph
                                          :scale-fp sfp)))
        (setf (gethash canvas *canvas-hidpi-meta*) meta
              (gethash (sb-sys:sap-int sap) *canvas-hidpi-by-sap*) meta)))
    canvas))

(defun destroy-rgba-canvas (canvas)
  (when (canvas-alien canvas)
    (when *gpu-ui-destroy-canvas-hook*
      (funcall (the function *gpu-ui-destroy-canvas-hook*) canvas))
    (unless (zerop (hash-table-count *canvas-gpu-dl*))
      (remhash canvas *canvas-gpu-dl*))
    (unless (zerop (hash-table-count *canvas-hidpi-meta*))
      (remhash canvas *canvas-hidpi-meta*))
    (unless (zerop (hash-table-count *canvas-hidpi-by-sap*))
      (remhash (sb-sys:sap-int (canvas-sap canvas)) *canvas-hidpi-by-sap*))
    (sb-alien:free-alien (canvas-alien canvas))
    (setf (canvas-alien canvas) nil)))

(declaim (inline %rgba->premul-argb32))
(defun %rgba->premul-argb32 (rgba)
  (declare (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 0)))
  (let* ((r (ldb (byte 8 24) rgba))
         (g (ldb (byte 8 16) rgba))
         (b (ldb (byte 8 8) rgba))
         (a (ldb (byte 8 0) rgba))
         (pr (truncate (+ (* r a) 127) 255))
         (pg (truncate (+ (* g a) 127) 255))
         (pb (truncate (+ (* b a) 127) 255)))
    (logior (ash a 24) (ash pr 16) (ash pg 8) pb)))

(defvar *canvas-clips* nil)

(declaim (inline %clip-bounds %physical-clip-bounds))
(defun %clip-bounds (canvas)
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (let ((clips *canvas-clips*))
    (if (null clips)
        (values 0 0 (the fixnum (canvas-width canvas)) (the fixnum (canvas-height canvas)))
        (let ((clip (assoc canvas clips :test #'eq)))
          (if clip
              (let ((b (cdr clip)))
                (values (the fixnum (first b)) (the fixnum (second b))
                        (the fixnum (third b)) (the fixnum (fourth b))))
              (values 0 0 (the fixnum (canvas-width canvas)) (the fixnum (canvas-height canvas))))))))

(defun %physical-clip-bounds (canvas)
  "Return CANVAS's active half-open clip rectangle in physical backing pixels (0 B GC)."
  (declare (type rgba-canvas canvas) (optimize (speed 3) (safety 1)))
  (multiple-value-bind (left top right bottom) (%clip-bounds canvas)
    (declare (type fixnum left top right bottom))
    (let ((meta (%canvas-hidpi-meta canvas)))
      (if (null meta)
          (values left top right bottom)
          (let* ((m (the canvas-hidpi-meta meta))
                 (sfp (chm-scale-fp m))
                 (pw (the fixnum (chm-pixel-width m)))
                 (ph (the fixnum (chm-pixel-height m))))
            (values (max 0 (min pw (canvas-scale-px left sfp)))
                    (max 0 (min ph (canvas-scale-px top sfp)))
                    (max 0 (min pw (canvas-scale-px right sfp)))
                    (max 0 (min ph (canvas-scale-px bottom sfp)))))))))

(defun %call-with-clip (canvas x y w h function)
  (multiple-value-bind (left top right bottom) (%clip-bounds canvas)
    (let ((x0 (max x left)) (y0 (max y top))
          (x1 (min right (+ x w))) (y1 (min bottom (+ y h))))
      (when (and (< x0 x1) (< y0 y1))
        ;; Special bindings unwind automatically, including through THROW.
        (let ((*canvas-clips* (acons canvas (list x0 y0 x1 y1) *canvas-clips*)))
          (funcall function))))))

(defmacro with-canvas-clip ((canvas x y width height) &body body)
  "Paint within the intersection with CANVAS's enclosing half-open clip."
  `(%call-with-clip ,canvas ,x ,y ,width ,height (lambda () ,@body)))

(defun %fill-pixel-rows (sap stride x0 y0 x1 y1 pixel)
  "Fill a clipped rectangle in physical pixels. STRIDE counts pixels."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum stride x0 y0 x1 y1)
           (type (unsigned-byte 32) pixel)
           (optimize (speed 3) (safety 1)))
  (when (and (< x0 x1) (< y0 y1))
    (let ((pair (logior pixel (ash pixel 32)))
          (span (the fixnum (* 4 (- x1 x0)))))
      (declare (type (unsigned-byte 64) pair))
      (loop for y fixnum from y0 below y1
            for off fixnum = (the fixnum (* 4 (the fixnum (+ (the fixnum (* y stride)) x0))))
            for end fixnum = (+ off span) do
              ;; Odd strides can change alignment from row to row.
              (when (logbitp 2 off)
                (setf (sb-sys:sap-ref-32 sap off) pixel)
                (incf off 4))
              ;; Four 64-bit stores per iteration for wide fills. Leave the
              ;; tail to scalar stores so a clip never leaks into its neighbor.
              (loop while (<= (+ off 32) end) do
                (setf (sb-sys:sap-ref-64 sap off) pair
                      (sb-sys:sap-ref-64 sap (+ off 8)) pair
                      (sb-sys:sap-ref-64 sap (+ off 16)) pair
                      (sb-sys:sap-ref-64 sap (+ off 24)) pair)
                (incf off 32))
              (loop while (< off end) do
                (setf (sb-sys:sap-ref-32 sap off) pixel)
                (incf off 4))))))

(defun canvas-fill-rect (canvas x y w h rgba)
  "Fill rect using packed premultiplied ARGB8888 (little-endian BGRA) stores."
  (declare (type rgba-canvas canvas)
           (type fixnum x y w h)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (multiple-value-bind (left top right bottom) (%clip-bounds canvas)
    (declare (type fixnum left top right bottom))
    ;; Scaling is monotonic. Intersect in logical coordinates, then
    ;; round each shared edge exactly once, including for nested clips.
    (let ((x0 (max left x)) (y0 (max top y))
          (x1 (min right (the fixnum (+ x w)))) (y1 (min bottom (the fixnum (+ y h)))))
      (when (and (< x0 x1) (< y0 y1))
        (let ((dl (%canvas-gpu-dl canvas))
              (meta (%canvas-hidpi-meta canvas)))
          (when (and dl *gpu-ui-fill-rect-hook*)
            (if meta
                (let ((sfp (chm-scale-fp meta)))
                  (funcall (the function *gpu-ui-fill-rect-hook*)
                           dl
                           (canvas-scale-px x0 sfp) (canvas-scale-px y0 sfp)
                           (canvas-scale-px x1 sfp) (canvas-scale-px y1 sfp) rgba))
                (funcall (the function *gpu-ui-fill-rect-hook*) dl x0 y0 x1 y1 rgba))
            (return-from canvas-fill-rect nil))
          (let ((sap (canvas-sap canvas))
                (pixel (%rgba->premul-argb32 rgba)))
            (if meta
                (let ((sfp (chm-scale-fp meta)))
                  (%fill-pixel-rows sap (chm-pixel-width meta)
                                    (canvas-scale-px x0 sfp) (canvas-scale-px y0 sfp)
                                    (canvas-scale-px x1 sfp) (canvas-scale-px y1 sfp) pixel))
                (%fill-pixel-rows sap (canvas-width canvas) x0 y0 x1 y1 pixel))))))))

(defun canvas-clear (canvas rgba)
  (canvas-fill-rect canvas 0 0 (canvas-width canvas) (canvas-height canvas) rgba))

(defun canvas-stroke-rect (canvas x y w h thickness rgba)
  (canvas-fill-rect canvas x y w thickness rgba)
  (canvas-fill-rect canvas x (+ y (- h thickness)) w thickness rgba)
  (canvas-fill-rect canvas x y thickness h rgba)
  (canvas-fill-rect canvas (+ x (- w thickness)) y thickness h rgba))

;;; ---------------------------------------------------------------------------
;;; Chroma Lithograph Graphic Shadow & Stipple Helpers (0 B GC, HiDPI-safe)
;;; ---------------------------------------------------------------------------

(defun canvas-fill-hard-shadow (canvas x y w h &key (offset-x 4) (offset-y 4) (rgba #x161614FF))
  "Paint the two non-overlapping exposed strips of a solid hard-offset graphic shadow
shifted by (OFFSET-X, OFFSET-Y) outside (X, Y, W, H), with 0 B GC and HiDPI support."
  (declare (type rgba-canvas canvas)
           (type fixnum x y w h offset-x offset-y)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp w) (plusp h) (not (and (zerop offset-x) (zerop offset-y))))
    (let ((sx (the fixnum (+ x offset-x)))
          (sy (the fixnum (+ y offset-y))))
      (declare (type fixnum sx sy))
      (if (or (>= (abs offset-x) w) (>= (abs offset-y) h))
          (canvas-fill-rect canvas sx sy w h rgba)
          (progn
            ;; Horizontal exposed strip (bottom for offset-y > 0, top for offset-y < 0)
            (cond ((plusp offset-y)
                   (canvas-fill-rect canvas sx (the fixnum (+ y h)) w offset-y rgba))
                  ((minusp offset-y)
                   (canvas-fill-rect canvas sx sy w (the fixnum (- offset-y)) rgba)))
            ;; Vertical exposed strip in the remaining Y span (right for offset-x > 0, left for offset-x < 0)
            (let ((vy (if (plusp offset-y) sy y))
                  (vh (the fixnum (- h (abs offset-y)))))
              (declare (type fixnum vy vh))
              (when (plusp vh)
                (cond ((plusp offset-x)
                       (canvas-fill-rect canvas (the fixnum (+ x w)) vy offset-x vh rgba))
                      ((minusp offset-x)
                       (canvas-fill-rect canvas sx vy (the fixnum (- offset-x)) vh rgba)))))))))
  nil)

(defun canvas-fill-stipple-rect (canvas x y w h bg-rgba stripe-rgba &key (step 6) (stripe-w 2))
  "Fill (X, Y, W, H) with BG-RGBA, then draw vertical architectural print stripes of width
STRIPE-W every STEP px in STRIPE-RGBA clipped cleanly within (X, Y, W, H) (0 B GC, HiDPI-safe)."
  (declare (type rgba-canvas canvas)
           (type fixnum x y w h step stripe-w)
           (type (unsigned-byte 32) bg-rgba stripe-rgba)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp w) (plusp h))
    (let ((dl (%canvas-gpu-dl canvas)))
      (when (or dl (/= (logand bg-rgba #xFF) #xFF) (/= (logand stripe-rgba #xFF) #xFF))
        (canvas-fill-rect canvas x y w h bg-rgba)
        (when (and (plusp step) (plusp stripe-w))
          (let ((x-end (the fixnum (+ x w))))
            (declare (type fixnum x-end))
            (loop for sx fixnum from x below x-end by step
                  for sw fixnum = (min stripe-w (the fixnum (- x-end sx)))
                  do (canvas-fill-rect canvas sx y sw h stripe-rgba))))
        (return-from canvas-fill-stipple-rect nil)))
    ;; CPU opaque fast path: paint one physical scanline with the exact repeating
    ;; stripe pattern and memcpy it down every row (sequential writes, ~15x faster).
    (let* ((sfp (the (unsigned-byte 32) (canvas-scale-fp canvas)))
           (hi-p (> sfp +canvas-scale-fp-one+))
           (pw (the fixnum (canvas-pixel-width canvas)))
           (ph (the fixnum (canvas-pixel-height canvas)))
           (stride (the fixnum (canvas-stride canvas)))
           (sap (canvas-sap canvas))
           (prx (if hi-p (canvas-scale-px x sfp) x))
           (pry (if hi-p (canvas-scale-px y sfp) y))
           (prx1 (if hi-p (canvas-scale-px (the fixnum (+ x w)) sfp) (the fixnum (+ x w))))
           (pry1 (if hi-p (canvas-scale-px (the fixnum (+ y h)) sfp) (the fixnum (+ y h)))))
      (declare (type fixnum pw ph stride prx pry prx1 pry1)
               (type sb-sys:system-area-pointer sap))
      (multiple-value-bind (cx0 cy0 cx1 cy1)
          (if hi-p (%physical-clip-bounds canvas) (%clip-bounds canvas))
        (declare (type fixnum cx0 cy0 cx1 cy1))
        (let ((x0 (max 0 cx0 prx))
              (y0 (max 0 cy0 pry))
              (x1 (min pw cx1 prx1))
              (y1 (min ph cy1 pry1)))
          (declare (type fixnum x0 y0 x1 y1))
          (when (and (< x0 x1) (< y0 y1))
            (let ((bg-px (%rgba->premul-argb32 bg-rgba))
                  (st-px (%rgba->premul-argb32 stripe-rgba))
                  (row0-off (the fixnum (* y0 stride)))
                  (x-end (the fixnum (+ x w))))
              (declare (type (unsigned-byte 32) bg-px st-px)
                       (type fixnum row0-off x-end))
              (loop for px fixnum from x0 below x1
                    do (setf (sb-sys:sap-ref-32 sap (the fixnum (+ row0-off (the fixnum (ash px 2)))))
                             bg-px))
              (when (and (plusp step) (plusp stripe-w))
                (loop for sx fixnum from x below x-end by step
                      for sw fixnum = (min stripe-w (the fixnum (- x-end sx)))
                      for psx0 fixnum = (max x0 (if hi-p (canvas-scale-px sx sfp) sx))
                      for psx1 fixnum = (min x1 (if hi-p (canvas-scale-px (the fixnum (+ sx sw)) sfp)
                                                    (the fixnum (+ sx sw))))
                      when (< psx0 psx1) do
                        (loop for px fixnum from psx0 below psx1
                              do (setf (sb-sys:sap-ref-32 sap (the fixnum (+ row0-off (the fixnum (ash px 2)))))
                                       st-px))))
              (let ((src-row (sb-sys:sap+ sap (the fixnum (+ row0-off (the fixnum (ash x0 2))))))
                    (row-bytes (the fixnum (ash (the fixnum (- x1 x0)) 2))))
                (declare (type fixnum row-bytes))
                (loop for py fixnum from (1+ y0) below y1
                      do (%sap-memcpy (sb-sys:sap+ sap (the fixnum (+ (the fixnum (* py stride))
                                                                       (the fixnum (ash x0 2)))))
                                      src-row row-bytes)))))))))
  nil)

;;; ---------------------------------------------------------------------------
;;; Motif / CDE 3D Chiseled Bevel, Groove, Scrollbar & Instrument Primitives
;;; ---------------------------------------------------------------------------

(defun canvas-fill-bevel-rect (canvas x y w h fill-rgba hi-rgba lo-rgba &key (bevel 2) sunken-p)
  "Draw a raised or SUNKEN-P Motif bevel. NIL for FILL-RGBA paints only the edges."
  (when (and (> w 0) (> h 0))
    (let ((tl (if sunken-p lo-rgba hi-rgba))
          (br (if sunken-p hi-rgba lo-rgba))
          (b (min bevel (truncate w 2) (truncate h 2))))
      (when fill-rgba (canvas-fill-rect canvas x y w h fill-rgba))
      (when (> b 0)
        ;; Top & left bevels
        (canvas-fill-rect canvas x y w b tl)
        (canvas-fill-rect canvas x y b h tl)
        ;; Bottom & right bevels (stepped 1px per bevel layer for crisp 45-deg miter corners!)
        (dotimes (i b)
          (canvas-fill-rect canvas (+ x i) (+ y h (- (1+ i))) (- w i) 1 br)
          (canvas-fill-rect canvas (+ x w (- (1+ i))) (+ y i) 1 (- h i) br))))))

(defun canvas-draw-groove (canvas x y length &key (orientation :horizontal) hi-rgba lo-rgba)
  "Draw a 2px etched Motif groove (1px shadow immediately paired with 1px highlight)."
  (if (eq orientation :vertical)
      (progn
        (canvas-fill-rect canvas x y 1 length lo-rgba)
        (canvas-fill-rect canvas (1+ x) y 1 length hi-rgba))
      (progn
        (canvas-fill-rect canvas x y length 1 lo-rgba)
        (canvas-fill-rect canvas x (1+ y) length 1 hi-rgba))))

(defun canvas-draw-triangle (canvas cx cy size direction rgba)
  "Draw a crisp pixel-aligned geometric triangle centered at (CX, CY) pointing DIRECTION."
  (case direction
    (:up
     (dotimes (r size)
       (let ((span (1+ (* r 2))))
         (canvas-fill-rect canvas (- cx r) (+ (- cy (truncate size 2)) r) span 1 rgba))))
    (:down
     (dotimes (r size)
       (let ((span (1+ (* (- size 1 r) 2))))
         (canvas-fill-rect canvas (- cx (- size 1 r)) (+ (- cy (truncate size 2)) r) span 1 rgba))))
    (:left
     (dotimes (c size)
       (let ((span (1+ (* c 2))))
         (canvas-fill-rect canvas (+ (- cx (truncate size 2)) c) (- cy c) 1 span rgba))))
    (:right
     (dotimes (c size)
       (let ((span (1+ (* (- size 1 c) 2))))
         (canvas-fill-rect canvas (+ (- cx (truncate size 2)) c) (- cy (- size 1 c)) 1 span rgba))))))

(defun canvas-draw-line (canvas x0 y0 x1 y1 rgba &key (thickness 1))
  "Draw a clipped Bresenham line from (X0, Y0) to (X1, Y1) in RGBA with optional pixel THICKNESS."
  (let ((dl (%canvas-gpu-dl canvas)))
    (when (and dl *gpu-ui-line-hook*)
      (let* ((meta (%canvas-hidpi-meta canvas))
             (sfp (if meta (chm-scale-fp meta) +canvas-scale-fp-one+))
             (ax (round x0)) (ay (round y0))
             (bx (round x1)) (by (round y1))
             (th (max 1 (round thickness))))
        (multiple-value-bind (left top right bottom)
            (if meta (%physical-clip-bounds canvas) (%clip-bounds canvas))
          (funcall (the function *gpu-ui-line-hook*)
                   dl
                   (if meta (canvas-scale-px ax sfp) ax)
                   (if meta (canvas-scale-px ay sfp) ay)
                   (if meta (canvas-scale-px bx sfp) bx)
                   (if meta (canvas-scale-px by sfp) by)
                   (if meta (max 1 (canvas-scale-px th sfp)) th)
                   left top right bottom rgba))
        (return-from canvas-draw-line nil))))
  (let* ((ax (round x0)) (ay (round y0))
         (bx (round x1)) (by (round y1))
         (dx (abs (- bx ax))) (dy (- (abs (- by ay))))
         (sx (if (< ax bx) 1 -1)) (sy (if (< ay by) 1 -1))
         (err (+ dx dy))
         (th (max 1 (round thickness)))
         (half (floor th 2)))
    (loop
      (canvas-fill-rect canvas (- ax half) (- ay half) th th rgba)
      (when (and (= ax bx) (= ay by)) (return))
      (let ((e2 (* 2 err)))
        (when (>= e2 dy) (incf err dy) (incf ax sx))
        (when (<= e2 dx) (incf err dx) (incf ay sy))))))

(defun canvas-fill-disc (canvas cx cy radius rgba)
  "Draw a crisp filled pixel-aligned disc (LED / dot) centered at (CX, CY) with RADIUS."
  (let ((dl (%canvas-gpu-dl canvas)))
    (when (and dl *gpu-ui-disc-hook*)
      (let* ((meta (%canvas-hidpi-meta canvas))
             (sfp (if meta (chm-scale-fp meta) +canvas-scale-fp-one+))
             (icx (round cx)) (icy (round cy)) (ir (max 1 (round radius))))
        (multiple-value-bind (left top right bottom)
            (if meta (%physical-clip-bounds canvas) (%clip-bounds canvas))
          (funcall (the function *gpu-ui-disc-hook*)
                   dl
                   (if meta (canvas-scale-px icx sfp) icx)
                   (if meta (canvas-scale-px icy sfp) icy)
                   (if meta (max 1 (canvas-scale-px ir sfp)) ir)
                   left top right bottom rgba))
        (return-from canvas-fill-disc nil))))
  (let* ((r (max 0 (round radius)))
         (icx (round cx)) (icy (round cy))
         (r2 (* r r)))
    (if (zerop r)
        (canvas-fill-rect canvas icx icy 1 1 rgba)
        (loop for dy from (- r) to r
              for dx = (isqrt (max 0 (- r2 (* dy dy))))
              do (canvas-fill-rect canvas (- icx dx) (+ icy dy) (1+ (* 2 dx)) 1 rgba)))))

(defun canvas-draw-scrollbar (canvas x y w h total visible offset base-rgba hi-rgba lo-rgba sel-rgba fg-rgba)
  "Draw an authentic Motif recessed scrollbar with raised up/down arrow buttons and proportional thumb."
  (when (and (>= w 10) (>= h 36))
    (canvas-fill-bevel-rect canvas x y w h sel-rgba hi-rgba lo-rgba :bevel 2 :sunken-p t)
    (let* ((btn-h (min 14 (truncate (- h 12) 2)))
           (ix (+ x 2))
           (iw (- w 4))
           (top-y (+ y 2))
           (bot-y (- (+ y h) btn-h 2))
           (track-y (+ top-y btn-h 2))
           (track-h (max 8 (- bot-y track-y 2))))
      ;; Up / Down arrow buttons
      (canvas-fill-bevel-rect canvas ix top-y iw btn-h base-rgba hi-rgba lo-rgba :bevel 1)
      (canvas-draw-triangle canvas (+ ix (truncate iw 2)) (+ top-y (truncate btn-h 2)) 3 :up fg-rgba)
      (canvas-fill-bevel-rect canvas ix bot-y iw btn-h base-rgba hi-rgba lo-rgba :bevel 1)
      (canvas-draw-triangle canvas (+ ix (truncate iw 2)) (+ bot-y (truncate btn-h 2)) 3 :down fg-rgba)
      ;; Proportional thumb
      (let* ((tot (max 1 total))
             (vis (max 1 (min tot visible)))
             (max-off (max 1 (- tot vis)))
             (clamped-off (max 0 (min max-off offset)))
             (thumb-h (max 14 (min track-h (truncate (* track-h vis) tot))))
             (thumb-y (+ track-y (if (<= tot vis)
                                     0
                                     (truncate (* (- track-h thumb-h) clamped-off) max-off)))))
        (canvas-fill-bevel-rect canvas ix thumb-y iw thumb-h base-rgba hi-rgba lo-rgba :bevel 2)))))

(defun canvas-draw-sparkline (canvas x y w h samples max-val bg-rgba grid-rgba trace-rgba
                              &key secondary-samples secondary-rgba (min-val 0)
                                   (secondary-min-val 0) secondary-max-val)
  "Draw a crisp oscilloscope sparkline well for Front Panel and app telemetry widgets.
PRIMARY samples scale across [MIN-VAL, MAX-VAL]; optional SECONDARY-SAMPLES scale
across [SECONDARY-MIN-VAL, SECONDARY-MAX-VAL] (defaulting to [0, MAX-VAL])."
  (when (and (> w 8) (> h 8))
    (canvas-fill-rect canvas x y w h bg-rgba)
    ;; Subtle horizontal scope grid lines
    (canvas-fill-rect canvas x (+ y (truncate h 3)) w 1 grid-rgba)
    (canvas-fill-rect canvas x (+ y (truncate (* h 2) 3)) w 1 grid-rgba)
    (labels ((draw-series (vec col lo-v hi-v)
               (let* ((n (length vec))
                      (lo (float lo-v 1.0f0))
                      (hi (float hi-v 1.0f0))
                      (span (max 1.0f0 (- hi lo)))
                      (prev-x nil)
                      (prev-y nil))
                 (when (> n 0)
                   (dotimes (i n)
                     (let* ((sx (+ x 1 (if (= n 1) 0 (truncate (* (- w 3) i) (1- n)))))
                            (raw (float (aref vec i) 1.0f0))
                            (norm (max 0.0f0 (min span (- raw lo))))
                            (sy (- (+ y h -2) (truncate (* (- h 4) norm) span))))
                       (when prev-x
                         ;; Connect adjacent points cleanly with vertical + horizontal segments
                         (let ((y0 (min prev-y sy))
                               (y1 (max prev-y sy)))
                           (canvas-fill-rect canvas prev-x prev-y (max 1 (- sx prev-x)) 2 col)
                           (canvas-fill-rect canvas sx y0 2 (max 2 (1+ (- y1 y0))) col)))
                       (canvas-fill-rect canvas sx sy 2 2 col)
                       (setf prev-x sx prev-y sy)))))))
      (when (and secondary-samples secondary-rgba)
        (draw-series secondary-samples secondary-rgba
                     secondary-min-val (or secondary-max-val max-val)))
      (draw-series samples trace-rgba min-val max-val))))

(defun canvas-draw-bar-meter (canvas x y w h value max-val dim-rgba ok-rgba warn-rgba err-rgba hi-rgba
                              &key (segments 16) (warn-at 70) (crit-at 90) fixed-rgba proportional-p)
  "Draw a horizontal bar meter inside (X, Y, W, H) with 0 B heap allocation.
When PROPORTIONAL-P is NIL (default), draws a segmented LED meter using SEGMENTS blocks
colored by WARN-AT/CRIT-AT thresholds or FIXED-RGBA. When PROPORTIONAL-P is true, draws
a smooth proportional fill bar suitable for inline table cells."
  (when (and (> w 2) (> h 2))
    (let* ((mv (if (and (realp max-val) (plusp max-val)) max-val 1))
           (val (if (realp value) value 0))
           (pct (max 0 (min 100 (round (* 100 val) mv)))))
      (if proportional-p
          (let* ((fill-w (floor (* w pct) 100))
                 (col (or fixed-rgba
                          (cond ((>= pct crit-at) err-rgba)
                                ((>= pct warn-at) warn-rgba)
                                (t ok-rgba)))))
            (canvas-fill-rect canvas x y w h dim-rgba)
            (when (plusp fill-w)
              (canvas-fill-rect canvas x y fill-w h col)
              (when (and hi-rgba (> h 3))
                (canvas-fill-rect canvas x y fill-w 1 hi-rgba))))
          (let* ((segs (max 4 (min segments (max 4 (floor w 4)))))
                 (lit (round (* segs pct) 100))
                 (gap 1)
                 (step (max 2 (floor (+ w gap) segs)))
                 (seg-w (max 1 (- step gap))))
            (dotimes (i segs)
              (let* ((sx (+ x (* i step)))
                     (sw (min seg-w (- (+ x w) sx))))
                (when (plusp sw)
                  (if (< i lit)
                      (let* ((seg-pct (round (* 100 (1+ i)) segs))
                             (col (or fixed-rgba
                                      (cond ((>= seg-pct crit-at) err-rgba)
                                            ((>= seg-pct warn-at) warn-rgba)
                                            (t ok-rgba)))))
                        (canvas-fill-rect canvas sx y sw h col)
                        (when (and hi-rgba (> h 3))
                          (canvas-fill-rect canvas sx y sw 1 hi-rgba)))
                      (canvas-fill-rect canvas sx (+ y (floor h 3)) sw (max 1 (floor h 3)) dim-rgba))))))))))

;;; ---------------------------------------------------------------------------
;;; Built-In 8x8 Fallback Bitmap Font (Used if FreeType2 is unavailable)
;;; ---------------------------------------------------------------------------

(defparameter *font-8x8*
  (let ((tbl (make-hash-table :test #'eql)))
    (dolist (entry
             '((#\Space #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
               (#\!     #x18 #x18 #x18 #x18 #x18 #x00 #x18 #x00)
               (#\"     #x66 #x66 #x24 #x00 #x00 #x00 #x00 #x00)
               (#\#     #x36 #x7F #x36 #x36 #x7F #x36 #x00 #x00)
               (#\$     #x18 #x3E #x60 #x3C #x06 #x7C #x18 #x00)
               (#\%     #x62 #x64 #x08 #x10 #x26 #x46 #x00 #x00)
               (#\&     #x38 #x44 #x38 #x72 #x4C #x4C #x3A #x00)
               (#\'     #x18 #x18 #x30 #x00 #x00 #x00 #x00 #x00)
               (#\(     #x0C #x18 #x30 #x30 #x30 #x18 #x0C #x00)
               (#\)     #x30 #x18 #x0C #x0C #x0C #x18 #x30 #x00)
               (#\*     #x00 #x66 #x3C #xFF #x3C #x66 #x00 #x00)
               (#\+     #x00 #x18 #x18 #x7E #x18 #x18 #x00 #x00)
               (#\,     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x30)
               (#\-     #x00 #x00 #x00 #x7E #x00 #x00 #x00 #x00)
               (#\.     #x00 #x00 #x00 #x00 #x00 #x18 #x18 #x00)
               (#\/     #x02 #x04 #x08 #x10 #x20 #x40 #x00 #x00)
               (#\0     #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00)
               (#\1     #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00)
               (#\2     #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00)
               (#\3     #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00)
               (#\4     #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00)
               (#\5     #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00)
               (#\6     #x1C #x30 #x60 #x7C #x66 #x66 #x3C #x00)
               (#\7     #x7E #x66 #x0C #x18 #x18 #x18 #x18 #x00)
               (#\8     #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00)
               (#\9     #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00)
               (#\:     #x00 #x18 #x18 #x00 #x18 #x18 #x00 #x00)
               (#\;     #x00 #x18 #x18 #x00 #x18 #x18 #x30 #x00)
               (#\<     #x0C #x18 #x30 #x60 #x30 #x18 #x0C #x00)
               (#\=     #x00 #x00 #x7E #x00 #x7E #x00 #x00 #x00)
               (#\>     #x30 #x18 #x0C #x06 #x0C #x18 #x30 #x00)
               (#\?     #x3C #x66 #x06 #x1C #x18 #x00 #x18 #x00)
               (#\@     #x3C #x66 #x6E #x6A #x6E #x60 #x3C #x00)
               (#\A     #x18 #x3C #x66 #x66 #x7E #x66 #x66 #x00)
               (#\B     #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00)
               (#\C     #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00)
               (#\D     #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00)
               (#\E     #x7E #x60 #x60 #x7C #x60 #x60 #x7E #x00)
               (#\F     #x7E #x60 #x60 #x7C #x60 #x60 #x60 #x00)
               (#\G     #x3C #x66 #x60 #x6E #x66 #x66 #x3E #x00)
               (#\H     #x66 #x66 #x66 #x7E #x66 #x66 #x66 #x00)
               (#\I     #x3C #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\J     #x1E #x0C #x0C #x0C #x6C #x6C #x38 #x00)
               (#\K     #x66 #x6C #x78 #x70 #x78 #x6C #x66 #x00)
               (#\L     #x60 #x60 #x60 #x60 #x60 #x60 #x7E #x00)
               (#\M     #x63 #x77 #x7F #x6B #x63 #x63 #x63 #x00)
               (#\N     #x66 #x76 #x7E #x7E #x6E #x66 #x66 #x00)
               (#\O     #x3C #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\P     #x7C #x66 #x66 #x7C #x60 #x60 #x60 #x00)
               (#\Q     #x3C #x66 #x66 #x66 #x6A #x6C #x36 #x00)
               (#\R     #x7C #x66 #x66 #x7C #x6C #x66 #x66 #x00)
               (#\S     #x3C #x66 #x60 #x3C #x06 #x66 #x3C #x00)
               (#\T     #x7E #x18 #x18 #x18 #x18 #x18 #x18 #x00)
               (#\U     #x66 #x66 #x66 #x66 #x66 #x66 #x3C #x00)
               (#\V     #x66 #x66 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\W     #x63 #x63 #x63 #x6B #x7F #x77 #x63 #x00)
               (#\X     #x66 #x66 #x3C #x18 #x3C #x66 #x66 #x00)
               (#\Y     #x66 #x66 #x66 #x3C #x18 #x18 #x18 #x00)
               (#\Z     #x7E #x06 #x0C #x18 #x30 #x60 #x7E #x00)
               (#\[     #x3C #x30 #x30 #x30 #x30 #x30 #x3C #x00)
               (#\\     #x40 #x20 #x10 #x08 #x04 #x02 #x00 #x00)
               (#\]     #x3C #x0C #x0C #x0C #x0C #x0C #x3C #x00)
               (#\^     #x18 #x3C #x66 #x00 #x00 #x00 #x00 #x00)
               (#\_     #x00 #x00 #x00 #x00 #x00 #x00 #x7E #x00)
               (#\{     #x0E #x18 #x18 #x70 #x18 #x18 #x0E #x00)
               (#\|     #x18 #x18 #x18 #x00 #x18 #x18 #x18 #x00)
               (#\}     #x70 #x18 #x18 #x0E #x18 #x18 #x70 #x00)
               (#\~     #x36 #x6C #x00 #x00 #x00 #x00 #x00 #x00)
               (#\a     #x00 #x00 #x3C #x06 #x3E #x66 #x3E #x00)
               (#\b     #x60 #x60 #x7C #x66 #x66 #x66 #x7C #x00)
               (#\c     #x00 #x00 #x3C #x66 #x60 #x66 #x3C #x00)
               (#\d     #x06 #x06 #x3E #x66 #x66 #x66 #x3E #x00)
               (#\e     #x00 #x00 #x3C #x66 #x7E #x60 #x3C #x00)
               (#\f     #x1C #x30 #x7C #x30 #x30 #x30 #x30 #x00)
               (#\g     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x3C)
               (#\h     #x60 #x60 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\i     #x18 #x00 #x38 #x18 #x18 #x18 #x3C #x00)
               (#\j     #x0C #x00 #x1C #x0C #x0C #x0C #x6C #x38)
               (#\k     #x60 #x60 #x66 #x6C #x78 #x6C #x66 #x00)
               (#\l     #x38 #x18 #x18 #x18 #x18 #x18 #x3C #x00)
               (#\m     #x00 #x00 #x66 #x7F #x7F #x6B #x63 #x00)
               (#\n     #x00 #x00 #x7C #x66 #x66 #x66 #x66 #x00)
               (#\o     #x00 #x00 #x3C #x66 #x66 #x66 #x3C #x00)
               (#\p     #x00 #x00 #x7C #x66 #x66 #x7C #x60 #x60)
               (#\q     #x00 #x00 #x3E #x66 #x66 #x3E #x06 #x06)
               (#\r     #x00 #x00 #x6E #x70 #x60 #x60 #x60 #x00)
               (#\s     #x00 #x00 #x3E #x60 #x3C #x06 #x7C #x00)
               (#\t     #x30 #x30 #x7C #x30 #x30 #x30 #x1C #x00)
               (#\u     #x00 #x00 #x66 #x66 #x66 #x66 #x3E #x00)
               (#\v     #x00 #x00 #x66 #x66 #x66 #x3C #x18 #x00)
               (#\w     #x00 #x00 #x63 #x6B #x7F #x3E #x36 #x00)
               (#\x     #x00 #x00 #x66 #x3C #x18 #x3C #x66 #x00)
               (#\y     #x00 #x00 #x66 #x66 #x66 #x3E #x06 #x3C)
               (#\z     #x00 #x00 #x7E #x0C #x18 #x30 #x7E #x00)))
      (setf (gethash (car entry) tbl)
            (make-array 8 :element-type '(unsigned-byte 8)
                          :initial-contents (cdr entry))))
    tbl))

(defun %draw-char-bitmap (canvas ch x y scale rgba)
  (let ((glyph (or (gethash ch *font-8x8*)
                   (gethash (char-upcase ch) *font-8x8*)
                   (gethash #\? *font-8x8*))))
    (dotimes (row 8)
      (let ((bits (aref glyph row)))
        (dotimes (col 8)
          (when (logbitp (- 7 col) bits)
            (canvas-fill-rect canvas
                              (+ x (* col scale))
                              (+ y (* row scale))
                              scale scale rgba)))))))

(defun %font-spec-px (font scale)
  (cond ((and (consp font) (integerp (cdr font))) (max 8 (min 36 (cdr font))))
        ((eq font :ui-small) (max 9 (- *ui-font-size* 2)))
        ((member font '(:ui :ui-bold)) *ui-font-size*)
        ((eq font :mono-small) (if (= *ui-font-size* 13) 11 (max 9 (- *ui-font-size* 2))))
        ((>= scale 2) 15)
        (t 13)))

(defun %resolve-font (scale font)
  (if (consp font)
      (let ((kind (car font))
            (px (cdr font)))
        (when (integerp px)
          (case kind
            (:mono-bold (mono-font-handle px :bold-p t))
            (:ui-bold   (ui-font-handle px :bold-p t))
            (:ui        (ui-font-handle px :bold-p nil))
            (otherwise  (mono-font-handle px :bold-p nil)))))
      (if (= *ui-font-size* 13)
          (case font
            (:ui-bold    (if *ui-font-use-mono-p* *font-mono-bold* *font-ui-bold*))
            (:ui         (if *ui-font-use-mono-p* *font-regular*   *font-ui-regular*))
            (:ui-small   (if *ui-font-use-mono-p* *font-mono-small* *font-ui-small*))
            (:mono-bold  *font-mono-bold*)
            (:mono-small *font-mono-small*)
            (otherwise   (if (>= scale 2) *font-large* *font-regular*)))
          (case font
            (:ui-bold    (ui-font-handle *ui-font-size* :bold-p t))
            (:ui         (ui-font-handle *ui-font-size* :bold-p nil))
            (:ui-small   (ui-font-handle (max 9 (- *ui-font-size* 2)) :bold-p nil))
            (:mono-bold  *font-mono-bold*)
            (:mono-small (mono-font-handle (max 9 (- *ui-font-size* 2)) :bold-p nil))
            (otherwise   (if (>= scale 2) *font-large* *font-regular*))))))

(defun %font-spec-kind-and-px (font scale)
  "Return (VALUES kind-code base-px) where kind-code is 0=:mono, 1=:mono-bold, 2=:ui, 3=:ui-bold."
  (if (consp font)
      (let ((kind (car font))
            (px (if (integerp (cdr font)) (max 8 (min 36 (cdr font))) 13)))
        (case kind
          (:mono-bold (values 1 px))
          (:ui-bold   (values (if *ui-font-use-mono-p* 1 3) px))
          (:ui        (values (if *ui-font-use-mono-p* 0 2) px))
          (otherwise  (values 0 px))))
      (case font
        (:ui-bold    (values (if *ui-font-use-mono-p* 1 3) *ui-font-size*))
        (:ui         (values (if *ui-font-use-mono-p* 0 2) *ui-font-size*))
        (:ui-small   (values (if *ui-font-use-mono-p* 0 2) (max 9 (- *ui-font-size* 2))))
        (:mono-bold  (values 1 13))
        (:mono-small (values 0 (if (= *ui-font-size* 13) 11 (max 9 (- *ui-font-size* 2)))))
        (otherwise   (values 0 (if (>= scale 2) 15 13))))))

(defun %get-scaled-font-by-kind-px (kind phys-px)
  "Return a cached FreeType handle for KIND (0..3) at physical pixel size PHYS-PX (clamped 8..144)."
  (let* ((px (max 8 (min 144 phys-px)))
         (key (logior (ash kind 16) px)))
    (or (gethash key *scaled-fonts*)
        (when *font-lib-loaded*
          (let* ((path (case kind
                         (1 (or *mono-bold-font-path* *mono-font-path*))
                         (2 (or *ui-font-path* *mono-font-path*))
                         (3 (or *ui-bold-font-path* *ui-font-path* *mono-bold-font-path* *mono-font-path*))
                         (otherwise *mono-font-path*)))
                 (handle (and path (%open-ft-checked path px *font-fallbacks*))))
            (when handle
              (setf (gethash key *scaled-fonts*) handle)
              handle))))))

(defun scaled-font-handle (font scale-fp &key (scale 1))
  "Return a cached FreeType font handle for FONT scaled by 16.16 SCALE-FP.
At SCALE-FP <= 65536 (1.0x), returns the exact base handle with zero extra overhead."
  (if (<= scale-fp +canvas-scale-fp-one+)
      (%resolve-font scale font)
      (multiple-value-bind (kind base-px) (%font-spec-kind-and-px font scale)
        (or (%get-scaled-font-by-kind-px
             kind (values (round (* base-px scale-fp) +canvas-scale-fp-one+)))
            (%resolve-font scale font)))))

(defun %scale-font-sap-int (sap-int scale-fp)
  "Map a base FreeType handle integer address SAP-INT to its SCALE-FP scaled handle address (0 B on hit)."
  (declare (type (unsigned-byte 64) sap-int) (type (unsigned-byte 32) scale-fp))
  (if (or (zerop sap-int) (<= scale-fp +canvas-scale-fp-one+))
      sap-int
      (let ((info (gethash sap-int *font-sap-info*)))
        (if (null info)
            sap-int
            (let* ((kind (ash info -16))
                   (base-px (logand info #xFFFF))
                   (phys-px (values (round (* base-px scale-fp) +canvas-scale-fp-one+)))
                   (handle (%get-scaled-font-by-kind-px kind phys-px)))
              (if handle (sb-sys:sap-int handle) sap-int))))))

(defun font-metrics (&key (scale 1) font)
  "Return (VALUES cell-w cell-h ascender) in pixels for FONT/SCALE."
  (let ((f (%resolve-font scale font)))
    (cond ((and f (%font-metrics-available-p))
           (sb-alien:with-alien ((cw sb-alien:int 0)
                                 (ch sb-alien:int 0)
                                 (asc sb-alien:int 0))
             (%ft-metrics f (sb-alien:addr cw) (sb-alien:addr ch) (sb-alien:addr asc))
             (values (max 1 cw) (max 1 ch) asc)))
          (f
           (let* ((px (%font-spec-px font scale))
                  (cw (max 1 (%ft-measure f "M")))
                  (ch (max (+ px 3) (round (* px 1.25)))))
             (values cw ch (max 1 (round (* px 0.85))))))
          (t
           (let* ((px (%font-spec-px font scale))
                  (cw (max 6 (round (* px 8) 13)))
                  (ch (max 10 (+ px 4))))
             (values cw ch (max 8 (round (* px 11) 13))))))))

;; Keep the measurement scratch pointer unboxed across this call.
(declaim (inline %font-cell-range))
(defun %font-cell-range (f sap w h x y rgba text from to left top right bottom)
  ;; WITH-ARRAY-DATA also accounts for adjustable and displaced strings. The
  ;; native renderer accepts character counts and a byte width, never UTF-8.
  (sb-kernel:with-array-data ((data (the string (%font-text text))) (start from) (end to)
                              :force-inline t)
    (let ((unit (if (typep data 'simple-base-string) 1 4)))
      (sb-sys:with-pinned-objects (data)
        (%ft-draw-cells f sap w h x y rgba
                        (sb-sys:sap+ (sb-sys:vector-sap data) (* start unit))
                        (- end start) unit left top right bottom)))))

(defun %legacy-font-range (text start end)
  (%font-text (if (and (zerop start) (= end (length text))) text (subseq text start end))))

(defun %measure-prefix (f text end &optional (start 0))
  ;; The cell renderer returns pen advance even for a transparent, empty clip.
  (if (%font-cells-available-p)
      (sb-alien:with-alien ((scratch (sb-alien:unsigned 32) 0))
        (%font-cell-range f (sb-alien:alien-sap (sb-alien:addr scratch))
                          0 0 0 0 0 text start end 0 0 0 0))
      (%ft-measure f (%legacy-font-range text start end))))

(defun measure-text (text &key (scale 1) font (start 0) (end (length text)))
  "Return the advance in pixels of characters [START, END) in TEXT."
  (unless (<= 0 start end (length text)) (error "Text measurement outside the string."))
  (let ((f (%resolve-font scale font)))
    (if f
        (%measure-prefix f text end start)
        (if (and (consp font) (integerp (cdr font)))
            (* (- end start) (max 6 (round (* (cdr font) 8) 13)))
            (* (- end start) 8 scale)))))

(defun measure-text-at-scale (text scale-fp &key (scale 1) font (start 0) (end (length text)))
  "Measure TEXT over [START, END) in logical pixels at 16.16 SCALE-FP."
  (unless (<= 0 start end (length text)) (error "Text measurement outside the string."))
  (let ((f (when (and scale-fp (> scale-fp +canvas-scale-fp-one+))
             (scaled-font-handle font scale-fp :scale scale))))
    (if f
        (values (round (* (%measure-prefix f text end start) +canvas-scale-fp-one+) scale-fp))
        (measure-text text :scale scale :font font :start start :end end))))

(defun canvas-measure-text (canvas text &key (scale 1) font (start 0) (end (length text)))
  "Measure TEXT over [START, END) in logical pixels matching CANVAS-DRAW-TEXT on CANVAS."
  (measure-text-at-scale text (if canvas (canvas-scale-fp canvas) +canvas-scale-fp-one+)
                         :scale scale :font font :start start :end end))

(defun truncate-text (s max-chars)
  (if (> (length s) max-chars)
      (concatenate 'string (subseq s 0 (max 0 (- max-chars 2))) "..")
      s))

(defvar *font-scratch* (make-array 0 :element-type '(unsigned-byte 32)))
(defvar *font-scratch-lock* (sb-thread:make-mutex :name "legacy font scratch"))
(defvar *clipped-font-available* :unknown)

(defun %clipped-font-available-p ()
  (when (eq *clipped-font-available* :unknown)
    (setf *clipped-font-available*
          (not (null (sb-sys:find-foreign-symbol-address "generix_font_draw_clipped")))))
  *clipped-font-available*)

(defun %legacy-clipped-text (font canvas text x y color left top right bottom)
  (let* ((w (- right left)) (h (- bottom top)) (size (* w h))
         (sap (canvas-sap canvas)) (stride (canvas-pixel-width canvas)))
    (sb-thread:with-mutex (*font-scratch-lock*)
      (when (< (length *font-scratch*) size)
        (setf *font-scratch* (make-array size :element-type '(unsigned-byte 32))))
      (let ((pixels *font-scratch*))
        (flet ((copy-rows (restore-p)
                 (dotimes (row h)
                   (let ((start (+ (* (+ top row) stride) left)))
                     (dotimes (col w)
                       (let ((index (+ (* row w) col)) (offset (* 4 (+ start col))))
                         (if restore-p
                             (setf (sb-sys:sap-ref-32 sap offset) (aref pixels index))
                             (setf (aref pixels index) (sb-sys:sap-ref-32 sap offset)))))))))
          (copy-rows nil)
          (prog1
              (sb-sys:with-pinned-objects (pixels)
                (%ft-draw-bgra font (sb-sys:vector-sap pixels) w h
                               (- x left) (- y top) color text))
            (copy-rows t)))))))

(defun canvas-draw-text (canvas text x y rgba &key (scale 1) font (start 0) (end (length text)))
  "Draw characters [START, END) of TEXT at X,Y and return the logical advance.
On the FreeType cell path, drawing a range never allocates a substring."
  (unless (<= 0 start end (length text)) (error "Text drawing outside the string."))
  (let* ((meta (%canvas-hidpi-meta canvas))
         (sfp (and meta (chm-scale-fp meta)))
         (f (if meta (scaled-font-handle font sfp :scale scale) (%resolve-font scale font))))
    (if f
        (let ((px (if meta (canvas-scale-px x sfp) x))
              (py (if meta (canvas-scale-px y sfp) y))
              (w (if meta (chm-pixel-width meta) (canvas-width canvas)))
              (h (if meta (chm-pixel-height meta) (canvas-height canvas))))
          (multiple-value-bind (left top right bottom)
              (if meta (%physical-clip-bounds canvas) (%clip-bounds canvas))
            (let ((dl (%canvas-gpu-dl canvas)))
              (when (and dl *gpu-ui-text-hook*)
                (let ((adv (funcall (the function *gpu-ui-text-hook*)
                                    dl f text start end px py rgba left top right bottom)))
                  (return-from canvas-draw-text
                    (if meta (values (round (* adv +canvas-scale-fp-one+) sfp)) adv)))))
            (let ((adv
                    (if (%font-cells-available-p)
                        (%font-cell-range f (canvas-sap canvas) w h px py rgba text start end
                                          left top right bottom)
                        (let ((part (%legacy-font-range text start end)))
                          (cond ((and (zerop left) (zerop top) (= right w) (= bottom h))
                                 (%ft-draw-bgra f (canvas-sap canvas) w h px py rgba part))
                                ((%clipped-font-available-p)
                                 (%ft-draw-clipped f (canvas-sap canvas) w h px py rgba part
                                                   left top right bottom))
                                (t (%legacy-clipped-text f canvas part px py rgba
                                                         left top right bottom)))))))
              (if meta (values (round (* adv +canvas-scale-fp-one+) sfp)) adv))))
        (let ((cx x) (step (* 8 scale)))
          (loop for i from start below end do
            (%draw-char-bitmap canvas (char text i) cx y scale rgba)
            (incf cx step))
          (- cx x)))))

;;; ---------------------------------------------------------------------------
;;; Core Presentation Hit-Box & Listener Entry Data Structures
;;; ---------------------------------------------------------------------------

(defstruct presentation-box
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (object nil)
  (ptype t :type symbol)
  (label "" :type simple-string)
  (action-fn nil))

(defclass listener-entry ()
  ((input        :initarg :input        :initform ""  :accessor listener-entry-input)
   (output-label :initarg :output-label :initform ""  :accessor listener-entry-output-label)
   (objects      :initarg :objects      :initform nil :accessor listener-entry-objects)
   (error-p      :initarg :error-p      :initform nil :accessor listener-entry-error-p))
  (:documentation "CLOS presentation listener history entry (live-migratable across reloads)."))

(defun make-listener-entry (&key (input "") (output-label "") objects error-p)
  (make-instance 'listener-entry :input input :output-label output-label
                                 :objects objects :error-p error-p))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(canvas-fill-machined-bevel canvas-draw-corner-reticle canvas-fill-drop-shadow)))

(declaim (inline sheen-color))
(defun sheen-color (rgba percent)
  (declare (type (unsigned-byte 32) rgba) (type (integer -9 9) percent)
           (optimize (speed 3) (safety 0)))
  (let ((scale (the (integer 91 109) (+ 100 percent))))
    (flet ((shade (channel)
             (declare (type (unsigned-byte 8) channel))
             (min 255 (the fixnum (round (the fixnum (* channel scale)) 100)))))
      (declare (inline shade))
      (the (unsigned-byte 32)
           (logior (ash (shade (ldb (byte 8 24) rgba)) 24)
                   (ash (shade (ldb (byte 8 16) rgba)) 16)
                   (ash (shade (ldb (byte 8 8) rgba)) 8)
                   (ldb (byte 8 0) rgba))))))

(defun canvas-fill-machined-bevel (canvas x y w h base-rgba hi-rgba lo-rgba
                                   &key (bevel 2) sunken-p (hairline-p t) (sheen-p t) accent-top-rgba)
  "Draw a machined control within the half-open bounds, including its optional outer rule."
  (declare (type rgba-canvas canvas) (type fixnum x y w h bevel)
           (type (unsigned-byte 32) base-rgba hi-rgba lo-rgba)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp w) (plusp h))
    (when hairline-p
      (canvas-stroke-rect canvas x y w h 1 #x080a0eff)
      (incf x) (incf y) (decf w 2) (decf h 2))
    (let ((b (max 0 (min bevel (the fixnum (floor w 2)) (the fixnum (floor h 2))))))
      (declare (type fixnum b))
      (canvas-fill-bevel-rect canvas x y w h base-rgba hi-rgba lo-rgba :bevel b :sunken-p sunken-p)
      (incf x b) (incf y b) (decf w (the fixnum (* 2 b))) (decf h (the fixnum (* 2 b)))
      (when (and (plusp w) (plusp h))
        (when sheen-p
          (let ((dl (%canvas-gpu-dl canvas))
                (meta (%canvas-hidpi-meta canvas)))
            (cond
              ((and dl *gpu-ui-machined-sheen-hook*)
               (if meta
                   (let* ((sfp (chm-scale-fp meta))
                          (px (canvas-scale-px x sfp))
                          (py (canvas-scale-px y sfp))
                          (pw (- (canvas-scale-px (+ x w) sfp) px))
                          (ph (- (canvas-scale-px (+ y h) sfp) py)))
                     (multiple-value-bind (left top right bottom) (%physical-clip-bounds canvas)
                       (when (and (plusp pw) (plusp ph))
                         (funcall (the function *gpu-ui-machined-sheen-hook*)
                                  dl px py pw ph left top right bottom base-rgba sunken-p))))
                   (multiple-value-bind (left top right bottom) (%clip-bounds canvas)
                     (funcall (the function *gpu-ui-machined-sheen-hook*)
                              dl x y w h left top right bottom base-rgba sunken-p))))
              ((null meta)
                (multiple-value-bind (left top right bottom) (%clip-bounds canvas)
                  (let* ((x0 (max left x))
                         (x1 (min right (the fixnum (+ x w))))
                         (r0 (max 0 (the fixnum (- top y))))
                         (r1 (min h (the fixnum (- bottom y))))
                         (denom (max 1 (the fixnum (1- h))))
                         (cw (the fixnum (canvas-width canvas)))
                         (sap (canvas-sap canvas)))
                    (declare (type fixnum left top right bottom x0 x1 r0 r1 denom cw)
                             (type sb-sys:system-area-pointer sap))
                    (when (and (< x0 x1) (< r0 r1))
                      (loop for row fixnum from r0 below r1
                            for change fixnum = (- 7 (the fixnum (round (the fixnum (* 16 row)) denom)))
                            for pct of-type (integer -9 9) = (if sunken-p (- change) change)
                            for px32 of-type (unsigned-byte 32) = (%rgba->premul-argb32 (sheen-color base-rgba pct))
                            for start fixnum = (the fixnum (ash (the fixnum (+ (the fixnum (* (the fixnum (+ y row)) cw)) x0)) 2))
                            for end fixnum = (the fixnum (+ start (the fixnum (ash (the fixnum (- x1 x0)) 2))))
                            do (loop for off fixnum from start below end by 4 do
                                 (setf (sb-sys:sap-ref-32 sap off) px32)))))))
              (t
                (let* ((m (the canvas-hidpi-meta meta))
                       (sfp (chm-scale-fp m))
                       (cw (the fixnum (chm-pixel-width m)))
                       (sap (canvas-sap canvas))
                       (px (canvas-scale-px x sfp))
                       (py (canvas-scale-px y sfp))
                       (px-end (canvas-scale-px (the fixnum (+ x w)) sfp))
                       (py-end (canvas-scale-px (the fixnum (+ y h)) sfp))
                       (ph (the fixnum (- py-end py))))
                  (declare (type fixnum cw px py px-end py-end ph)
                           (type sb-sys:system-area-pointer sap))
                  (when (plusp ph)
                    (multiple-value-bind (left top right bottom) (%physical-clip-bounds canvas)
                      (let* ((x0 (max left px))
                             (x1 (min right px-end))
                             (r0 (max 0 (the fixnum (- top py))))
                             (r1 (min ph (the fixnum (- bottom py))))
                             (denom (max 1 (the fixnum (1- ph)))))
                        (declare (type fixnum left top right bottom x0 x1 r0 r1 denom))
                        (when (and (< x0 x1) (< r0 r1))
                          (loop for row fixnum from r0 below r1
                                for change fixnum = (- 7 (the fixnum (round (the fixnum (* 16 row)) denom)))
                                for pct of-type (integer -9 9) = (if sunken-p (- change) change)
                                for px32 of-type (unsigned-byte 32) = (%rgba->premul-argb32 (sheen-color base-rgba pct))
                                for start fixnum = (the fixnum (ash (the fixnum (+ (the fixnum (* (the fixnum (+ py row)) cw)) x0)) 2))
                                for end fixnum = (the fixnum (+ start (the fixnum (ash (the fixnum (- x1 x0)) 2))))
                                do (loop for off fixnum from start below end by 4 do
                                     (setf (sb-sys:sap-ref-32 sap off) px32))))))))))))
        (when accent-top-rgba (canvas-fill-rect canvas x y w (min 2 h) accent-top-rgba))))))

(defun canvas-draw-corner-reticle (canvas x y w h rgba &key (arm 6) (thickness 2))
  (when (and (plusp w) (plusp h) (plusp thickness) (plusp arm))
    (let ((aw (min arm w)) (ah (min arm h)) (tw (min thickness w)) (th (min thickness h)))
      (dotimes (iy 2)
        (dotimes (ix 2)
          (canvas-fill-rect canvas (if (zerop ix) x (+ x (- w aw)))
                            (if (zerop iy) y (+ y (- h th))) aw th rgba)
          (canvas-fill-rect canvas (if (zerop ix) x (+ x (- w tw)))
                            (if (zerop iy) y (+ y (- h ah))) tw ah rgba))))))

;; Channels in both words are already premultiplied. Scale every source
;; channel (including its alpha) once before doing Porter-Duff source-over.
(declaim (inline scale-pixel-channel %darken-pixel-black pixel-over))
(defun scale-pixel-channel (value opacity)
  (declare (type (unsigned-byte 8) value opacity)
           (optimize (speed 3) (safety 0)))
  (let ((t1 (the fixnum (+ (the fixnum (* value opacity)) 128))))
    (the (unsigned-byte 8) (ash (the fixnum (+ t1 (ash t1 -8))) -8))))

(defun %darken-pixel-black (dst a inv)
  "Fast Porter-Duff source-over of pure premultiplied black (0,0,0,A) over DST, with INV = (- 255 A)."
  (declare (type (unsigned-byte 32) dst)
           (type (unsigned-byte 8) a inv)
           (optimize (speed 3) (safety 0)))
  (cond ((zerop a) dst)
        ((= a 255) #xFF000000)
        (t (the (unsigned-byte 32)
                (logior (ash (the (unsigned-byte 8)
                                  (+ a (scale-pixel-channel (ldb (byte 8 24) dst) inv)))
                             24)
                        (ash (scale-pixel-channel (ldb (byte 8 16) dst) inv) 16)
                        (ash (scale-pixel-channel (ldb (byte 8 8) dst) inv) 8)
                        (scale-pixel-channel (ldb (byte 8 0) dst) inv))))))

(defun pixel-over (src dst opacity)
  (declare (type (unsigned-byte 32) src dst) (type (unsigned-byte 8) opacity)
           (optimize (speed 3) (safety 0)))
  (let* ((alpha (scale-pixel-channel (ldb (byte 8 24) src) opacity))
         (inv (the (unsigned-byte 8) (- 255 alpha))))
    (cond ((zerop alpha) dst)
          ((= alpha 255) src)
          (t (flet ((channel (shift)
                      (the (unsigned-byte 8)
                           (+ (scale-pixel-channel (ldb (byte 8 shift) src) opacity)
                              (scale-pixel-channel (ldb (byte 8 shift) dst) inv)))))
               (declare (inline channel))
               (the (unsigned-byte 32)
                    (logior (ash (the (unsigned-byte 8)
                                      (+ alpha (scale-pixel-channel (ldb (byte 8 24) dst) inv)))
                                 24)
                            (ash (channel 16) 16) (ash (channel 8) 8) (channel 0))))))))

(defun canvas-fill-drop-shadow (canvas x y w h &key (offset-x 3) (offset-y 4) (spread 4) (alpha 110))
  "Shade the exposed area outside the control. The outer skirt uses one third opacity."
  (declare (type rgba-canvas canvas) (type fixnum x y w h offset-x offset-y spread)
           (type (unsigned-byte 8) alpha) (optimize (speed 3) (safety 1)))
  (when (and (plusp w) (plusp h) (plusp alpha))
    (let* ((meta (%canvas-hidpi-meta canvas))
           (sfp (if meta (chm-scale-fp (the canvas-hidpi-meta meta)) +canvas-scale-fp-one+))
           (hi-p (not (null meta)))
           (cx0 (if hi-p (canvas-scale-px x sfp) x))
           (cy0 (if hi-p (canvas-scale-px y sfp) y))
           (x-end (if hi-p (canvas-scale-px (the fixnum (+ x w)) sfp) (the fixnum (+ x w))))
           (y-end (if hi-p (canvas-scale-px (the fixnum (+ y h)) sfp) (the fixnum (+ y h))))
           (sx (if hi-p (canvas-scale-px (the fixnum (+ x offset-x)) sfp) (the fixnum (+ x offset-x))))
           (sy (if hi-p (canvas-scale-px (the fixnum (+ y offset-y)) sfp) (the fixnum (+ y offset-y))))
           (ex (if hi-p (canvas-scale-px (the fixnum (+ x offset-x w)) sfp) (the fixnum (+ sx w))))
           (ey (if hi-p (canvas-scale-px (the fixnum (+ y offset-y h)) sfp) (the fixnum (+ sy h))))
           (spread-c (max 0 spread))
           (pspread (if hi-p (canvas-scale-px spread-c sfp) spread-c))
           (cw (the fixnum (if meta (chm-pixel-width (the canvas-hidpi-meta meta)) (canvas-width canvas))))
           (sap (canvas-sap canvas))
           (inner-a alpha)
           (inner-inv (the (unsigned-byte 8) (- 255 inner-a)))
           (outer-a (the (unsigned-byte 8) (round alpha 3)))
           (outer-inv (the (unsigned-byte 8) (- 255 outer-a))))
      (declare (type fixnum cx0 cy0 sx sy spread-c pspread ex ey x-end y-end cw)
               (type sb-sys:system-area-pointer sap)
               (type (unsigned-byte 8) inner-a inner-inv outer-a outer-inv))
      (multiple-value-bind (left top right bottom)
          (if hi-p (%physical-clip-bounds canvas) (%clip-bounds canvas))
        (let ((py0 (max top (the fixnum (- sy pspread))))
              (py1 (min bottom (the fixnum (+ ey pspread))))
              (px0 (max left (the fixnum (- sx pspread))))
              (px1 (min right (the fixnum (+ ex pspread)))))
          (declare (type fixnum left top right bottom py0 py1 px0 px1))
          (let ((dl (%canvas-gpu-dl canvas)))
            (when (and dl *gpu-ui-drop-shadow-hook*)
              (when (and (< px0 px1) (< py0 py1))
                (funcall (the function *gpu-ui-drop-shadow-hook*)
                         dl (- sx pspread) (- sy pspread)
                         (+ (- ex sx) (* 2 pspread)) (+ (- ey sy) (* 2 pspread))
                         cx0 cy0 x-end y-end
                         left top right bottom
                         pspread inner-a outer-a))
              (return-from canvas-fill-drop-shadow nil)))
          (when (and (< px0 px1) (< py0 py1))
            (loop for py fixnum from py0 below py1
                  for in-y-ctrl = (and (<= cy0 py) (< py y-end))
                  for in-y-inner = (and (<= sy py) (< py ey))
                  for off fixnum = (the fixnum (ash (the fixnum (+ (the fixnum (* py cw)) px0)) 2)) do
                    (loop for px fixnum from px0 below px1 do
                      (unless (and in-y-ctrl (<= cx0 px) (< px x-end))
                        (if (and in-y-inner (<= sx px) (< px ex))
                            (setf (sb-sys:sap-ref-32 sap off)
                                  (%darken-pixel-black (sb-sys:sap-ref-32 sap off) inner-a inner-inv))
                            (setf (sb-sys:sap-ref-32 sap off)
                                  (%darken-pixel-black (sb-sys:sap-ref-32 sap off) outer-a outer-inv))))
                      (incf off 4)))))))))

;;; ---------------------------------------------------------------------------
;;; Physical-Pixel Anti-Aliased Vector Window Decorator Glyphs (HiDPI-Native, 0 B GC)
;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(canvas-draw-window-glyph)))

(declaim (inline %fill-phys-rect %stroke-phys-rect %seg-dist-sq))

(defun %fill-phys-rect (sap cw cleft ctop cright cbottom x0 y0 x1 y1 px32)
  "Fill an exact physical-pixel rectangle [X0,X1) x [Y0,Y1) with PX32 (0 B GC)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw cleft ctop cright cbottom x0 y0 x1 y1)
           (type (unsigned-byte 32) px32)
           (optimize (speed 3) (safety 0)))
  (let ((ax0 (max cleft x0))
        (ay0 (max ctop y0))
        (ax1 (min cright x1))
        (ay1 (min cbottom y1)))
    (declare (type fixnum ax0 ay0 ax1 ay1))
    (when (and (< ax0 ax1) (< ay0 ay1))
      (loop for py fixnum from ay0 below ay1
            for off fixnum = (the fixnum (ash (the fixnum (+ (the fixnum (* py cw)) ax0)) 2)) do
              (loop for px fixnum from ax0 below ax1 do
                (setf (sb-sys:sap-ref-32 sap off) px32)
                (incf off 4))))))

(defun %stroke-phys-rect (sap cw cleft ctop cright cbottom x0 y0 x1 y1 sw px32)
  "Stroke an exact physical-pixel border of uniform thickness SW inside [X0,X1) x [Y0,Y1) (0 B GC)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cw cleft ctop cright cbottom x0 y0 x1 y1 sw)
           (type (unsigned-byte 32) px32)
           (optimize (speed 3) (safety 0)))
  (when (and (< x0 x1) (< y0 y1) (plusp sw))
    (%fill-phys-rect sap cw cleft ctop cright cbottom x0 y0 x1 (+ y0 sw) px32)
    (%fill-phys-rect sap cw cleft ctop cright cbottom x0 (- y1 sw) x1 y1 px32)
    (%fill-phys-rect sap cw cleft ctop cright cbottom x0 y0 (+ x0 sw) y1 px32)
    (%fill-phys-rect sap cw cleft ctop cright cbottom (- x1 sw) y0 x1 y1 px32)))

(defun %seg-dist-sq (px py ax ay bx by)
  "Squared Euclidean distance from (PX,PY) to line segment (AX,AY)->(BX,BY) (0 B GC)."
  (declare (type single-float px py ax ay bx by)
           (optimize (speed 3) (safety 0)))
  (let* ((vx (- bx ax))
         (vy (- by ay))
         (wx (- px ax))
         (wy (- py ay))
         (len2 (+ (* vx vx) (* vy vy)))
         (tval (if (> len2 1.0f-6)
                   (max 0.0f0 (min 1.0f0 (/ (+ (* wx vx) (* wy vy)) len2)))
                   0.0f0))
         (dx (- wx (* tval vx)))
         (dy (- wy (* tval vy))))
    (+ (* dx dx) (* dy dy))))

(defun canvas-draw-window-glyph (canvas kind cx cy size rgba &key bg-rgba)
  "Draw a crisp, HiDPI-native vector window decorator glyph at logical center (CX, CY).
KIND is one of :CLOSE, :MENU, :TILE, :FLOAT, :MAXIMIZE, :SHADE.
Renders directly in physical backing pixels (SDF anti-aliased for diagonals, uniform
physical integer strokes for orthogonal geometry) so 1.0x, 1.25x, 1.5x, 2.0x, and 3.0x
outputs are equally razor-sharp with 0 B heap allocation."
  (declare (type rgba-canvas canvas)
           (type fixnum cx cy size)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let* ((meta (%canvas-hidpi-meta canvas))
         (hi-p (not (null meta)))
         (sfp (if hi-p (chm-scale-fp (the canvas-hidpi-meta meta)) +canvas-scale-fp-one+))
         (scale (the single-float (/ (float sfp 1.0f0) 65536.0f0)))
         (cw (the fixnum (if hi-p (chm-pixel-width (the canvas-hidpi-meta meta)) (canvas-width canvas))))
         (sap (canvas-sap canvas))
         (pcx (the single-float (* (float cx 1.0f0) scale)))
         (pcy (the single-float (* (float cy 1.0f0) scale)))
         (px32 (%rgba->premul-argb32 rgba))
         (bg32 (if bg-rgba (%rgba->premul-argb32 (the (unsigned-byte 32) bg-rgba)) 0)))
    (declare (type fixnum sfp cw)
             (type single-float scale pcx pcy)
             (type (unsigned-byte 32) px32 bg32)
             (type sb-sys:system-area-pointer sap))
    (multiple-value-bind (cleft ctop cright cbottom)
        (if hi-p (%physical-clip-bounds canvas) (%clip-bounds canvas))
      (declare (type fixnum cleft ctop cright cbottom))
      (let ((dl (%canvas-gpu-dl canvas)))
        (when (and dl *gpu-ui-fill-rect-hook* *gpu-ui-line-hook*)
          (flet ((gfill (x0 y0 x1 y1 col)
                   (let ((ax0 (max cleft x0)) (ay0 (max ctop y0))
                         (ax1 (min cright x1)) (ay1 (min cbottom y1)))
                     (when (and (< ax0 ax1) (< ay0 ay1))
                       (funcall (the function *gpu-ui-fill-rect-hook*) dl ax0 ay0 ax1 ay1 col))))
                 (gstroke (x0 y0 x1 y1 sw col)
                   (let ((ax0 (max cleft x0)) (ay0 (max ctop y0))
                         (ax1 (min cright x1)) (ay1 (min cbottom y1)))
                     (when (and (< ax0 ax1) (< ay0 ay1))
                       (funcall (the function *gpu-ui-fill-rect-hook*) dl ax0 ay0 ax1 (min ay1 (+ y0 sw)) col)
                       (funcall (the function *gpu-ui-fill-rect-hook*) dl ax0 (max ay0 (- y1 sw)) ax1 ay1 col)
                       (funcall (the function *gpu-ui-fill-rect-hook*) dl ax0 ay0 (min ax1 (+ x0 sw)) ay1 col)
                       (funcall (the function *gpu-ui-fill-rect-hook*) dl (max ax0 (- x1 sw)) ay0 ax1 ay1 col)))))
            (case kind
              (:close
               (let* ((r (round (* (float size 1.0f0) 0.41f0 scale)))
                      (th (max 1 (round (* 1.35f0 scale))))
                      (icx (round pcx)) (icy (round pcy)))
                 (funcall (the function *gpu-ui-line-hook*) dl (- icx r) (- icy r) (+ icx r) (+ icy r)
                          th cleft ctop cright cbottom rgba)
                 (funcall (the function *gpu-ui-line-hook*) dl (- icx r) (+ icy r) (+ icx r) (- icy r)
                          th cleft ctop cright cbottom rgba)))
              (:menu
               (let* ((bar-h (max 1 (round (* 1.15f0 scale))))
                      (bar-w (max 6 (round (* (float size 1.0f0) 1.05f0 scale))))
                      (step  (max (+ bar-h 2) (round (* 3.6f0 scale))))
                      (x0 (round (- pcx (* 0.5f0 (float bar-w 1.0f0)))))
                      (x1 (+ x0 bar-w))
                      (ymid (round (- pcy (* 0.5f0 (float bar-h 1.0f0))))))
                 (gfill x0 (- ymid step) x1 (+ (- ymid step) bar-h) rgba)
                 (gfill x0 ymid x1 (+ ymid bar-h) rgba)
                 (gfill x0 (+ ymid step) x1 (+ (+ ymid step) bar-h) rgba)))
              (:tile
               (let* ((sw (max 1 (round (* 1.05f0 scale))))
                      (bw (max 8 (round (* (float size 1.0f0) 1.05f0 scale))))
                      (bh (max 7 (round (* (float size 1.0f0) 0.94f0 scale))))
                      (x0 (round (- pcx (* 0.5f0 (float bw 1.0f0)))))
                      (y0 (round (- pcy (* 0.5f0 (float bh 1.0f0)))))
                      (x1 (+ x0 bw)) (y1 (+ y0 bh))
                      (hdr-h (max (+ sw 1) (round (* 2.1f0 scale))))
                      (mx (- (floor (+ x0 x1) 2) (floor sw 2))))
                 (gstroke x0 y0 x1 y1 sw rgba)
                 (gfill x0 y0 x1 (+ y0 hdr-h) rgba)
                 (gfill mx (+ y0 hdr-h) (+ mx sw) y1 rgba)))
              (:float
               (let* ((sw (max 1 (round (* 1.05f0 scale))))
                      (fw (max 6 (round (* (float size 1.0f0) 0.78f0 scale))))
                      (fh (max 6 (round (* (float size 1.0f0) 0.74f0 scale))))
                      (sh (max 2 (round (* 2.6f0 scale))))
                      (bx0 (round (- pcx (* 0.5f0 (float (+ fw sh) 1.0f0)))))
                      (by0 (round (- pcy (* 0.5f0 (float (+ fh sh) 1.0f0)))))
                      (fx0 (+ bx0 sh)) (fy0 (+ by0 sh))
                      (hdr-h (max (+ sw 1) (round (* 2.0f0 scale)))))
                 (gstroke bx0 by0 (+ bx0 fw) (+ by0 fh) sw rgba)
                 (when bg-rgba (gfill fx0 fy0 (+ fx0 fw) (+ fy0 fh) bg-rgba))
                 (gstroke fx0 fy0 (+ fx0 fw) (+ fy0 fh) sw rgba)
                 (gfill fx0 fy0 (+ fx0 fw) (+ fy0 hdr-h) rgba)))
              (:maximize
               (let* ((sw (max 1 (round (* 1.05f0 scale))))
                      (bw (max 8 (round (* (float size 1.0f0) 1.0f0 scale))))
                      (bh (max 7 (round (* (float size 1.0f0) 0.92f0 scale))))
                      (x0 (round (- pcx (* 0.5f0 (float bw 1.0f0)))))
                      (y0 (round (- pcy (* 0.5f0 (float bh 1.0f0)))))
                      (hdr-h (max (+ sw 1) (round (* 2.3f0 scale)))))
                 (gstroke x0 y0 (+ x0 bw) (+ y0 bh) sw rgba)
                 (gfill x0 y0 (+ x0 bw) (+ y0 hdr-h) rgba)))
              (:shade
               (let* ((bh (max 2 (round (* 2.0f0 scale))))
                      (bw (max 8 (round (* (float size 1.0f0) 1.05f0 scale))))
                      (x0 (round (- pcx (* 0.5f0 (float bw 1.0f0)))))
                      (y0 (round (- pcy (* 0.5f0 (float bh 1.0f0))))))
                 (gfill x0 y0 (+ x0 bw) (+ y0 bh) rgba)))))
          (return-from canvas-draw-window-glyph nil)))
      (case kind
        (:close
         ;; True continuous 2D SDF anti-aliased 45-degree cross in physical pixels!
         (let* ((r (the single-float (* (float size 1.0f0) 0.41f0 scale)))
                (hw (the single-float (max 0.65f0 (* 0.68f0 scale))))
                (pad (the fixnum (ceiling (+ r hw 1.5f0))))
                (bx0 (max cleft (the fixnum (- (floor pcx) pad))))
                (by0 (max ctop (the fixnum (- (floor pcy) pad))))
                (bx1 (min cright (the fixnum (+ (ceiling pcx) pad))))
                (by1 (min cbottom (the fixnum (+ (ceiling pcy) pad))))
                (src-a (ldb (byte 8 24) px32))
                (edge-hi (+ hw 0.52f0)))
           (declare (type single-float r hw edge-hi)
                    (type fixnum pad bx0 by0 bx1 by1)
                    (type (unsigned-byte 8) src-a))
           (when (and (< bx0 bx1) (< by0 by1) (plusp src-a))
             (loop for py fixnum from by0 below by1
                   for fy single-float = (- (+ (float py 1.0f0) 0.5f0) pcy)
                   for row-off fixnum = (the fixnum (* py cw)) do
                     (loop for px fixnum from bx0 below bx1
                           for fx single-float = (- (+ (float px 1.0f0) 0.5f0) pcx) do
                             (let* ((d1sq (%seg-dist-sq fx fy (- r) (- r) r r))
                                    (d2sq (%seg-dist-sq fx fy (- r) r r (- r)))
                                    (d (sqrt (the (single-float 0.0f0) (min d1sq d2sq)))))
                               (declare (type single-float d1sq d2sq d))
                               (when (< d edge-hi)
                                 (let* ((cov (max 0.0f0 (min 1.0f0 (- edge-hi d))))
                                        (op (the (unsigned-byte 8)
                                                 (min 255 (max 0 (the fixnum (round (* cov 255.0f0)))))))
                                        (off (the fixnum (ash (the fixnum (+ row-off px)) 2))))
                                   (declare (type single-float cov)
                                            (type (unsigned-byte 8) op)
                                            (type fixnum off))
                                   (when (plusp op)
                                     (setf (sb-sys:sap-ref-32 sap off)
                                           (pixel-over px32 (sb-sys:sap-ref-32 sap off) op)))))))))))
        (:menu
         ;; Three uniform physical-pixel horizontal bars with exact symmetric spacing
         (let* ((bar-h (the fixnum (max 1 (round (* 1.15f0 scale)))))
                (bar-w (the fixnum (max 6 (round (* (float size 1.0f0) 1.05f0 scale)))))
                (step  (the fixnum (max (+ bar-h 2) (round (* 3.6f0 scale)))))
                (x0    (the fixnum (round (- pcx (* 0.5f0 (float bar-w 1.0f0))))))
                (x1    (the fixnum (+ x0 bar-w)))
                (ymid  (the fixnum (round (- pcy (* 0.5f0 (float bar-h 1.0f0))))))
                (ytop  (the fixnum (- ymid step)))
                (ybot  (the fixnum (+ ymid step))))
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 ytop x1 (+ ytop bar-h) px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 ymid x1 (+ ymid bar-h) px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 ybot x1 (+ ybot bar-h) px32)))
        (:tile
         ;; Uniform physical-pixel tiled split-pane frame with crisp top bar & center split
         (let* ((sw (the fixnum (max 1 (round (* 1.05f0 scale)))))
                (bw (the fixnum (max 8 (round (* (float size 1.0f0) 1.05f0 scale)))))
                (bh (the fixnum (max 7 (round (* (float size 1.0f0) 0.94f0 scale)))))
                (x0 (the fixnum (round (- pcx (* 0.5f0 (float bw 1.0f0))))))
                (y0 (the fixnum (round (- pcy (* 0.5f0 (float bh 1.0f0))))))
                (x1 (the fixnum (+ x0 bw)))
                (y1 (the fixnum (+ y0 bh)))
                (hdr-h (the fixnum (max (+ sw 1) (round (* 2.1f0 scale)))))
                (mx (the fixnum (- (floor (+ x0 x1) 2) (floor sw 2)))))
           (%stroke-phys-rect sap cw cleft ctop cright cbottom x0 y0 x1 y1 sw px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 y0 x1 (+ y0 hdr-h) px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom mx (+ y0 hdr-h) (+ mx sw) y1 px32)))
        (:float
         ;; Uniform physical-pixel overlapping dual-window icon
         (let* ((sw (the fixnum (max 1 (round (* 1.05f0 scale)))))
                (fw (the fixnum (max 6 (round (* (float size 1.0f0) 0.78f0 scale)))))
                (fh (the fixnum (max 6 (round (* (float size 1.0f0) 0.74f0 scale)))))
                (sh (the fixnum (max 2 (round (* 2.6f0 scale)))))
                (tw (the fixnum (+ fw sh)))
                (th (the fixnum (+ fh sh)))
                (bx0 (the fixnum (round (- pcx (* 0.5f0 (float tw 1.0f0))))))
                (by0 (the fixnum (round (- pcy (* 0.5f0 (float th 1.0f0))))))
                (fx0 (the fixnum (+ bx0 sh)))
                (fy0 (the fixnum (+ by0 sh)))
                (hdr-h (the fixnum (max (+ sw 1) (round (* 2.0f0 scale))))))
           (%stroke-phys-rect sap cw cleft ctop cright cbottom bx0 by0 (+ bx0 fw) (+ by0 fh) sw px32)
           (when bg-rgba
             (%fill-phys-rect sap cw cleft ctop cright cbottom fx0 fy0 (+ fx0 fw) (+ fy0 fh) bg32))
           (%stroke-phys-rect sap cw cleft ctop cright cbottom fx0 fy0 (+ fx0 fw) (+ fy0 fh) sw px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom fx0 fy0 (+ fx0 fw) (+ fy0 hdr-h) px32)))
        (:maximize
         ;; Uniform physical-pixel crisp maximize frame with bold title band
         (let* ((sw (the fixnum (max 1 (round (* 1.05f0 scale)))))
                (bw (the fixnum (max 8 (round (* (float size 1.0f0) 1.0f0 scale)))))
                (bh (the fixnum (max 7 (round (* (float size 1.0f0) 0.92f0 scale)))))
                (x0 (the fixnum (round (- pcx (* 0.5f0 (float bw 1.0f0))))))
                (y0 (the fixnum (round (- pcy (* 0.5f0 (float bh 1.0f0))))))
                (hdr-h (the fixnum (max (+ sw 1) (round (* 2.3f0 scale))))))
           (%stroke-phys-rect sap cw cleft ctop cright cbottom x0 y0 (+ x0 bw) (+ y0 bh) sw px32)
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 y0 (+ x0 bw) (+ y0 hdr-h) px32)))
        (:shade
         ;; Uniform physical-pixel crisp horizontal shade bar
         (let* ((bh (the fixnum (max 2 (round (* 2.0f0 scale)))))
                (bw (the fixnum (max 8 (round (* (float size 1.0f0) 1.05f0 scale)))))
                (x0 (the fixnum (round (- pcx (* 0.5f0 (float bw 1.0f0))))))
                (y0 (the fixnum (round (- pcy (* 0.5f0 (float bh 1.0f0)))))))
           (%fill-phys-rect sap cw cleft ctop cright cbottom x0 y0 (+ x0 bw) (+ y0 bh) px32))))))
  nil)

;;; ---------------------------------------------------------------------------
;;; GPU-UI-Aware Image & Offscreen Canvas Blit Primitives
;;; ---------------------------------------------------------------------------

(defun canvas-blit-rgba (canvas rgba-octets sw sh rx ry rw rh
                         &key (alpha 255) (checker-p nil) (linear-p nil))
  "Blit a straight-alpha RGBA8 octet buffer RGBA-OCTETS (SW x SH) onto CANVAS at
logical rectangle (RX, RY, RW, RH), honoring CANVAS's active clip bounds and HiDPI
scale. Uses an interleaved GPU textured quad when CANVAS has an attached GPU display
list, or a zero-allocation CPU premultiplied BGRA blit otherwise."
  (declare (type rgba-canvas canvas)
           (type (simple-array (unsigned-byte 8) (*)) rgba-octets)
           (type fixnum sw sh rx ry rw rh)
           (type (unsigned-byte 8) alpha)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp sw) (plusp sh) (plusp rw) (plusp rh))
    (let* ((sfp (canvas-scale-fp canvas))
           (hi-p (> sfp +canvas-scale-fp-one+))
           (cw (the fixnum (canvas-pixel-width canvas)))
           (ch (the fixnum (canvas-pixel-height canvas)))
           (prx (if hi-p (canvas-scale-px rx sfp) rx))
           (pry (if hi-p (canvas-scale-px ry sfp) ry))
           (prx1 (if hi-p (canvas-scale-px (the fixnum (+ rx rw)) sfp) (the fixnum (+ rx rw))))
           (pry1 (if hi-p (canvas-scale-px (the fixnum (+ ry rh)) sfp) (the fixnum (+ ry rh))))
           (prw (the fixnum (- prx1 prx)))
           (prh (the fixnum (- pry1 pry))))
      (declare (type (unsigned-byte 32) sfp)
               (type fixnum cw ch prx pry prx1 pry1 prw prh))
      (multiple-value-bind (pcx0 pcy0 pcx1 pcy1)
          (if hi-p (%physical-clip-bounds canvas) (%clip-bounds canvas))
        (declare (type fixnum pcx0 pcy0 pcx1 pcy1))
        (let ((x0 (max 0 pcx0 prx))
              (y0 (max 0 pcy0 pry))
              (x1 (min cw pcx1 prx1))
              (y1 (min ch pcy1 pry1)))
          (declare (type fixnum x0 y0 x1 y1))
          (when (and (< x0 x1) (< y0 y1) (plusp prw) (plusp prh))
            (let ((dl (%canvas-gpu-dl canvas)))
              (when (and dl *gpu-ui-blit-hook*)
                (when checker-p
                  ;; Subtle neutral backdrop behind translucent RGBA images on GPU
                  (when *gpu-ui-fill-rect-hook*
                    (funcall (the function *gpu-ui-fill-rect-hook*)
                             dl x0 y0 x1 y1 #x383838FF)))
                (funcall (the function *gpu-ui-blit-hook*)
                         dl rgba-octets nil sw sh prx pry prw prh
                         x0 y0 x1 y1 alpha linear-p)
                (return-from canvas-blit-rgba t)))
            (let ((dst (canvas-sap canvas)))
              (loop for py fixnum from y0 below y1
                    for iy fixnum = (min (the fixnum (1- sh))
                                         (the fixnum (floor (the fixnum (* (- py pry) sh)) prh)))
                    for src-row fixnum = (the fixnum (* iy sw))
                    for dst-row fixnum = (the fixnum (* py cw))
                    for ck-y fixnum = (logand (ash (- py pry) -3) 1) do
                      (loop for px fixnum from x0 below x1
                            for ix fixnum = (min (the fixnum (1- sw))
                                                 (the fixnum (floor (the fixnum (* (- px prx) sw)) prw)))
                            for soff fixnum = (the fixnum (* 4 (the fixnum (+ src-row ix))))
                            for r of-type (unsigned-byte 8) = (aref rgba-octets soff)
                            for g of-type (unsigned-byte 8) = (aref rgba-octets (+ soff 1))
                            for b of-type (unsigned-byte 8) = (aref rgba-octets (+ soff 2))
                            for sa of-type (unsigned-byte 8) = (aref rgba-octets (+ soff 3))
                            for a of-type (unsigned-byte 8) = (if (= alpha 255) sa (ash (+ (* sa alpha) 127) -8))
                            for doff fixnum = (the fixnum (* 4 (the fixnum (+ dst-row px)))) do
                              (cond
                                ((= a 255)
                                 (setf (sb-sys:sap-ref-32 dst doff)
                                       (logior #xFF000000 (ash r 16) (ash g 8) b)))
                                (checker-p
                                 (let* ((ck (if (zerop (logxor ck-y (logand (ash (- px prx) -3) 1))) 46 68))
                                        (inv (- 255 a))
                                        (or-v (ash (+ (* r a) (* ck inv) 127) -8))
                                        (og-v (ash (+ (* g a) (* ck inv) 127) -8))
                                        (ob-v (ash (+ (* b a) (* ck inv) 127) -8)))
                                   (setf (sb-sys:sap-ref-32 dst doff)
                                         (logior #xFF000000 (ash or-v 16) (ash og-v 8) ob-v))))
                                ((plusp a)
                                 (let* ((dp (sb-sys:sap-ref-32 dst doff))
                                        (db (ldb (byte 8 0) dp))
                                        (dg (ldb (byte 8 8) dp))
                                        (dr (ldb (byte 8 16) dp))
                                        (da (ldb (byte 8 24) dp))
                                        (inv (- 255 a))
                                        (or-v (min 255 (ash (+ (* r a) (* dr inv) 127) -8)))
                                        (og-v (min 255 (ash (+ (* g a) (* dg inv) 127) -8)))
                                        (ob-v (min 255 (ash (+ (* b a) (* db inv) 127) -8)))
                                        (oa-v (min 255 (+ a (ash (+ (* da inv) 127) -8)))))
                                   (setf (sb-sys:sap-ref-32 dst doff)
                                         (logior (ash oa-v 24) (ash or-v 16) (ash og-v 8) ob-v))))))))
              t))))))

(defun canvas-blit-bgra-canvas (dst-canvas src-canvas rx ry rw rh
                                &key (alpha 255) (linear-p nil))
  "Blit a premultiplied BGRA8888 RGBA-CANVAS SRC-CANVAS into DST-CANVAS at logical
rectangle (RX, RY, RW, RH), honoring DST-CANVAS's active clip bounds and HiDPI scale.
Uses an interleaved zero-swizzle GPU textured quad when DST-CANVAS has an attached GPU
display list, or a zero-allocation CPU nearest-neighbor blit otherwise."
  (declare (type rgba-canvas dst-canvas src-canvas)
           (type fixnum rx ry rw rh)
           (type (unsigned-byte 8) alpha)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp rw) (plusp rh))
    (let ((sw (the fixnum (canvas-pixel-width src-canvas)))
          (sh (the fixnum (canvas-pixel-height src-canvas)))
          (sstride (the fixnum (canvas-stride src-canvas)))
          (src-sap (canvas-sap src-canvas))
          (dw (the fixnum (canvas-pixel-width dst-canvas)))
          (dh (the fixnum (canvas-pixel-height dst-canvas)))
          (dstride (the fixnum (canvas-stride dst-canvas)))
          (dst-sap (canvas-sap dst-canvas))
          (sfp (the (unsigned-byte 32) (canvas-scale-fp dst-canvas))))
      (declare (type fixnum sw sh sstride dw dh dstride)
               (type sb-sys:system-area-pointer src-sap dst-sap))
      (when (and (plusp sw) (plusp sh) (plusp dw) (plusp dh))
        (let* ((hi-p (> sfp +canvas-scale-fp-one+))
               (prx (if hi-p (the fixnum (canvas-scale-px rx sfp)) rx))
               (pry (if hi-p (the fixnum (canvas-scale-px ry sfp)) ry))
               (prx1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ rx rw)) sfp))
                         (the fixnum (+ rx rw))))
               (pry1 (if hi-p (the fixnum (canvas-scale-px (the fixnum (+ ry rh)) sfp))
                         (the fixnum (+ ry rh))))
               (prw (the fixnum (- prx1 prx)))
               (prh (the fixnum (- pry1 pry))))
          (declare (type fixnum prx pry prx1 pry1 prw prh))
          (multiple-value-bind (pcx0 pcy0 pcx1 pcy1)
              (if hi-p (%physical-clip-bounds dst-canvas) (%clip-bounds dst-canvas))
            (declare (type fixnum pcx0 pcy0 pcx1 pcy1))
            (let ((x0 (max 0 pcx0 prx))
                  (y0 (max 0 pcy0 pry))
                  (x1 (min dw pcx1 prx1))
                  (y1 (min dh pcy1 pry1)))
              (declare (type fixnum x0 y0 x1 y1))
              (when (and (< x0 x1) (< y0 y1) (plusp prw) (plusp prh))
                (let ((dl (%canvas-gpu-dl dst-canvas)))
                  (when (and dl *gpu-ui-blit-hook*)
                    (funcall (the function *gpu-ui-blit-hook*)
                             dl src-canvas t sw sh prx pry prw prh
                             x0 y0 x1 y1 alpha linear-p)
                    (return-from canvas-blit-bgra-canvas t)))
                (if (and (= sw prw) (= sh prh))
                    ;; Exact 1:1 physical pixel blit: row-wise memcpy (~24x faster than per-pixel floor)
                    (let ((sx0-bytes (the fixnum (ash (the fixnum (- x0 prx)) 2)))
                          (dx0-bytes (the fixnum (ash x0 2)))
                          (row-bytes (the fixnum (ash (the fixnum (- x1 x0)) 2))))
                      (declare (type fixnum sx0-bytes dx0-bytes row-bytes))
                      (loop for py fixnum from y0 below y1
                            for sy fixnum = (the fixnum (- py pry))
                            do (%sap-memcpy
                                (sb-sys:sap+ dst-sap (the fixnum (+ (the fixnum (* py dstride)) dx0-bytes)))
                                (sb-sys:sap+ src-sap (the fixnum (+ (the fixnum (* sy sstride)) sx0-bytes)))
                                row-bytes)))
                    ;; Scaled blit: 24-bit fixed-point DDA eliminates per-pixel integer division
                    (let* ((max-sx (the fixnum (1- sw)))
                           (max-sy (the fixnum (1- sh)))
                           (step-x (the fixnum (floor (the fixnum (ash sw 24)) prw)))
                           (start-sx (the fixnum (floor (the fixnum (ash (the fixnum (* (the fixnum (- x0 prx)) sw)) 24)) prw))))
                      (declare (type fixnum max-sx max-sy step-x start-sx))
                      (loop for py fixnum from y0 below y1
                            for sy fixnum = (min max-sy
                                                 (the fixnum (floor (the fixnum (* (the fixnum (- py pry)) sh)) prh)))
                            for srow fixnum = (the fixnum (* sy sstride))
                            for drow fixnum = (the fixnum (* py dstride)) do
                              (loop for px fixnum from x0 below x1
                                    for sx-fp fixnum = start-sx then (the fixnum (+ sx-fp step-x))
                                    for sx fixnum = (min max-sx (the fixnum (ash sx-fp -24)))
                                    do (setf (sb-sys:sap-ref-32 dst-sap (the fixnum (+ drow (the fixnum (ash px 2)))))
                                             (sb-sys:sap-ref-32 src-sap (the fixnum (+ srow (the fixnum (ash sx 2))))))))))
                t))))))))
