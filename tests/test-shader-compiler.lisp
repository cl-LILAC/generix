;;;; Standalone unit & CPU-canvas verification suite for Generix's in-tree
;;;; Common Lisp -> GLSL ES 3.00 shader compiler & built-in shader library.
;;;; Run from repo root:
;;;;   sbcl --noinform --non-interactive --load tests/test-shader-compiler.lisp

(require :asdf)
(let* ((test-dir (make-pathname :name nil :type nil :defaults *load-truename*))
       (repo-root (truename (merge-pathnames "../" test-dir))))
  (asdf:load-asd (merge-pathnames "generix.asd" repo-root))
  (asdf:load-system :generix/base)
  (load (merge-pathnames "test-helpers.lisp" test-dir)))

(defpackage #:generix.shader-tests
  (:use #:cl #:generix.test-helpers)
  (:local-nicknames (#:sh #:generix.shader)
                    (#:cv #:generix.canvas)
                    (#:th #:generix.theme)))

(in-package #:generix.shader-tests)

(defmacro check (label &body body)
  `(run-check ,label ,@body))

(defun %read-canvas-px32 (canvas px py)
  (let ((sap (cv:canvas-sap canvas))
        (stride (cv:canvas-stride canvas)))
    (sb-sys:sap-ref-32 sap (+ (* py stride) (ash px 2)))))

(defun %valid-premul-px32-p (px32)
  (let ((a (ldb (byte 8 24) px32))
        (r (ldb (byte 8 16) px32))
        (g (ldb (byte 8  8) px32))
        (b (ldb (byte 8  0) px32)))
    (and (<= r a) (<= g a) (<= b a))))

(defun %canvas-stats (canvas)
  "Return (VALUES ALL-VALID-PREMUL-P DISTINCT-PIXEL-COUNT MEAN-R MEAN-G MEAN-B NONZERO-COUNT)."
  (let* ((pw (cv:canvas-pixel-width canvas))
         (ph (cv:canvas-pixel-height canvas))
         (seen (make-hash-table :test #'eql))
         (all-valid t)
         (sum-r 0) (sum-g 0) (sum-b 0) (nonzero 0)
         (total (* pw ph)))
    (dotimes (py ph)
      (dotimes (px pw)
        (let ((px32 (%read-canvas-px32 canvas px py)))
          (unless (%valid-premul-px32-p px32)
            (setf all-valid nil))
          (unless (zerop px32)
            (incf nonzero))
          (setf (gethash px32 seen) t)
          (incf sum-r (ldb (byte 8 16) px32))
          (incf sum-g (ldb (byte 8  8) px32))
          (incf sum-b (ldb (byte 8  0) px32)))))
    (values all-valid
            (hash-table-count seen)
            (/ (float sum-r 1.0f0) (max 1 total))
            (/ (float sum-g 1.0f0) (max 1 total))
            (/ (float sum-b 1.0f0) (max 1 total))
            nonzero)))

(defun %signals-compile-error-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (sh:shader-compile-error (c)
      (and (stringp (sh:shader-error-message c))
           (plusp (length (sh:shader-error-message c)))))))

(defun run-shader-compiler-tests ()
  (with-checks ("generix-shader-compiler")

    ;; -----------------------------------------------------------------------
    ;; 1. Built-in Library Registration & Metadata
    ;; -----------------------------------------------------------------------
    (let ((expected '(:litho-archival :motif-woven-sheen :aurora-wave
                      :cadr-blueprint :plasma-prism :litho-bevel-sheen)))
      (check "All 6 built-in shaders register cleanly with valid GLSL ES 3.00 and zero faults"
        (every (lambda (name)
                 (let ((p (sh:find-shader name)))
                   (and p
                        (not (sh:shader-faulted-p p))
                        (null (sh:shader-last-error p))
                        (>= (sh:shader-revision p) 1)
                        (stringp (sh:shader-glsl p))
                        (search "#version 300 es" (sh:shader-glsl p))
                        (search "precision highp float;" (sh:shader-glsl p))
                        (search "out vec4 fragColor;" (sh:shader-glsl p))
                        (search "void main()" (sh:shader-glsl p))
                        (functionp (sh:shader-cpu-fn p))
                        (consp (sh:shader-uniform-specs p))
                        (plusp (length (sh:shader-source-string p)))
                        (plusp (length (sh:shader-title p))))))
               expected))

      (check "shaders-by-kind partitions built-in shaders into :backdrop, :effect, and :finish"
        (and (>= (length (sh:shaders-by-kind :backdrop)) 4)
             (>= (length (sh:shaders-by-kind :effect)) 1)
             (>= (length (sh:shaders-by-kind :finish)) 1)
             (member :litho-archival (mapcar #'sh:shader-name (sh:shaders-by-kind :backdrop)))
             (member :plasma-prism (mapcar #'sh:shader-name (sh:shaders-by-kind :effect)))
             (member :litho-bevel-sheen (mapcar #'sh:shader-name (sh:shaders-by-kind :finish)))))

      (check "Shared procedural helpers register in *shader-functions*"
        (let ((fns (sh:list-shader-fns)))
          (every (lambda (k) (and (member k fns) (sh:find-shader-fn k)))
                 '(:hash21 :value-noise :fbm2 :rot2 :sd-rounded-box :palette-cos))))

      (check "shader-uniform-default-alist and shader-theme-uniforms return valid uniform bindings"
        (let ((defs (sh:shader-uniform-default-alist :litho-archival))
              (theme-u (sh:shader-theme-uniforms (th:active-theme)))
              (chrome-u (sh:shader-theme-uniforms (th:active-theme) :surface :chrome)))
          (and (assoc :u-grain defs)
               (assoc :u-base theme-u)
               (assoc :u-accent theme-u)
               (assoc :u-ink theme-u)
               (assoc :u-hi theme-u)
               (assoc :u-lo theme-u)
               (= 4 (length (cdr (assoc :u-base theme-u))))
               (= 4 (length (cdr (assoc :u-base chrome-u))))))))

    ;; -----------------------------------------------------------------------
    ;; 2. Type Inference, Operators, Swizzles, Control Flow, Loops & Textures
    ;; -----------------------------------------------------------------------
    (check "GLSL codegen handles scalars, vectors, ivec, matrices, broadcasting, and swizzles"
      (multiple-value-bind (glsl specs)
          (sh:compile-shader-glsl
           '((let* (((s :float) 0.5)
                    ((n :int) 2)
                    (v2 (vec2 (.x uv) (.y uv)))
                    (iv (ivec2 n 3))
                    (v3 (* s (vec3 v2 1.0)))
                    (v3b (+ (vec3 0.1 0.2 0.3) (.zyx v3)))
                    (m2 (mat2 1.0 0.0 0.0 1.0))
                    (m3 (* (mat3 1.0) (mat3 0.5)))
                    (rv (* m2 (swizzle v2 :yx)))
                    (v3c (* m3 v3b))
                    (tex (sample u-tex rv))
                    (tsz (tex-size u-tex)))
               (vec4 (+ (vrgb tex) (.rgb (vec4 v3c 1.0)) (float (.x tsz)) (float (.x iv)))
                     1.0)))
           :uniforms '((u-tex :sampler2d)))
        (and (= (length specs) 1)
             (search "uniform sampler2D u_tex;" glsl)
             (search "texture(u_tex," glsl)
             (search "textureSize(u_tex, 0)" glsl)
             (search ".zyx" glsl)
             (search ".yx" glsl)
             (search "mat2(" glsl)
             (search "mat3(" glsl)
             (search "ivec2(" glsl))))

    (check "GLSL codegen handles if (ternary & block), cond, when, unless, logical ops & comparisons"
      (multiple-value-bind (glsl)
          (sh:compile-shader-glsl
           '((let* ((flag (and (> (.x uv) 0.2) (or (< (.y uv) 0.8) (not (= (.x uv) 0.5)))))
                    (a (if flag 0.9 0.1))
                    (b (if (/= a 0.0)
                           (let ((tmp (* a 0.5)))
                             (+ tmp 0.25))
                           (let ((tmp 0.1))
                             tmp)))
                    (c (cond ((< (.x uv) 0.3) 0.2)
                             ((<= (.x uv) 0.7) 0.5)
                             (t 0.8))))
               (when (>= (.y uv) 0.99)
                 (setf c 1.0))
               (unless (< c 0.0)
                 (setf (.x uv) (+ (.x uv) 0.0)))
               (vec4 a b c 1.0))))
        (and (search "&&" glsl)
             (search "||" glsl)
             (search "==" glsl)
             (search "!=" glsl)
             (search "?" glsl)
             (search "if (" glsl)
             (search "else {" glsl))))

    (check "GLSL codegen and CPU evaluator handle dotimes, for loops, setf swizzles, and parallel let"
      (multiple-value-bind (prog ok err)
          (sh:compile-shader-from-string
           "(let ((acc 0.0)
                  (v (vec4 0.0 0.0 0.0 1.0)))
              (dotimes (i 4)
                (setf acc (+ acc 0.1)))
              (for (k 0 6 2)
                (setf acc (+ acc 0.05)))
              (let ((a 0.2) (b 0.8))
                (let ((a b) (b a))
                  (setf (.xy v) (vec2 a b))))
              (setf (.z v) acc)
              v)"
           :name :test-loops-and-setf)
        (unwind-protect
             (multiple-value-bind (r g b a) (sh:shader-eval-cpu prog 0.5 0.5 16 16)
               (and ok (null err)
                    (search "for (int i = 0; i < 4; i++)" (sh:shader-glsl prog))
                    (search "for (int k = 0; k < 6; k += 2)" (sh:shader-glsl prog))
                    (search "v.xy =" (sh:shader-glsl prog))
                    (< (abs (- r 0.8f0)) 0.01f0)
                    (< (abs (- g 0.2f0)) 0.01f0)
                    (< (abs (- b 0.55f0)) 0.01f0)
                    (< (abs (- a 1.0f0)) 0.01f0)))
          (sh:remove-shader :test-loops-and-setf))))

    (check "GLSL discard statement compiles cleanly and CPU discard returns transparent zero"
      (multiple-value-bind (prog ok err)
          (sh:compile-shader-from-string
           "(progn
              (when (< (.x uv) 0.5)
                (discard))
              (vec4 1.0 0.5 0.25 1.0))"
           :name :test-discard)
        (unwind-protect
             (multiple-value-bind (r0 g0 b0 a0) (sh:shader-eval-cpu prog 0.25 0.5 16 16)
               (multiple-value-bind (r1 g1 b1 a1) (sh:shader-eval-cpu prog 0.75 0.5 16 16)
                 (and ok (null err)
                      (search "discard;" (sh:shader-glsl prog))
                      (= r0 0.0f0) (= g0 0.0f0) (= b0 0.0f0) (= a0 0.0f0)
                      (= r1 1.0f0) (= g1 0.5f0) (= b1 0.25f0) (= a1 1.0f0))))
          (sh:remove-shader :test-discard))))

    ;; -----------------------------------------------------------------------
    ;; 3. Transitive Helper Emission & Cycle Detection
    ;; -----------------------------------------------------------------------
    (check "Transitive helper functions emit in topological dependency order (hash21 < value_noise < fbm2)"
      (multiple-value-bind (glsl)
          (sh:compile-shader-glsl '((let ((v (fbm2 (* uv 4.0)))) (vec4 v v v 1.0))))
        (let ((p-hash (search "float hash21(" glsl))
              (p-vn   (search "float value_noise(" glsl))
              (p-fbm  (search "float fbm2(" glsl))
              (p-main (search "void main()" glsl)))
          (and p-hash p-vn p-fbm p-main
               (< p-hash p-vn p-fbm p-main)))))

    (check "Recursive shader function cycles (direct & mutual) signal shader-compile-error"
      (unwind-protect
           (progn
             (sh:define-shader-fn %test-self-rec ((x :float)) :float
               (%test-self-rec x))
             (sh:define-shader-fn %test-cyc-a ((x :float)) :float
               (%test-cyc-b x))
             (sh:define-shader-fn %test-cyc-b ((x :float)) :float
               (%test-cyc-a x))
             (and (%signals-compile-error-p
                   (lambda () (sh:compile-shader-glsl '((vec4 (%test-self-rec 1.0) 0.0 0.0 1.0)))))
                  (%signals-compile-error-p
                   (lambda () (sh:compile-shader-glsl '((vec4 (%test-cyc-a 1.0) 0.0 0.0 1.0)))))))
        (remhash :%test-self-rec sh:*shader-functions*)
        (remhash :%test-cyc-a sh:*shader-functions*)
        (remhash :%test-cyc-b sh:*shader-functions*)))

    ;; -----------------------------------------------------------------------
    ;; 4. Reusable Shader Macros (define-shader-macro)
    ;; -----------------------------------------------------------------------
    (check "define-shader-macro expands recursively before type-checking and matches CPU eval"
      (unwind-protect
           (progn
             (sh:define-shader-macro %test-gray (v)
               `(vec4 ,v ,v ,v 1.0))
             (sh:define-shader-macro %test-half-gray (v)
               `(%test-gray (* ,v 0.5)))
             (multiple-value-bind (prog ok err)
                 (sh:compile-shader-from-string "(%test-half-gray 0.8)" :name :test-macro-shader)
               (unwind-protect
                    (multiple-value-bind (r g b a) (sh:shader-eval-cpu prog 0.5 0.5 16 16)
                      (and ok (null err)
                           (< (abs (- r 0.4f0)) 0.01f0)
                           (< (abs (- g 0.4f0)) 0.01f0)
                           (< (abs (- b 0.4f0)) 0.01f0)
                           (< (abs (- a 1.0f0)) 0.01f0)))
                 (sh:remove-shader :test-macro-shader))))
        (remhash :%test-gray sh:*shader-macros*)
        (remhash :%test-half-gray sh:*shader-macros*)))

    ;; -----------------------------------------------------------------------
    ;; 5. Compile Error Diagnostics
    ;; -----------------------------------------------------------------------
    (check "Compile errors signal shader-compile-error on type mismatch, bad swizzle, unknown var, bad return & non-const loop"
      (and (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((vec4 (+ 1 2.0) 0.0 0.0 1.0)))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((vec4 (.xw uv) 0.0 1.0)))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((vec4 (.xr (vec4 1.0)) 0.0 1.0)))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((vec4 unknown-symbol 0.0 0.0 1.0)))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((vec3 1.0 0.5 0.25)))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((let ((n 4)) (dotimes (i n) (setf n 1)) (vec4 1.0))))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((progn (setf u-time 1.0) (vec4 1.0))))))
           (%signals-compile-error-p
            (lambda () (sh:compile-shader-glsl '((let ((v (vec4 1.0))) (setf (.xx v) (vec2 1.0)) v)))))))

    ;; -----------------------------------------------------------------------
    ;; 6. Fault Guard Live Hot-Reload & Recovery
    ;; -----------------------------------------------------------------------
    (check "Fault Guard preserves last-good GLSL, CPU evaluator & revision on compile/syntax errors and recovers on fix"
      (unwind-protect
           (multiple-value-bind (p1 ok1 err1)
               (sh:compile-shader-from-string
                "(define-shader :test-fault-guard (:title \"FG Test\" :kind :effect)
                   (vec4 0.2 0.4 0.8 1.0))")
             (let ((good-glsl (sh:shader-glsl p1))
                   (good-fn   (sh:shader-cpu-fn p1)))
               ;; Break with a type error
               (multiple-value-bind (p2 ok2 err2)
                   (sh:compile-shader-from-string
                    "(define-shader :test-fault-guard (:title \"FG Test\" :kind :effect)
                       (vec3 1.0 0.0 0.0))")
                 ;; Break with reader syntax error & blocked #. read-eval
                 (multiple-value-bind (p3 ok3 err3)
                     (sh:compile-shader-from-string "(vec4 #.(+ 1 2) 0.0 0.0 1.0)"
                                                    :name :test-fault-guard)
                   (multiple-value-bind (r-still g-still b-still a-still)
                       (sh:shader-eval-cpu p1 0.5 0.5 16 16)
                     (let ((glsl-during-fault (sh:shader-glsl p1))
                           (fn-during-fault   (sh:shader-cpu-fn p1))
                           (rev-during-fault  (sh:shader-revision p1))
                           (faulted-during    (sh:shader-faulted-p p1)))
                       ;; Recover with valid v2
                       (multiple-value-bind (p4 ok4 err4)
                           (sh:compile-shader-from-string
                            "(define-shader :test-fault-guard (:title \"FG Test v2\" :kind :effect)
                               (vec4 0.9 0.1 0.3 1.0))")
                         (multiple-value-bind (r-new g-new b-new a-new)
                             (sh:shader-eval-cpu p4 0.5 0.5 16 16)
                           (and ok1 (null err1)
                                (eq p1 p2) (not ok2) (stringp err2)
                                (eq p1 p3) (not ok3) (stringp err3)
                                faulted-during
                                (string= good-glsl glsl-during-fault)
                                (eq good-fn fn-during-fault)
                                (= 1 rev-during-fault)
                                (eq p1 p4) ok4 (null err4)
                                (not (sh:shader-faulted-p p4))
                                (null (sh:shader-last-error p4))
                                (= 2 (sh:shader-revision p4))
                                (not (string= good-glsl (sh:shader-glsl p4)))
                                (< (abs (- r-still 0.2f0)) 0.01f0)
                                (< (abs (- g-still 0.4f0)) 0.01f0)
                                (< (abs (- b-still 0.8f0)) 0.01f0)
                                (< (abs (- a-still 1.0f0)) 0.01f0)
                                (< (abs (- r-new 0.9f0)) 0.01f0)
                                (< (abs (- g-new 0.1f0)) 0.01f0)
                                (< (abs (- b-new 0.3f0)) 0.01f0)
                                (< (abs (- a-new 1.0f0)) 0.01f0))))))))))
        (sh:remove-shader :test-fault-guard)))

    ;; Separate crisp check confirming faulted-p & revision BEFORE recovery
    (check "Fault Guard flags shader-faulted-p and preserves revision immediately after failure"
      (unwind-protect
           (multiple-value-bind (p1 ok1)
               (sh:compile-shader-from-string "(vec4 0.25 0.5 0.75 1.0)" :name :test-fg-mid)
             (let ((good-glsl (sh:shader-glsl p1))
                   (good-fn   (sh:shader-cpu-fn p1)))
               (multiple-value-bind (p2 ok2 err2)
                   (sh:compile-shader-from-string "(vec4 (+ 1 2.0) 0.0 0.0 1.0)" :name :test-fg-mid)
                 (and ok1 (eq p1 p2) (not ok2) (stringp err2)
                      (sh:shader-faulted-p p2)
                      (stringp (sh:shader-last-error p2))
                      (= 1 (sh:shader-revision p2))
                      (string= good-glsl (sh:shader-glsl p2))
                      (eq good-fn (sh:shader-cpu-fn p2))))))
        (sh:remove-shader :test-fg-mid)))

    ;; -----------------------------------------------------------------------
    ;; 7. CPU Fallback Evaluator & RGBA-CANVAS Rendering (1x, Downsample, HiDPI 2x)
    ;; -----------------------------------------------------------------------
    (check "All 6 built-in shaders render distinct, non-uniform valid premultiplied pixels to RGBA-CANVAS"
      (let ((names '(:litho-archival :motif-woven-sheen :aurora-wave
                     :cadr-blueprint :plasma-prism :litho-bevel-sheen))
            (means nil)
            (all-ok t))
        (dolist (name names)
          (let ((canvas (cv:make-rgba-canvas 64 48)))
            (unwind-protect
                 (progn
                   (sh:shader-render-to-canvas name canvas :time 1.25f0)
                   (multiple-value-bind (valid-p distinct mr mg mb nonzero)
                       (%canvas-stats canvas)
                     (unless (and valid-p (> distinct 8) (= nonzero (* 64 48)))
                       (setf all-ok nil))
                     (push (list name mr mg mb) means)))
              (cv:destroy-rgba-canvas canvas))))
        ;; Verify shaders produce distinct mean colors (not identical fallbacks)
        (let ((distinct-pairs 0))
          (loop for (a . rest) on means do
            (dolist (b rest)
              (let ((dist (+ (abs (- (second a) (second b)))
                             (abs (- (third a) (third b)))
                             (abs (- (fourth a) (fourth b))))))
                (when (> dist 5.0f0)
                  (incf distinct-pairs)))))
          (and all-ok (>= distinct-pairs 12)))))

    (check "Translucent shader premultiplies BGRA8888 correctly into RGBA-CANVAS"
      (unwind-protect
           (multiple-value-bind (prog ok)
               (sh:compile-shader-from-string "(vec4 1.0 0.5 0.0 0.5)" :name :test-premul)
             (let ((canvas (cv:make-rgba-canvas 8 8)))
               (unwind-protect
                    (progn
                      (sh:shader-render-to-canvas prog canvas)
                      (let* ((px32 (%read-canvas-px32 canvas 4 4))
                             (a (ldb (byte 8 24) px32))
                             (r (ldb (byte 8 16) px32))
                             (g (ldb (byte 8  8) px32))
                             (b (ldb (byte 8  0) px32)))
                        (and ok
                             (%valid-premul-px32-p px32)
                             (<= 127 a 128)
                             (<= 127 r 128)
                             (<= 63 g 65)
                             (= b 0))))
                 (cv:destroy-rgba-canvas canvas))))
        (sh:remove-shader :test-premul)))

    (check "Downsample rendering and HiDPI 2.0x physical backing fill work cleanly"
      (let ((c-ds (cv:make-rgba-canvas 33 25))
            (c-hi (cv:make-rgba-canvas 40 30 :scale-fp 131072))) ; 2.0x -> 80x60 physical
        (unwind-protect
             (progn
               (sh:shader-render-to-canvas :plasma-prism c-ds :time 0.7f0 :downsample 2)
               (sh:shader-render-to-canvas :litho-archival c-hi :time 0.0f0)
               (multiple-value-bind (valid-ds distinct-ds mr1 mg1 mb1 nonzero-ds)
                   (%canvas-stats c-ds)
                 (declare (ignore mr1 mg1 mb1))
                 (multiple-value-bind (valid-hi distinct-hi mr2 mg2 mb2 nonzero-hi)
                     (%canvas-stats c-hi)
                   (declare (ignore mr2 mg2 mb2))
                   (and valid-ds (> distinct-ds 4) (= nonzero-ds (* 33 25))
                        (= (cv:canvas-pixel-width c-hi) 80)
                        (= (cv:canvas-pixel-height c-hi) 60)
                        valid-hi (> distinct-hi 8) (= nonzero-hi (* 80 60))
                        ;; Bottom-right physical quadrant (x=79, y=59) is filled!
                        (not (zerop (%read-canvas-px32 c-hi 79 59)))))))
          (cv:destroy-rgba-canvas c-ds)
          (cv:destroy-rgba-canvas c-hi))))

    ;; -----------------------------------------------------------------------
    ;; 7b. Single-Source-of-Truth glisp Delegation & Dual GLES Target
    ;; -----------------------------------------------------------------------
    (check "generix.shader delegates single-source-of-truth registry & compiler to cl-LILAC/glisp"
      (and (eq (find-symbol "*SHADERS*" '#:generix.shader)
               (find-symbol "*SHADERS*" '#:glisp))
           (eq sh:*shaders* glisp:*shaders*)
           (search "#version 100" (sh:shader-glsl-for :litho-archival :version :es100 :precision :mediump))
           (search "precision mediump float;" (sh:shader-glsl-for :aurora-wave :version :es100 :precision :mediump))))

    ;; -----------------------------------------------------------------------
    ;; 8. Exported Docstring Audit
    ;; -----------------------------------------------------------------------
    (check "Every external symbol of GENERIX.SHADER carries a non-empty docstring"
      (let ((pkg (find-package '#:generix.shader))
            (missing nil)
            (wb-pkg (find-package '#:generix.workbench)))
        (if (and wb-pkg (find-symbol "AUDIT-EXPORTED-DOCSTRINGS" wb-pkg)
                 (fboundp (find-symbol "AUDIT-EXPORTED-DOCSTRINGS" wb-pkg)))
            (setf missing (funcall (find-symbol "AUDIT-EXPORTED-DOCSTRINGS" wb-pkg)
                                   '(:generix.shader)))
            (do-external-symbols (s pkg)
              (flet ((chk (kind doc)
                       (unless (and (stringp doc)
                                    (plusp (length (string-trim '(#\Space #\Tab #\Newline) doc))))
                         (push (list pkg s kind) missing))))
                (when (find-class s nil) (chk :class (documentation s 'type)))
                (when (boundp s) (chk :variable (documentation s 'variable)))
                (when (fboundp s) (chk :function (documentation s 'function))))))
        (when missing
          (format t "  Missing docstrings: ~S~%" missing))
        (null missing)))))

(run-shader-compiler-tests)
