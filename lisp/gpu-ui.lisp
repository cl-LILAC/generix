;;;; Phase A Full-Desktop Shader-Drawn GPU UI Renderer (GENERIX.GPU-UI)
;;;;
;;;; Replaces CPU RGBA-CANVAS software rasterization across native Generix
;;;; windows and desktop chrome overlays with a 0 B steady-state display-list
;;;; recorder + unified FreeType glyph & Chroma Lithograph icon GPU atlas +
;;;; 1-draw-call glisp instanced vertex/fragment shader renderer.
;;;;
;;;; Execution tiers:
;;;;   1. Tier 0 Shared-Context (live libhal_wlroots.so GLES 3.x instanced or
;;;;      GLES 2.0 expanded quad VBO): reuses wlroots' own EGL context directly
;;;;      with zero second Mesa context (~50 MB RSS saved) and zero DMA-BUF sync.
;;;;   2. Standalone glisp/egl fallback (headless Pixman / mock / visual parity):
;;;;      runs the exact same glisp shaders via glisp/egl with readback support.
;;;;
;;;; Automatically selects a 4-instruction branch-free flat shader and compact
;;;; 512x512 atlas when GENERIX.THEME:*MINIMAL-SESSION-P* is true (--minimal).

(defpackage #:generix.gpu-ui
  (:nicknames #:gx.gpu-ui)
  (:use #:cl)
  (:export
   #:*gpu-ui-enabled-p*
   #:*gpu-ui-materials-mode*
   #:*gpu-ui-pointer-style*
   #:*gpu-ui-pointer-diameter*
   #:*gpu-ui-pointer-intensity*
   #:gpu-ui-available-p
   #:gpu-ui-tier0-available-p
   #:gpu-display-list
   #:make-gpu-display-list
   #:gpu-dl-reset
   #:gpu-dl-count
   #:gpu-dl-capacity
   #:gpu-dl-flush-to-hal
   #:gpu-dl-flush-to-target
   #:gpu-dl-destroy
   #:gpu-ui-shutdown
   #:gpu-ui-shutdown-hal
   #:gpu-ui-stats
   #:gpu-ui-atlas-glyph-count
   #:gpu-ui-atlas-icon-count
   #:gpu-ui-record-glyph-codepoint
   #:gpu-ui-desired-mode
   #:gpu-ui-overlay-mode
   #:gpu-ui-attach-overlay
   #:gpu-ui-detach-overlay
   #:gpu-ui-flush-overlay))

(in-package #:generix.gpu-ui)

;;; ---------------------------------------------------------------------------
;;; Configuration & Constants
;;; ---------------------------------------------------------------------------

(defvar *gpu-ui-enabled-p* nil
  "When non-NIL, native Generix windows and desktop chrome overlays render via
the 1-draw-call glisp GPU shader UI pipeline instead of CPU RGBA-CANVAS.")

(defvar *gpu-ui-materials-mode* :rich
  "Procedural GPU surface material mode (:INSANE, :RICH, :SUBTLE, or :OFF; always :OFF in --minimal).
Controls Chroma Lithograph cotton-paper weave & grazing light, Motif brushed anodized metal
& prismatic pointer catch-light, monochrome CRT/LCD scanline bloom (:INSANE), and smooth shadows.")

(defvar *gpu-ui-pointer-style* :auto
  "Decoupled GPU-UI pointer highlight style (:AUTO, :OFF, :WHITE, :WARM, or :PRISMATIC).")

(defvar *gpu-ui-pointer-diameter* 320
  "GPU-UI pointer highlight diameter in physical pixels (60..720).")

(defvar *gpu-ui-pointer-intensity* 100
  "GPU-UI pointer highlight intensity percentage (0..200; 0 disables hover glow).")

(defparameter *gpu-ui-env-vec*
  (make-array 4 :element-type 'single-float :initial-element 0.0f0))

(defparameter *gpu-ui-ptr-vec*
  (make-array 4 :element-type 'single-float :initial-element 0.0f0))

(defun %fill-ui-env (pointer-x pointer-y)
  "Populate *GPU-UI-ENV-VEC* and *GPU-UI-PTR-VEC* (0 B GC) and return (VALUES PX PY MAT-MODE MAT-STRENGTH)."
  (let* ((px (if pointer-x (float pointer-x 1.0f0) -10000.0f0))
         (py (if pointer-y (float pointer-y 1.0f0) -10000.0f0))
         (insane-p (eq *gpu-ui-materials-mode* :insane))
         (mono-p (generix.theme:mono-theme-p (generix.theme:active-theme)))
         (litho-p (generix.theme:litho-theme-p (generix.theme:active-theme)))
         (mode (cond
                 ((or (eq *gpu-ui-materials-mode* :off)
                      (and mono-p (not insane-p)))
                  0.0f0)
                 (mono-p 3.0f0)
                 (litho-p 1.0f0)
                 (t 2.0f0)))
         (strength (cond
                     ((zerop mode) 0.0f0)
                     ((eq *gpu-ui-materials-mode* :subtle) 0.5f0)
                     (insane-p 2.0f0)
                     (t 1.0f0)))
         (pstyle-code
           (case *gpu-ui-pointer-style*
             (:off       0.0f0)
             (:white     1.0f0)
             (:warm      2.0f0)
             (:prismatic 3.0f0)
             (otherwise
              (cond ((zerop mode) 0.0f0)
                    (insane-p 3.0f0)
                    (litho-p 2.0f0)
                    (t 1.0f0)))))
         (pradius (* 0.5f0 (float (max 60 (min 720 *gpu-ui-pointer-diameter*)) 1.0f0)))
         (pint (if (zerop pstyle-code)
                   0.0f0
                   (* 0.01f0 (float (max 0 (min 200 *gpu-ui-pointer-intensity*)) 1.0f0))))
         (v *gpu-ui-env-vec*)
         (pv *gpu-ui-ptr-vec*))
    (setf (aref v 0) px
          (aref v 1) py
          (aref v 2) mode
          (aref v 3) strength
          (aref pv 0) pstyle-code
          (aref pv 1) pradius
          (aref pv 2) pint
          (aref pv 3) (if (eq *gpu-ui-pointer-style* :auto) 0.0f0 1.0f0))
    (values px py mode strength)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +gpu-ui-floats-per-prim+ 24)
  (defconstant +gpu-ui-bytes-per-prim+  96)
  (defconstant +gpu-ui-default-cap+     16384)
  (defconstant +gpu-ui-glyph-scratch+   (* 128 128)))

;;; ---------------------------------------------------------------------------
;;; FreeType Glyph Extractor FFI (build/libgenerix_font.so)
;;; ---------------------------------------------------------------------------

(defvar *addr-ft-get-glyph* :unprobed)

(defun %probe-ft-get-glyph ()
  (when (eq *addr-ft-get-glyph* :unprobed)
    (setf *addr-ft-get-glyph*
          (or (sb-sys:find-dynamic-foreign-symbol-address "generix_font_get_glyph")
              (sb-sys:find-foreign-symbol-address "generix_font_get_glyph"))))
  *addr-ft-get-glyph*)

(defvar *glyph-metrics-buf*
  (make-array 6 :element-type '(signed-byte 32) :initial-element 0))
(defvar *glyph-alpha-buf*
  (make-array +gpu-ui-glyph-scratch+ :element-type '(unsigned-byte 8) :initial-element 0))

(defun %ft-extract-glyph (font-sap codepoint)
  "Extract glyph metrics and 8-bit coverage alpha into *GLYPH-ALPHA-BUF*.
Returns (VALUES RC W H LEFT TOP ADVANCE ASCENDER) where RC is 1 (ink), 0 (blank), or -1 (err)."
  (let ((addr (%probe-ft-get-glyph)))
    (unless addr
      (return-from %ft-extract-glyph (values -1 0 0 0 0 0 0)))
    (let ((mbuf *glyph-metrics-buf*)
          (abuf *glyph-alpha-buf*))
      (sb-sys:with-pinned-objects (mbuf abuf)
        (let* ((msap (sb-sys:vector-sap mbuf))
               (asap (sb-sys:vector-sap abuf))
               (rc (sb-alien:alien-funcall
                    (sb-alien:sap-alien
                     (sb-sys:int-sap addr)
                     (function sb-alien:int
                               sb-sys:system-area-pointer
                               (sb-alien:unsigned 32)
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-sys:system-area-pointer
                               sb-alien:size-t))
                    font-sap
                    (logand #xFFFFFFFF codepoint)
                    (sb-sys:sap+ msap 0)
                    (sb-sys:sap+ msap 4)
                    (sb-sys:sap+ msap 8)
                    (sb-sys:sap+ msap 12)
                    (sb-sys:sap+ msap 16)
                    (sb-sys:sap+ msap 20)
                    asap
                    +gpu-ui-glyph-scratch+)))
          (values rc
                  (aref mbuf 0) (aref mbuf 1) (aref mbuf 2)
                  (aref mbuf 3) (aref mbuf 4) (aref mbuf 5)))))))

;;; ---------------------------------------------------------------------------
;;; Shared Unified Shelf-Packed Glyph & Icon CPU Atlas (512px minimal / 1024px)
;;; ---------------------------------------------------------------------------

(defstruct (gpu-glyph-entry (:conc-name gge-))
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (left 0 :type fixnum)
  (top 0 :type fixnum)
  (advance 0 :type fixnum)
  (ascender 0 :type fixnum)
  (u0 0.0f0 :type single-float)
  (v0 0.0f0 :type single-float)
  (u1 0.0f0 :type single-float)
  (v1 0.0f0 :type single-float)
  (has-ink-p nil :type boolean))

(defstruct (gpu-icon-entry (:conc-name gie-))
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (u0 0.0f0 :type single-float)
  (v0 0.0f0 :type single-float)
  (u1 0.0f0 :type single-float)
  (v1 0.0f0 :type single-float))

(defstruct (gpu-ui-atlas (:conc-name gua-))
  (size 1024 :type fixnum)
  (buf nil)                  ; (simple-array (unsigned-byte 8) (*)) RGBA8 size*size*4
  (generation 1 :type fixnum)
  (shelf-x 1 :type fixnum)
  (shelf-y 1 :type fixnum)
  (shelf-h 0 :type fixnum)
  (glyph-cache (make-hash-table :test #'eql))
  (icon-cache (make-hash-table :test #'eq)))

(defvar *gpu-ui-atlas* nil)

(defun %desired-atlas-size ()
  (if generix.theme:*minimal-session-p* 512 1024))

(defun %ensure-gpu-ui-atlas ()
  (let ((want (%desired-atlas-size)))
    (if (and *gpu-ui-atlas* (= (gua-size *gpu-ui-atlas*) want))
        *gpu-ui-atlas*
        (setf *gpu-ui-atlas*
              (make-gpu-ui-atlas
               :size want
               :buf (make-array (* want want 4)
                                :element-type '(unsigned-byte 8)
                                :initial-element 0))))))

(defun %atlas-alloc (atlas w h)
  (declare (type gpu-ui-atlas atlas) (type fixnum w h))
  (let ((asize (gua-size atlas))
        (sx (gua-shelf-x atlas))
        (sy (gua-shelf-y atlas))
        (sh (gua-shelf-h atlas)))
    (when (> (+ sx w 1) asize)
      (setf sx 1
            sy (+ sy sh 1)
            sh 0))
    (when (> (+ sy h 1) asize)
      (return-from %atlas-alloc (values nil nil)))
    (setf (gua-shelf-x atlas) (+ sx w 1)
          (gua-shelf-y atlas) sy
          (gua-shelf-h atlas) (max sh h))
    (values sx sy)))

(defun %atlas-reset (atlas)
  (fill (the (simple-array (unsigned-byte 8) (*)) (gua-buf atlas)) 0)
  (setf (gua-shelf-x atlas) 1
        (gua-shelf-y atlas) 1
        (gua-shelf-h atlas) 0)
  (incf (gua-generation atlas))
  (clrhash (gua-glyph-cache atlas))
  (clrhash (gua-icon-cache atlas)))

(defun %atlas-lookup-glyph (atlas font-sap cp)
  (declare (type gpu-ui-atlas atlas)
           (type sb-sys:system-area-pointer font-sap)
           (type (unsigned-byte 32) cp))
  (let* ((key (logior (ash (logand (sb-sys:sap-int font-sap) #xFFFFFFFF) 21)
                      (logand cp #x1FFFFF)))
         (cached (gethash key (gua-glyph-cache atlas))))
    (when cached
      (return-from %atlas-lookup-glyph cached))
    (multiple-value-bind (rc gw gh gleft gtop gadv gasc)
        (%ft-extract-glyph font-sap cp)
      (when (minusp rc)
        (return-from %atlas-lookup-glyph nil))
      (let ((entry (make-gpu-glyph-entry :w gw :h gh :left gleft :top gtop
                                         :advance gadv :ascender gasc
                                         :has-ink-p (= rc 1))))
        (when (and (= rc 1) (plusp gw) (plusp gh))
          (multiple-value-bind (ax ay) (%atlas-alloc atlas gw gh)
            (unless ax
              (%atlas-reset atlas)
              (multiple-value-setq (ax ay) (%atlas-alloc atlas gw gh)))
            (when ax
              (let* ((abuf (the (simple-array (unsigned-byte 8) (*)) (gua-buf atlas)))
                     (src *glyph-alpha-buf*)
                     (asize (gua-size atlas))
                     (inv-s (/ 1.0f0 (float asize 1.0f0))))
                (declare (type (simple-array (unsigned-byte 8) (*)) abuf src)
                         (type fixnum asize ax ay gw gh))
                (dotimes (r gh)
                  (let ((drow (* (+ ay r) asize))
                        (srow (* r gw)))
                    (dotimes (c gw)
                      (let ((doff (* (+ drow ax c) 4))
                            (cov (aref src (+ srow c))))
                        (setf (aref abuf doff)       255
                              (aref abuf (+ doff 1)) 255
                              (aref abuf (+ doff 2)) 255
                              (aref abuf (+ doff 3)) cov)))))
                (setf (gge-u0 entry) (* (float ax 1.0f0) inv-s)
                      (gge-v0 entry) (* (float ay 1.0f0) inv-s)
                      (gge-u1 entry) (* (float (+ ax gw) 1.0f0) inv-s)
                      (gge-v1 entry) (* (float (+ ay gh) 1.0f0) inv-s))
                (incf (gua-generation atlas))))))
        (setf (gethash key (gua-glyph-cache atlas)) entry)))))

(defun %atlas-lookup-icon (atlas source-canvas)
  "Pack an icon's premultiplied BGRA8888 RGBA-CANVAS into the unified straight-alpha
RGBA8 atlas on first sight. Returns a GPU-ICON-ENTRY or NIL."
  (let ((cached (gethash source-canvas (gua-icon-cache atlas))))
    (when cached
      (return-from %atlas-lookup-icon cached))
    (let ((sw (generix.canvas:canvas-pixel-width source-canvas))
          (sh (generix.canvas:canvas-pixel-height source-canvas))
          (ssap (generix.canvas:canvas-sap source-canvas)))
      (when (and (plusp sw) (plusp sh) (<= sw 256) (<= sh 256))
        (multiple-value-bind (ax ay) (%atlas-alloc atlas sw sh)
          (unless ax
            (%atlas-reset atlas)
            (multiple-value-setq (ax ay) (%atlas-alloc atlas sw sh)))
          (when ax
            (let* ((abuf (the (simple-array (unsigned-byte 8) (*)) (gua-buf atlas)))
                   (asize (gua-size atlas))
                   (inv-s (/ 1.0f0 (float asize 1.0f0))))
              (dotimes (r sh)
                (let ((drow (* (+ ay r) asize))
                      (srow (* r sw)))
                  (dotimes (c sw)
                    (let* ((p32 (sb-sys:sap-ref-32 ssap (* (+ srow c) 4)))
                           (b (ldb (byte 8 0) p32))
                           (g (ldb (byte 8 8) p32))
                           (red (ldb (byte 8 16) p32))
                           (a (ldb (byte 8 24) p32))
                           (doff (* (+ drow ax c) 4)))
                      (if (and (plusp a) (< a 255))
                          (setf (aref abuf doff)       (min 255 (round (* red 255) a))
                                (aref abuf (+ doff 1)) (min 255 (round (* g 255) a))
                                (aref abuf (+ doff 2)) (min 255 (round (* b 255) a))
                                (aref abuf (+ doff 3)) a)
                          (setf (aref abuf doff)       red
                                (aref abuf (+ doff 1)) g
                                (aref abuf (+ doff 2)) b
                                (aref abuf (+ doff 3)) a))))))
              (incf (gua-generation atlas))
              (let ((entry (make-gpu-icon-entry
                            :w sw :h sh
                            :u0 (* (float ax 1.0f0) inv-s)
                            :v0 (* (float ay 1.0f0) inv-s)
                            :u1 (* (float (+ ax sw) 1.0f0) inv-s)
                            :v1 (* (float (+ ay sh) 1.0f0) inv-s))))
                (setf (gethash source-canvas (gua-icon-cache atlas)) entry)))))))))

;;; ---------------------------------------------------------------------------
;;; 100% glisp-Compiled UI Shaders (Full + Ultra-Lean --minimal Flat Variant)
;;; ---------------------------------------------------------------------------

(defun %compile-ui-shader-sources (&key (version :es300) (minimal-p nil))
  "Compile (VALUES VERT-GLSL FRAG-GLSL) via glisp. When MINIMAL-P is true,
emits an ultra-lean branch-minimal flat+atlas shader for --minimal / Vivante GPUs."
  (let* ((prec (if (eq version :es100) :mediump :highp))
         (v-glsl
           (gx.shader:compile-vertex-glsl
            (if minimal-p
                '((let* ((pos (+ (swizzle a-rect xy) (* a-quad (swizzle a-rect zw))))
                         (ndc (- (* (/ pos u-resolution) 2.0) (vec2 1.0))))
                    (setf v-uv a-quad
                          v-pos pos
                          v-local a-quad
                          v-rect a-rect
                          v-clip a-clip
                          v-tex (mix (swizzle a-uv xy) (swizzle a-uv zw) a-quad)
                          v-color a-color
                          v-color2 a-color2
                          v-params a-params)
                    (vec4 ndc 0.0 1.0)))
                '((let* ((kind (swizzle a-params x))
                         (pos (if (and (>= kind 5.5) (< kind 6.5))
                                  (let* ((pad (+ (* (swizzle a-params y) 0.5) 1.5))
                                         (p0 (swizzle a-rect xy))
                                         (p1 (swizzle a-rect zw))
                                         (bmin (- (min p0 p1) (vec2 pad)))
                                         (bmax (+ (max p0 p1) (vec2 pad))))
                                    (mix bmin bmax a-quad))
                                  (+ (swizzle a-rect xy) (* a-quad (swizzle a-rect zw)))))
                         (ndc (- (* (/ pos u-resolution) 2.0) (vec2 1.0))))
                    (setf v-uv a-quad
                          v-pos pos
                          v-local a-quad
                          v-rect a-rect
                          v-clip a-clip
                          v-tex (mix (swizzle a-uv xy) (swizzle a-uv zw) a-quad)
                          v-color a-color
                          v-color2 a-color2
                          v-params a-params)
                    (vec4 ndc 0.0 1.0))))
            :attributes '((a-quad   :vec2 :location 0 :divisor 0)
                          (a-rect   :vec4 :location 1 :divisor 1)
                          (a-clip   :vec4 :location 2 :divisor 1)
                          (a-uv     :vec4 :location 3 :divisor 1)
                          (a-color  :vec4 :location 4 :divisor 1)
                          (a-color2 :vec4 :location 5 :divisor 1)
                          (a-params :vec4 :location 6 :divisor 1))
            :varyings '((v-uv     :vec2)
                        (v-pos    :vec2)
                        (v-local  :vec2)
                        (v-rect   :vec4)
                        (v-clip   :vec4)
                        (v-tex    :vec2)
                        (v-color  :vec4)
                        (v-color2 :vec4)
                        (v-params :vec4))
            :version version :precision prec))
         (f-glsl
           (gx.shader:compile-shader-glsl
            (if minimal-p
                ;; Ultra-lean 4-op branch-minimal shader for --minimal / Vivante GC7000L:
                ;; handles clip + solid rect (0), FreeType glyph (2), RGBA icon (3), BGRA canvas (7).
                '((when (or (< (swizzle v-pos x) (swizzle v-clip x))
                            (< (swizzle v-pos y) (swizzle v-clip y))
                            (>= (swizzle v-pos x) (swizzle v-clip z))
                            (>= (swizzle v-pos y) (swizzle v-clip w)))
                    (discard))
                  (let ((kind (swizzle v-params x)))
                    (cond
                      ((< kind 1.5) v-color)
                      ((< kind 2.5)
                       (let ((cov (swizzle (sample u-atlas v-tex) a)))
                         (when (<= cov 0.001) (discard))
                         (vec4 (swizzle v-color rgb) (* (swizzle v-color a) cov))))
                      ((< kind 6.5)
                       (let ((tex (sample u-atlas v-tex)))
                         (when (<= (swizzle tex a) 0.001) (discard))
                         (vec4 (* (swizzle tex rgb) (swizzle v-color rgb))
                               (* (swizzle tex a) (swizzle v-color a)))))
                      (t
                       ;; 7: Premultiplied BGRA8888 canvas blit (zero CPU swizzle!)
                       (let* ((tex (sample u-atlas v-tex))
                              (a (swizzle tex a))
                              (rgb (if (> a 0.001) (/ (swizzle tex bgr) a) (vec3 0.0))))
                         (when (<= a 0.001) (discard))
                         (vec4 rgb (* a (swizzle v-color a))))))))
                ;; Full Generix GPU UI shader (Phase A + Phase A.2 Theme-Native Materials):
                ;; 0=flat + paper/satin/CRT materials, 1=brushed anodized machined bevel + Fresnel catch-light,
                ;; 2=glyph, 3=RGBA icon/image, 4=SDF disc, 5=smooth ambient drop shadow,
                ;; 6=AA capsule line, 7=zero-swizzle premul BGRA canvas.
                ;; u-ui-env = vec4(pointer_x, pointer_y,
                ;;                 mat_mode [0=off 1=litho 2=motif 3=mono-insane],
                ;;                 mat_strength [0.0=off 0.5=subtle 1.0=rich 2.0=insane])
                '((when (or (< (swizzle v-pos x) (swizzle v-clip x))
                            (< (swizzle v-pos y) (swizzle v-clip y))
                            (>= (swizzle v-pos x) (swizzle v-clip z))
                            (>= (swizzle v-pos y) (swizzle v-clip w)))
                    (discard))
                  (let ((kind (swizzle v-params x))
                        (mat-mode (swizzle u-ui-env z))
                        (mat-str (swizzle u-ui-env w))
                        (insane (clamp (- (swizzle u-ui-env w) 1.0) 0.0 1.0))
                        (ptr-style (swizzle u-ui-ptr x))
                        (ptr-rad (max 30.0 (swizzle u-ui-ptr y)))
                        (ptr-int (swizzle u-ui-ptr z)))
                    (cond
                      ((< kind 0.5)
                       (let* ((big-p (and (>= (swizzle v-rect z) 28.0)
                                          (>= (swizzle v-rect w) 24.0)))
                              (luma (dot (swizzle v-color rgb) (vec3 0.299 0.587 0.114)))
                              (has-ptr (and (>= (swizzle u-ui-env x) 0.0)
                                            (> ptr-style 0.5)
                                            (> ptr-int 0.001)))
                              (pdist (length (- v-pos (swizzle u-ui-env xy))))
                              (base-rgb (swizzle v-color rgb)))
                         (if (and big-p (or (> mat-str 0.01) has-ptr))
                             (let* ((mat-delta
                                      (if (> mat-str 0.01)
                                          (cond
                                            ((< mat-mode 1.5)
                                             (let* ((p (floor v-pos))
                                                    (g1 (- (fract (* (sin (dot p (vec2 12.9898 78.233))) 43758.5453)) 0.5))
                                                    (pf (floor (vec2 (* (swizzle v-pos x) 0.22) (swizzle v-pos y))))
                                                    (g2 (- (fract (* (sin (dot pf (vec2 39.346 11.135))) 23421.631)) 0.5))
                                                    (rib (* (sin (* (swizzle v-pos y) 0.7854)) 0.008 insane))
                                                    (well-damp (mix 1.0 0.35 (smoothstep 0.92 0.98 luma)))
                                                    (grain (* (+ (* g1 0.55) (* g2 0.45)) 0.044 mat-str well-damp))
                                                    (py-local (* (swizzle v-local y) (swizzle v-rect w)))
                                                    (top-lip (if (< py-local (+ 1.5 (* 1.0 insane)))
                                                                 (* (+ 0.020 (* 0.048 insane)) mat-str well-damp)
                                                                 0.0))
                                                    (bot-edge (if (> py-local (- (swizzle v-rect w) 2.0))
                                                                  (* -0.032 insane well-damp)
                                                                  0.0))
                                                    (foil-tint (* (vec3 1.0 0.86 0.52) top-lip insane)))
                                               (+ (vec3 (+ grain (* rib well-damp) top-lip bot-edge)) foil-tint)))
                                            ((< mat-mode 2.5)
                                             (let* ((pb (floor (vec2 (* (swizzle v-pos x) 0.055) (swizzle v-pos y))))
                                                    (chrome-w (smoothstep 0.14 0.36 luma))
                                                    (brush (* (- (fract (* (sin (dot pb (vec2 12.9898 78.233))) 43758.5453)) 0.5)
                                                              0.036 mat-str chrome-w))
                                                    (studio-grad (* (- 0.5 (swizzle v-local y))
                                                                    (+ 0.034 (* 0.050 insane))
                                                                    (min mat-str 1.5) chrome-w))
                                                    (diag-band (* (sin (+ (* (swizzle v-local x) 4.2)
                                                                          (* (swizzle v-local y) 2.6)))
                                                                  0.032 insane chrome-w))
                                                    (py-local (* (swizzle v-local y) (swizzle v-rect w)))
                                                    (top-rim (if (< py-local 2.0) (* 0.055 insane chrome-w) 0.0)))
                                               (vec3 (+ brush studio-grad diag-band top-rim))))
                                            (t
                                             (let* ((scan (* (sin (* (swizzle v-pos y) 3.14159)) 0.052))
                                                    (subpx (* (sin (* (swizzle v-pos x) 2.0944)) 0.018))
                                                    (py-local (* (swizzle v-local y) (swizzle v-rect w)))
                                                    (edge-hi (if (< py-local 1.5) 0.06 0.0)))
                                               (vec3 (+ scan subpx edge-hi)))))
                                          (vec3 0.0)))
                                    (ptr-delta
                                      (if has-ptr
                                          (let* ((spot-f (smoothstep ptr-rad 0.0 pdist))
                                                 (phase (+ (* pdist 0.026) (* (swizzle v-pos x) 0.008)))
                                                 (ptint (cond
                                                          ((< ptr-style 1.5) (vec3 0.96 0.98 1.03))
                                                          ((< ptr-style 2.5) (vec3 1.04 0.94 0.78))
                                                          (t (vec3 (+ 0.72 (* 0.42 (sin phase)))
                                                                   (+ 0.76 (* 0.38 (sin (+ phase 2.094))))
                                                                   (+ 0.85 (* 0.38 (sin (+ phase 4.188))))))))
                                                 (chrome-w (smoothstep 0.14 0.36 luma))
                                                 (well-damp (mix 1.0 0.25 (smoothstep 0.92 0.98 luma)))
                                                 (surf-w (cond
                                                           ((and (> mat-mode 2.5) (> mat-str 0.01)) 1.0)
                                                           ((and (> mat-str 0.01) (< mat-mode 1.5)) well-damp)
                                                           (t (+ (* chrome-w 1.0) (* (- 1.0 chrome-w) 0.22)))))
                                                 (tier-gain (if (> mat-str 0.01)
                                                                (+ 0.048 (* 0.095 insane))
                                                                0.090)))
                                            (* ptint spot-f tier-gain ptr-int surf-w))
                                          (vec3 0.0))))
                               (vec4 (clamp (+ base-rgb mat-delta ptr-delta) 0.0 1.0)
                                     (swizzle v-color a)))
                             v-color)))
                      ((< kind 1.5)
                       (let* ((ly (swizzle v-local y))
                              (sign-dir (swizzle v-params y))
                              (pct (* (- 7.0 (* 16.0 ly)) sign-dir 0.01))
                              (base-rgb (* (swizzle v-color rgb) (+ 1.0 pct)))
                              (has-ptr (and (>= (swizzle u-ui-env x) 0.0)
                                            (> ptr-style 0.5)
                                            (> ptr-int 0.001))))
                         (if (or (> mat-str 0.01) has-ptr)
                             ;; Brushed anodized metal micro-grain + specular edge lips + decoupled pointer catch-light
                             (let* ((pb (floor (vec2 (* (swizzle v-pos x) 0.075) (swizzle v-pos y))))
                                    (brush (if (> mat-str 0.01)
                                               (* (- (fract (* (sin (dot pb (vec2 12.9898 78.233))) 43758.5453)) 0.5)
                                                  0.044 mat-str)
                                               0.0))
                                    (py-local (* ly (swizzle v-rect w)))
                                    (top-lip (if (and (> mat-str 0.01) (> sign-dir 0.0) (< py-local (+ 1.5 (* 1.0 insane))))
                                                 (* (+ 0.072 (* 0.075 insane)) (min mat-str 1.4))
                                                 0.0))
                                    (bot-bounce (if (and (> mat-str 0.01) (> sign-dir 0.0)
                                                         (> py-local (- (swizzle v-rect w) 2.0)))
                                                    (* 0.055 insane)
                                                    0.0))
                                    (sheen-wave (if (> mat-str 0.01)
                                                    (* (sin (+ (* (swizzle v-local x) 5.0)
                                                               (* ly 3.0)))
                                                       0.048 insane)
                                                    0.0))
                                    (pdist (length (- v-pos (swizzle u-ui-env xy))))
                                    (spot-f (if has-ptr (smoothstep ptr-rad 0.0 pdist) 0.0))
                                    (phase (+ (* pdist 0.032) (* (swizzle v-pos x) 0.012)))
                                    (glint-tint (cond
                                                  ((< ptr-style 1.5) (vec3 1.0 0.99 0.97))
                                                  ((< ptr-style 2.5) (vec3 1.05 0.95 0.78))
                                                  (t (vec3 (+ 0.78 (* 0.45 (sin phase)))
                                                           (+ 0.80 (* 0.40 (sin (+ phase 2.094))))
                                                           (+ 0.90 (* 0.42 (sin (+ phase 4.188))))))))
                                    (glint (if has-ptr
                                               (* glint-tint spot-f
                                                  (if (> sign-dir 0.0)
                                                      (+ 0.135 (* 0.145 insane))
                                                      (+ 0.055 (* 0.068 insane)))
                                                  ptr-int
                                                  (if (> mat-str 0.01) (min mat-str 1.35) 1.0))
                                               (vec3 0.0))))
                               (vec4 (clamp (+ base-rgb
                                               (vec3 (+ brush top-lip bot-bounce sheen-wave))
                                               glint)
                                            0.0 1.0)
                                     (swizzle v-color a)))
                             (vec4 (clamp base-rgb 0.0 1.0) (swizzle v-color a)))))
                      ((< kind 2.5)
                       (let ((cov (swizzle (sample u-atlas v-tex) a)))
                         (when (<= cov 0.001) (discard))
                         (vec4 (swizzle v-color rgb) (* (swizzle v-color a) cov))))
                      ((< kind 3.5)
                       (let ((tex (sample u-atlas v-tex)))
                         (when (<= (swizzle tex a) 0.001) (discard))
                         (vec4 (* (swizzle tex rgb) (swizzle v-color rgb))
                               (* (swizzle tex a) (swizzle v-color a)))))
                      ((< kind 4.5)
                       (let* ((d (- (length (* (- v-local (vec2 0.5)) (swizzle v-rect zw)))
                                    (* 0.5 (min (swizzle v-rect z) (swizzle v-rect w)))))
                              (aa (clamp (- 0.5 d) 0.0 1.0)))
                         (when (<= aa 0.001) (discard))
                         (vec4 (swizzle v-color rgb) (* (swizzle v-color a) aa))))
                      ((< kind 5.5)
                       (let ((px (swizzle v-pos x))
                             (py (swizzle v-pos y)))
                         (when (and (>= px (swizzle v-color2 x)) (< px (swizzle v-color2 z))
                                    (>= py (swizzle v-color2 y)) (< py (swizzle v-color2 w)))
                           (discard))
                         (let* ((sp (swizzle v-params y))
                                (ix0 (+ (swizzle v-rect x) sp))
                                (iy0 (+ (swizzle v-rect y) sp))
                                (ix1 (- (+ (swizzle v-rect x) (swizzle v-rect z)) sp))
                                (iy1 (- (+ (swizzle v-rect y) (swizzle v-rect w)) sp)))
                           (if (> mat-str 0.01)
                               ;; Smooth Gaussian-like ambient shadow falloff across spread skirt
                               (let* ((dx (max 0.0 (max (- ix0 px) (- px ix1))))
                                      (dy (max 0.0 (max (- iy0 py) (- py iy1))))
                                      (dist (length (vec2 dx dy)))
                                      (falloff (- 1.0 (smoothstep 0.0 (max 1.0 sp) dist)))
                                      (a (min 0.85 (* (swizzle v-params z) falloff falloff (+ 1.0 (* 0.35 insane))))))
                                 (when (<= a 0.002) (discard))
                                 (vec4 0.0 0.0 0.0 a))
                               (let* ((in-inner (and (>= px ix0) (< px ix1) (>= py iy0) (< py iy1)))
                                      (a (if in-inner (swizzle v-params z) (swizzle v-params w))))
                                 (vec4 0.0 0.0 0.0 a))))))
                      ((< kind 6.5)
                       (let* ((a (swizzle v-rect xy))
                              (b (swizzle v-rect zw))
                              (pa (- v-pos a))
                              (ba (- b a))
                              (denom (max 0.0001 (dot ba ba)))
                              (h (clamp (/ (dot pa ba) denom) 0.0 1.0))
                              (dist (length (- pa (* ba h))))
                              (aa (clamp (- (+ (* (swizzle v-params y) 0.5) 0.5) dist) 0.0 1.0)))
                         (when (<= aa 0.001) (discard))
                         (vec4 (swizzle v-color rgb) (* (swizzle v-color a) aa))))
                      (t
                       ;; 7: Premultiplied BGRA8888 canvas blit (zero CPU swizzle!)
                       (let* ((tex (sample u-atlas v-tex))
                              (a (swizzle tex a))
                              (rgb (if (> a 0.001) (/ (swizzle tex bgr) a) (vec3 0.0))))
                         (when (<= a 0.001) (discard))
                         (vec4 rgb (* a (swizzle v-color a)))))))))
            :uniforms '((u-atlas :sampler2d nil)
                        (u-ui-env :vec4 nil)
                        (u-ui-ptr :vec4 nil))
            :varyings '((v-pos    :vec2)
                        (v-local  :vec2)
                        (v-rect   :vec4)
                        (v-clip   :vec4)
                        (v-tex    :vec2)
                        (v-color  :vec4)
                        (v-color2 :vec4)
                        (v-params :vec4))
            :premultiply nil :clamp t
            :version version :precision prec)))
    (values v-glsl f-glsl)))

;;; ---------------------------------------------------------------------------
;;; Tier 0 Shared-Context Runtime (Zero Second Mesa Context!)
;;; ---------------------------------------------------------------------------

(defstruct (hal-ui-runtime (:conc-name hur-))
  (backend nil)
  (pipe-full 0 :type (unsigned-byte 64))
  (pipe-minimal 0 :type (unsigned-byte 64))
  (atlas-tex 0 :type (unsigned-byte 32))
  (atlas-gen -1 :type fixnum)
  (aux-tex 0 :type (unsigned-byte 32))
  (sheet-tex-cache (make-hash-table :test #'eq :weakness :key)))

(defvar *hal-ui-runtimes* (make-hash-table :test #'eq :weakness :key))

(defun %ensure-hal-ui-runtime (backend)
  (when (and backend (gx.shader-hal:hal-shader-ui-batch-p backend))
    (let ((rt (gethash backend *hal-ui-runtimes*)))
      (when (and rt (plusp (hur-pipe-full rt)))
        (return-from %ensure-hal-ui-runtime rt))
      (let* ((ver (or (gx.shader-hal:hal-shader-glsl-version backend) :es300))
             (pipe-full 0)
             (pipe-min 0))
        (multiple-value-bind (vm fm) (%compile-ui-shader-sources :version ver :minimal-p t)
          (multiple-value-bind (h err) (gx.shader-hal:hal-shader-create-pipeline backend vm fm)
            (if (and h (plusp h))
                (setf pipe-min h)
                (format *error-output* "~&[gpu-ui] Tier 0 minimal pipeline failed: ~A~%" err))))
        (multiple-value-bind (vf ff) (%compile-ui-shader-sources :version ver :minimal-p nil)
          (multiple-value-bind (h err) (gx.shader-hal:hal-shader-create-pipeline backend vf ff)
            (if (and h (plusp h))
                (setf pipe-full h)
                (progn
                  (format *error-output* "~&[gpu-ui] Tier 0 full pipeline failed (falling back to minimal): ~A~%" err)
                  (setf pipe-full pipe-min)))))
        (when (zerop pipe-min)
          (setf pipe-min pipe-full))
        (when (zerop pipe-full)
          (return-from %ensure-hal-ui-runtime nil))
        (setf (gethash backend *hal-ui-runtimes*)
              (make-hal-ui-runtime :backend backend
                                   :pipe-full pipe-full
                                   :pipe-minimal pipe-min))))))

(defun gpu-ui-shutdown-hal (backend)
  "Release shared-context Tier 0 GPU UI pipelines and atlas textures owned by BACKEND."
  (when backend
    (let ((rt (gethash backend *hal-ui-runtimes*)))
      (when rt
        (remhash backend *hal-ui-runtimes*)
        (when (plusp (hur-atlas-tex rt))
          (ignore-errors (gx.shader-hal:hal-shader-upload-atlas backend (hur-atlas-tex rt) 0 0 nil)))
        (when (plusp (hur-aux-tex rt))
          (ignore-errors (gx.shader-hal:hal-shader-upload-atlas backend (hur-aux-tex rt) 0 0 nil)))
        (maphash (lambda (k tid)
                   (declare (ignore k))
                   (when (and (integerp tid) (plusp tid))
                     (ignore-errors (gx.shader-hal:hal-shader-upload-atlas backend tid 0 0 nil))))
                 (hur-sheet-tex-cache rt))
        (clrhash (hur-sheet-tex-cache rt))
        (when (plusp (hur-pipe-full rt))
          (ignore-errors (gx.shader-hal:hal-shader-destroy backend (hur-pipe-full rt))))
        (when (and (plusp (hur-pipe-minimal rt))
                   (/= (hur-pipe-minimal rt) (hur-pipe-full rt)))
          (ignore-errors (gx.shader-hal:hal-shader-destroy backend (hur-pipe-minimal rt)))))))
  (values))

;;; ---------------------------------------------------------------------------
;;; Standalone glisp/egl Fallback Runtime (Pixman / Mock / Headless Parity)
;;; ---------------------------------------------------------------------------

(defstruct (egl-ui-runtime (:conc-name eur-))
  (pipe-full 0 :type fixnum)
  (pipe-minimal 0 :type fixnum)
  (quad-vbo 0 :type fixnum)
  (atlas-tex 0 :type fixnum)
  (atlas-size 0 :type fixnum)
  (atlas-gen -1 :type fixnum)
  (aux-tex 0 :type fixnum)
  (aux-w 0 :type fixnum)
  (aux-h 0 :type fixnum)
  (sheet-tex-cache (make-hash-table :test #'eq :weakness :key))
  (uniforms (list (list "u_atlas" :sampler2d 0)
                  (list "u_ui_env" :vec4 *gpu-ui-env-vec*)
                  (list "u_ui_ptr" :vec4 *gpu-ui-ptr-vec*)))
  (aux-uniforms (list (list "u_atlas" :sampler2d 0)
                      (list "u_ui_env" :vec4 *gpu-ui-env-vec*)
                      (list "u_ui_ptr" :vec4 *gpu-ui-ptr-vec*))))

(defvar *egl-ui-rt* nil)

(defun %ensure-egl-ui-runtime ()
  (or *egl-ui-rt*
      (when (and (gx.shader-hal:egl-shader-available-p)
                 (gx.shader-hal:egl-shader-instancing-p))
        (let* ((ver (or (gx.shader-hal:egl-shader-glsl-version) :es300))
               (pf 0) (pm 0))
          (multiple-value-bind (vf ff) (%compile-ui-shader-sources :version ver :minimal-p nil)
            (multiple-value-bind (pid err) (gx.shader-hal:egl-shader-compile-pipeline vf ff)
              (unless (and (integerp pid) (plusp pid))
                (format *error-output* "~&[gpu-ui] EGL pipeline compile failed: ~A~%" err)
                (return-from %ensure-egl-ui-runtime nil))
              (setf pf pid)))
          (multiple-value-bind (vm fm) (%compile-ui-shader-sources :version ver :minimal-p t)
            (multiple-value-bind (pid err) (gx.shader-hal:egl-shader-compile-pipeline vm fm)
              (declare (ignore err))
              (setf pm (if (and (integerp pid) (plusp pid)) pid pf))))
          (let* ((quad-data (make-array 12 :element-type 'single-float
                                           :initial-contents '(0.0f0 0.0f0 1.0f0 0.0f0 1.0f0 1.0f0
                                                               0.0f0 0.0f0 1.0f0 1.0f0 0.0f0 1.0f0)))
                 (qvbo (gx.shader-hal:egl-shader-create-ssbo 48 :initial-data quad-data)))
            (if (and qvbo (plusp qvbo))
                (setf *egl-ui-rt*
                      (make-egl-ui-runtime :pipe-full pf :pipe-minimal pm :quad-vbo qvbo))
                (progn
                  (gx.shader-hal:egl-shader-destroy-program pf)
                  (when (/= pm pf) (gx.shader-hal:egl-shader-destroy-program pm))
                  nil)))))))

(defun gpu-ui-tier0-available-p (backend)
  "Return T when BACKEND supports zero-copy shared-context Tier 0 GPU UI batching
and libgenerix_font.so exports generix_font_get_glyph."
  (and backend
       (gx.shader-hal:hal-shader-ui-batch-p backend)
       (not (null (%probe-ft-get-glyph)))))

(defun gpu-ui-available-p (&optional backend)
  "Return T when GPU shader UI rendering is available (either via BACKEND's
Tier 0 shared GLES context or standalone glisp/egl instancing)."
  (and (not (null (%probe-ft-get-glyph)))
       (or (and backend (gx.shader-hal:hal-shader-ui-batch-p backend))
           (and (gx.shader-hal:egl-shader-available-p)
                (gx.shader-hal:egl-shader-instancing-p)))))

(defun gpu-ui-atlas-glyph-count ()
  "Return the number of unique FreeType glyphs currently packed into the GPU UI atlas."
  (if *gpu-ui-atlas* (hash-table-count (gua-glyph-cache *gpu-ui-atlas*)) 0))

(defun gpu-ui-atlas-icon-count ()
  "Return the number of Chroma Lithograph icons currently packed into the GPU UI atlas."
  (if *gpu-ui-atlas* (hash-table-count (gua-icon-cache *gpu-ui-atlas*)) 0))

;;; ---------------------------------------------------------------------------
;;; Per-Surface Zero-Allocation GPU Display List + Interleaved Aux Blits
;;; ---------------------------------------------------------------------------

(defstruct (gpu-aux-blit (:conc-name gab-))
  "Interleaved textured-quad batch for dynamic pixel buffers (ui-image, Side2
terminal canvas, ui-shader-view fallback) or persistent cached sprite sheets
(generix.games:paint-sprite), preserving exact z-order with 0 B steady-state GC."
  (prim-index 0 :type fixnum)
  (source nil)        ; (simple-array (unsigned-byte 8|32) (*)) or RGBA-CANVAS
  (bgra-p nil :type boolean)
  (static-p nil :type boolean)
  (sw 0 :type fixnum)
  (sh 0 :type fixnum)
  (linear-p nil :type boolean)
  (quad-start 0 :type fixnum)
  (quad-count 0 :type fixnum))

(defstruct (gpu-display-list (:conc-name gdl-) (:constructor %make-gpu-dl))
  "Pre-allocated per-window/overlay display list recording UI primitives into a
flat single-float array for 1-draw-call GPU shader rendering."
  (data nil :type (simple-array single-float (*)))
  (count 0 :type fixnum)
  (capacity 0 :type fixnum)
  ;; Optional EGL VBO/VAO (lazily allocated ONLY when flushing via standalone glisp/egl)
  (inst-vbo 0 :type fixnum)
  (mesh-id 0 :type fixnum)
  (aux-vbo 0 :type fixnum)
  (aux-mesh-id 0 :type fixnum)
  (aux-vbo-cap 0 :type fixnum)
  ;; Reusable zero-alloc pool of interleaved dynamic/sprite-sheet textured batches
  (aux-pool (make-array 16 :initial-element nil) :type simple-vector)
  (aux-count 0 :type fixnum)
  (aux-quad-data (make-array (* 512 +gpu-ui-floats-per-prim+)
                             :element-type 'single-float :initial-element 0.0f0)
                 :type (simple-array single-float (*)))
  (aux-quad-count 0 :type fixnum)
  (aux-quad-cap 512 :type fixnum)
  (last-flush-ms 0.0f0 :type single-float)
  (last-prim-count 0 :type fixnum)
  (last-backend :none :type keyword))

(defun gdl-aux-blits (dl)
  "Return the list of active interleaved auxiliary blits in DL (NIL when empty, 0 B)."
  (let ((n (gdl-aux-count dl)))
    (unless (zerop n)
      (let ((pool (gdl-aux-pool dl)))
        (loop for i below n collect (svref pool i))))))

(defun gpu-dl-count (dl)
  "Return the number of UI primitives currently recorded in GPU-DISPLAY-LIST DL."
  (gdl-count dl))

(defun gpu-dl-capacity (dl)
  "Return the current primitive capacity of GPU-DISPLAY-LIST DL."
  (gdl-capacity dl))

(defun make-gpu-display-list (&key (capacity +gpu-ui-default-cap+))
  "Allocate a reusable GPU-DISPLAY-LIST with pre-allocated flat float storage."
  (%ensure-gpu-ui-atlas)
  (let* ((cap (max 256 capacity))
         (arr (make-array (* cap +gpu-ui-floats-per-prim+)
                          :element-type 'single-float :initial-element 0.0f0)))
    (%make-gpu-dl :data arr :count 0 :capacity cap)))

(defun gpu-dl-reset (dl)
  "Reset GPU-DISPLAY-LIST DL for a new frame (0 B allocation)."
  (declare (type gpu-display-list dl))
  (let ((n (gdl-aux-count dl))
        (pool (gdl-aux-pool dl)))
    (dotimes (i n)
      (let ((b (svref pool i)))
        (when b (setf (gab-source b) nil (gab-quad-count b) 0)))))
  (setf (gdl-count dl) 0
        (gdl-aux-count dl) 0
        (gdl-aux-quad-count dl) 0)
  dl)

(defun %dl-release-egl-mesh (dl)
  (when (plusp (gdl-mesh-id dl))
    (ignore-errors (gx.shader-hal:egl-shader-destroy-mesh (gdl-mesh-id dl)))
    (setf (gdl-mesh-id dl) 0))
  (when (plusp (gdl-inst-vbo dl))
    (ignore-errors (gx.shader-hal:egl-shader-destroy-ssbo (gdl-inst-vbo dl)))
    (setf (gdl-inst-vbo dl) 0))
  (when (plusp (gdl-aux-mesh-id dl))
    (ignore-errors (gx.shader-hal:egl-shader-destroy-mesh (gdl-aux-mesh-id dl)))
    (setf (gdl-aux-mesh-id dl) 0))
  (when (plusp (gdl-aux-vbo dl))
    (ignore-errors (gx.shader-hal:egl-shader-destroy-ssbo (gdl-aux-vbo dl)))
    (setf (gdl-aux-vbo dl) 0))
  (setf (gdl-aux-vbo-cap dl) 0))

(defun gpu-dl-destroy (dl)
  "Release any GPU VAO/VBO resources owned by GPU-DISPLAY-LIST DL."
  (when dl
    (%dl-release-egl-mesh dl)
    (gpu-dl-reset dl))
  (values))

(defun gpu-ui-shutdown ()
  "Release shared standalone EGL GPU UI resources and reset the shared atlas."
  (when *egl-ui-rt*
    (let ((rt *egl-ui-rt*))
      (setf *egl-ui-rt* nil)
      (when (plusp (eur-quad-vbo rt))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-ssbo (eur-quad-vbo rt))))
      (when (plusp (eur-atlas-tex rt))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-texture (eur-atlas-tex rt))))
      (when (plusp (eur-aux-tex rt))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-texture (eur-aux-tex rt))))
      (maphash (lambda (k tid)
                 (declare (ignore k))
                 (when (and (integerp tid) (plusp tid))
                   (ignore-errors (gx.shader-hal:egl-shader-destroy-texture tid))))
               (eur-sheet-tex-cache rt))
      (clrhash (eur-sheet-tex-cache rt))
      (when (plusp (eur-pipe-full rt))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-program (eur-pipe-full rt))))
      (when (and (plusp (eur-pipe-minimal rt))
                 (/= (eur-pipe-minimal rt) (eur-pipe-full rt)))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-program (eur-pipe-minimal rt))))))
  (values))

(defun %gdl-grow (dl)
  (let* ((old-cap (gdl-capacity dl))
         (new-cap (* old-cap 2))
         (new-arr (make-array (* new-cap +gpu-ui-floats-per-prim+)
                              :element-type 'single-float :initial-element 0.0f0)))
    (replace new-arr (gdl-data dl))
    (%dl-release-egl-mesh dl)
    (setf (gdl-data dl) new-arr
          (gdl-capacity dl) new-cap)))

(declaim (inline %gdl-write-prim %gdl-push %u8->f))

(defun %gdl-write-prim (arr off rx ry rw rh cx0 cy0 cx1 cy1 u0 v0 u1 v1
                        r g b a r2 g2 b2 a2 kind p1 p2 p3)
  (declare (type (simple-array single-float (*)) arr)
           (type fixnum off)
           (type single-float rx ry rw rh cx0 cy0 cx1 cy1 u0 v0 u1 v1
                 r g b a r2 g2 b2 a2 kind p1 p2 p3)
           (optimize (speed 3) (safety 1)))
  (setf (aref arr (+ off 0))  rx
        (aref arr (+ off 1))  ry
        (aref arr (+ off 2))  rw
        (aref arr (+ off 3))  rh
        (aref arr (+ off 4))  cx0
        (aref arr (+ off 5))  cy0
        (aref arr (+ off 6))  cx1
        (aref arr (+ off 7))  cy1
        (aref arr (+ off 8))  u0
        (aref arr (+ off 9))  v0
        (aref arr (+ off 10)) u1
        (aref arr (+ off 11)) v1
        (aref arr (+ off 12)) r
        (aref arr (+ off 13)) g
        (aref arr (+ off 14)) b
        (aref arr (+ off 15)) a
        (aref arr (+ off 16)) r2
        (aref arr (+ off 17)) g2
        (aref arr (+ off 18)) b2
        (aref arr (+ off 19)) a2
        (aref arr (+ off 20)) kind
        (aref arr (+ off 21)) p1
        (aref arr (+ off 22)) p2
        (aref arr (+ off 23)) p3))

(defun %gdl-push (dl rx ry rw rh cx0 cy0 cx1 cy1 u0 v0 u1 v1
                  r g b a r2 g2 b2 a2 kind p1 p2 p3)
  (declare (type gpu-display-list dl)
           (type single-float rx ry rw rh cx0 cy0 cx1 cy1 u0 v0 u1 v1
                 r g b a r2 g2 b2 a2 kind p1 p2 p3)
           (optimize (speed 3) (safety 1)))
  (let ((n (gdl-count dl)))
    (declare (type fixnum n))
    (when (>= n (gdl-capacity dl))
      (%gdl-grow dl))
    (%gdl-write-prim (gdl-data dl) (the fixnum (* n +gpu-ui-floats-per-prim+))
                     rx ry rw rh cx0 cy0 cx1 cy1 u0 v0 u1 v1
                     r g b a r2 g2 b2 a2 kind p1 p2 p3)
    (setf (gdl-count dl) (the fixnum (1+ n)))))

(defun %u8->f (u)
  (declare (type (unsigned-byte 8) u) (optimize (speed 3) (safety 0)))
  (* (float u 1.0f0) #.(/ 1.0f0 255.0f0)))

;;; ---------------------------------------------------------------------------
;;; Canvas, Icon, Blit & Terminal Recorder Hooks (0 B Steady-State)
;;; ---------------------------------------------------------------------------

(defun %hook-fill-rect (dl x0 y0 x1 y1 rgba)
  (declare (type gpu-display-list dl)
           (type fixnum x0 y0 x1 y1)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let ((fx0 (float x0 1.0f0))
        (fy0 (float y0 1.0f0))
        (fx1 (float x1 1.0f0))
        (fy1 (float y1 1.0f0)))
    (%gdl-push dl fx0 fy0 (- fx1 fx0) (- fy1 fy0)
               fx0 fy0 fx1 fy1
               0.0f0 0.0f0 0.0f0 0.0f0
               (%u8->f (ldb (byte 8 24) rgba))
               (%u8->f (ldb (byte 8 16) rgba))
               (%u8->f (ldb (byte 8 8) rgba))
               (%u8->f (ldb (byte 8 0) rgba))
               0.0f0 0.0f0 0.0f0 0.0f0
               0.0f0 0.0f0 0.0f0 0.0f0)))

(defun %hook-machined-sheen (dl x y w h cx0 cy0 cx1 cy1 rgba sunken-p)
  (declare (type gpu-display-list dl)
           (type fixnum x y w h cx0 cy0 cx1 cy1)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (%gdl-push dl (float x 1.0f0) (float y 1.0f0) (float w 1.0f0) (float h 1.0f0)
             (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
             0.0f0 0.0f0 0.0f0 0.0f0
             (%u8->f (ldb (byte 8 24) rgba))
             (%u8->f (ldb (byte 8 16) rgba))
             (%u8->f (ldb (byte 8 8) rgba))
             (%u8->f (ldb (byte 8 0) rgba))
             0.0f0 0.0f0 0.0f0 0.0f0
             1.0f0 (if sunken-p -1.0f0 1.0f0) 0.0f0 0.0f0))

(defun %hook-drop-shadow (dl sx sy sw sh ctrl-x0 ctrl-y0 ctrl-x1 ctrl-y1
                          cx0 cy0 cx1 cy1 spread inner-a outer-a)
  (declare (type gpu-display-list dl)
           (type fixnum sx sy sw sh ctrl-x0 ctrl-y0 ctrl-x1 ctrl-y1 cx0 cy0 cx1 cy1 spread)
           (type (unsigned-byte 8) inner-a outer-a)
           (optimize (speed 3) (safety 1)))
  (%gdl-push dl (float sx 1.0f0) (float sy 1.0f0) (float sw 1.0f0) (float sh 1.0f0)
             (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
             0.0f0 0.0f0 0.0f0 0.0f0
             0.0f0 0.0f0 0.0f0 1.0f0
             (float ctrl-x0 1.0f0) (float ctrl-y0 1.0f0)
             (float ctrl-x1 1.0f0) (float ctrl-y1 1.0f0)
             5.0f0 (float spread 1.0f0) (%u8->f inner-a) (%u8->f outer-a)))

(defun %hook-disc (dl cx cy radius cx0 cy0 cx1 cy1 rgba)
  (declare (type gpu-display-list dl)
           (type fixnum cx cy radius cx0 cy0 cx1 cy1)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let* ((r (max 0.5f0 (float radius 1.0f0)))
         (d (* 2.0f0 r)))
    (%gdl-push dl (- (float cx 1.0f0) r) (- (float cy 1.0f0) r) d d
               (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
               0.0f0 0.0f0 0.0f0 0.0f0
               (%u8->f (ldb (byte 8 24) rgba))
               (%u8->f (ldb (byte 8 16) rgba))
               (%u8->f (ldb (byte 8 8) rgba))
               (%u8->f (ldb (byte 8 0) rgba))
               0.0f0 0.0f0 0.0f0 0.0f0
               4.0f0 0.0f0 0.0f0 0.0f0)))

(defun %hook-line (dl x0 y0 x1 y1 thickness cx0 cy0 cx1 cy1 rgba)
  (declare (type gpu-display-list dl)
           (type fixnum x0 y0 x1 y1 thickness cx0 cy0 cx1 cy1)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (%gdl-push dl (+ (float x0 1.0f0) 0.5f0) (+ (float y0 1.0f0) 0.5f0)
             (+ (float x1 1.0f0) 0.5f0) (+ (float y1 1.0f0) 0.5f0)
             (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
             0.0f0 0.0f0 0.0f0 0.0f0
             (%u8->f (ldb (byte 8 24) rgba))
             (%u8->f (ldb (byte 8 16) rgba))
             (%u8->f (ldb (byte 8 8) rgba))
             (%u8->f (ldb (byte 8 0) rgba))
             0.0f0 0.0f0 0.0f0 0.0f0
             6.0f0 (float (max 1 thickness) 1.0f0) 0.0f0 0.0f0))

(defun gpu-ui-record-glyph-codepoint (dl font-sap cp px py rgba cx0 cy0 cx1 cy1)
  "Record a single FreeType glyph CODEPOINT into GPU-DISPLAY-LIST DL at physical
(PX, PY) clipped to [CX0..CX1) x [CY0..CY1). Returns physical advance (0 B steady-state)."
  (declare (type gpu-display-list dl)
           (type sb-sys:system-area-pointer font-sap)
           (type (unsigned-byte 32) cp rgba)
           (type fixnum px py cx0 cy0 cx1 cy1)
           (optimize (speed 3) (safety 1)))
  (let* ((atlas (%ensure-gpu-ui-atlas))
         (ge (%atlas-lookup-glyph atlas font-sap cp)))
    (if ge
        (progn
          (let ((gx (the fixnum (+ px (gge-left ge))))
                (gy (the fixnum (+ py (- (gge-ascender ge) (gge-top ge)))))
                (gw (gge-w ge))
                (gh (gge-h ge)))
            (declare (type fixnum gx gy gw gh))
            (when (and (gge-has-ink-p ge) (plusp gw) (plusp gh)
                       (< gx cx1) (< gy cy1)
                       (> (the fixnum (+ gx gw)) cx0)
                       (> (the fixnum (+ gy gh)) cy0))
              (%gdl-push dl (float gx 1.0f0) (float gy 1.0f0)
                         (float gw 1.0f0) (float gh 1.0f0)
                         (float cx0 1.0f0) (float cy0 1.0f0)
                         (float cx1 1.0f0) (float cy1 1.0f0)
                         (gge-u0 ge) (gge-v0 ge) (gge-u1 ge) (gge-v1 ge)
                         (%u8->f (ldb (byte 8 24) rgba))
                         (%u8->f (ldb (byte 8 16) rgba))
                         (%u8->f (ldb (byte 8 8) rgba))
                         (%u8->f (ldb (byte 8 0) rgba))
                         0.0f0 0.0f0 0.0f0 0.0f0
                         2.0f0 0.0f0 0.0f0 0.0f0)))
          (gge-advance ge))
        0)))

(defun %hook-text (dl font-sap text start end px py rgba cx0 cy0 cx1 cy1)
  "Record FreeType glyph quads for TEXT[START..END) into DL and return physical advance (0 B steady-state)."
  (declare (type gpu-display-list dl)
           (type sb-sys:system-area-pointer font-sap)
           (type string text)
           (type fixnum start end px py cx0 cy0 cx1 cy1)
           (type (unsigned-byte 32) rgba)
           (optimize (speed 3) (safety 1)))
  (let ((atlas (%ensure-gpu-ui-atlas))
        (pen px)
        (r (%u8->f (ldb (byte 8 24) rgba)))
        (g (%u8->f (ldb (byte 8 16) rgba)))
        (b (%u8->f (ldb (byte 8 8) rgba)))
        (a (%u8->f (ldb (byte 8 0) rgba)))
        (fcx0 (float cx0 1.0f0))
        (fcy0 (float cy0 1.0f0))
        (fcx1 (float cx1 1.0f0))
        (fcy1 (float cy1 1.0f0)))
    (declare (type fixnum pen)
             (type single-float r g b a fcx0 fcy0 fcx1 fcy1))
    (loop for i fixnum from start below end do
      (let* ((cp (char-code (char text i)))
             (ge (%atlas-lookup-glyph atlas font-sap cp)))
        (when ge
          (let ((gx (the fixnum (+ pen (gge-left ge))))
                (gy (the fixnum (+ py (- (gge-ascender ge) (gge-top ge)))))
                (gw (gge-w ge))
                (gh (gge-h ge)))
            (declare (type fixnum gx gy gw gh))
            (when (and (gge-has-ink-p ge) (plusp gw) (plusp gh)
                       (< gx cx1) (< gy cy1)
                       (> (the fixnum (+ gx gw)) cx0)
                       (> (the fixnum (+ gy gh)) cy0))
              (%gdl-push dl (float gx 1.0f0) (float gy 1.0f0)
                         (float gw 1.0f0) (float gh 1.0f0)
                         fcx0 fcy0 fcx1 fcy1
                         (gge-u0 ge) (gge-v0 ge) (gge-u1 ge) (gge-v1 ge)
                         r g b a
                         0.0f0 0.0f0 0.0f0 0.0f0
                         2.0f0 0.0f0 0.0f0 0.0f0)))
          (incf pen (gge-advance ge)))))
    (the fixnum (- pen px))))

(defun %hook-icon (dl source-canvas dx dy w h cx0 cy0 cx1 cy1 alpha)
  (declare (type gpu-display-list dl)
           (type fixnum dx dy w h cx0 cy0 cx1 cy1)
           (type (unsigned-byte 8) alpha)
           (optimize (speed 3) (safety 1)))
  (let* ((atlas (%ensure-gpu-ui-atlas))
         (ie (%atlas-lookup-icon atlas source-canvas)))
    (when ie
      (%gdl-push dl (float dx 1.0f0) (float dy 1.0f0) (float w 1.0f0) (float h 1.0f0)
                 (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
                 (gie-u0 ie) (gie-v0 ie) (gie-u1 ie) (gie-v1 ie)
                 1.0f0 1.0f0 1.0f0 (%u8->f alpha)
                 0.0f0 0.0f0 0.0f0 0.0f0
                 3.0f0 0.0f0 0.0f0 0.0f0)
      t)))

(defun %gdl-grow-aux-quads (dl)
  (let* ((old-cap (gdl-aux-quad-cap dl))
         (new-cap (* old-cap 2))
         (new-arr (make-array (* new-cap +gpu-ui-floats-per-prim+)
                              :element-type 'single-float :initial-element 0.0f0)))
    (replace new-arr (gdl-aux-quad-data dl))
    (setf (gdl-aux-quad-data dl) new-arr
          (gdl-aux-quad-cap dl) new-cap)))

(defun %gdl-alloc-aux-slot (dl)
  (let* ((idx (gdl-aux-count dl))
         (pool (gdl-aux-pool dl)))
    (when (>= idx (length pool))
      (let ((new-pool (make-array (* (length pool) 2) :initial-element nil)))
        (replace new-pool pool)
        (setf pool new-pool (gdl-aux-pool dl) new-pool)))
    (let ((b (or (svref pool idx)
                 (setf (svref pool idx) (make-gpu-aux-blit)))))
      (setf (gdl-aux-count dl) (1+ idx))
      b)))

(defun %hook-blit (dl source bgra-p sw sh dx dy dw dh cx0 cy0 cx1 cy1 alpha linear-p)
  "Record an interleaved dynamic image/canvas textured quad at the current z-order (0 B steady-state)."
  (when (and (plusp sw) (plusp sh) (plusp dw) (plusp dh) (< cx0 cx1) (< cy0 cy1))
    (let ((qidx (gdl-aux-quad-count dl)))
      (when (>= qidx (gdl-aux-quad-cap dl))
        (%gdl-grow-aux-quads dl))
      (let ((b (%gdl-alloc-aux-slot dl)))
        (setf (gab-prim-index b) (gdl-count dl)
              (gab-source b) source
              (gab-bgra-p b) (and bgra-p t)
              (gab-static-p b) nil
              (gab-sw b) sw
              (gab-sh b) sh
              (gab-linear-p b) (and linear-p t)
              (gab-quad-start b) qidx
              (gab-quad-count b) 1)
        (%gdl-write-prim (gdl-aux-quad-data dl) (the fixnum (* qidx +gpu-ui-floats-per-prim+))
                         (float dx 1.0f0) (float dy 1.0f0) (float dw 1.0f0) (float dh 1.0f0)
                         (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
                         0.0f0 0.0f0 1.0f0 1.0f0
                         1.0f0 1.0f0 1.0f0 (%u8->f alpha)
                         0.0f0 0.0f0 0.0f0 0.0f0
                         (if bgra-p 7.0f0 3.0f0) 0.0f0 0.0f0 0.0f0)
        (setf (gdl-aux-quad-count dl) (1+ qidx))
        t))))

(defun %hook-sprite (dl source sw sh u0 v0 u1 v1 dx dy dw dh cx0 cy0 cx1 cy1 linear-p)
  "Record a cached static sprite-sheet sub-quad into DL, coalescing consecutive
sprites from the same SOURCE sheet into a single instanced draw call (0 B steady-state)."
  (declare (type gpu-display-list dl)
           (type fixnum sw sh dx dy dw dh cx0 cy0 cx1 cy1)
           (type single-float u0 v0 u1 v1)
           (optimize (speed 3) (safety 1)))
  (when (and (plusp sw) (plusp sh) (plusp dw) (plusp dh) (< cx0 cx1) (< cy0 cy1))
    (let ((qidx (gdl-aux-quad-count dl)))
      (when (>= qidx (gdl-aux-quad-cap dl))
        (%gdl-grow-aux-quads dl))
      (let* ((ac (gdl-aux-count dl))
             (pcount (gdl-count dl))
             (lin-p (and linear-p t))
             (last (when (plusp ac) (svref (gdl-aux-pool dl) (the fixnum (1- ac))))))
        (if (and last
                 (gab-static-p last)
                 (eq (gab-source last) source)
                 (eq (gab-linear-p last) lin-p)
                 (= (gab-prim-index last) pcount))
            (incf (gab-quad-count last))
            (let ((b (%gdl-alloc-aux-slot dl)))
              (setf (gab-prim-index b) pcount
                    (gab-source b) source
                    (gab-bgra-p b) t
                    (gab-static-p b) t
                    (gab-sw b) sw
                    (gab-sh b) sh
                    (gab-linear-p b) lin-p
                    (gab-quad-start b) qidx
                    (gab-quad-count b) 1)))
        (%gdl-write-prim (gdl-aux-quad-data dl) (the fixnum (* qidx +gpu-ui-floats-per-prim+))
                         (float dx 1.0f0) (float dy 1.0f0) (float dw 1.0f0) (float dh 1.0f0)
                         (float cx0 1.0f0) (float cy0 1.0f0) (float cx1 1.0f0) (float cy1 1.0f0)
                         u0 v0 u1 v1
                         1.0f0 1.0f0 1.0f0 1.0f0
                         0.0f0 0.0f0 0.0f0 0.0f0
                         7.0f0 0.0f0 0.0f0 0.0f0)
        (setf (gdl-aux-quad-count dl) (the fixnum (1+ qidx)))
        t))))

;;; ---------------------------------------------------------------------------
;;; Flush Path 1: Tier 0 Shared-Context (Zero Second Mesa Context!)
;;; ---------------------------------------------------------------------------

(defun %upload-aux-to-hal (backend rt blit)
  (let ((src (gab-source blit))
        (sw (gab-sw blit))
        (sh (gab-sh blit)))
    (when (gab-static-p blit)
      (let* ((cache (hur-sheet-tex-cache rt))
             (cached (gethash src cache)))
        (when (and (integerp cached) (plusp cached))
          (return-from %upload-aux-to-hal cached))
        (let ((tid (cond
                     ((typep src '(simple-array (unsigned-byte 32) (*)))
                      (sb-sys:with-pinned-objects (src)
                        (gx.shader-hal:hal-shader-upload-atlas backend 0 sw sh (sb-sys:vector-sap src))))
                     ((typep src '(simple-array (unsigned-byte 8) (*)))
                      (sb-sys:with-pinned-objects (src)
                        (gx.shader-hal:hal-shader-upload-atlas backend 0 sw sh (sb-sys:vector-sap src))))
                     (t 0))))
          (when (and (integerp tid) (plusp tid))
            (setf (gethash src cache) tid)
            (return-from %upload-aux-to-hal tid))
          (return-from %upload-aux-to-hal 0))))
    (cond
      ((typep src 'generix.canvas:rgba-canvas)
       (setf (hur-aux-tex rt)
             (gx.shader-hal:hal-shader-upload-atlas backend (hur-aux-tex rt)
                                                    sw sh (generix.canvas:canvas-sap src))))
      ((typep src '(simple-array (unsigned-byte 8) (*)))
       (sb-sys:with-pinned-objects (src)
         (setf (hur-aux-tex rt)
               (gx.shader-hal:hal-shader-upload-atlas backend (hur-aux-tex rt)
                                                      sw sh (sb-sys:vector-sap src)))))
      ((typep src '(simple-array (unsigned-byte 32) (*)))
       (sb-sys:with-pinned-objects (src)
         (setf (hur-aux-tex rt)
               (gx.shader-hal:hal-shader-upload-atlas backend (hur-aux-tex rt)
                                                      sw sh (sb-sys:vector-sap src)))))
      (t 0))))

(defun gpu-dl-flush-to-hal (dl backend target-tex-id
                            &key (clear-p t) (cr 0.0f0) (cg 0.0f0) (cb 0.0f0) (ca 1.0f0)
                                 pointer-x pointer-y)
  "Flush GPU-DISPLAY-LIST DL directly into Tier 0 ping-pong FBO TARGET-TEX-HANDLE
inside BACKEND's wlroots GLES context (zero second Mesa context, zero DMA-BUF).
Returns T on success or NIL if Tier 0 UI batching is unavailable."
  (let ((rt (%ensure-hal-ui-runtime backend))
        (atlas (%ensure-gpu-ui-atlas)))
    (unless (and rt (plusp target-tex-id))
      (return-from gpu-dl-flush-to-hal nil))
    (multiple-value-bind (epx epy emode estr) (%fill-ui-env pointer-x pointer-y)
      (gx.shader-hal:hal-shader-set-ui-env backend epx epy emode estr)
      (let ((pv *gpu-ui-ptr-vec*))
        (gx.shader-hal:hal-shader-set-ui-ptr backend
                                             (aref pv 0) (aref pv 1) (aref pv 2) (aref pv 3))))
    (let ((t0 (get-internal-real-time))
          (pipe (if (and generix.theme:*minimal-session-p*
                         (eq *gpu-ui-materials-mode* :off)
                         (or (eq *gpu-ui-pointer-style* :auto)
                             (eq *gpu-ui-pointer-style* :off)
                             (zerop *gpu-ui-pointer-intensity*)))
                    (hur-pipe-minimal rt)
                    (hur-pipe-full rt)))
          (count (gdl-count dl))
          (aux-count (gdl-aux-count dl))
          (ok nil))
      (when (or (zerop (hur-atlas-tex rt))
                (/= (hur-atlas-gen rt) (gua-generation atlas)))
        (let ((abuf (the (simple-array (unsigned-byte 8) (*)) (gua-buf atlas)))
              (asize (gua-size atlas)))
          (sb-sys:with-pinned-objects (abuf)
            (let ((tid (gx.shader-hal:hal-shader-upload-atlas backend (hur-atlas-tex rt)
                                                              asize asize (sb-sys:vector-sap abuf))))
              (setf (hur-atlas-tex rt) tid
                    (hur-atlas-gen rt) (gua-generation atlas))))))
      (let ((arr (gdl-data dl))
            (atex (hur-atlas-tex rt)))
        (if (zerop aux-count)
            ;; Fast path (99% of frames): literally ONE Tier 0 draw call!
            (sb-sys:with-pinned-objects (arr)
              (setf ok (gx.shader-hal:hal-shader-draw-ui-batch
                        backend pipe target-tex-id atex
                        (sb-sys:vector-sap arr) count
                        :clear-p clear-p :swap-p t :linear-p nil
                        :cr cr :cg cg :cb cb :ca ca)))
            ;; Z-ordered interleaved auxiliary image/canvas & cached sprite-sheet batches
            (let ((cursor 0)
                  (did-clear nil)
                  (pool (gdl-aux-pool dl))
                  (qarr (gdl-aux-quad-data dl)))
              (setf ok t)
              (dotimes (bi aux-count)
                (let* ((b (svref pool bi))
                       (end (min count (gab-prim-index b))))
                  (when (or (> end cursor) (and clear-p (not did-clear)))
                    (sb-sys:with-pinned-objects (arr)
                      (let ((seg-sap (sb-sys:sap+ (sb-sys:vector-sap arr)
                                                  (* cursor +gpu-ui-bytes-per-prim+))))
                        (unless (gx.shader-hal:hal-shader-draw-ui-batch
                                 backend pipe target-tex-id atex seg-sap (- end cursor)
                                 :clear-p (and clear-p (not did-clear)) :swap-p nil :linear-p nil
                                 :cr cr :cg cg :cb cb :ca ca)
                          (setf ok nil))))
                    (setf did-clear t cursor end))
                  (let ((aux-tex (%upload-aux-to-hal backend rt b))
                        (qstart (gab-quad-start b))
                        (qcnt (gab-quad-count b)))
                    (when (and (plusp aux-tex) (plusp qcnt))
                      (sb-sys:with-pinned-objects (qarr)
                        (let ((qsap (sb-sys:sap+ (sb-sys:vector-sap qarr)
                                                 (* qstart +gpu-ui-bytes-per-prim+))))
                          (unless (gx.shader-hal:hal-shader-draw-ui-batch
                                   backend pipe target-tex-id aux-tex qsap qcnt
                                   :clear-p (and clear-p (not did-clear)) :swap-p nil
                                   :linear-p (gab-linear-p b)
                                   :cr cr :cg cg :cb cb :ca ca)
                            (setf ok nil))))
                      (setf did-clear t)))))
              ;; Final tail segment + ping-pong buffer swap
              (sb-sys:with-pinned-objects (arr)
                (let ((seg-sap (sb-sys:sap+ (sb-sys:vector-sap arr)
                                            (* cursor +gpu-ui-bytes-per-prim+))))
                  (unless (gx.shader-hal:hal-shader-draw-ui-batch
                           backend pipe target-tex-id atex seg-sap (- count cursor)
                           :clear-p (and clear-p (not did-clear)) :swap-p t :linear-p nil
                           :cr cr :cg cg :cb cb :ca ca)
                    (setf ok nil)))))))
      (setf (gdl-last-flush-ms dl)
            (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                  (float internal-time-units-per-second 1.0d0)))
                   1.0f0)
            (gdl-last-prim-count dl) (+ count (gdl-aux-quad-count dl))
            (gdl-last-backend dl) :tier0-shared)
      ok)))

;;; ---------------------------------------------------------------------------
;;; Flush Path 2: Standalone glisp/egl Fallback (Pixman / Mock / Parity)
;;; ---------------------------------------------------------------------------

(defun %ensure-dl-egl-mesh (dl rt)
  (when (and (plusp (gdl-aux-vbo dl))
             (< (gdl-aux-vbo-cap dl) (gdl-aux-quad-cap dl)))
    (when (plusp (gdl-aux-mesh-id dl))
      (ignore-errors (gx.shader-hal:egl-shader-destroy-mesh (gdl-aux-mesh-id dl)))
      (setf (gdl-aux-mesh-id dl) 0))
    (ignore-errors (gx.shader-hal:egl-shader-destroy-ssbo (gdl-aux-vbo dl)))
    (setf (gdl-aux-vbo dl) 0 (gdl-aux-vbo-cap dl) 0))
  (when (zerop (gdl-mesh-id dl))
    (let* ((cap (gdl-capacity dl))
           (vbo (gx.shader-hal:egl-shader-create-ssbo (* cap +gpu-ui-bytes-per-prim+)))
           (mesh (when (and vbo (plusp vbo))
                   (gx.shader-hal:egl-shader-create-mesh
                    (list (list :location 0 :components 2 :buffer (eur-quad-vbo rt) :stride 8 :offset 0 :divisor 0)
                          (list :location 1 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 0  :divisor 1)
                          (list :location 2 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 16 :divisor 1)
                          (list :location 3 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 32 :divisor 1)
                          (list :location 4 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 48 :divisor 1)
                          (list :location 5 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 64 :divisor 1)
                          (list :location 6 :components 4 :buffer vbo :stride +gpu-ui-bytes-per-prim+ :offset 80 :divisor 1))))))
      (setf (gdl-inst-vbo dl) (or vbo 0)
            (gdl-mesh-id dl) (or mesh 0))))
  (when (zerop (gdl-aux-mesh-id dl))
    (let* ((acap (gdl-aux-quad-cap dl))
           (avbo (gx.shader-hal:egl-shader-create-ssbo (* acap +gpu-ui-bytes-per-prim+)))
           (amesh (when (and avbo (plusp avbo))
                    (gx.shader-hal:egl-shader-create-mesh
                     (list (list :location 0 :components 2 :buffer (eur-quad-vbo rt) :stride 8 :offset 0 :divisor 0)
                           (list :location 1 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 0  :divisor 1)
                           (list :location 2 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 16 :divisor 1)
                           (list :location 3 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 32 :divisor 1)
                           (list :location 4 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 48 :divisor 1)
                           (list :location 5 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 64 :divisor 1)
                           (list :location 6 :components 4 :buffer avbo :stride +gpu-ui-bytes-per-prim+ :offset 80 :divisor 1))))))
      (setf (gdl-aux-vbo dl) (or avbo 0)
            (gdl-aux-mesh-id dl) (or amesh 0)
            (gdl-aux-vbo-cap dl) (if (and amesh (plusp amesh)) acap 0))))
  (and (plusp (gdl-mesh-id dl)) (plusp (gdl-aux-mesh-id dl))))

(defun %egl-upload-slice (vbo arr start-prim count)
  (when (plusp count)
    (sb-sys:with-pinned-objects (arr)
      (let ((ctx (glisp.egl::%ensure-egl-ctx))
            (addr glisp.egl::*addr-egl-upload-ssbo*)
            (src-sap (sb-sys:sap+ (sb-sys:vector-sap arr)
                                  (* start-prim +gpu-ui-bytes-per-prim+)))
            (n-bytes (* count +gpu-ui-bytes-per-prim+)))
        (when (and ctx addr)
          (sb-alien:alien-funcall
           (sb-alien:sap-alien
            (sb-sys:int-sap addr)
            (function sb-alien:int
                      sb-sys:system-area-pointer
                      (sb-alien:unsigned 32)
                      (sb-alien:unsigned 32)
                      (sb-alien:unsigned 32)
                      sb-sys:system-area-pointer))
           ctx vbo 0 n-bytes src-sap))))))

(defun %egl-upload-aux (rt blit)
  (let ((sw (gab-sw blit))
        (sh (gab-sh blit))
        (src (gab-source blit)))
    (when (gab-static-p blit)
      (let* ((cache (eur-sheet-tex-cache rt))
             (cached (gethash src cache)))
        (when (and (integerp cached) (plusp cached))
          (gx.shader-hal:egl-shader-set-texture-filter cached (if (gab-linear-p blit) :linear :nearest))
          (setf (third (first (eur-aux-uniforms rt))) cached)
          (return-from %egl-upload-aux cached))
        (let ((tid (gx.shader-hal:egl-shader-create-texture sw sh
                                                            :filter (if (gab-linear-p blit) :linear :nearest))))
          (when (and (integerp tid) (plusp tid))
            (cond
              ((typep src '(simple-array (unsigned-byte 32) (*)))
               (sb-sys:with-pinned-objects (src)
                 (glisp.egl:egl-update-rgba-sap tid (sb-sys:vector-sap src) sw sh (* sw 4))))
              ((typep src '(simple-array (unsigned-byte 8) (*)))
               (sb-sys:with-pinned-objects (src)
                 (glisp.egl:egl-update-rgba-sap tid (sb-sys:vector-sap src) sw sh (* sw 4)))))
            (setf (gethash src cache) tid
                  (third (first (eur-aux-uniforms rt))) tid)
            (return-from %egl-upload-aux tid))
          (return-from %egl-upload-aux nil))))
    (when (or (zerop (eur-aux-tex rt)) (/= (eur-aux-w rt) sw) (/= (eur-aux-h rt) sh))
      (when (plusp (eur-aux-tex rt))
        (ignore-errors (gx.shader-hal:egl-shader-destroy-texture (eur-aux-tex rt))))
      (let ((tid (gx.shader-hal:egl-shader-create-texture sw sh
                                                          :filter (if (gab-linear-p blit) :linear :nearest))))
        (setf (eur-aux-tex rt) (or tid 0)
              (eur-aux-w rt) sw
              (eur-aux-h rt) sh)))
    (when (plusp (eur-aux-tex rt))
      (setf (third (first (eur-aux-uniforms rt))) (eur-aux-tex rt))
      (gx.shader-hal:egl-shader-set-texture-filter (eur-aux-tex rt)
                                                   (if (gab-linear-p blit) :linear :nearest))
      (cond
        ((typep src 'generix.canvas:rgba-canvas)
         ;; Upload raw BGRA bytes directly via GL_RGBA (shader kind=7 swizzles .bgr!)
         (glisp.egl:egl-update-rgba-sap (eur-aux-tex rt) (generix.canvas:canvas-sap src)
                                        sw sh (generix.canvas:canvas-stride src)))
        ((typep src '(simple-array (unsigned-byte 8) (*)))
         (sb-sys:with-pinned-objects (src)
           (glisp.egl:egl-update-rgba-sap (eur-aux-tex rt) (sb-sys:vector-sap src)
                                          sw sh (* sw 4))))
        ((typep src '(simple-array (unsigned-byte 32) (*)))
         (sb-sys:with-pinned-objects (src)
           (glisp.egl:egl-update-rgba-sap (eur-aux-tex rt) (sb-sys:vector-sap src)
                                          sw sh (* sw 4)))))
      (eur-aux-tex rt))))

(defun gpu-dl-flush-to-target (dl target-id &key (clear #(0.0f0 0.0f0 0.0f0 1.0f0))
                                                pointer-x pointer-y)
  "Upload all recorded primitives in GPU-DISPLAY-LIST DL and draw them into
standalone glisp/egl offscreen FBO TARGET-ID inside a single batched EGL scope.
Returns T on success or NIL on failure."
  (let ((rt (%ensure-egl-ui-runtime))
        (atlas (%ensure-gpu-ui-atlas)))
    (unless (and rt (plusp target-id) (%ensure-dl-egl-mesh dl rt))
      (return-from gpu-dl-flush-to-target nil))
    (%fill-ui-env pointer-x pointer-y)
    (let ((t0 (get-internal-real-time))
          (pipe (if (and generix.theme:*minimal-session-p*
                         (eq *gpu-ui-materials-mode* :off)
                         (or (eq *gpu-ui-pointer-style* :auto)
                             (eq *gpu-ui-pointer-style* :off)
                             (zerop *gpu-ui-pointer-intensity*)))
                    (eur-pipe-minimal rt)
                    (eur-pipe-full rt)))
          (count (gdl-count dl))
          (aux-count (gdl-aux-count dl))
          (ok nil))
      (gx.shader-hal:with-egl-shader-batch ()
        (let ((asize (gua-size atlas)))
          (when (or (zerop (eur-atlas-tex rt)) (/= (eur-atlas-size rt) asize))
            (when (plusp (eur-atlas-tex rt))
              (ignore-errors (gx.shader-hal:egl-shader-destroy-texture (eur-atlas-tex rt))))
            (let ((tid (gx.shader-hal:egl-shader-create-texture asize asize :filter :nearest)))
              (setf (eur-atlas-tex rt) (or tid 0)
                    (eur-atlas-size rt) asize
                    (eur-atlas-gen rt) -1
                    (third (first (eur-uniforms rt))) (or tid 0))))
          (when (and (plusp (eur-atlas-tex rt))
                     (/= (eur-atlas-gen rt) (gua-generation atlas)))
            (let ((abuf (the (simple-array (unsigned-byte 8) (*)) (gua-buf atlas))))
              (sb-sys:with-pinned-objects (abuf)
                (glisp.egl:egl-update-rgba-sap (eur-atlas-tex rt)
                                               (sb-sys:vector-sap abuf)
                                               asize asize (* asize 4))))
            (setf (eur-atlas-gen rt) (gua-generation atlas))))
        (let ((arr (gdl-data dl)))
          (cond
            ((zerop aux-count)
             (if (plusp count)
                 (progn
                   (%egl-upload-slice (gdl-inst-vbo dl) arr 0 count)
                   (setf ok (gx.shader-hal:egl-shader-draw-instanced
                             pipe (gdl-mesh-id dl) target-id 6 count
                             :mode :triangles :uniforms (eur-uniforms rt)
                             :clear clear :blend :alpha)))
                 (setf ok t)))
            (t
             (let ((cursor 0)
                   (did-clear nil)
                   (pool (gdl-aux-pool dl))
                   (qarr (gdl-aux-quad-data dl)))
               (setf ok t)
               (dotimes (bi aux-count)
                 (let* ((b (svref pool bi))
                        (end (min count (gab-prim-index b))))
                   (when (> end cursor)
                     (%egl-upload-slice (gdl-inst-vbo dl) arr cursor (- end cursor))
                     (unless (gx.shader-hal:egl-shader-draw-instanced
                              pipe (gdl-mesh-id dl) target-id 6 (- end cursor)
                              :mode :triangles :uniforms (eur-uniforms rt)
                              :clear (unless did-clear clear) :blend :alpha)
                       (setf ok nil))
                     (setf did-clear t cursor end))
                   (let ((qstart (gab-quad-start b))
                         (qcnt (gab-quad-count b)))
                     (when (and (plusp qcnt) (%egl-upload-aux rt b))
                       (%egl-upload-slice (gdl-aux-vbo dl) qarr qstart qcnt)
                       (unless (gx.shader-hal:egl-shader-draw-instanced
                                pipe (gdl-aux-mesh-id dl) target-id 6 qcnt
                                :mode :triangles :uniforms (eur-aux-uniforms rt)
                                :clear (unless did-clear clear) :blend :alpha)
                         (setf ok nil))
                       (setf did-clear t)))))
               (when (> count cursor)
                 (%egl-upload-slice (gdl-inst-vbo dl) arr cursor (- count cursor))
                 (unless (gx.shader-hal:egl-shader-draw-instanced
                          pipe (gdl-mesh-id dl) target-id 6 (- count cursor)
                          :mode :triangles :uniforms (eur-uniforms rt)
                          :clear (unless did-clear clear) :blend :alpha)
                   (setf ok nil))))))))
      (setf (gdl-last-flush-ms dl)
            (float (* 1000.0d0 (/ (- (get-internal-real-time) t0)
                                  (float internal-time-units-per-second 1.0d0)))
                   1.0f0)
            (gdl-last-prim-count dl) (+ count (gdl-aux-quad-count dl))
            (gdl-last-backend dl) :egl)
      ok)))

(defun gpu-ui-stats (dl)
  "Return a plist summarizing the most recent GPU UI frame for DL:
\(:BACKEND :PRIMITIVES :FLUSH-MS :GLYPHS :ICONS :ATLAS-SIZE :CAPACITY)."
  (list :backend (if dl (gdl-last-backend dl) :none)
        :primitives (if dl (gdl-last-prim-count dl) 0)
        :flush-ms (if dl (gdl-last-flush-ms dl) 0.0f0)
        :glyphs (gpu-ui-atlas-glyph-count)
        :icons (gpu-ui-atlas-icon-count)
        :atlas-size (if *gpu-ui-atlas* (gua-size *gpu-ui-atlas*) 0)
        :capacity (if dl (gdl-capacity dl) 0)))

;;; ---------------------------------------------------------------------------
;;; Desktop Chrome & Overlay GPU-UI Surface Lifecycle (0 B Steady-State)
;;; ---------------------------------------------------------------------------

(defstruct (overlay-gpu-state (:conc-name ogs-))
  (dl nil)
  (mode nil :type (or null keyword))
  (egl-target-id 0 :type fixnum)
  (transparent-p nil :type boolean))

(defvar *overlay-gpu-states* (make-hash-table :test #'eq :weakness :key :synchronized t)
  "Weak-key map from GPU-UI overlay RGBA-CANVAS to its OVERLAY-GPU-STATE.")

(defparameter *gpu-clear-opaque* #(0.0f0 0.0f0 0.0f0 1.0f0))
(defparameter *gpu-clear-transparent* #(0.0f0 0.0f0 0.0f0 0.0f0))

(defun gpu-ui-desired-mode (backend)
  "Return the active GPU-UI execution mode for BACKEND (:TIER0-SHARED, :EGL, or NIL)."
  (cond
    ((not *gpu-ui-enabled-p*) nil)
    ((gpu-ui-tier0-available-p backend) :tier0-shared)
    ((gpu-ui-available-p backend) :egl)
    (t nil)))

(defun gpu-ui-overlay-mode (canvas)
  "Return the attached GPU-UI overlay mode for CANVAS (:TIER0-SHARED, :EGL, or NIL) with 0 B GC."
  (when (and canvas (not (zerop (hash-table-count *overlay-gpu-states*))))
    (let ((st (gethash canvas *overlay-gpu-states*)))
      (and st (ogs-mode st)))))

(defun gpu-ui-detach-overlay (canvas)
  "Release any GPU-UI overlay display list and EGL target attached to CANVAS."
  (when (and canvas (not (zerop (hash-table-count *overlay-gpu-states*))))
    (let ((st (gethash canvas *overlay-gpu-states*)))
      (when st
        (remhash canvas *overlay-gpu-states*)
        (generix.canvas::attach-canvas-gpu-dl canvas nil)
        (when (plusp (ogs-egl-target-id st))
          (ignore-errors (gx.shader-hal:egl-shader-target-destroy (ogs-egl-target-id st)))
          (setf (ogs-egl-target-id st) 0))
        (when (ogs-dl st)
          (ignore-errors (gpu-dl-destroy (ogs-dl st)))
          (setf (ogs-dl st) nil)))))
  (values))

(defun gpu-ui-attach-overlay (backend canvas pw ph &key transparent-p)
  "Attach a GPU-UI display list to overlay CANVAS (physical PW x PH).
Returns (VALUES HAL-TEX-HANDLE MODE) where HAL-TEX-HANDLE is a Tier 0 shared-context
target handle in :TIER0-SHARED mode, or 0 when caller should create a regular HAL texture."
  (gpu-ui-detach-overlay canvas)
  (let ((mode (gpu-ui-desired-mode backend)))
    (case mode
      (:tier0-shared
       (let ((t0-tex (gx.shader-hal:hal-shader-target-create backend pw ph))
             (dl (make-gpu-display-list :capacity 2048)))
         (if (and dl t0-tex (plusp t0-tex))
             (progn
               (setf (gethash canvas *overlay-gpu-states*)
                     (make-overlay-gpu-state :dl dl :mode :tier0-shared
                                             :egl-target-id 0
                                             :transparent-p (and transparent-p t)))
               (generix.canvas::attach-canvas-gpu-dl canvas dl)
               (values t0-tex :tier0-shared))
             (progn
               (when (and t0-tex (plusp t0-tex))
                 (ignore-errors (generix.hal:backend-destroy-texture backend t0-tex)))
               (when dl (ignore-errors (gpu-dl-destroy dl)))
               (values 0 nil)))))
      (:egl
       (let ((tid (gx.shader-hal:egl-shader-target-create pw ph :filter :nearest))
             (dl (make-gpu-display-list :capacity 2048)))
         (if (and dl tid (plusp tid))
             (progn
               (setf (gethash canvas *overlay-gpu-states*)
                     (make-overlay-gpu-state :dl dl :mode :egl
                                             :egl-target-id tid
                                             :transparent-p (and transparent-p t)))
               (generix.canvas::attach-canvas-gpu-dl canvas dl)
               (values 0 :egl))
             (progn
               (when (and tid (plusp tid))
                 (ignore-errors (gx.shader-hal:egl-shader-target-destroy tid)))
               (when dl (ignore-errors (gpu-dl-destroy dl)))
               (values 0 nil)))))
      (otherwise (values 0 nil)))))

(defun gpu-ui-flush-overlay (backend tex canvas)
  "If CANVAS has an attached GPU-UI overlay state, flush its recorded display list into
HAL texture TEX, reset the display list for the next frame, and return T. Returns NIL
for classic CPU canvases (0 B GC)."
  (when (and canvas (not (zerop (hash-table-count *overlay-gpu-states*))))
    (let ((st (gethash canvas *overlay-gpu-states*)))
      (when st
        (let ((dl (ogs-dl st))
              (trans-p (ogs-transparent-p st)))
          (when dl
            (ecase (ogs-mode st)
              (:tier0-shared
               (gpu-dl-flush-to-hal dl backend tex :clear-p t
                                    :cr 0.0f0 :cg 0.0f0 :cb 0.0f0
                                    :ca (if trans-p 0.0f0 1.0f0)))
              (:egl
               (let ((tid (ogs-egl-target-id st)))
                 (when (plusp tid)
                   (gpu-dl-flush-to-target dl tid
                                           :clear (if trans-p
                                                      *gpu-clear-transparent*
                                                      *gpu-clear-opaque*))
                   (when (gx.shader-hal:egl-shader-readback-to-canvas tid canvas)
                     (generix.hal:backend-upload-texture
                      backend tex 0 0
                      (generix.canvas:canvas-pixel-width canvas)
                      (generix.canvas:canvas-pixel-height canvas)
                      (generix.canvas:canvas-sap canvas)
                      (generix.canvas:canvas-stride canvas)))))))
            (gpu-dl-reset dl))
          t)))))

;;; Install recorder hooks into generix.canvas and generix.icons at load time
(setf generix.canvas::*gpu-ui-fill-rect-hook*      #'%hook-fill-rect
      generix.canvas::*gpu-ui-machined-sheen-hook* #'%hook-machined-sheen
      generix.canvas::*gpu-ui-drop-shadow-hook*    #'%hook-drop-shadow
      generix.canvas::*gpu-ui-disc-hook*           #'%hook-disc
      generix.canvas::*gpu-ui-line-hook*           #'%hook-line
      generix.canvas::*gpu-ui-text-hook*           #'%hook-text
      generix.canvas::*gpu-ui-blit-hook*           #'%hook-blit
      generix.canvas::*gpu-ui-sprite-hook*         #'%hook-sprite
      generix.canvas::*gpu-ui-destroy-canvas-hook* #'gpu-ui-detach-overlay
      generix.icons::*gpu-ui-icon-hook*            #'%hook-icon)
