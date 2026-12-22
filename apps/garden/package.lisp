(defpackage #:generix.garden
  (:use #:cl #:generix.protocol #:generix.ui #:generix.canvas #:generix.theme)
  (:local-nicknames (#:egl #:glisp.egl) (#:win #:generix.windows)
                    (#:session #:generix.session) (#:wm #:generix.tier1))
  (:export #:garden-app #:open-garden #:garden-package-version #:garden-package-self-check
           #:sapling #:grow-to #:prune #:branch-form #:branch-life #:maple-root))
(in-package #:generix.garden)

;; Keep the data passes private. They require specific textures and are
;; unsuitable for the desktop's catalogue of standalone backdrops.
(defmacro defpass (name options &body body)
  (let ((fn (intern (format nil "~A-PASS" name))))
    `(defun ,fn ()
       (glisp:compile-shader-glsl ',body :uniforms ',(getf options :uniforms)
                                        :premultiply nil))))
